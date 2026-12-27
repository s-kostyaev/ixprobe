open! Core

let protocol_version = "ixprobe.v1"

module Request = struct
  type t =
    | Ping
    | Status
    | Open of
        { url : string
        ; viewport : Ixprobe_core.Viewport.t option
        ; headed : bool option
        }
    | Reload
    | Resize of Ixprobe_core.Viewport.t
    | Handoff of
        { url : string option
        ; reason : string option
        }
    | Resume of { headless : bool }
    | Snapshot of
        { interactive_only : bool
        ; max_nodes : int
        ; out_path : string option
        }
    | Inspect of { target : string }
    | Click of { target : string }
    | Fill of
        { target : string
        ; value : string
        }
    | Press of
        { key : string
        ; target : string option
        }
    | Scroll of
        { x : int
        ; y : int
        ; target : string option
        }
    | Eval of { js : string }
    | Check
    | Console of
        { level : string
        ; since_last : bool
        ; limit : int
        }
    | Network of
        { failed_only : bool
        ; since_last : bool
        ; limit : int
        }
    | Screenshot of
        { out_path : string option
        ; full_page : bool
        ; selector : string option
        ; annotate : bool
        }
    | Close of { shutdown : bool }

  let opt_string name = Option.map ~f:(fun v -> name, `String v)

  let to_yojson t =
    let cmd, extra =
      match t with
      | Ping -> "ping", []
      | Status -> "status", []
      | Open { url; viewport; headed } ->
        ( "open"
        , List.filter_opt
            [ Some ("url", `String url)
            ; Option.map viewport ~f:(fun vp ->
                "viewport", Ixprobe_core.Viewport.to_yojson vp)
            ; Option.map headed ~f:(fun h -> "headed", `Bool h)
            ] )
      | Reload -> "reload", []
      | Resize vp -> "resize", [ "viewport", Ixprobe_core.Viewport.to_yojson vp ]
      | Handoff { url; reason } ->
        "handoff", List.filter_opt [ opt_string "url" url; opt_string "reason" reason ]
      | Resume { headless } -> "resume", [ "headless", `Bool headless ]
      | Snapshot { interactive_only; max_nodes; out_path } ->
        ( "snapshot"
        , List.filter_opt
            [ Some ("interactive_only", `Bool interactive_only)
            ; Some ("max_nodes", `Int max_nodes)
            ; opt_string "out_path" out_path
            ] )
      | Inspect { target } -> "inspect", [ "target", `String target ]
      | Click { target } -> "click", [ "target", `String target ]
      | Fill { target; value } ->
        "fill", [ "target", `String target; "value", `String value ]
      | Press { key; target } ->
        "press", List.filter_opt [ Some ("key", `String key); opt_string "target" target ]
      | Scroll { x; y; target } ->
        ( "scroll"
        , List.filter_opt
            [ Some ("x", `Int x); Some ("y", `Int y); opt_string "target" target ] )
      | Eval { js } -> "eval", [ "js", `String js ]
      | Check -> "check", []
      | Console { level; since_last; limit } ->
        ( "console"
        , [ "level", `String level
          ; "since_last", `Bool since_last
          ; "limit", `Int limit
          ] )
      | Network { failed_only; since_last; limit } ->
        ( "network"
        , [ "failed_only", `Bool failed_only
          ; "since_last", `Bool since_last
          ; "limit", `Int limit
          ] )
      | Screenshot { out_path; full_page; selector; annotate } ->
        ( "screenshot"
        , List.filter_opt
            [ opt_string "out_path" out_path
            ; Some ("full_page", `Bool full_page)
            ; opt_string "selector" selector
            ; Some ("annotate", `Bool annotate)
            ] )
      | Close { shutdown } ->
        "close", if shutdown then [ "shutdown", `Bool true ] else []
    in
    `Assoc (("protocol", `String protocol_version) :: ("cmd", `String cmd) :: extra)
  ;;

  let assoc_find fields k = List.Assoc.find fields k ~equal:String.equal

  let req_string fields k =
    match assoc_find fields k with
    | Some (`String s) -> Ok s
    | _ -> Error (sprintf "Missing or invalid string field %S." k)
  ;;

  let opt_string_field fields k =
    match assoc_find fields k with
    | None | Some `Null -> Ok None
    | Some (`String s) -> Ok (Some s)
    | _ -> Error (sprintf "Invalid optional string field %S." k)
  ;;

  let opt_bool_field fields k =
    match assoc_find fields k with
    | None | Some `Null -> Ok None
    | Some (`Bool b) -> Ok (Some b)
    | _ -> Error (sprintf "Invalid optional boolean field %S." k)
  ;;

  let bool_field ~default fields k =
    match assoc_find fields k with
    | None | Some `Null -> Ok default
    | Some (`Bool b) -> Ok b
    | _ -> Error (sprintf "Invalid boolean field %S." k)
  ;;

  let int_field ~default fields k =
    match assoc_find fields k with
    | None | Some `Null -> Ok default
    | Some (`Int i) -> Ok i
    | _ -> Error (sprintf "Invalid integer field %S." k)
  ;;

  let parse_viewport = function
    | `Assoc vf ->
      (match assoc_find vf "width", assoc_find vf "height" with
       | Some (`Int width), Some (`Int height)
         when width >= 200 && width <= 3840 && height >= 200 && height <= 4320 ->
         Ok { Ixprobe_core.Viewport.width; height }
       | _ -> Error "Invalid viewport object.")
    | _ -> Error "Invalid viewport object."
  ;;

  let of_yojson = function
    | `Assoc fields ->
      let open Result.Let_syntax in
      let%bind proto = req_string fields "protocol" in
      let%bind () =
        if String.equal proto protocol_version
        then Ok ()
        else Error (sprintf "Unsupported protocol %S." proto)
      in
      let%bind cmd = req_string fields "cmd" in
      (match cmd with
       | "ping" -> Ok Ping
       | "status" -> Ok Status
       | "open" ->
         let%bind url = req_string fields "url" in
         let%bind viewport =
           match assoc_find fields "viewport" with
           | None | Some `Null -> Ok None
           | Some v -> parse_viewport v >>| Option.some
         in
         let%bind headed = opt_bool_field fields "headed" in
         Ok (Open { url; viewport; headed })
       | "reload" -> Ok Reload
       | "resize" ->
         (match assoc_find fields "viewport" with
          | Some v -> parse_viewport v >>| fun vp -> Resize vp
          | None -> Error "Missing viewport.")
       | "handoff" ->
         let%bind url = opt_string_field fields "url" in
         let%bind reason = opt_string_field fields "reason" in
         Ok (Handoff { url; reason })
       | "resume" ->
         let%bind headless = bool_field ~default:true fields "headless" in
         Ok (Resume { headless })
       | "snapshot" ->
         let%bind interactive_only =
           bool_field ~default:false fields "interactive_only"
         in
         let%bind max_nodes = int_field ~default:400 fields "max_nodes" in
         let%bind out_path = opt_string_field fields "out_path" in
         Ok (Snapshot { interactive_only; max_nodes; out_path })
       | "inspect" ->
         let%bind target = req_string fields "target" in
         Ok (Inspect { target })
       | "click" ->
         let%bind target = req_string fields "target" in
         Ok (Click { target })
       | "fill" ->
         let%bind target = req_string fields "target" in
         let%bind value = req_string fields "value" in
         Ok (Fill { target; value })
       | "press" ->
         let%bind key = req_string fields "key" in
         let%bind target = opt_string_field fields "target" in
         Ok (Press { key; target })
       | "scroll" ->
         let%bind x = int_field ~default:0 fields "x" in
         let%bind y = int_field ~default:0 fields "y" in
         let%bind target = opt_string_field fields "target" in
         Ok (Scroll { x; y; target })
       | "eval" ->
         let%bind js = req_string fields "js" in
         Ok (Eval { js })
       | "check" -> Ok Check
       | "console" ->
         let%bind level =
           match opt_string_field fields "level" with
           | Ok (Some l) -> Ok l
           | Ok None -> Ok "all"
           | Error _ as e -> e
         in
         let%bind since_last = bool_field ~default:false fields "since_last" in
         let%bind limit = int_field ~default:50 fields "limit" in
         Ok (Console { level; since_last; limit })
       | "network" ->
         let%bind failed_only = bool_field ~default:false fields "failed_only" in
         let%bind since_last = bool_field ~default:false fields "since_last" in
         let%bind limit = int_field ~default:50 fields "limit" in
         Ok (Network { failed_only; since_last; limit })
       | "screenshot" ->
         let%bind out_path = opt_string_field fields "out_path" in
         let%bind full_page = bool_field ~default:false fields "full_page" in
         let%bind selector = opt_string_field fields "selector" in
         let%bind annotate = bool_field ~default:false fields "annotate" in
         Ok (Screenshot { out_path; full_page; selector; annotate })
       | "close" ->
         let%bind shutdown = bool_field ~default:false fields "shutdown" in
         Ok (Close { shutdown })
       | other -> Error (sprintf "Unknown command %S." other))
    | _ -> Error "Request must be a JSON object."
  ;;
end
