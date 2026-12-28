open! Core

let protocol_version = "ixprobe.v1"

module Request = struct
  type session_opts =
    { ephemeral : bool
    ; profile_dir : string option
    ; cdp_endpoint : string option
    ; browser_bin : string option
    ; idle_timeout_sec : int
    }

  type t =
    | Ping
    | Host_status
    | Host_shutdown
    | Status
    | Open of
        { url : string
        ; viewport : Ixprobe_core.Viewport.t option
        ; headed : bool option
        ; session_opts : session_opts option
        }
    | Reload
    | Resize of Ixprobe_core.Viewport.t
    | Handoff of
        { url : string option
        ; reason : string option
        ; session_opts : session_opts option
        }
    | Resume of { headless : bool }
    | Snapshot of
        { interactive_only : bool
        ; max_nodes : int
        ; out_path : string option
        }
    | Inspect of { target : string }
    | Click of { target : string }
    | Hover of { target : string }
    | Fill of
        { target : string
        ; value : string
        }
    | Upload of
        { target : string
        ; files : string list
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
    | Wait of
        { selector : string option
        ; text : string option
        ; gone : string option
        ; url_contains : string option
        ; timeout_ms : int
        }
    | Dialog of
        { accept : bool
        ; prompt_text : string option
        }
    | Tabs
    | Tab_switch of { target : string }
    | Tab_new of { url : string option }
    | Tab_close of { target : string option }
    | Frames
    | Frame_switch of { target : string }
    | Emulate of
        { color_scheme : string option
        ; reduced_motion : string option
        }
    | Eval of { js : string }
    | Check
    | Console of
        { level : string
        ; since_last : bool
        ; limit : int
        }
    | Network of
        { id : string option
        ; failed_only : bool
        ; since_last : bool
        ; limit : int
        ; out_path : string option
        ; js : string option
        }
    | Downloads of
        { id : string option
        ; cancel : string option
        ; since_last : bool
        ; wait : bool
        ; count : int
        ; timeout_ms : int
        ; limit : int
        ; out_path : string option
        }
    | Screenshot of
        { out_path : string option
        ; full_page : bool
        ; selector : string option
        ; annotate : bool
        }
    | Render of
        { url : string
        ; rendered_dom_path : string
        ; raw_response_path : string option
        ; metadata_path : string
        ; headed : bool
        ; public_only : bool
        ; block_media : bool
        ; max_requests : int
        ; max_artifact_bytes : int
        ; wait_ms : int
        ; session_opts : session_opts option
        }
    | Close of { shutdown : bool }

  let opt_string name = Option.map ~f:(fun v -> name, `String v)

  let session_opts_to_yojson (o : session_opts) =
    `Assoc
      (List.filter_opt
         [ Some ("ephemeral", `Bool o.ephemeral)
         ; opt_string "profile_dir" o.profile_dir
         ; opt_string "cdp_endpoint" o.cdp_endpoint
         ; opt_string "browser_bin" o.browser_bin
         ; Some ("idle_timeout_sec", `Int o.idle_timeout_sec)
         ])
  ;;

  let to_yojson ?session t =
    let cmd, extra =
      match t with
      | Ping -> "ping", []
      | Host_status -> "host_status", []
      | Host_shutdown -> "host_shutdown", []
      | Status -> "status", []
      | Open { url; viewport; headed; session_opts } ->
        ( "open"
        , List.filter_opt
            [ Some ("url", `String url)
            ; Option.map viewport ~f:(fun vp ->
                "viewport", Ixprobe_core.Viewport.to_yojson vp)
            ; Option.map headed ~f:(fun h -> "headed", `Bool h)
            ; Option.map session_opts ~f:(fun o ->
                "session_opts", session_opts_to_yojson o)
            ] )
      | Reload -> "reload", []
      | Resize vp -> "resize", [ "viewport", Ixprobe_core.Viewport.to_yojson vp ]
      | Handoff { url; reason; session_opts } ->
        ( "handoff"
        , List.filter_opt
            [ opt_string "url" url
            ; opt_string "reason" reason
            ; Option.map session_opts ~f:(fun o ->
                "session_opts", session_opts_to_yojson o)
            ] )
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
      | Hover { target } -> "hover", [ "target", `String target ]
      | Fill { target; value } ->
        "fill", [ "target", `String target; "value", `String value ]
      | Upload { target; files } ->
        ( "upload"
        , [ "target", `String target
          ; "files", `List (List.map files ~f:(fun f -> `String f))
          ] )
      | Press { key; target } ->
        "press", List.filter_opt [ Some ("key", `String key); opt_string "target" target ]
      | Scroll { x; y; target } ->
        ( "scroll"
        , List.filter_opt
            [ Some ("x", `Int x); Some ("y", `Int y); opt_string "target" target ] )
      | Wait { selector; text; gone; url_contains; timeout_ms } ->
        ( "wait"
        , List.filter_opt
            [ opt_string "selector" selector
            ; opt_string "text" text
            ; opt_string "gone" gone
            ; opt_string "url_contains" url_contains
            ; Some ("timeout_ms", `Int timeout_ms)
            ] )
      | Dialog { accept; prompt_text } ->
        ( "dialog"
        , List.filter_opt
            [ Some ("accept", `Bool accept); opt_string "prompt_text" prompt_text ] )
      | Tabs -> "tabs", []
      | Tab_switch { target } -> "tab_switch", [ "target", `String target ]
      | Tab_new { url } -> "tab_new", List.filter_opt [ opt_string "url" url ]
      | Tab_close { target } -> "tab_close", List.filter_opt [ opt_string "target" target ]
      | Frames -> "frames", []
      | Frame_switch { target } -> "frame_switch", [ "target", `String target ]
      | Emulate { color_scheme; reduced_motion } ->
        ( "emulate"
        , List.filter_opt
            [ opt_string "color_scheme" color_scheme
            ; opt_string "reduced_motion" reduced_motion
            ] )
      | Eval { js } -> "eval", [ "js", `String js ]
      | Check -> "check", []
      | Console { level; since_last; limit } ->
        ( "console"
        , [ "level", `String level
          ; "since_last", `Bool since_last
          ; "limit", `Int limit
          ] )
      | Network { id; failed_only; since_last; limit; out_path; js } ->
        ( "network"
        , List.filter_opt
            [ opt_string "id" id
            ; Some ("failed_only", `Bool failed_only)
            ; Some ("since_last", `Bool since_last)
            ; Some ("limit", `Int limit)
            ; opt_string "out_path" out_path
            ; opt_string "js" js
            ] )
      | Downloads { id; cancel; since_last; wait; count; timeout_ms; limit; out_path } ->
        ( "downloads"
        , List.filter_opt
            [ opt_string "id" id
            ; opt_string "cancel" cancel
            ; Some ("since_last", `Bool since_last)
            ; Some ("wait", `Bool wait)
            ; Some ("count", `Int count)
            ; Some ("timeout_ms", `Int timeout_ms)
            ; Some ("limit", `Int limit)
            ; opt_string "out_path" out_path
            ] )
      | Screenshot { out_path; full_page; selector; annotate } ->
        ( "screenshot"
        , List.filter_opt
            [ opt_string "out_path" out_path
            ; Some ("full_page", `Bool full_page)
            ; opt_string "selector" selector
            ; Some ("annotate", `Bool annotate)
            ] )
      | Render
          { url
          ; rendered_dom_path
          ; raw_response_path
          ; metadata_path
          ; headed
          ; public_only
          ; block_media
          ; max_requests
          ; max_artifact_bytes
          ; wait_ms
          ; session_opts
          } ->
        ( "render"
        , List.filter_opt
            [ Some ("url", `String url)
            ; Some ("rendered_dom_path", `String rendered_dom_path)
            ; opt_string "raw_response_path" raw_response_path
            ; Some ("metadata_path", `String metadata_path)
            ; Some ("headed", `Bool headed)
            ; Some ("public_only", `Bool public_only)
            ; Some ("block_media", `Bool block_media)
            ; Some ("max_requests", `Int max_requests)
            ; Some ("max_artifact_bytes", `Int max_artifact_bytes)
            ; Some ("wait_ms", `Int wait_ms)
            ; Option.map session_opts ~f:(fun o ->
                "session_opts", session_opts_to_yojson o)
            ] )
      | Close { shutdown } ->
        "close", if shutdown then [ "shutdown", `Bool true ] else []
    in
    let session_field =
      match session with
      | Some s -> [ "session", `String s ]
      | None -> []
    in
    `Assoc
      (("protocol", `String protocol_version)
       :: ("cmd", `String cmd)
       :: (session_field @ extra))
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

  let parse_session_opts = function
    | `Assoc sf ->
      let open Result.Let_syntax in
      let%bind ephemeral = bool_field ~default:false sf "ephemeral" in
      let%bind profile_dir = opt_string_field sf "profile_dir" in
      let%bind cdp_endpoint = opt_string_field sf "cdp_endpoint" in
      let%bind browser_bin = opt_string_field sf "browser_bin" in
      let%bind idle_timeout_sec = int_field ~default:900 sf "idle_timeout_sec" in
      Ok { ephemeral; profile_dir; cdp_endpoint; browser_bin; idle_timeout_sec }
    | _ -> Error "Invalid session_opts object."
  ;;

  let of_yojson_envelope = function
    | `Assoc fields ->
      let open Result.Let_syntax in
      let%bind proto = req_string fields "protocol" in
      let%bind () =
        if String.equal proto protocol_version
        then Ok ()
        else Error (sprintf "Unsupported protocol %S." proto)
      in
      let%bind session = opt_string_field fields "session" in
      let%bind cmd = req_string fields "cmd" in
      let%map req =
        match cmd with
        | "ping" -> Ok Ping
        | "host_status" -> Ok Host_status
        | "host_shutdown" -> Ok Host_shutdown
        | "status" -> Ok Status
        | "open" ->
          let%bind url = req_string fields "url" in
          let%bind viewport =
            match assoc_find fields "viewport" with
            | None | Some `Null -> Ok None
            | Some v -> parse_viewport v >>| Option.some
          in
          let%bind headed = opt_bool_field fields "headed" in
          let%bind session_opts =
            match assoc_find fields "session_opts" with
            | None | Some `Null -> Ok None
            | Some v -> parse_session_opts v >>| Option.some
          in
          Ok (Open { url; viewport; headed; session_opts })
        | "reload" -> Ok Reload
        | "resize" ->
          (match assoc_find fields "viewport" with
           | Some v -> parse_viewport v >>| fun vp -> Resize vp
           | None -> Error "Missing viewport.")
        | "handoff" ->
          let%bind url = opt_string_field fields "url" in
          let%bind reason = opt_string_field fields "reason" in
          let%bind session_opts =
            match assoc_find fields "session_opts" with
            | None | Some `Null -> Ok None
            | Some v -> parse_session_opts v >>| Option.some
          in
          Ok (Handoff { url; reason; session_opts })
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
       | "hover" ->
         let%bind target = req_string fields "target" in
         Ok (Hover { target })
       | "fill" ->
         let%bind target = req_string fields "target" in
         let%bind value = req_string fields "value" in
         Ok (Fill { target; value })
       | "upload" ->
         let%bind target = req_string fields "target" in
         let%bind files =
           match assoc_find fields "files" with
           | Some (`List xs) ->
             let parsed =
               List.fold_result xs ~init:[] ~f:(fun acc item ->
                 match item with
                 | `String s when not (String.is_empty s) -> Ok (s :: acc)
                 | _ -> Error "Field \"files\" must be a list of non-empty strings.")
             in
             Result.map parsed ~f:List.rev
           | _ -> Error "Missing or invalid string list field \"files\"."
         in
         if List.is_empty files
         then Error "Field \"files\" must contain at least one file path."
         else Ok (Upload { target; files })
       | "press" ->
         let%bind key = req_string fields "key" in
         let%bind target = opt_string_field fields "target" in
         Ok (Press { key; target })
       | "scroll" ->
         let%bind x = int_field ~default:0 fields "x" in
         let%bind y = int_field ~default:0 fields "y" in
         let%bind target = opt_string_field fields "target" in
         Ok (Scroll { x; y; target })
       | "wait" ->
         let%bind selector = opt_string_field fields "selector" in
         let%bind text = opt_string_field fields "text" in
         let%bind gone = opt_string_field fields "gone" in
         let%bind url_contains = opt_string_field fields "url_contains" in
         let%bind timeout_ms = int_field ~default:15000 fields "timeout_ms" in
         Ok (Wait { selector; text; gone; url_contains; timeout_ms })
       | "dialog" ->
         let%bind accept = bool_field ~default:true fields "accept" in
         let%bind prompt_text = opt_string_field fields "prompt_text" in
         Ok (Dialog { accept; prompt_text })
       | "tabs" -> Ok Tabs
       | "tab_switch" ->
         let%bind target = req_string fields "target" in
         Ok (Tab_switch { target })
       | "tab_new" ->
         let%bind url = opt_string_field fields "url" in
         Ok (Tab_new { url })
       | "tab_close" ->
         let%bind target = opt_string_field fields "target" in
         Ok (Tab_close { target })
       | "frames" -> Ok Frames
       | "frame_switch" ->
         let%bind target = req_string fields "target" in
         Ok (Frame_switch { target })
       | "emulate" ->
         let%bind color_scheme = opt_string_field fields "color_scheme" in
         let%bind reduced_motion = opt_string_field fields "reduced_motion" in
         Ok (Emulate { color_scheme; reduced_motion })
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
         let%bind id = opt_string_field fields "id" in
         let%bind failed_only = bool_field ~default:false fields "failed_only" in
         let%bind since_last = bool_field ~default:false fields "since_last" in
         let%bind limit = int_field ~default:50 fields "limit" in
         let%bind out_path = opt_string_field fields "out_path" in
         let%bind js = opt_string_field fields "js" in
         Ok (Network { id; failed_only; since_last; limit; out_path; js })
       | "downloads" ->
         let%bind id = opt_string_field fields "id" in
         let%bind cancel = opt_string_field fields "cancel" in
         let%bind since_last = bool_field ~default:false fields "since_last" in
         let%bind wait = bool_field ~default:false fields "wait" in
         let%bind count = int_field ~default:1 fields "count" in
         let%bind timeout_ms = int_field ~default:15000 fields "timeout_ms" in
         let%bind limit = int_field ~default:50 fields "limit" in
         let%bind out_path = opt_string_field fields "out_path" in
         Ok (Downloads { id; cancel; since_last; wait; count; timeout_ms; limit; out_path })
       | "screenshot" ->
         let%bind out_path = opt_string_field fields "out_path" in
         let%bind full_page = bool_field ~default:false fields "full_page" in
         let%bind selector = opt_string_field fields "selector" in
         let%bind annotate = bool_field ~default:false fields "annotate" in
         Ok (Screenshot { out_path; full_page; selector; annotate })
       | "render" ->
         let%bind url = req_string fields "url" in
         let%bind rendered_dom_path = req_string fields "rendered_dom_path" in
         let%bind raw_response_path = opt_string_field fields "raw_response_path" in
         let%bind metadata_path = req_string fields "metadata_path" in
         let%bind headed = bool_field ~default:false fields "headed" in
         let%bind public_only = bool_field ~default:false fields "public_only" in
         let%bind block_media = bool_field ~default:false fields "block_media" in
         let%bind max_requests = int_field ~default:300 fields "max_requests" in
         let%bind max_artifact_bytes =
           int_field ~default:(20 * 1024 * 1024) fields "max_artifact_bytes"
         in
         let%bind wait_ms = int_field ~default:8000 fields "wait_ms" in
         let%bind session_opts =
           match assoc_find fields "session_opts" with
           | None | Some `Null -> Ok None
           | Some v -> parse_session_opts v >>| Option.some
         in
         Ok
           (Render
              { url
              ; rendered_dom_path
              ; raw_response_path
              ; metadata_path
              ; headed
              ; public_only
              ; block_media
              ; max_requests
              ; max_artifact_bytes
              ; wait_ms
              ; session_opts
              })
        | "close" ->
          let%bind shutdown = bool_field ~default:false fields "shutdown" in
          Ok (Close { shutdown })
        | other -> Error (sprintf "Unknown command %S." other)
      in
      session, req
    | _ -> Error "Request must be a JSON object."
  ;;

  let of_yojson json = Result.map (of_yojson_envelope json) ~f:snd
end
