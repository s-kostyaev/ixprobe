let posix_setsid = Unix.setsid

open! Core
open! Async

module Paths = struct
  let state_root () =
    match Sys.getenv "IXPROBE_STATE_DIR" with
    | Some d when not (String.is_empty (String.strip d)) -> String.strip d
    | _ ->
      (match Sys.getenv "XDG_STATE_HOME" with
       | Some d when not (String.is_empty (String.strip d)) ->
         Filename.concat (String.strip d) "ixprobe"
       | _ ->
         let home = Sys.getenv "HOME" |> Option.value ~default:"." in
         if String.equal (Core_unix.uname () |> Core_unix.Utsname.sysname) "Darwin"
         then Filename.concat home "Library/Application Support/ixprobe"
         else Filename.concat home ".local/state/ixprobe")
  ;;

  let sessions_root () = Filename.concat (state_root ()) "sessions"

  let session_dir ~slug =
    Filename.concat (sessions_root ()) (Ixprobe_core.Slug.to_string slug)
  ;;

  let socket_path ~slug =
    let dir = session_dir ~slug in
    let candidate = Filename.concat dir "daemon.sock" in
    if String.length candidate < 96
    then candidate
    else (
      let digest = Ixprobe_core.Sha256.hex dir |> Fn.flip String.prefix 16 in
      let uid = Core_unix.getuid () in
      sprintf "/tmp/ixp-%d-%s.sock" uid digest)
  ;;

  let host_socket_path () =
    let dir = sessions_root () in
    let candidate = Filename.concat dir "host.sock" in
    if String.length candidate < 96
    then candidate
    else (
      let digest = Ixprobe_core.Sha256.hex dir |> Fn.flip String.prefix 16 in
      let uid = Core_unix.getuid () in
      sprintf "/tmp/ixp-host-%d-%s.sock" uid digest)
  ;;

  let host_lock_path () = Filename.concat (sessions_root ()) "host.lock"
  let host_log_path () = Filename.concat (sessions_root ()) "host.log"
  let lock_path ~slug = Filename.concat (session_dir ~slug) "lifecycle.lock"
  let log_path ~slug = Filename.concat (session_dir ~slug) "daemon.log"
  let artifacts_dir ~slug = Filename.concat (session_dir ~slug) "artifacts"
  let downloads_dir ~slug = Filename.concat (session_dir ~slug) "downloads"

  let persistent_profile_dir ~slug =
    Filename.concat (Filename.concat (state_root ()) "profiles") (Ixprobe_core.Slug.to_string slug)
  ;;

  let ephemeral_profile_dir ~slug =
    Filename.concat (session_dir ~slug) "ephemeral-profile"
  ;;
end

module Config = struct
  type profile_mode =
    | Persistent
    | Ephemeral
    | Explicit of string

  type t =
    { slug : Ixprobe_core.Slug.t
    ; profile_mode : profile_mode
    ; cdp_endpoint : string option
    ; browser_bin : string option
    ; initial_headed : bool
    ; viewport : Ixprobe_core.Viewport.t
    ; idle_timeout_sec : int
    ; stay_alive : bool
    }
end

type browser_handle =
  | Managed of Ixprobe_cdp.Process_browser.t
  | Handoff of Ixprobe_cdp.Plain_browser.t
  | Attached of string

type frame_entry =
  { id : string
  ; frame_id : string
  ; name : string
  ; url : string
  ; is_main : bool
  }

type state =
  { config : Config.t
  ; profile_dir : string
  ; mutable browser : browser_handle option
  ; mutable cdp : Ixprobe_cdp.Client.t option
  ; mutable target_session_id : string option
  ; mutable active_frame_id : string option
  ; mutable active_frame_context_id : int option
  ; mutable active_frame_label : string
  ; mutable emulated_color_scheme : string option
  ; mutable emulated_reduced_motion : string option
  ; mutable headed : bool
  ; mutable viewport : Ixprobe_core.Viewport.t
  ; mutable awaiting_user : bool
  ; mutable handoff_reason : string option
  ; mutable handoff_url : string option
  ; mutable last_activity : Time_float.t
  ; mutable shutdown_requested : bool
  ; refs : (string, int) Hashtbl.t
  ; frames : (string, frame_entry) Hashtbl.t
  ; events : Ixprobe_cdp.Events.t
  }

let assoc_find fields k = List.Assoc.find fields k ~equal:String.equal

let string_field fields k =
  match assoc_find fields k with
  | Some (`String s) -> Some s
  | _ -> None
;;

let float_field fields k =
  match assoc_find fields k with
  | Some (`Float f) -> Some f
  | Some (`Int i) -> Some (Float.of_int i)
  | _ -> None
;;

let rec remove_tree path =
  match
    try Some (Core_unix.lstat path) with
    | Core_unix.Unix_error (Core_unix.ENOENT, _, _) -> None
  with
  | None -> ()
  | Some st ->
    (match st.st_kind with
     | Core_unix.S_DIR ->
       Sys_unix.ls_dir path
       |> List.iter ~f:(fun entry -> remove_tree (Filename.concat path entry));
       Core_unix.rmdir path
     | _ -> Core_unix.unlink path)
;;

let safe_remove_tree path =
  try remove_tree path with
  | _ -> ()
;;

let page_call ?timeout st ~method_ ~params =
  match st.cdp with
  | None ->
    Deferred.return
      (Error (Ixprobe_core.Error_domain.Environment, "BROWSER_NOT_CONNECTED", "No active browser connection."))
  | Some cdp ->
    (match%map
       Ixprobe_cdp.Client.call ?session_id:st.target_session_id ?timeout cdp ~method_ ~params
     with
     | Ok json -> Ok json
     | Error (`Timeout msg) -> Error (Ixprobe_core.Error_domain.Timeout, "CDP_TIMEOUT", msg)
     | Error (`Protocol msg) -> Error (Ixprobe_core.Error_domain.Protocol, "CDP_PROTOCOL_ERROR", msg)
     | Error (`Target msg) -> Error (Ixprobe_core.Error_domain.Target, "CDP_ERROR", msg))
;;

let eval_value ?(main_frame = false) ?(await_promise = true) st expression =
  let ctx_field =
    if main_frame
    then []
    else
      Option.value_map st.active_frame_context_id ~default:[] ~f:(fun cid ->
        [ "contextId", `Int cid ])
  in
  let params =
    `Assoc
      ([ "expression", `String expression
       ; "returnByValue", `Bool true
       ; "awaitPromise", `Bool await_promise
       ]
       @ ctx_field)
  in
  match%map page_call st ~method_:"Runtime.evaluate" ~params with
  | Error _ as err -> err
  | Ok (`Assoc fields) ->
    (match assoc_find fields "exceptionDetails" with
     | Some (`Assoc ed) ->
       let text = string_field ed "text" |> Option.value ~default:"JavaScript evaluation failed" in
       let desc =
         match assoc_find ed "exception" with
         | Some (`Assoc ex) -> string_field ex "description"
         | _ -> None
       in
       let msg =
         match desc with
         | Some d when not (String.is_empty d) -> text ^ ": " ^ d
         | _ -> text
       in
       Error (Ixprobe_core.Error_domain.Target, "EVAL_EXCEPTION", msg)
     | _ ->
       (match assoc_find fields "result" with
        | Some (`Assoc rf) ->
          (match assoc_find rf "value" with
           | Some v -> Ok v
           | None ->
             (match string_field rf "type" with
              | Some "undefined" -> Ok `Null
              | _ -> Ok (`Assoc rf)))
        | _ -> Ok `Null))
  | Ok other -> Ok other
;;

let current_url_and_title st =
  if Option.is_some (Ixprobe_cdp.Events.open_dialog st.events)
  then Deferred.return (Ixprobe_cdp.Events.current_url st.events, "")
  else (
    let%bind url =
      match%map eval_value ~main_frame:true ~await_promise:false st "location.href" with
      | Ok (`String u) when not (String.is_empty u) ->
        Ixprobe_cdp.Events.set_current_url st.events u;
        u
      | _ -> Ixprobe_cdp.Events.current_url st.events
    in
    let%map title =
      match%map eval_value ~main_frame:true ~await_promise:false st "document.title || ''" with
      | Ok (`String t) -> t
      | _ -> ""
    in
    url, title)
;;

let apply_emulated_media st =
  let features =
    List.filter_opt
      [ Option.map st.emulated_color_scheme ~f:(fun v ->
          `Assoc [ "name", `String "prefers-color-scheme"; "value", `String v ])
      ; Option.map st.emulated_reduced_motion ~f:(fun v ->
          `Assoc [ "name", `String "prefers-reduced-motion"; "value", `String v ])
      ]
  in
  match%map
    page_call st ~method_:"Emulation.setEmulatedMedia" ~params:(`Assoc [ "features", `List features ])
  with
  | Ok _ -> Ok ()
  | Error _ as err -> err
;;

let reset_active_frame st =
  st.active_frame_id <- None;
  st.active_frame_context_id <- None;
  st.active_frame_label <- "main";
  Hashtbl.clear st.frames
;;

let fetch_frames st =
  match%map page_call st ~method_:"Page.getFrameTree" ~params:(`Assoc []) with
  | Error _ as err -> err
  | Ok (`Assoc fields) ->
    let rec walk is_root acc = function
      | `Assoc tree ->
        let cur =
          match assoc_find tree "frame" with
          | Some (`Assoc ff) ->
            (match string_field ff "id" with
             | Some fid ->
               let name = string_field ff "name" |> Option.value ~default:"" in
               let url = string_field ff "url" |> Option.value ~default:"" in
               (fid, name, url, is_root) :: acc
             | None -> acc)
          | _ -> acc
        in
        (match assoc_find tree "childFrames" with
         | Some (`List children) -> List.fold children ~init:cur ~f:(walk false)
         | _ -> cur)
      | _ -> acc
    in
    let raw =
      match assoc_find fields "frameTree" with
      | Some ft -> List.rev (walk true [] ft)
      | None -> []
    in
    let child_idx = ref 0 in
    let entries =
      List.map raw ~f:(fun (frame_id, name, url, is_main) ->
        let id =
          if is_main
          then "main"
          else (
            Int.incr child_idx;
            sprintf "f%d" !child_idx)
        in
        { id; frame_id; name; url; is_main })
    in
    Hashtbl.clear st.frames;
    List.iter entries ~f:(fun e ->
      Hashtbl.set st.frames ~key:e.id ~data:e;
      Hashtbl.set st.frames ~key:e.frame_id ~data:e);
    Ok entries
  | Ok _ ->
    Error
      ( Ixprobe_core.Error_domain.Protocol
      , "CDP_PROTOCOL_ERROR"
      , "Unexpected Page.getFrameTree response." )
;;

let apply_viewport st (vp : Ixprobe_core.Viewport.t) =
  st.viewport <- vp;
  if st.headed
  then Deferred.return (Ok ())
  else (
    let params =
      `Assoc
        [ "width", `Int vp.width
        ; "height", `Int vp.height
        ; "deviceScaleFactor", `Int 1
        ; "mobile", `Bool (vp.width <= 500)
        ]
    in
    match%map page_call st ~method_:"Emulation.setDeviceMetricsOverride" ~params with
    | Ok _ -> Ok ()
    | Error _ as err -> err)
;;

let enable_domains st =
  let domains =
    [ "Page.enable"
    ; "Runtime.enable"
    ; "DOM.enable"
    ; "CSS.enable"
    ; "Network.enable"
    ; "Accessibility.enable"
    ]
  in
  Deferred.List.fold domains ~init:(Ok ()) ~f:(fun acc method_ ->
    match acc with
    | Error _ as err -> Deferred.return err
    | Ok () ->
      (match%map page_call st ~method_ ~params:(`Assoc []) with
       | Ok _ -> Ok ()
       | Error _ as err -> err))
;;

let fetch_page_targets cdp =
  match%map Ixprobe_cdp.Client.call cdp ~method_:"Target.getTargets" ~params:(`Assoc []) with
  | Error (`Timeout msg) -> Error (Ixprobe_core.Error_domain.Timeout, "CDP_TIMEOUT", msg)
  | Error (`Protocol msg) -> Error (Ixprobe_core.Error_domain.Protocol, "CDP_PROTOCOL_ERROR", msg)
  | Error (`Target msg) -> Error (Ixprobe_core.Error_domain.Target, "CDP_ERROR", msg)
  | Ok targets_json ->
    let infos =
      match targets_json with
      | `Assoc fields ->
        (match assoc_find fields "targetInfos" with
         | Some (`List infos) ->
           List.filter_map infos ~f:(function
             | `Assoc tf ->
               (match string_field tf "type", string_field tf "targetId" with
                | Some "page", Some tid ->
                  let url = string_field tf "url" |> Option.value ~default:"" in
                  let title = string_field tf "title" |> Option.value ~default:"" in
                  if String.is_prefix url ~prefix:"devtools://"
                     || String.is_prefix url ~prefix:"chrome-extension://"
                  then None
                  else Some (tid, url, title)
                | _ -> None)
             | _ -> None)
         | _ -> [])
      | _ -> []
    in
    Ok infos
;;

let attach_to_target st cdp ~target_id =
  let prev_sid = st.target_session_id in
  let prev_tid = Ixprobe_cdp.Events.active_target_id st.events in
  let%bind () =
    match prev_sid, prev_tid with
    | Some sid, Some ptid when not (String.equal ptid target_id) ->
      let%map _ =
        Ixprobe_cdp.Client.call
          ~timeout:(Time_float.Span.of_sec 3.)
          cdp
          ~method_:"Target.detachFromTarget"
          ~params:(`Assoc [ "sessionId", `String sid ])
      in
      ()
    | _ -> return ()
  in
  match%bind
    Ixprobe_cdp.Client.call
      cdp
      ~method_:"Target.attachToTarget"
      ~params:(`Assoc [ "targetId", `String target_id; "flatten", `Bool true ])
  with
  | Error (`Timeout msg) ->
    Deferred.return (Error (Ixprobe_core.Error_domain.Timeout, "CDP_TIMEOUT", msg))
  | Error (`Protocol msg) ->
    Deferred.return (Error (Ixprobe_core.Error_domain.Protocol, "CDP_PROTOCOL_ERROR", msg))
  | Error (`Target msg) ->
    Deferred.return (Error (Ixprobe_core.Error_domain.Target, "CDP_ERROR", msg))
  | Ok (`Assoc fields) ->
    (match string_field fields "sessionId" with
     | None ->
       Deferred.return
         (Error
            ( Ixprobe_core.Error_domain.Protocol
            , "CDP_PROTOCOL_ERROR"
            , "Target.attachToTarget omitted sessionId." ))
     | Some sid ->
       st.target_session_id <- Some sid;
       Ixprobe_cdp.Events.set_active_target_id st.events (Some target_id);
       Hashtbl.clear st.refs;
       reset_active_frame st;
       Ixprobe_cdp.Events.clear_open_dialog st.events;
       let%bind _ =
         Ixprobe_cdp.Client.call
           ~timeout:(Time_float.Span.of_sec 3.)
           cdp
           ~method_:"Target.activateTarget"
           ~params:(`Assoc [ "targetId", `String target_id ])
       in
       let%bind _ = enable_domains st in
       let%bind _ =
         if Option.is_some st.emulated_color_scheme || Option.is_some st.emulated_reduced_motion
         then apply_emulated_media st
         else Deferred.return (Ok ())
       in
       let%map _ = apply_viewport st st.viewport in
       Ok ())
  | Ok _ ->
    Deferred.return
      (Error
         ( Ixprobe_core.Error_domain.Protocol
         , "CDP_PROTOCOL_ERROR"
         , "Target.attachToTarget returned invalid response." ))
;;

let attach_target_on_client st cdp ~ws_url =
  st.cdp <- Some cdp;
  let%bind attach_res =
    if String.is_substring ws_url ~substring:"/devtools/page/"
    then (
      st.target_session_id <- None;
      Ixprobe_cdp.Events.set_active_target_id st.events None;
      let%bind _ = enable_domains st in
      let%map _ = apply_viewport st st.viewport in
      Ok ())
    else (
      let%bind _ =
        Ixprobe_cdp.Client.call
          cdp
          ~method_:"Target.setDiscoverTargets"
          ~params:(`Assoc [ "discover", `Bool true ])
      in
      match%bind fetch_page_targets cdp with
      | Error _ as err -> Deferred.return err
      | Ok page_targets ->
        Ixprobe_cdp.Events.sync_tabs st.events page_targets;
        let%bind target_id_res =
          match
            List.find page_targets ~f:(fun (_, u, _) -> not (String.equal u "about:blank"))
            |> Option.first_some (List.hd page_targets)
          with
          | Some (tid, _, _) -> Deferred.return (Ok tid)
          | None ->
            (match%map
               Ixprobe_cdp.Client.call
                 cdp
                 ~method_:"Target.createTarget"
                 ~params:(`Assoc [ "url", `String "about:blank" ])
             with
             | Ok (`Assoc fields) ->
               (match string_field fields "targetId" with
                | Some tid ->
                  ignore
                    (Ixprobe_cdp.Events.upsert_tab
                       st.events
                       ~target_id:tid
                       ~url:"about:blank"
                       ~title:""
                       ~record_seq:false
                     : Ixprobe_cdp.Events.tab_entry);
                  Ok tid
                | None ->
                  Error
                    ( Ixprobe_core.Error_domain.Protocol
                    , "CDP_PROTOCOL_ERROR"
                    , "Target.createTarget omitted targetId." ))
             | Ok _ ->
               Error
                 ( Ixprobe_core.Error_domain.Protocol
                 , "CDP_PROTOCOL_ERROR"
                 , "Target.createTarget returned invalid response." )
             | Error (`Timeout msg) -> Error (Ixprobe_core.Error_domain.Timeout, "CDP_TIMEOUT", msg)
             | Error (`Protocol msg) -> Error (Ixprobe_core.Error_domain.Protocol, "CDP_PROTOCOL_ERROR", msg)
             | Error (`Target msg) -> Error (Ixprobe_core.Error_domain.Target, "CDP_ERROR", msg))
        in
        (match target_id_res with
         | Error _ as err -> Deferred.return err
         | Ok target_id -> attach_to_target st cdp ~target_id))
  in
  match attach_res with
  | Error _ as err -> Deferred.return err
  | Ok () ->
    let%map () =
      let dl_dir = Paths.downloads_dir ~slug:st.config.slug in
      (match Or_error.try_with (fun () -> Core_unix.mkdir_p ~perm:0o700 dl_dir) with
       | Error _ -> return ()
       | Ok () ->
         Ixprobe_cdp.Events.set_downloads_dir st.events dl_dir;
         let dl_params =
           `Assoc
             [ "behavior", `String "allowAndName"
             ; "downloadPath", `String dl_dir
             ; "eventsEnabled", `Bool true
             ]
         in
         let%map _ =
           Ixprobe_cdp.Client.call cdp ~method_:"Browser.setDownloadBehavior" ~params:dl_params
         in
         ())
    in
    Ok ()
;;

let stop_browser st =
  let cdp = st.cdp in
  st.cdp <- None;
  st.target_session_id <- None;
  Hashtbl.clear st.refs;
  reset_active_frame st;
  Ixprobe_cdp.Events.clear_open_dialog st.events;
  Ixprobe_cdp.Events.clear_tabs st.events;
  match st.browser with
  | None ->
    (match cdp with
     | Some c -> Ixprobe_cdp.Client.close c
     | None -> return ())
  | Some (Attached _) ->
    st.browser <- None;
    (match cdp with
     | Some c -> Ixprobe_cdp.Client.close c
     | None -> return ())
  | Some (Managed proc) ->
    st.browser <- None;
    Ixprobe_cdp.Process_browser.stop ?cdp proc
  | Some (Handoff proc) ->
    st.browser <- None;
    Ixprobe_cdp.Plain_browser.stop proc
;;

let ensure_browser ?initial_url ?headed_override st =
  match st.browser with
  | Some (Handoff _) ->
    Deferred.return
      (Error
         ( Ixprobe_core.Error_domain.Contract
         , "SESSION_AWAITING_USER"
         , "Session is handed off to the user for interactive sign-in; run `ixprobe resume` first." ))
  | _ ->
  match st.cdp with
  | Some c when not (Ixprobe_cdp.Client.is_closed c) -> Deferred.return (Ok ())
  | _ ->
    let%bind () = stop_browser st in
    (match st.config.cdp_endpoint with
     | Some endpoint ->
       (match%bind Ixprobe_cdp.discover_ws_url endpoint with
        | Error err ->
          Deferred.return
            (Error
               ( Ixprobe_core.Error_domain.Environment
               , "CDP_CONNECT_FAILED"
               , Error.to_string_hum err ))
        | Ok ws_url ->
          (match%bind Ixprobe_cdp.Client.connect ~ws_url ~events:st.events with
           | Error err ->
             Deferred.return
               (Error
                  ( Ixprobe_core.Error_domain.Environment
                  , "CDP_CONNECT_FAILED"
                  , Error.to_string_hum err ))
           | Ok client ->
             st.browser <- Some (Attached endpoint);
             st.headed <- true;
             attach_target_on_client st client ~ws_url))
     | None ->
       (match Ixprobe_cdp.Browser_binary.resolve ?explicit:st.config.browser_bin () with
        | Error msg ->
          Deferred.return
            (Error (Ixprobe_core.Error_domain.Environment, "BROWSER_NOT_FOUND", msg))
        | Ok binary ->
          let headed = Option.value headed_override ~default:st.headed in
          (match%bind
             Ixprobe_cdp.Process_browser.launch
               ~binary
               ~profile_dir:st.profile_dir
               ~headed
               ~viewport:st.viewport
               ?initial_url
               ()
           with
           | Error err ->
             Deferred.return
               (Error
                  ( Ixprobe_core.Error_domain.Environment
                  , "BROWSER_LAUNCH_FAILED"
                  , Error.to_string_hum err ))
           | Ok proc ->
             let ws_url = Ixprobe_cdp.Process_browser.ws_url proc in
             (match%bind Ixprobe_cdp.Client.connect ~ws_url ~events:st.events with
              | Error err ->
                let%bind () = Ixprobe_cdp.Process_browser.stop proc in
                Deferred.return
                  (Error
                     ( Ixprobe_core.Error_domain.Environment
                     , "CDP_CONNECT_FAILED"
                     , Error.to_string_hum err ))
              | Ok client ->
                st.browser <- Some (Managed proc);
                st.headed <- headed;
                attach_target_on_client st client ~ws_url))))
;;

let race_with_dialog st d =
  Deferred.choose
    [ Deferred.choice d (fun r -> `Done r)
    ; Deferred.choice (Ixprobe_cdp.Events.wait_dialog_opened st.events) (fun dlg ->
        `Dialog dlg)
    ]
;;

let check_no_open_dialog st =
  match Ixprobe_cdp.Events.open_dialog st.events with
  | None -> Ok ()
  | Some d ->
    let slug_s = Ixprobe_core.Slug.to_string st.config.slug in
    Error
      ( Ixprobe_core.Error_domain.Contract
      , "DIALOG_OPEN"
      , sprintf
          "A JavaScript %s dialog is open (%S). Handle it with `ixprobe dialog accept` or `ixprobe dialog dismiss` first."
          d.kind
          d.message
      , Some (sprintf "ixprobe dialog accept --session %s" slug_s) )
;;

let settle_page ?(max_wait_ms = 4000) st =
  if Option.is_some (Ixprobe_cdp.Events.open_dialog st.events)
  then return ()
  else (
    let%bind () =
      match%map
        Deferred.choose
          [ Deferred.choice (Clock.after (Time_float.Span.of_ms 150.)) (fun () -> ())
          ; Deferred.choice (Ixprobe_cdp.Events.wait_dialog_opened st.events) (fun _ -> ())
          ]
      with
      | () -> ()
    in
    let now0 = Time_float.now () in
    let deadline = Time_float.add now0 (Time_float.Span.of_ms (Float.of_int max_wait_ms)) in
    let dl_deadline =
      Time_float.add now0 (Time_float.Span.of_ms (Float.of_int (Int.min max_wait_ms 1500)))
    in
    let rec loop quiet_ticks =
      if Option.is_some (Ixprobe_cdp.Events.open_dialog st.events)
      then return ()
      else (
        let now = Time_float.now () in
        if Time_float.( >= ) now deadline
        then return ()
        else (
          let inflight = Ixprobe_cdp.Events.inflight_count st.events in
          let dl_in_progress =
            Time_float.( < ) now dl_deadline
            && Ixprobe_cdp.Events.in_progress_downloads_count st.events > 0
          in
          let%bind ready =
            match%map
              race_with_dialog
                st
                (eval_value ~main_frame:true ~await_promise:false st "document.readyState")
            with
            | `Dialog _ -> true
            | `Done (Ok (`String "complete")) -> true
            | `Done _ -> false
          in
          if Option.is_some (Ixprobe_cdp.Events.open_dialog st.events)
          then return ()
          else if inflight = 0 && (not dl_in_progress) && ready
          then
            if quiet_ticks >= 1
            then return ()
            else (
              let%bind () = Clock.after (Time_float.Span.of_ms 75.) in
              loop (quiet_ticks + 1))
          else (
            let%bind () = Clock.after (Time_float.Span.of_ms 75.) in
            loop 0)))
    in
    loop 0)
;;

let is_ref_token s =
  String.length s >= 2
  && Char.equal s.[0] 'e'
  && String.for_all (String.drop_prefix s 1) ~f:Char.is_digit
;;

let resolve_target_object_id st target =
  let slug = Ixprobe_core.Slug.to_string st.config.slug in
  if is_ref_token target
  then (
    match Hashtbl.find st.refs target with
    | None ->
      Deferred.return
        (Error
           ( Ixprobe_core.Error_domain.Contract
           , "UNKNOWN_REF"
           , sprintf
               "Unknown element ref %S. Run `ixprobe snapshot --session %s` first."
               target
               slug ))
    | Some backend_node_id ->
      (match%map
         page_call
           st
           ~method_:"DOM.resolveNode"
           ~params:(`Assoc [ "backendNodeId", `Int backend_node_id ])
       with
       | Error _ as err -> err
       | Ok (`Assoc fields) ->
         (match assoc_find fields "object" with
          | Some (`Assoc obj) ->
            (match string_field obj "objectId" with
             | Some oid -> Ok (oid, Some backend_node_id)
             | None ->
               Error
                 ( Ixprobe_core.Error_domain.Target
                 , "ELEMENT_DETACHED"
                 , sprintf "Element %s is no longer attached to the DOM." target ))
          | _ ->
            Error
              ( Ixprobe_core.Error_domain.Target
              , "ELEMENT_DETACHED"
              , sprintf "Element %s could not be resolved." target ))
       | Ok _ ->
         Error
           ( Ixprobe_core.Error_domain.Protocol
           , "CDP_PROTOCOL_ERROR"
           , "Unexpected DOM.resolveNode response." )))
  else (
    let js =
      sprintf "document.querySelector(%s)" (Yojson.Safe.to_string (`String target))
    in
    let ctx_field =
      Option.value_map st.active_frame_context_id ~default:[] ~f:(fun cid ->
        [ "contextId", `Int cid ])
    in
    match%map
      page_call
        st
        ~method_:"Runtime.evaluate"
        ~params:
          (`Assoc
            ([ "expression", `String js; "returnByValue", `Bool false ] @ ctx_field))
    with
    | Error _ as err -> err
    | Ok (`Assoc fields) ->
      (match assoc_find fields "result" with
       | Some (`Assoc rf) ->
         (match string_field rf "objectId" with
          | Some oid -> Ok (oid, None)
          | None ->
            Error
              ( Ixprobe_core.Error_domain.Target
              , "ELEMENT_NOT_FOUND"
              , sprintf "No element matched selector %S." target ))
       | _ ->
         Error
           ( Ixprobe_core.Error_domain.Target
           , "ELEMENT_NOT_FOUND"
           , sprintf "No element matched selector %S." target ))
    | Ok _ ->
      Error
        ( Ixprobe_core.Error_domain.Protocol
        , "CDP_PROTOCOL_ERROR"
        , "Unexpected Runtime.evaluate response." ))
;;

let call_function_on ~object_id ?(args = []) ?(return_by_value = true) st fn_decl =
  let params =
    `Assoc
      [ "objectId", `String object_id
      ; "functionDeclaration", `String fn_decl
      ; "arguments", `List args
      ; "returnByValue", `Bool return_by_value
      ; "awaitPromise", `Bool true
      ]
  in
  match%map page_call st ~method_:"Runtime.callFunctionOn" ~params with
  | Error _ as err -> err
  | Ok (`Assoc fields) ->
    (match assoc_find fields "exceptionDetails" with
     | Some (`Assoc ed) ->
       let msg = string_field ed "text" |> Option.value ~default:"Element script failed" in
       Error (Ixprobe_core.Error_domain.Target, "ACTION_ERROR", msg)
     | _ ->
       (match assoc_find fields "result" with
        | Some (`Assoc rf) ->
          Ok (assoc_find rf "value" |> Option.value ~default:`Null)
        | _ -> Ok `Null))
  | Ok other -> Ok other
;;

let frame_viewport_offset st =
  match st.active_frame_id with
  | None -> Deferred.return (0., 0.)
  | Some fid ->
    (match%bind
       page_call st ~method_:"DOM.getFrameOwner" ~params:(`Assoc [ "frameId", `String fid ])
     with
     | Ok (`Assoc fields) ->
       (match assoc_find fields "backendNodeId" with
        | Some (`Int bid) ->
          (match%bind
             page_call
               st
               ~method_:"DOM.resolveNode"
               ~params:(`Assoc [ "backendNodeId", `Int bid ])
           with
           | Ok (`Assoc rf) ->
             (match assoc_find rf "object" with
              | Some (`Assoc obj) ->
                (match string_field obj "objectId" with
                 | Some oid ->
                   let fn =
                     {|function() {
                       const r = this.getBoundingClientRect();
                       const cs = getComputedStyle(this);
                       return {
                         ox: r.left + (parseFloat(cs.borderLeftWidth) || 0) + (parseFloat(cs.paddingLeft) || 0),
                         oy: r.top + (parseFloat(cs.borderTopWidth) || 0) + (parseFloat(cs.paddingTop) || 0)
                       };
                     }|}
                   in
                   (match%map call_function_on ~object_id:oid st fn with
                    | Ok (`Assoc of_) ->
                      ( float_field of_ "ox" |> Option.value ~default:0.
                      , float_field of_ "oy" |> Option.value ~default:0. )
                    | _ -> 0., 0.)
                 | None -> Deferred.return (0., 0.))
              | _ -> Deferred.return (0., 0.))
           | _ -> Deferred.return (0., 0.))
        | _ -> Deferred.return (0., 0.))
     | _ -> Deferred.return (0., 0.))
;;

let element_center st ~object_id =
  let fn =
    {|function() {
      this.scrollIntoView({block: "center", inline: "center", behavior: "instant"});
      const r = this.getBoundingClientRect();
      return {x: r.left + r.width / 2, y: r.top + r.height / 2, width: r.width, height: r.height};
    }|}
  in
  match%bind call_function_on ~object_id st fn with
  | Error _ as err -> Deferred.return err
  | Ok (`Assoc fields) ->
    (match float_field fields "x", float_field fields "y", float_field fields "width", float_field fields "height" with
     | Some x, Some y, Some w, Some h when Float.(w > 0. && h > 0.) ->
       let%map ox, oy = frame_viewport_offset st in
       Ok (x +. ox, y +. oy)
     | Some _, Some _, Some _, Some _ ->
       Deferred.return
         (Error
            ( Ixprobe_core.Error_domain.Target
            , "ELEMENT_NOT_VISIBLE"
            , "Target element has zero width or height." ))
     | _ ->
       Deferred.return
         (Error
            ( Ixprobe_core.Error_domain.Target
            , "ELEMENT_NOT_VISIBLE"
            , "Could not compute target element geometry." )))
  | Ok _ ->
    Deferred.return
      (Error (Ixprobe_core.Error_domain.Protocol, "CDP_PROTOCOL_ERROR", "Unexpected geometry response."))
;;

let dispatch_click st ~x ~y =
  let move =
    `Assoc
      [ "type", `String "mouseMoved"
      ; "x", `Float x
      ; "y", `Float y
      ]
  in
  let down =
    `Assoc
      [ "type", `String "mousePressed"
      ; "x", `Float x
      ; "y", `Float y
      ; "button", `String "left"
      ; "clickCount", `Int 1
      ]
  in
  let up =
    `Assoc
      [ "type", `String "mouseReleased"
      ; "x", `Float x
      ; "y", `Float y
      ; "button", `String "left"
      ; "clickCount", `Int 1
      ]
  in
  let open Deferred.Result.Let_syntax in
  let%bind _ = page_call st ~method_:"Input.dispatchMouseEvent" ~params:move in
  let%bind _ = page_call st ~method_:"Input.dispatchMouseEvent" ~params:down in
  let%map _ = page_call st ~method_:"Input.dispatchMouseEvent" ~params:up in
  ()
;;

let key_code_for = function
  | "Enter" -> 13, Some "\r"
  | "Tab" -> 9, None
  | "Escape" -> 27, None
  | "Backspace" -> 8, None
  | "Space" | " " -> 32, Some " "
  | "ArrowUp" -> 38, None
  | "ArrowDown" -> 40, None
  | "ArrowLeft" -> 37, None
  | "ArrowRight" -> 39, None
  | s when String.length s = 1 -> Char.to_int (Char.uppercase s.[0]), Some s
  | _ -> 0, None
;;

let dispatch_key st ~key =
  let vk, text_opt = key_code_for key in
  let base kind =
    List.filter_opt
      [ Some ("type", `String kind)
      ; Some ("key", `String key)
      ; (if vk > 0 then Some ("windowsVirtualKeyCode", `Int vk) else None)
      ; (match kind, text_opt with
         | "keyDown", Some t -> Some ("text", `String t)
         | _ -> None)
      ]
  in
  let open Deferred.Result.Let_syntax in
  let%bind _ = page_call st ~method_:"Input.dispatchKeyEvent" ~params:(`Assoc (base "keyDown")) in
  let%map _ = page_call st ~method_:"Input.dispatchKeyEvent" ~params:(`Assoc (base "keyUp")) in
  ()
;;

let mode_string st =
  match st.browser with
  | Some (Attached _) -> "attached"
  | Some (Handoff _) -> "handoff"
  | Some (Managed _) -> if st.headed then "headed" else "headless"
  | None -> "stopped"
;;

let profile_mode_string st =
  match st.config.profile_mode with
  | Config.Persistent -> "persistent"
  | Config.Ephemeral -> "ephemeral"
  | Config.Explicit _ -> "explicit"
;;

let action_envelope st ~action ~prev_url ~since_seq ?(extra = []) () =
  let%map url, title = current_url_and_title st in
  let delta = Ixprobe_cdp.Events.delta_since st.events ~since_seq in
  let slug_s = Ixprobe_core.Slug.to_string st.config.slug in
  let dialog_extra, next =
    match Ixprobe_cdp.Events.open_dialog st.events with
    | Some d ->
      ( [ "dialog_open", Ixprobe_cdp.Events.dialog_to_yojson d ]
      , Some (sprintf "ixprobe dialog accept --session %s" slug_s) )
    | None -> [], None
  in
  let base =
    [ "action", `String action
    ; "url", `String url
    ; "previous_url", `String prev_url
    ; "url_changed", `Bool (not (String.equal url prev_url))
    ; "title", `String title
    ; "delta", delta
    ]
    @ dialog_extra
    @ extra
  in
  Ixprobe_core.Envelope.success ?next ~result:(`Assoc base) ()
;;

let version_string = "0.3.3"

let int_field fields k =
  match assoc_find fields k with
  | Some (`Int i) -> Some i
  | Some (`Float f) -> Some (Int.of_float f)
  | _ -> None
;;

let bool_field fields k =
  match assoc_find fields k with
  | Some (`Bool b) -> Some b
  | _ -> None
;;

let detect_host_platform () =
  match Or_error.try_with Core_unix.uname with
  | Ok uts ->
    Ixprobe_core.User_agent.platform_of_uname
      ~os_type:Sys.os_type
      ~sysname:(Core_unix.Utsname.sysname uts)
      ~machine:(Core_unix.Utsname.machine uts)
  | Error _ ->
    Ixprobe_core.User_agent.platform_of_uname
      ~os_type:Sys.os_type
      ~sysname:""
      ~machine:""
;;

let render_on_cdp
      ?(restore_downloads_dir = None)
      ?(restore_active_target_id = None)
      cdp
      ~ephemeral_context
      ~headed
      ~session_name
      ~url
      ~rendered_dom_path
      ~raw_response_path
      ~metadata_path
      ~public_only
      ~block_media
      ~max_requests
      ~max_artifact_bytes
      ~wait_ms
  =
  let host_guard = Ixprobe_cdp.Host_guard.create () in
  let err ?next domain code message =
    Deferred.return (Ixprobe_core.Envelope.failure ?next ~domain ~code ~message ())
  in
  let url_valid_res =
    if public_only
    then (
      match Ixprobe_core.Public_host.parse_http_url url with
      | Error msg -> Deferred.return (Error msg)
      | Ok { scheme; host } ->
        (match%map Ixprobe_cdp.Host_guard.is_public_host host_guard ~scheme host with
         | true -> Ok ()
         | false -> Error "URL does not resolve to a public HTTP/HTTPS address."))
    else if String.is_prefix url ~prefix:"http://"
            || String.is_prefix url ~prefix:"https://"
            || String.is_prefix url ~prefix:"about:"
    then Deferred.return (Ok ())
    else Deferred.return (Error "URL must use http:// or https://.")
  in
  match%bind url_valid_res with
  | Error msg -> err Ixprobe_core.Error_domain.Contract "INVALID_URL" msg
  | Ok () ->
    let call_raw ?session_id ?(timeout = Time_float.Span.of_sec 30.) ~method_ ~params () =
      match%map Ixprobe_cdp.Client.call ?session_id ~timeout cdp ~method_ ~params with
      | Ok json -> Ok json
      | Error (`Timeout msg) -> Error (Ixprobe_core.Error_domain.Timeout, "CDP_TIMEOUT", msg)
      | Error (`Protocol msg) -> Error (Ixprobe_core.Error_domain.Protocol, "CDP_PROTOCOL_ERROR", msg)
      | Error (`Target msg) -> Error (Ixprobe_core.Error_domain.Target, "CDP_ERROR", msg)
    in
    let browser_context_id_ref = ref None in
    let target_id_ref = ref None in
    let listener_id_ref = ref None in
    Monitor.protect
      ~finally:(fun () ->
        Option.iter !listener_id_ref ~f:(fun lid ->
          Ixprobe_cdp.Client.remove_listener cdp lid);
        let%bind () =
          match !target_id_ref with
          | Some tid ->
            let%map _ =
              Ixprobe_cdp.Client.call
                ~timeout:(Time_float.Span.of_sec 3.)
                cdp
                ~method_:"Target.closeTarget"
                ~params:(`Assoc [ "targetId", `String tid ])
            in
            ()
          | None -> return ()
        in
        let%bind () =
          match !browser_context_id_ref with
          | Some cid ->
            let%map _ =
              Ixprobe_cdp.Client.call
                ~timeout:(Time_float.Span.of_sec 3.)
                cdp
                ~method_:"Target.disposeBrowserContext"
                ~params:(`Assoc [ "browserContextId", `String cid ])
            in
            ()
          | None -> return ()
        in
        let%bind () =
          match restore_active_target_id with
          | Some prev_tid when not ephemeral_context ->
            let%map _ =
              Ixprobe_cdp.Client.call
                ~timeout:(Time_float.Span.of_sec 3.)
                cdp
                ~method_:"Target.activateTarget"
                ~params:(`Assoc [ "targetId", `String prev_tid ])
            in
            ()
          | _ -> return ()
        in
        match restore_downloads_dir with
        | Some dir when not ephemeral_context ->
          let%map _ =
            Ixprobe_cdp.Client.call
              ~timeout:(Time_float.Span.of_sec 3.)
              cdp
              ~method_:"Browser.setDownloadBehavior"
              ~params:
                (`Assoc
                  [ "behavior", `String "allowAndName"
                  ; "downloadPath", `String dir
                  ; "eventsEnabled", `Bool true
                  ])
          in
          ()
        | _ -> return ())
      (fun () ->
        let%bind () =
          if not ephemeral_context
          then return ()
          else (
            match%map
              call_raw
                ~method_:"Target.createBrowserContext"
                ~params:(`Assoc [ "disposeOnDetach", `Bool true ])
                ()
            with
            | Ok (`Assoc fields) ->
              browser_context_id_ref := string_field fields "browserContextId"
            | _ -> ())
        in
        let create_params =
          `Assoc
            (List.filter_opt
               [ Some ("url", `String "about:blank")
               ; Option.map !browser_context_id_ref ~f:(fun cid ->
                   "browserContextId", `String cid)
               ])
        in
        match%bind call_raw ~method_:"Target.createTarget" ~params:create_params () with
        | Error (d, c, m) -> err d c m
        | Ok (`Assoc tf) ->
          (match string_field tf "targetId" with
           | None ->
             err
               Ixprobe_core.Error_domain.Protocol
               "CDP_PROTOCOL_ERROR"
               "Target.createTarget omitted targetId."
           | Some tid ->
             target_id_ref := Some tid;
             (match%bind
                call_raw
                  ~method_:"Target.attachToTarget"
                  ~params:(`Assoc [ "targetId", `String tid; "flatten", `Bool true ])
                  ()
              with
              | Error (d, c, m) -> err d c m
              | Ok (`Assoc af) ->
                (match string_field af "sessionId" with
                 | None ->
                   err
                     Ixprobe_core.Error_domain.Protocol
                     "CDP_PROTOCOL_ERROR"
                     "Target.attachToTarget omitted sessionId."
                 | Some sid ->
                   let call_tab ?timeout ~method_ ~params () =
                     call_raw ~session_id:sid ?timeout ~method_ ~params ()
                   in
                   let%bind _ =
                     call_raw
                       ~timeout:(Time_float.Span.of_sec 3.)
                       ~method_:"Target.activateTarget"
                       ~params:(`Assoc [ "targetId", `String tid ])
                       ()
                   in
                   let%bind chromium_version =
                     match%map
                       call_raw ~method_:"Browser.getVersion" ~params:(`Assoc []) ()
                     with
                     | Ok (`Assoc vf) ->
                       string_field vf "product" |> Option.value ~default:"Chrome"
                     | _ -> "Chrome"
                   in
                   let%bind () =
                     let dl_params =
                       `Assoc
                         (List.filter_opt
                            [ Some ("behavior", `String "deny")
                            ; Option.map !browser_context_id_ref ~f:(fun cid ->
                                "browserContextId", `String cid)
                            ])
                     in
                     let%map _ =
                       call_raw ~method_:"Browser.setDownloadBehavior" ~params:dl_params ()
                     in
                     ()
                   in
                   let%bind _ = call_tab ~method_:"Page.enable" ~params:(`Assoc []) () in
                   let%bind _ = call_tab ~method_:"Runtime.enable" ~params:(`Assoc []) () in
                   let%bind _ = call_tab ~method_:"Network.enable" ~params:(`Assoc []) () in
                   let deterministic_locale_tz =
                     (not headed) && Option.is_none session_name
                   in
                   let%bind () =
                     if headed
                     then return ()
                     else (
                       let%bind _ =
                         call_tab
                           ~method_:"Emulation.setDeviceMetricsOverride"
                           ~params:
                             (`Assoc
                               [ "width", `Int 1440
                               ; "height", `Int 900
                               ; "deviceScaleFactor", `Int 1
                               ; "mobile", `Bool false
                               ])
                           ()
                       in
                       let accept_language =
                         if deterministic_locale_tz then Some "en-US,en" else None
                       in
                       let ua_override =
                         Ixprobe_core.User_agent.build_override
                           ?accept_language
                           ~platform:(detect_host_platform ())
                           ~chromium_version
                           ()
                       in
                       let%map _ =
                         call_tab
                           ~method_:"Emulation.setUserAgentOverride"
                           ~params:ua_override.cdp_params
                           ()
                       in
                       ())
                   in
                   let%bind () =
                     if not deterministic_locale_tz
                     then return ()
                     else (
                       let%bind _ =
                         call_tab
                           ~method_:"Emulation.setLocaleOverride"
                           ~params:(`Assoc [ "locale", `String "en-US" ])
                           ()
                       in
                       let%map _ =
                         call_tab
                           ~method_:"Emulation.setTimezoneOverride"
                           ~params:(`Assoc [ "timezoneId", `String "UTC" ])
                           ()
                       in
                       ())
                   in
                   let request_count = ref 0 in
                   let inflight = String.Hash_set.create () in
                   let main_frame_id = ref None in
                   let main_request_id = ref None in
                   let main_status = ref 200 in
                   let main_content_type = ref "text/html" in
                   let main_final_url = ref url in
                   let redirect_chain_rev = ref [] in
                   let blocked_resource rt =
                     String.equal rt "Image"
                     || String.equal rt "Font"
                     || String.equal rt "Media"
                   in
                   let on_event ~method_ ~params =
                     match method_, params with
                     | "Fetch.requestPaused", `Assoc pf ->
                       (match string_field pf "requestId" with
                        | None -> ()
                        | Some rid ->
                          Int.incr request_count;
                          let rt = string_field pf "resourceType" |> Option.value ~default:"" in
                          let req_url =
                            match assoc_find pf "request" with
                            | Some (`Assoc rf) -> string_field rf "url" |> Option.value ~default:""
                            | _ -> ""
                          in
                          don't_wait_for
                            (let%bind allow =
                               if !request_count > max_requests
                               then Deferred.return false
                               else if block_media && blocked_resource rt
                               then Deferred.return false
                               else if not public_only
                               then Deferred.return true
                               else if String.is_prefix req_url ~prefix:"data:"
                                       || String.is_prefix req_url ~prefix:"blob:"
                                       || String.is_prefix req_url ~prefix:"about:"
                               then Deferred.return true
                               else Ixprobe_cdp.Host_guard.is_public_http_url host_guard req_url
                             in
                             let%map _ =
                               if allow
                               then
                                 Ixprobe_cdp.Client.call
                                   ~session_id:sid
                                   ~timeout:(Time_float.Span.of_sec 5.)
                                   cdp
                                   ~method_:"Fetch.continueRequest"
                                   ~params:(`Assoc [ "requestId", `String rid ])
                               else
                                 Ixprobe_cdp.Client.call
                                   ~session_id:sid
                                   ~timeout:(Time_float.Span.of_sec 5.)
                                   cdp
                                   ~method_:"Fetch.failRequest"
                                   ~params:
                                     (`Assoc
                                       [ "requestId", `String rid
                                       ; "errorReason", `String "BlockedByClient"
                                       ])
                             in
                             ()))
                     | "Network.requestWillBeSent", `Assoc pf ->
                       (match string_field pf "requestId" with
                        | Some rid -> Hash_set.add inflight rid
                        | None -> ());
                       let is_doc =
                         Option.equal String.equal (string_field pf "type") (Some "Document")
                       in
                       let matches_frame =
                         match !main_frame_id, string_field pf "frameId" with
                         | None, Some _ -> is_doc
                         | Some mf, Some f -> String.equal mf f
                         | _ -> false
                       in
                       if is_doc && matches_frame
                       then (
                         (match assoc_find pf "redirectResponse" with
                          | Some (`Assoc rr) ->
                            (match string_field rr "url" with
                             | Some prev -> redirect_chain_rev := prev :: !redirect_chain_rev
                             | None -> ())
                          | _ -> ());
                         Option.iter (string_field pf "requestId") ~f:(fun rid ->
                           main_request_id := Some rid))
                     | "Network.responseReceived", `Assoc pf ->
                       let is_doc =
                         Option.equal String.equal (string_field pf "type") (Some "Document")
                       in
                       let matches_frame =
                         match !main_frame_id, string_field pf "frameId" with
                         | None, Some _ -> is_doc
                         | Some mf, Some f -> String.equal mf f
                         | _ -> false
                       in
                       if is_doc && matches_frame
                       then (
                         Option.iter (string_field pf "requestId") ~f:(fun rid ->
                           main_request_id := Some rid);
                         match assoc_find pf "response" with
                         | Some (`Assoc rf) ->
                           Option.iter (int_field rf "status") ~f:(fun s -> main_status := s);
                           Option.iter (string_field rf "url") ~f:(fun u -> main_final_url := u);
                           Option.iter (string_field rf "mimeType") ~f:(fun m ->
                             main_content_type := m)
                         | _ -> ())
                     | ("Network.loadingFinished" | "Network.loadingFailed"), `Assoc pf ->
                       Option.iter (string_field pf "requestId") ~f:(Hash_set.remove inflight)
                     | _ -> ()
                   in
                   listener_id_ref :=
                     Some (Ixprobe_cdp.Client.add_listener ~session_id:sid cdp ~f:on_event);
                   let%bind () =
                     if public_only || block_media || max_requests > 0
                     then (
                       let%map _ =
                         call_tab
                           ~method_:"Fetch.enable"
                           ~params:
                             (`Assoc
                               [ "patterns", `List [ `Assoc [ "urlPattern", `String "*" ] ] ])
                           ()
                       in
                       ())
                     else return ()
                   in
                   match%bind
                     call_tab
                       ~timeout:(Time_float.Span.of_sec 45.)
                       ~method_:"Page.navigate"
                       ~params:(`Assoc [ "url", `String url ])
                       ()
                   with
                   | Error (d, c, m) -> err d c m
                   | Ok (`Assoc nf) ->
                     (match string_field nf "errorText" with
                      | Some et when not (String.is_empty et) ->
                        err Ixprobe_core.Error_domain.Target "NAVIGATION_FAILED" et
                      | _ ->
                        Option.iter (string_field nf "frameId") ~f:(fun fid ->
                          main_frame_id := Some fid);
                        let eval_tab expr =
                          match%map
                            call_tab
                              ~timeout:(Time_float.Span.of_sec 15.)
                              ~method_:"Runtime.evaluate"
                              ~params:
                                (`Assoc
                                  [ "expression", `String expr
                                  ; "returnByValue", `Bool true
                                  ; "awaitPromise", `Bool false
                                  ])
                              ()
                          with
                          | Ok (`Assoc fields) ->
                            (match assoc_find fields "result" with
                             | Some (`Assoc rf) -> assoc_find rf "value"
                             | _ -> None)
                          | _ -> None
                        in
                        let%bind () = Clock.after (Time_float.Span.of_ms 200.) in
                        let deadline =
                          Time_float.add
                            (Time_float.now ())
                            (Time_float.Span.of_ms (Float.of_int (max 500 wait_ms)))
                        in
                        let rec wait_settle quiet =
                          if Time_float.( >= ) (Time_float.now ()) deadline
                          then return ()
                          else (
                            let%bind ready =
                              match%map eval_tab "document.readyState" with
                              | Some (`String "complete") -> true
                              | _ -> false
                            in
                            if ready && Hash_set.is_empty inflight
                            then
                              if quiet >= 2
                              then return ()
                              else (
                                let%bind () = Clock.after (Time_float.Span.of_ms 150.) in
                                wait_settle (quiet + 1))
                            else (
                              let%bind () = Clock.after (Time_float.Span.of_ms 150.) in
                              wait_settle 0))
                        in
                        let%bind () = wait_settle 0 in
                        let%bind live_url =
                          match%map eval_tab "location.href" with
                          | Some (`String u) when not (String.is_empty u) -> u
                          | _ -> !main_final_url
                        in
                        let%bind dom_html =
                          match%map
                            eval_tab
                              "document.documentElement ? document.documentElement.outerHTML : ''"
                          with
                          | Some (`String s) -> s
                          | _ -> ""
                        in
                        let%bind visible_text =
                          match%map
                            eval_tab
                              "(document.body && document.body.innerText) ? document.body.innerText : ''"
                          with
                          | Some (`String s) -> s
                          | _ -> ""
                        in
                        let%bind has_password_input =
                          match%map
                            eval_tab
                              "Boolean(document.querySelector('input[type=\"password\"]'))"
                          with
                          | Some (`Bool b) -> b
                          | _ -> false
                        in
                        if String.length dom_html > max_artifact_bytes
                        then
                          err
                            Ixprobe_core.Error_domain.Target
                            "ARTIFACT_TOO_LARGE"
                            (sprintf
                               "Rendered DOM exceeds max_artifact_bytes (%d)."
                               max_artifact_bytes)
                        else (
                          let%bind raw_bytes_written =
                            match raw_response_path, !main_request_id with
                            | Some rpath, Some req_id ->
                              (match%map
                                 call_tab
                                   ~timeout:(Time_float.Span.of_sec 10.)
                                   ~method_:"Network.getResponseBody"
                                   ~params:(`Assoc [ "requestId", `String req_id ])
                                   ()
                               with
                               | Ok (`Assoc bf) ->
                                 (match string_field bf "body" with
                                  | Some body ->
                                    let decoded =
                                      if Option.value (bool_field bf "base64Encoded") ~default:false
                                      then
                                        Ixprobe_core.Base64.decode body
                                        |> Result.ok
                                        |> Option.value ~default:""
                                      else body
                                    in
                                    if (not (String.is_empty decoded))
                                       && String.length decoded <= max_artifact_bytes
                                    then (
                                      Core_unix.mkdir_p ~perm:0o700 (Filename.dirname rpath);
                                      Out_channel.write_all rpath ~data:decoded;
                                      true)
                                    else false
                                  | None -> false)
                               | _ -> false)
                            | _ -> Deferred.return false
                          in
                          Core_unix.mkdir_p ~perm:0o700 (Filename.dirname rendered_dom_path);
                          Out_channel.write_all rendered_dom_path ~data:dom_html;
                          let visible_chars =
                            visible_text
                            |> String.split_on_chars ~on:[ ' '; '\t'; '\n'; '\r' ]
                            |> List.filter ~f:(Fn.non String.is_empty)
                            |> String.concat ~sep:" "
                            |> String.length
                          in
                          let classification =
                            Ixprobe_core.Page_classifier.classify
                              ~status:!main_status
                              ~requested_url:url
                              ~final_url:live_url
                              ~has_password_input
                              visible_text
                          in
                          let redirects = List.rev !redirect_chain_rev in
                          let metadata_json =
                            `Assoc
                              [ "profile", `String (if public_only then "ixprobe-public-web-v1" else "ixprobe-web-v1")
                              ; "url", `String url
                              ; "final_url", `String live_url
                              ; "status", `Int !main_status
                              ; "content_type", `String !main_content_type
                              ; "redirect_chain", `List (List.map redirects ~f:(fun u -> `String u))
                              ; "request_count", `Int !request_count
                              ; "visible_text_characters", `Int visible_chars
                              ; "classification", `String classification
                              ; "ixprobe_version", `String version_string
                              ; "chromium_version", `String chromium_version
                              ; "wait_profile", `String "load+network-quiet-v1"
                              ; "headed", `Bool headed
                              ; ( "session"
                                , Option.value_map session_name ~default:`Null ~f:(fun s ->
                                    `String s) )
                              ; "public_only", `Bool public_only
                              ; "locale", `String (if deterministic_locale_tz then "en-US" else "inherited")
                              ; "timezone", `String (if deterministic_locale_tz then "UTC" else "inherited")
                              ]
                          in
                          Core_unix.mkdir_p ~perm:0o700 (Filename.dirname metadata_path);
                          Out_channel.write_all
                            metadata_path
                            ~data:(Yojson.Safe.pretty_to_string metadata_json ^ "\n");
                          let next =
                            match classification, headed, session_name with
                            | "login-wall", _, Some s ->
                              Some
                                (sprintf
                                   "ixprobe handoff --session %s --url %S --reason \"Sign in required\""
                                   s
                                   live_url)
                            | "login-wall", _, None ->
                              Some
                                (sprintf
                                   "ixprobe handoff --session auth --url %S --reason \"Sign in required\""
                                   live_url)
                            | "bot-challenge", false, _ ->
                              Some "Retry with --headed (and optionally --session <slug>)."
                            | _ -> None
                          in
                          Deferred.return
                            (Ixprobe_core.Envelope.success
                               ?next
                               ~result:
                                 (`Assoc
                                   [ "url", `String url
                                   ; "final_url", `String live_url
                                   ; "status", `Int !main_status
                                   ; "content_type", `String !main_content_type
                                   ; "classification", `String classification
                                   ; "visible_text_characters", `Int visible_chars
                                   ; "request_count", `Int !request_count
                                   ; "headed", `Bool headed
                                   ; ( "session"
                                     , Option.value_map session_name ~default:`Null ~f:(fun s ->
                                         `String s) )
                                   ; "rendered_dom", `String rendered_dom_path
                                   ; "rendered_dom_bytes", `Int (String.length dom_html)
                                   ; ( "raw_response"
                                     , if raw_bytes_written
                                       then
                                         Option.value_map
                                           raw_response_path
                                           ~default:`Null
                                           ~f:(fun p -> `String p)
                                       else `Null )
                                   ; "metadata", `String metadata_path
                                   ])
                               ())))
                   | Ok _ ->
                     err
                       Ixprobe_core.Error_domain.Protocol
                       "CDP_PROTOCOL_ERROR"
                       "Unexpected Page.navigate response.")
              | Ok _ ->
                err
                  Ixprobe_core.Error_domain.Protocol
                  "CDP_PROTOCOL_ERROR"
                  "Unexpected Target.attachToTarget response."))
        | Ok _ ->
          err
            Ixprobe_core.Error_domain.Protocol
            "CDP_PROTOCOL_ERROR"
            "Unexpected Target.createTarget response.")
;;

let render_ephemeral_browser
      ?cdp_endpoint
      ?browser_bin
      ~url
      ~rendered_dom_path
      ~raw_response_path
      ~metadata_path
      ~headed
      ~public_only
      ~block_media
      ~max_requests
      ~max_artifact_bytes
      ~wait_ms
      ()
  =
  let err ?next domain code message =
    Deferred.return (Ixprobe_core.Envelope.failure ?next ~domain ~code ~message ())
  in
  let events = Ixprobe_cdp.Events.create () in
  match cdp_endpoint with
  | Some endpoint ->
    (match%bind Ixprobe_cdp.discover_ws_url endpoint with
     | Error e ->
       err Ixprobe_core.Error_domain.Environment "CDP_CONNECT_FAILED" (Error.to_string_hum e)
     | Ok ws_url ->
       (match%bind Ixprobe_cdp.Client.connect ~ws_url ~events with
        | Error e ->
          err Ixprobe_core.Error_domain.Environment "CDP_CONNECT_FAILED" (Error.to_string_hum e)
        | Ok client ->
          Monitor.protect
            ~finally:(fun () -> Ixprobe_cdp.Client.close client)
            (fun () ->
              render_on_cdp
                client
                ~ephemeral_context:true
                ~headed
                ~session_name:None
                ~url
                ~rendered_dom_path
                ~raw_response_path
                ~metadata_path
                ~public_only
                ~block_media
                ~max_requests
                ~max_artifact_bytes
                ~wait_ms)))
  | None ->
    (match Ixprobe_cdp.Browser_binary.resolve ?explicit:browser_bin () with
     | Error msg -> err Ixprobe_core.Error_domain.Environment "BROWSER_NOT_FOUND" msg
     | Ok binary ->
       let ts =
         Time_ns.now ()
         |> Time_ns.to_int63_ns_since_epoch
         |> Int63.to_int64
         |> Int64.to_string
       in
       let tmp_profile =
         Filename.concat
           (Paths.sessions_root ())
           (sprintf "ephemeral-render-%d-%s" (Core_unix.getpid () |> Pid.to_int) ts)
       in
       Monitor.protect
         ~finally:(fun () ->
           safe_remove_tree tmp_profile;
           return ())
         (fun () ->
           let vp : Ixprobe_core.Viewport.t = { width = 1440; height = 900 } in
           match%bind
             Ixprobe_cdp.Process_browser.launch
               ~binary
               ~profile_dir:tmp_profile
               ~headed
               ~viewport:vp
               ()
           with
           | Error e ->
             let msg = Error.to_string_hum e in
             let next =
               if String.is_substring msg ~substring:"sandbox_extension_issue_file_to_process"
                  || String.is_substring msg ~substring:"Operation not permitted"
                  || String.is_substring msg ~substring:"Permission denied"
               then
                 Some
                   "Chrome cannot launch inside a sandbox. Ask the user to start \
                    the host daemon outside the sandbox with `ixprobe serve`, then retry."
               else None
             in
             err ?next Ixprobe_core.Error_domain.Environment "BROWSER_LAUNCH_FAILED" msg
           | Ok proc ->
             let ws_url = Ixprobe_cdp.Process_browser.ws_url proc in
             (match%bind Ixprobe_cdp.Client.connect ~ws_url ~events with
              | Error e ->
                let%bind () = Ixprobe_cdp.Process_browser.stop proc in
                err
                  Ixprobe_core.Error_domain.Environment
                  "CDP_CONNECT_FAILED"
                  (Error.to_string_hum e)
              | Ok client ->
                Monitor.protect
                  ~finally:(fun () -> Ixprobe_cdp.Process_browser.stop ~cdp:client proc)
                  (fun () ->
                    render_on_cdp
                      client
                      ~ephemeral_context:true
                      ~headed
                      ~session_name:None
                      ~url
                      ~rendered_dom_path
                      ~raw_response_path
                      ~metadata_path
                      ~public_only
                      ~block_media
                      ~max_requests
                      ~max_artifact_bytes
                      ~wait_ms))))
;;


let handle_request st (req : Ixprobe_protocol.Request.t) =
  st.last_activity <- Time_float.now ();
  let slug_s = Ixprobe_core.Slug.to_string st.config.slug in
  let err ?next domain code message =
    let next =
      match next, code with
      | Some _, _ -> next
      | None, "SESSION_AWAITING_USER" ->
        Some (sprintf "ixprobe resume --session %s" slug_s)
      | None, "BROWSER_LAUNCH_FAILED"
        when String.is_substring message ~substring:"sandbox_extension_issue_file_to_process"
             || String.is_substring message ~substring:"Operation not permitted"
             || String.is_substring message ~substring:"Permission denied" ->
        Some
          "Chrome cannot launch inside a sandbox. Ask the user to start the \
           host daemon outside the sandbox with `ixprobe serve`, then retry."
      | _ -> None
    in
    Deferred.return (Ixprobe_core.Envelope.failure ?next ~domain ~code ~message ())
  in
  let dialog_blocked =
    match req with
    | Ping | Host_status | Host_shutdown | Status | Dialog _ | Console _
    | Network { js = None; _ } | Downloads _ | Tabs | Tab_switch _ | Tab_new _
    | Tab_close _ | Frames | Frame_switch _ | Emulate _ | Close _ | Handoff _
    | Resume _ | Render _ -> false
    | Open _ | Reload | Resize _ | Snapshot _ | Inspect _ | Click _ | Hover _
    | Fill _ | Upload _ | Press _ | Scroll _ | Wait _ | Eval _ | Check
    | Screenshot _ | Network { js = Some _; _ } -> true
  in
  match if dialog_blocked then check_no_open_dialog st else Ok () with
  | Error (d, c, m, next) -> err ?next d c m
  | Ok () ->
  match req with
  | Ping ->
    Deferred.return
      (Ixprobe_core.Envelope.success
         ~result:(`Assoc [ "pong", `Bool true; "session", `String slug_s ])
         ())
  | Host_status | Host_shutdown ->
    err
      Ixprobe_core.Error_domain.Contract
      "NOT_HOST_DAEMON"
      "This command is only supported by the multi-session host daemon (`ixprobe serve`)."
  | Status ->
    let%map url, title =
      match st.browser, st.cdp with
      | Some (Handoff _), _ ->
        let u =
          Option.value st.handoff_url ~default:(Ixprobe_cdp.Events.current_url st.events)
        in
        Deferred.return (u, "")
      | _, Some c when not (Ixprobe_cdp.Client.is_closed c) -> current_url_and_title st
      | _ -> Deferred.return (Ixprobe_cdp.Events.current_url st.events, "")
    in
    let handoff_window_open =
      match st.browser with
      | Some (Handoff proc) -> Some (not (Ixprobe_cdp.Plain_browser.is_exited proc))
      | _ -> None
    in
    let c_errs, p_errs, net_errs = Ixprobe_cdp.Events.all_errors st.events in
    let base_fields =
      [ "session", `String slug_s
      ; "mode", `String (mode_string st)
      ; "profile_mode", `String (profile_mode_string st)
      ; "profile_dir", `String st.profile_dir
      ; "state", `String (if st.awaiting_user then "awaiting_user" else "ready")
      ; "url", `String url
      ; "title", `String title
      ; "viewport", Ixprobe_core.Viewport.to_yojson st.viewport
      ; "cached_refs", `Int (Hashtbl.length st.refs)
      ; "console_errors", `Int (List.length c_errs)
      ; "page_errors", `Int (List.length p_errs)
      ; "failed_requests", `Int (List.length net_errs)
      ]
      @
      (match handoff_window_open with
       | Some b -> [ "handoff_window_open", `Bool b ]
       | None -> [])
      @
      match Ixprobe_cdp.Events.open_dialog st.events with
      | Some d -> [ "dialog_open", Ixprobe_cdp.Events.dialog_to_yojson d ]
      | None -> []
    in
    Ixprobe_core.Envelope.success ~result:(`Assoc base_fields) ()
  | Open { url; viewport; headed; session_opts = _ } ->
    if not
         (String.is_prefix url ~prefix:"http://"
          || String.is_prefix url ~prefix:"https://"
          || String.is_prefix url ~prefix:"about:")
    then
      err
        Ixprobe_core.Error_domain.Contract
        "INVALID_URL"
        "URL must use http:// or https://."
    else (
      Option.iter viewport ~f:(fun vp -> st.viewport <- vp);
      let%bind () =
        match headed with
        | None -> return ()
        | Some want_headed ->
          (match st.browser with
           | Some (Managed _) when Bool.(st.headed <> want_headed) ->
             let%map () = stop_browser st in
             st.headed <- want_headed
           | None ->
             st.headed <- want_headed;
             return ()
           | _ -> return ())
      in
      match%bind ensure_browser st with
      | Error (d, c, m) -> err d c m
      | Ok () ->
        let%bind () =
          match viewport with
          | Some vp ->
            let%map _ = apply_viewport st vp in
            ()
          | None -> return ()
        in
        let prev_url = Ixprobe_cdp.Events.current_url st.events in
        let since_seq = Ixprobe_cdp.Events.seq st.events in
        Hashtbl.clear st.refs;
        reset_active_frame st;
        (match%bind
           race_with_dialog
             st
             (page_call st ~method_:"Page.navigate" ~params:(`Assoc [ "url", `String url ]))
         with
         | `Done (Error (d, c, m)) -> err d c m
         | `Dialog _ ->
           action_envelope
             st
             ~action:"open"
             ~prev_url
             ~since_seq
             ~extra:
               [ "session", `String slug_s
               ; "mode", `String (mode_string st)
               ; "viewport", Ixprobe_core.Viewport.to_yojson st.viewport
               ]
             ()
         | `Done (Ok (`Assoc fields)) ->
           (match string_field fields "errorText" with
            | Some et when not (String.is_empty et) ->
              err Ixprobe_core.Error_domain.Target "NAVIGATION_FAILED" et
            | _ ->
              let%bind () = settle_page st in
              action_envelope
                st
                ~action:"open"
                ~prev_url
                ~since_seq
                ~extra:
                  [ "session", `String slug_s
                  ; "mode", `String (mode_string st)
                  ; "viewport", Ixprobe_core.Viewport.to_yojson st.viewport
                  ]
                ())
         | `Done (Ok _) ->
           let%bind () = settle_page st in
           action_envelope st ~action:"open" ~prev_url ~since_seq ()))
  | Reload ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let prev_url = Ixprobe_cdp.Events.current_url st.events in
       let since_seq = Ixprobe_cdp.Events.seq st.events in
       Hashtbl.clear st.refs;
       reset_active_frame st;
       (match%bind
          race_with_dialog st (page_call st ~method_:"Page.reload" ~params:(`Assoc []))
        with
        | `Done (Error (d, c, m)) -> err d c m
        | `Dialog _ -> action_envelope st ~action:"reload" ~prev_url ~since_seq ()
        | `Done (Ok _) ->
          let%bind () = settle_page st in
          action_envelope st ~action:"reload" ~prev_url ~since_seq ()))
  | Resize vp ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       (match%bind apply_viewport st vp with
        | Error (d, c, m) -> err d c m
        | Ok () ->
          Deferred.return
            (Ixprobe_core.Envelope.success
               ~result:
                 (`Assoc
                   [ "session", `String slug_s
                   ; "viewport", Ixprobe_core.Viewport.to_yojson vp
                   ])
               ())))
  | Handoff { url; reason; session_opts = _ } ->
    let%bind target_url =
      match url with
      | Some u when not (String.is_empty u) -> Deferred.return u
      | _ ->
        (match st.cdp with
         | Some c when not (Ixprobe_cdp.Client.is_closed c) ->
           let%map u, _ = current_url_and_title st in
           u
         | _ ->
           Deferred.return
             (Option.value
                st.handoff_url
                ~default:(Ixprobe_cdp.Events.current_url st.events)))
    in
    let is_attached =
      Option.is_some st.config.cdp_endpoint
      ||
      match st.browser with
      | Some (Attached _) -> true
      | _ -> false
    in
    if is_attached
    then (
      match%bind ensure_browser st with
      | Error (d, c, m) -> err d c m
      | Ok () ->
        let%bind () =
          match url with
          | Some u when not (String.is_empty u) ->
            let%bind _ =
              page_call st ~method_:"Page.navigate" ~params:(`Assoc [ "url", `String u ])
            in
            settle_page st
          | _ -> return ()
        in
        let%bind _ = page_call st ~method_:"Page.bringToFront" ~params:(`Assoc []) in
        st.awaiting_user <- true;
        st.handoff_reason <- reason;
        st.handoff_url <- Some target_url;
        let%map live_url, title = current_url_and_title st in
        let next =
          sprintf
            "Ask the user to complete sign-in in the browser window, then \
             run: ixprobe resume --session %s"
            slug_s
        in
        Ixprobe_core.Envelope.success
          ~next
          ~result:
            (`Assoc
              [ "session", `String slug_s
              ; "mode", `String (mode_string st)
              ; "cdp_attached", `Bool true
              ; "state", `String "awaiting_user"
              ; "url", `String live_url
              ; "title", `String title
              ; "profile_dir", `String st.profile_dir
              ; "reason", Option.value_map reason ~default:`Null ~f:(fun r -> `String r)
              ])
          ())
    else (
      (* Managed browser: launch a plain, un-instrumented Chrome window WITHOUT
         --remote-debugging-port so OAuth/SSO providers (e.g. Google Sign-In)
         accept the browser and no CDP client is attached while the user enters
         credentials. *)
      let%bind () = stop_browser st in
      match Ixprobe_cdp.Browser_binary.resolve ?explicit:st.config.browser_bin () with
      | Error msg -> err Ixprobe_core.Error_domain.Environment "BROWSER_NOT_FOUND" msg
      | Ok binary ->
        (match%bind
           Ixprobe_cdp.Plain_browser.launch
             ~binary
             ~profile_dir:st.profile_dir
             ~viewport:st.viewport
             ~initial_url:target_url
             ()
         with
         | Error e ->
           err
             Ixprobe_core.Error_domain.Environment
             "BROWSER_LAUNCH_FAILED"
             (Error.to_string_hum e)
         | Ok proc ->
           st.browser <- Some (Handoff proc);
           st.headed <- true;
           st.awaiting_user <- true;
           st.handoff_reason <- reason;
           st.handoff_url <- Some target_url;
           let next =
             sprintf
               "Ask the user to complete sign-in in the opened browser window, then \
                run: ixprobe resume --session %s"
               slug_s
           in
           Deferred.return
             (Ixprobe_core.Envelope.success
                ~next
                ~result:
                  (`Assoc
                    [ "session", `String slug_s
                    ; "mode", `String (mode_string st)
                    ; "cdp_attached", `Bool false
                    ; "state", `String "awaiting_user"
                    ; "url", `String target_url
                    ; "title", `String ""
                    ; "profile_dir", `String st.profile_dir
                    ; "reason", Option.value_map reason ~default:`Null ~f:(fun r -> `String r)
                    ])
                ())))
  | Resume { headless } ->
    let resume_from_plain =
      match st.browser with
      | Some (Handoff _) -> true
      | _ -> false
    in
    if resume_from_plain
    then (
      let resume_url = st.handoff_url in
      let%bind () = stop_browser st in
      st.awaiting_user <- false;
      st.handoff_reason <- None;
      st.handoff_url <- None;
      match%bind ensure_browser ~headed_override:(not headless) st with
      | Error (d, c, m) -> err d c m
      | Ok () ->
        let%bind () =
          match resume_url with
          | Some u
            when String.is_prefix u ~prefix:"http://"
                 || String.is_prefix u ~prefix:"https://" ->
            let%bind _ =
              page_call st ~method_:"Page.navigate" ~params:(`Assoc [ "url", `String u ])
            in
            settle_page st
          | _ -> return ()
        in
        let%map url, title = current_url_and_title st in
        Ixprobe_core.Envelope.success
          ~result:
            (`Assoc
              [ "session", `String slug_s
              ; "mode", `String (mode_string st)
              ; "state", `String "ready"
              ; "url", `String url
              ; "title", `String title
              ])
          ())
    else (
      match%bind ensure_browser st with
      | Error (d, c, m) -> err d c m
      | Ok () ->
        let%bind post_login_url, _ = current_url_and_title st in
        let switch_to_headless =
          headless
          && st.headed
          &&
          match st.browser with
          | Some (Managed _) -> true
          | _ -> false
        in
        let%bind switch_res =
          if not switch_to_headless
          then Deferred.return (Ok ())
          else (
            let%bind () = stop_browser st in
            match%bind ensure_browser ~headed_override:false st with
            | Error _ as e -> Deferred.return e
            | Ok () ->
              if String.is_prefix post_login_url ~prefix:"http://"
                 || String.is_prefix post_login_url ~prefix:"https://"
              then (
                let%bind _ =
                  page_call
                    st
                    ~method_:"Page.navigate"
                    ~params:(`Assoc [ "url", `String post_login_url ])
                in
                let%map () = settle_page st in
                Ok ())
              else Deferred.return (Ok ()))
        in
        (match switch_res with
         | Error (d, c, m) -> err d c m
         | Ok () ->
           st.awaiting_user <- false;
           st.handoff_reason <- None;
           st.handoff_url <- None;
           let%map url, title = current_url_and_title st in
           Ixprobe_core.Envelope.success
             ~result:
               (`Assoc
                 [ "session", `String slug_s
                 ; "mode", `String (mode_string st)
                 ; "state", `String "ready"
                 ; "url", `String url
                 ; "title", `String title
                 ])
             ()))
  | Snapshot { interactive_only; max_nodes; out_path } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let ax_params =
         `Assoc
           (Option.value_map st.active_frame_id ~default:[] ~f:(fun fid ->
              [ "frameId", `String fid ]))
       in
       (match%bind page_call st ~method_:"Accessibility.getFullAXTree" ~params:ax_params with
        | Error (d, c, m) -> err d c m
        | Ok (`Assoc fields) ->
          let nodes = assoc_find fields "nodes" |> Option.value ~default:(`List []) in
          let snap = Ixprobe_core.A11y.compress ~interactive_only ~max_nodes nodes in
          Hashtbl.clear st.refs;
          List.iter snap.refs ~f:(fun r ->
            Hashtbl.set st.refs ~key:r.ref_id ~data:r.backend_node_id);
          let%map url, title = current_url_and_title st in
          let c_errs, p_errs, net_errs = Ixprobe_cdp.Events.all_errors st.events in
          let header =
            sprintf
              "URL: %s\nTitle: %s\nErrors: console=%d page=%d network_failed=%d\n\n%s\n"
              url
              title
              (List.length c_errs)
              (List.length p_errs)
              (List.length net_errs)
              snap.outline
          in
          let path_opt, inline_outline =
            match out_path with
            | Some p ->
              Out_channel.write_all p ~data:header;
              Some p, None
            | None when String.length header > 32768 ->
              let dir = Paths.artifacts_dir ~slug:st.config.slug in
              Core_unix.mkdir_p ~perm:0o700 dir;
              let ts = Int64.to_string (Time_ns.to_int63_ns_since_epoch (Time_ns.now ()) |> Int63.to_int64) in
              let p = Filename.concat dir (sprintf "snapshot-%s.txt" ts) in
              Out_channel.write_all p ~data:header;
              Some p, Some (Ixprobe_core.Utf8.truncate_bytes header ~max_bytes:4096)
            | None -> None, Some header
          in
          Ixprobe_core.Envelope.success
            ~result:
              (`Assoc
                (List.filter_opt
                   [ Some ("url", `String url)
                   ; Some ("title", `String title)
                   ; Some ("total_nodes", `Int snap.total_nodes)
                   ; Some ("emitted_nodes", `Int snap.emitted_nodes)
                   ; Some ("ref_count", `Int (List.length snap.refs))
                   ; Some ("truncated", `Bool snap.truncated)
                   ; Some ("console_errors", `Int (List.length c_errs))
                   ; Some ("page_errors", `Int (List.length p_errs))
                   ; Some ("failed_requests", `Int (List.length net_errs))
                   ; Option.map path_opt ~f:(fun p -> "path", `String p)
                   ; Option.map inline_outline ~f:(fun o -> "snapshot", `String o)
                   ]))
            ()
        | Ok _ ->
          err
            Ixprobe_core.Error_domain.Protocol
            "CDP_PROTOCOL_ERROR"
            "Unexpected Accessibility.getFullAXTree response."))
  | Inspect { target } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       (match%bind resolve_target_object_id st target with
        | Error (d, c, m) ->
          let next =
            if is_ref_token target
            then Some (sprintf "ixprobe snapshot --session %s" slug_s)
            else None
          in
          err ?next d c m
        | Ok (object_id, _bid) ->
          (match%bind
             call_function_on ~object_id st Ixprobe_probes.inspect_element_js
           with
           | Error (d, c, m) -> err d c m
           | Ok info_json ->
             let%map matched_rules =
               let%bind _ =
                 page_call
                   st
                   ~method_:"DOM.getDocument"
                   ~params:(`Assoc [ "depth", `Int 0 ])
               in
               match%bind
                 page_call
                   st
                   ~method_:"DOM.requestNode"
                   ~params:(`Assoc [ "objectId", `String object_id ])
               with
               | Ok (`Assoc nf) ->
                 (match assoc_find nf "nodeId" with
                  | Some (`Int node_id) when node_id > 0 ->
                    (match%map
                       page_call
                         st
                         ~method_:"CSS.getMatchedStylesForNode"
                         ~params:(`Assoc [ "nodeId", `Int node_id ])
                     with
                     | Ok (`Assoc cf) ->
                       (match assoc_find cf "matchedCSSRules" with
                        | Some (`List rules) ->
                          List.take rules 10
                          |> List.filter_map ~f:(function
                            | `Assoc rf ->
                              (match assoc_find rf "rule" with
                               | Some (`Assoc rule) ->
                                 let sel =
                                   match assoc_find rule "selectorList" with
                                   | Some (`Assoc sl) -> string_field sl "text" |> Option.value ~default:""
                                   | _ -> ""
                                 in
                                 let css_text =
                                   match assoc_find rule "style" with
                                   | Some (`Assoc stl) ->
                                     string_field stl "cssText"
                                     |> Option.map ~f:(fun s ->
                                       Ixprobe_core.Utf8.truncate_bytes (String.strip s) ~max_bytes:240)
                                     |> Option.value ~default:""
                                   | _ -> ""
                                 in
                                 if String.is_empty sel && String.is_empty css_text
                                 then None
                                 else Some (`Assoc [ "selector", `String sel; "css", `String css_text ])
                               | _ -> None)
                            | _ -> None)
                        | _ -> [])
                     | _ -> [])
                  | _ -> Deferred.return [])
               | _ -> Deferred.return []
             in
             Ixprobe_core.Envelope.success
               ~result:
                 (`Assoc
                   [ "target", `String target
                   ; "element", info_json
                   ; "matched_rules", `List matched_rules
                   ])
               ())))
  | Click { target } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let prev_url = Ixprobe_cdp.Events.current_url st.events in
       let since_seq = Ixprobe_cdp.Events.seq st.events in
       (match%bind resolve_target_object_id st target with
        | Error (d, c, m) ->
          let next =
            if is_ref_token target
            then Some (sprintf "ixprobe snapshot --session %s" slug_s)
            else None
          in
          err ?next d c m
        | Ok (object_id, _) ->
          (match%bind element_center st ~object_id with
           | Error (d, c, m) -> err d c m
           | Ok (x, y) ->
             (match%bind race_with_dialog st (dispatch_click st ~x ~y) with
              | `Done (Error (d, c, m)) -> err d c m
              | `Dialog _ ->
                action_envelope
                  st
                  ~action:"click"
                  ~prev_url
                  ~since_seq
                  ~extra:[ "target", `String target ]
                  ()
              | `Done (Ok ()) ->
                let%bind () = settle_page st in
                action_envelope
                  st
                  ~action:"click"
                  ~prev_url
                  ~since_seq
                  ~extra:[ "target", `String target ]
                  ()))))
  | Hover { target } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let prev_url = Ixprobe_cdp.Events.current_url st.events in
       let since_seq = Ixprobe_cdp.Events.seq st.events in
       (match%bind resolve_target_object_id st target with
        | Error (d, c, m) ->
          let next =
            if is_ref_token target
            then Some (sprintf "ixprobe snapshot --session %s" slug_s)
            else None
          in
          err ?next d c m
        | Ok (object_id, _) ->
          (match%bind element_center st ~object_id with
           | Error (d, c, m) -> err d c m
           | Ok (x, y) ->
             let move =
               `Assoc
                 [ "type", `String "mouseMoved"
                 ; "x", `Float x
                 ; "y", `Float y
                 ]
             in
             (match%bind page_call st ~method_:"Input.dispatchMouseEvent" ~params:move with
              | Error (d, c, m) -> err d c m
              | Ok _ ->
                let%bind () = settle_page st in
                action_envelope
                  st
                  ~action:"hover"
                  ~prev_url
                  ~since_seq
                  ~extra:[ "target", `String target ]
                  ()))))
  | Fill { target; value } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let prev_url = Ixprobe_cdp.Events.current_url st.events in
       let since_seq = Ixprobe_cdp.Events.seq st.events in
       (match%bind resolve_target_object_id st target with
        | Error (d, c, m) ->
          let next =
            if is_ref_token target
            then Some (sprintf "ixprobe snapshot --session %s" slug_s)
            else None
          in
          err ?next d c m
        | Ok (object_id, _) ->
          let fill_fn =
            {|function(val) {
              this.scrollIntoView({block: "center", inline: "center", behavior: "instant"});
              this.focus();
              if (this.tagName === "SELECT") {
                const opts = Array.from(this.options || []);
                let chosen = opts.find(o => o.value === val);
                if (!chosen) chosen = opts.find(o => (o.textContent || "").trim() === val);
                if (!chosen) {
                  const low = val.trim().toLowerCase();
                  chosen = opts.find(o => (o.textContent || "").trim().toLowerCase() === low);
                }
                if (!chosen) return { ok: false, error: "No <option> matched value or label: " + val };
                const desc = Object.getOwnPropertyDescriptor(HTMLSelectElement.prototype, "value");
                if (desc && desc.set) desc.set.call(this, chosen.value);
                else this.value = chosen.value;
                this.dispatchEvent(new Event("input", {bubbles: true}));
                this.dispatchEvent(new Event("change", {bubbles: true}));
                return { ok: true, selected_value: chosen.value, selected_label: (chosen.textContent || "").trim() };
              }
              if (this.tagName === "INPUT" && ((this.type || "").toLowerCase() === "checkbox" || (this.type || "").toLowerCase() === "radio")) {
                const low = val.trim().toLowerCase();
                let want = null;
                if (["true", "1", "yes", "on", "checked"].includes(low)) want = true;
                else if (["false", "0", "no", "off", "unchecked"].includes(low)) want = false;
                if (want === null) return { ok: false, error: "Checkbox/radio value must be true/false (or checked/unchecked)." };
                const desc = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, "checked");
                if (desc && desc.set) desc.set.call(this, want);
                else this.checked = want;
                this.dispatchEvent(new Event("input", {bubbles: true}));
                this.dispatchEvent(new Event("change", {bubbles: true}));
                return { ok: true, checked: !!this.checked };
              }
              const proto = this.tagName === "TEXTAREA"
                ? HTMLTextAreaElement.prototype
                : HTMLInputElement.prototype;
              const desc = Object.getOwnPropertyDescriptor(proto, "value");
              if (desc && desc.set) {
                desc.set.call(this, val);
              } else {
                this.value = val;
              }
              this.dispatchEvent(new Event("input", {bubbles: true}));
              this.dispatchEvent(new Event("change", {bubbles: true}));
              return { ok: true };
            }|}
          in
          (match%bind
             call_function_on
               ~object_id
               ~args:[ `Assoc [ "value", `String value ] ]
               st
               fill_fn
           with
           | Error (d, c, m) -> err d c m
           | Ok (`Assoc rf) when Option.equal Bool.equal (bool_field rf "ok") (Some false) ->
             let msg = string_field rf "error" |> Option.value ~default:"Fill rejected value." in
             err Ixprobe_core.Error_domain.Contract "INVALID_FILL_VALUE" msg
           | Ok _ ->
             let%bind () = settle_page st in
             action_envelope
               st
               ~action:"fill"
               ~prev_url
               ~since_seq
               ~extra:[ "target", `String target ]
               ())))
  | Upload { target; files } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let prev_url = Ixprobe_cdp.Events.current_url st.events in
       let since_seq = Ixprobe_cdp.Events.seq st.events in
       (match%bind resolve_target_object_id st target with
        | Error (d, c, m) ->
          let next =
            if is_ref_token target
            then Some (sprintf "ixprobe snapshot --session %s" slug_s)
            else None
          in
          err ?next d c m
        | Ok (object_id, backend_node_id) ->
          let check_fn =
            {|function() {
              const isFile = this && this.tagName === "INPUT" && (this.type || "").toLowerCase() === "file";
              return { is_file: !!isFile, multiple: !!(isFile && this.multiple) };
            }|}
          in
          (match%bind call_function_on ~object_id st check_fn with
           | Error (d, c, m) -> err d c m
           | Ok (`Assoc cf) ->
             let is_file = bool_field cf "is_file" |> Option.value ~default:false in
             let multiple = bool_field cf "multiple" |> Option.value ~default:false in
             if not is_file
             then
               err
                 Ixprobe_core.Error_domain.Contract
                 "NOT_A_FILE_INPUT"
                 (sprintf "Target %S is not an <input type=\"file\"> element." target)
             else if List.length files > 1 && not multiple
             then
               err
                 Ixprobe_core.Error_domain.Contract
                 "MULTIPLE_FILES_NOT_SUPPORTED"
                 (sprintf
                    "Target %S does not allow multiple files (missing `multiple` attribute)."
                    target)
             else (
               let id_field =
                 match backend_node_id with
                 | Some bid -> "backendNodeId", `Int bid
                 | None -> "objectId", `String object_id
               in
               let params =
                 `Assoc
                   [ "files", `List (List.map files ~f:(fun f -> `String f))
                   ; id_field
                   ]
               in
               match%bind page_call st ~method_:"DOM.setFileInputFiles" ~params with
               | Error (d, c, m) -> err d c m
               | Ok _ ->
                 let%bind () = settle_page st in
                 action_envelope
                   st
                   ~action:"upload"
                   ~prev_url
                   ~since_seq
                   ~extra:
                     [ "target", `String target
                     ; "files", `List (List.map files ~f:(fun f -> `String f))
                     ; "count", `Int (List.length files)
                     ]
                   ())
           | Ok _ ->
             err
               Ixprobe_core.Error_domain.Protocol
               "CDP_PROTOCOL_ERROR"
               "Unexpected file input inspection response.")))
  | Press { key; target } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let prev_url = Ixprobe_cdp.Events.current_url st.events in
       let since_seq = Ixprobe_cdp.Events.seq st.events in
       let%bind focus_res =
         match target with
         | None -> Deferred.return (Ok ())
         | Some tgt ->
           (match%bind resolve_target_object_id st tgt with
            | Error _ as e -> Deferred.return e
            | Ok (object_id, _) ->
              (match%map
                 call_function_on ~object_id st "function() { this.focus(); return true; }"
               with
               | Ok _ -> Ok ()
               | Error _ as e -> e))
       in
       (match focus_res with
        | Error (d, c, m) -> err d c m
        | Ok () ->
          (match%bind race_with_dialog st (dispatch_key st ~key) with
           | `Done (Error (d, c, m)) -> err d c m
           | `Dialog _ ->
             action_envelope
               st
               ~action:"press"
               ~prev_url
               ~since_seq
               ~extra:[ "key", `String key ]
               ()
           | `Done (Ok ()) ->
             let%bind () = settle_page st in
             action_envelope
               st
               ~action:"press"
               ~prev_url
               ~since_seq
               ~extra:[ "key", `String key ]
               ())))
  | Scroll { x; y; target } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let prev_url = Ixprobe_cdp.Events.current_url st.events in
       let since_seq = Ixprobe_cdp.Events.seq st.events in
       let window_metrics_js ~before_sw ~before_sh =
         sprintf
           {|(() => {
             const doc = document.scrollingElement || document.documentElement;
             const sx = Math.round(window.scrollX);
             const sy = Math.round(window.scrollY);
             const vw = Math.round(window.innerWidth);
             const vh = Math.round(window.innerHeight);
             const sw = Math.round(doc ? doc.scrollWidth : vw);
             const sh = Math.round(doc ? doc.scrollHeight : vh);
             return {
               x: sx,
               y: sy,
               viewport_width: vw,
               viewport_height: vh,
               scroll_width: sw,
               scroll_height: sh,
               scroll_height_before: %d,
               grew: sh > %d || sw > %d,
               at_top: sy <= 0,
               at_bottom: sy + vh >= sh - 1,
               at_left: sx <= 0,
               at_right: sx + vw >= sw - 1
             };
           })()|}
           before_sh
           before_sh
           before_sw
       in
       let element_metrics_js ~before_sw ~before_sh =
         sprintf
           {|function() {
             const sx = Math.round(this.scrollLeft);
             const sy = Math.round(this.scrollTop);
             const vw = Math.round(this.clientWidth);
             const vh = Math.round(this.clientHeight);
             const sw = Math.round(this.scrollWidth);
             const sh = Math.round(this.scrollHeight);
             return {
               x: sx,
               y: sy,
               viewport_width: vw,
               viewport_height: vh,
               scroll_width: sw,
               scroll_height: sh,
               scroll_height_before: %d,
               grew: sh > %d || sw > %d,
               at_top: sy <= 0,
               at_bottom: sy + vh >= sh - 1,
               at_left: sx <= 0,
               at_right: sx + vw >= sw - 1
             };
           }|}
           before_sh
           before_sh
           before_sw
       in
       let extract_before = function
         | `Assoc f ->
           let sw = int_field f "scroll_width" |> Option.value ~default:0 in
           let sh = int_field f "scroll_height" |> Option.value ~default:0 in
           sw, sh
         | _ -> 0, 0
       in
       let%bind scroll_step_res =
         match target with
         | None ->
           (match%map
              eval_value
                ~await_promise:false
                st
                (sprintf
                   {|(() => {
                     const doc = document.scrollingElement || document.documentElement;
                     const before_sw = Math.round(doc ? doc.scrollWidth : window.innerWidth);
                     const before_sh = Math.round(doc ? doc.scrollHeight : window.innerHeight);
                     window.scrollBy(%d, %d);
                     return {
                       x: Math.round(window.scrollX),
                       y: Math.round(window.scrollY),
                       scroll_width: before_sw,
                       scroll_height: before_sh
                     };
                   })()|}
                   x
                   y)
            with
            | Error _ as e -> e
            | Ok initial -> Ok (None, initial))
         | Some tgt ->
           (match%bind resolve_target_object_id st tgt with
            | Error _ as e -> Deferred.return e
            | Ok (object_id, _) ->
              (match%map
                 call_function_on
                   ~object_id
                   st
                   (sprintf
                      {|function() {
                        const before_sw = Math.round(this.scrollWidth);
                        const before_sh = Math.round(this.scrollHeight);
                        this.scrollBy(%d, %d);
                        return {
                          x: Math.round(this.scrollLeft),
                          y: Math.round(this.scrollTop),
                          scroll_width: before_sw,
                          scroll_height: before_sh
                        };
                      }|}
                      x
                      y)
               with
               | Error _ as e -> e
               | Ok initial -> Ok (Some object_id, initial)))
       in
       (match scroll_step_res with
        | Error (d, c, m) -> err d c m
        | Ok (target_oid_opt, initial) ->
          let before_sw, before_sh = extract_before initial in
          let%bind () = settle_page st in
          let%bind pos =
            match target_oid_opt with
            | None ->
              (match%map
                 eval_value
                   ~await_promise:false
                   st
                   (window_metrics_js ~before_sw ~before_sh)
               with
               | Ok p -> p
               | Error _ -> initial)
            | Some object_id ->
              (match%map
                 call_function_on
                   ~object_id
                   st
                   (element_metrics_js ~before_sw ~before_sh)
               with
               | Ok p -> p
               | Error _ -> initial)
          in
          action_envelope
            st
            ~action:"scroll"
            ~prev_url
            ~since_seq
            ~extra:[ "position", pos ]
            ()))
  | Wait { selector; text; gone; url_contains; timeout_ms } ->
    if Option.is_none selector
       && Option.is_none text
       && Option.is_none gone
       && Option.is_none url_contains
    then
      err
        Ixprobe_core.Error_domain.Contract
        "MISSING_WAIT_CONDITION"
        "Specify at least one of --selector, --text, --gone, or --url-contains."
    else (
      match%bind ensure_browser st with
      | Error (d, c, m) -> err d c m
      | Ok () ->
        let timeout_ms = Int.clamp_exn timeout_ms ~min:100 ~max:120000 in
        let prev_url = Ixprobe_cdp.Events.current_url st.events in
        let since_seq = Ixprobe_cdp.Events.seq st.events in
        let start = Time_float.now () in
        let deadline =
          Time_float.add start (Time_float.Span.of_ms (Float.of_int timeout_ms))
        in
        let check_js =
          let opt_json = function
            | None -> "null"
            | Some s -> Yojson.Safe.to_string (`String s)
          in
          sprintf
            {|(() => {
              const sel = %s;
              const txt = %s;
              const gone = %s;
              const urlSub = %s;
              if (sel !== null && !document.querySelector(sel)) return false;
              if (gone !== null) {
                const el = document.querySelector(gone);
                if (el) {
                  const cs = getComputedStyle(el);
                  if (cs.display !== "none" && cs.visibility !== "hidden") return false;
                }
              }
              if (txt !== null) {
                const bodyText = document.body ? (document.body.innerText || "") : "";
                if (!bodyText.includes(txt)) return false;
              }
              if (urlSub !== null && !location.href.includes(urlSub)) return false;
              return true;
            })()|}
            (opt_json selector)
            (opt_json text)
            (opt_json gone)
            (opt_json url_contains)
        in
        let rec poll () =
          match check_no_open_dialog st with
          | Error (d, c, m, next) -> err ?next d c m
          | Ok () ->
            (match%bind eval_value ~await_promise:false st check_js with
             | Ok (`Bool true) ->
               let elapsed_ms =
                 Time_float.Span.to_ms (Time_float.diff (Time_float.now ()) start)
                 |> Float.iround_nearest_exn
               in
               action_envelope
                 st
                 ~action:"wait"
                 ~prev_url
                 ~since_seq
                 ~extra:[ "matched", `Bool true; "elapsed_ms", `Int elapsed_ms ]
                 ()
             | _ ->
               if Time_float.( >= ) (Time_float.now ()) deadline
               then
                 err
                   Ixprobe_core.Error_domain.Timeout
                   "WAIT_TIMEOUT"
                   (sprintf "Wait condition was not satisfied within %d ms." timeout_ms)
               else (
                 let%bind () = Clock.after (Time_float.Span.of_ms 100.) in
                 poll ()))
        in
        poll ())
  | Frames ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       (match%bind fetch_frames st with
        | Error (d, c, m) -> err d c m
        | Ok entries ->
          let to_json (f : frame_entry) =
            let active =
              match st.active_frame_id with
              | None -> f.is_main
              | Some fid -> String.equal fid f.frame_id
            in
            `Assoc
              [ "id", `String f.id
              ; "frame_id", `String f.frame_id
              ; "name", `String f.name
              ; "url", `String f.url
              ; "is_main", `Bool f.is_main
              ; "active", `Bool active
              ]
          in
          Deferred.return
            (Ixprobe_core.Envelope.success
               ~result:
                 (`Assoc
                   [ "count", `Int (List.length entries)
                   ; "active_frame", `String st.active_frame_label
                   ; "frames", `List (List.map entries ~f:to_json)
                   ])
               ())))
  | Frame_switch { target } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let trimmed = String.strip target in
       if String.Caseless.equal trimmed "main" || String.Caseless.equal trimmed "top"
       then (
         reset_active_frame st;
         Hashtbl.clear st.refs;
         Deferred.return
           (Ixprobe_core.Envelope.success
              ~result:(`Assoc [ "active_frame", `String "main"; "is_main", `Bool true ])
              ()))
       else (
         match%bind fetch_frames st with
         | Error (d, c, m) -> err d c m
         | Ok _ ->
           (match Hashtbl.find st.frames trimmed with
            | None ->
              err
                ~next:(sprintf "ixprobe frames --session %s" slug_s)
                Ixprobe_core.Error_domain.Contract
                "UNKNOWN_FRAME_ID"
                (sprintf "Unknown frame %S." target)
            | Some entry ->
              if entry.is_main
              then (
                reset_active_frame st;
                Hashtbl.clear st.refs;
                Deferred.return
                  (Ixprobe_core.Envelope.success
                     ~result:
                       (`Assoc
                         [ "active_frame", `String "main"
                         ; "frame_id", `String entry.frame_id
                         ; "is_main", `Bool true
                         ])
                     ()))
              else (
                match%bind
                  page_call
                    st
                    ~method_:"Page.createIsolatedWorld"
                    ~params:
                      (`Assoc
                        [ "frameId", `String entry.frame_id
                        ; "worldName", `String "ixprobe"
                        ; "grantUniveralAccess", `Bool true
                        ])
                with
                | Error (d, c, m) -> err d c m
                | Ok (`Assoc wf) ->
                  (match int_field wf "executionContextId" with
                   | None ->
                     err
                       Ixprobe_core.Error_domain.Protocol
                       "CDP_PROTOCOL_ERROR"
                       "Page.createIsolatedWorld omitted executionContextId."
                   | Some cid ->
                     st.active_frame_id <- Some entry.frame_id;
                     st.active_frame_context_id <- Some cid;
                     st.active_frame_label <- entry.id;
                     Hashtbl.clear st.refs;
                     Deferred.return
                       (Ixprobe_core.Envelope.success
                          ~result:
                            (`Assoc
                              [ "active_frame", `String entry.id
                              ; "frame_id", `String entry.frame_id
                              ; "name", `String entry.name
                              ; "url", `String entry.url
                              ; "is_main", `Bool false
                              ])
                          ()))
                | Ok _ ->
                  err
                    Ixprobe_core.Error_domain.Protocol
                    "CDP_PROTOCOL_ERROR"
                    "Unexpected Page.createIsolatedWorld response."))))
  | Emulate { color_scheme; reduced_motion } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       Option.iter color_scheme ~f:(fun cs ->
         st.emulated_color_scheme <-
           if String.Caseless.equal cs "auto" then None else Some cs);
       Option.iter reduced_motion ~f:(fun rm ->
         st.emulated_reduced_motion <-
           if String.Caseless.equal rm "auto" then None else Some rm);
       (match%bind apply_emulated_media st with
        | Error (d, c, m) -> err d c m
        | Ok () ->
          Deferred.return
            (Ixprobe_core.Envelope.success
               ~result:
                 (`Assoc
                   [ ( "color_scheme"
                     , `String (Option.value st.emulated_color_scheme ~default:"auto") )
                   ; ( "reduced_motion"
                     , `String (Option.value st.emulated_reduced_motion ~default:"auto") )
                   ])
               ())))
  | Dialog { accept; prompt_text } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       (match Ixprobe_cdp.Events.open_dialog st.events with
        | None ->
          err
            Ixprobe_core.Error_domain.Contract
            "NO_DIALOG_OPEN"
            "No JavaScript dialog is currently open."
        | Some dlg ->
          let prev_url = Ixprobe_cdp.Events.current_url st.events in
          let since_seq = Ixprobe_cdp.Events.seq st.events in
          let params =
            `Assoc
              (List.filter_opt
                 [ Some ("accept", `Bool accept)
                 ; (if accept
                    then Option.map prompt_text ~f:(fun t -> "promptText", `String t)
                    else None)
                 ])
          in
          (match%bind
             page_call st ~method_:"Page.handleJavaScriptDialog" ~params
           with
           | Error (d, c, m) -> err d c m
           | Ok _ ->
             let%bind _ =
               Ixprobe_cdp.Events.wait_dialog_closed
                 st.events
                 ~timeout:(Time_float.Span.of_ms 1000.)
             in
             (match Ixprobe_cdp.Events.open_dialog st.events with
              | Some cur when cur.seq = dlg.seq ->
                Ixprobe_cdp.Events.clear_open_dialog st.events
              | _ -> ());
             let%bind () = settle_page st in
             action_envelope
               st
               ~action:"dialog"
               ~prev_url
               ~since_seq
               ~extra:
                 ([ "accepted", `Bool accept
                  ; "dialog_type", `String dlg.kind
                  ; "message", `String dlg.message
                  ]
                  @
                  if accept
                  then
                    Option.value_map prompt_text ~default:[] ~f:(fun t ->
                      [ "prompt_text", `String t ])
                  else [])
               ())))
  | Tabs ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       (match st.cdp with
        | None ->
          err Ixprobe_core.Error_domain.Environment "BROWSER_NOT_CONNECTED" "No active browser connection."
        | Some cdp ->
          let%bind () =
            match%map fetch_page_targets cdp with
            | Ok infos -> Ixprobe_cdp.Events.sync_tabs st.events infos
            | Error _ -> ()
          in
          let tabs = Ixprobe_cdp.Events.tabs_list st.events in
          let active_id =
            List.find_map tabs ~f:(fun tab ->
              if Option.equal String.equal (Ixprobe_cdp.Events.active_target_id st.events) (Some tab.target_id)
              then Some tab.id
              else None)
          in
          Deferred.return
            (Ixprobe_core.Envelope.success
               ~result:
                 (`Assoc
                   [ "count", `Int (List.length tabs)
                   ; ( "active_tab"
                     , Option.value_map active_id ~default:`Null ~f:(fun id -> `String id) )
                   ; ( "tabs"
                     , `List (List.map tabs ~f:(Ixprobe_cdp.Events.tab_to_yojson st.events)) )
                   ])
               ())))
  | Tab_switch { target } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       (match st.cdp with
        | None ->
          err Ixprobe_core.Error_domain.Environment "BROWSER_NOT_CONNECTED" "No active browser connection."
        | Some cdp ->
          let%bind () =
            match%map fetch_page_targets cdp with
            | Ok infos -> Ixprobe_cdp.Events.sync_tabs st.events infos
            | Error _ -> ()
          in
          (match Ixprobe_cdp.Events.find_tab st.events target with
           | None ->
             err
               ~next:(sprintf "ixprobe tabs --session %s" slug_s)
               Ixprobe_core.Error_domain.Contract
               "UNKNOWN_TAB_ID"
               (sprintf "Unknown tab %S." target)
           | Some tab ->
             let prev_url = Ixprobe_cdp.Events.current_url st.events in
             let since_seq = Ixprobe_cdp.Events.seq st.events in
             (match%bind attach_to_target st cdp ~target_id:tab.target_id with
              | Error (d, c, m) -> err d c m
              | Ok () ->
                let%bind () = settle_page ~max_wait_ms:1500 st in
                action_envelope
                  st
                  ~action:"tab_switch"
                  ~prev_url
                  ~since_seq
                  ~extra:
                    [ "tab", Ixprobe_cdp.Events.tab_to_yojson st.events tab ]
                  ()))))
  | Tab_new { url } ->
    let target_url = Option.value url ~default:"about:blank" in
    if not
         (String.is_prefix target_url ~prefix:"http://"
          || String.is_prefix target_url ~prefix:"https://"
          || String.is_prefix target_url ~prefix:"about:")
    then
      err
        Ixprobe_core.Error_domain.Contract
        "INVALID_URL"
        "URL must use http://, https://, or about:blank."
    else (
      match%bind ensure_browser st with
      | Error (d, c, m) -> err d c m
      | Ok () ->
        (match st.cdp with
         | None ->
           err Ixprobe_core.Error_domain.Environment "BROWSER_NOT_CONNECTED" "No active browser connection."
         | Some cdp ->
           let prev_url = Ixprobe_cdp.Events.current_url st.events in
           let since_seq = Ixprobe_cdp.Events.seq st.events in
           (match%bind
              Ixprobe_cdp.Client.call
                cdp
                ~method_:"Target.createTarget"
                ~params:(`Assoc [ "url", `String target_url ])
            with
            | Error (`Timeout msg) -> err Ixprobe_core.Error_domain.Timeout "CDP_TIMEOUT" msg
            | Error (`Protocol msg) -> err Ixprobe_core.Error_domain.Protocol "CDP_PROTOCOL_ERROR" msg
            | Error (`Target msg) -> err Ixprobe_core.Error_domain.Target "CDP_ERROR" msg
            | Ok (`Assoc fields) ->
              (match string_field fields "targetId" with
               | None ->
                 err
                   Ixprobe_core.Error_domain.Protocol
                   "CDP_PROTOCOL_ERROR"
                   "Target.createTarget omitted targetId."
               | Some tid ->
                 let tab =
                   Ixprobe_cdp.Events.upsert_tab
                     st.events
                     ~target_id:tid
                     ~url:target_url
                     ~title:""
                     ~record_seq:false
                 in
                 (match%bind attach_to_target st cdp ~target_id:tid with
                  | Error (d, c, m) -> err d c m
                  | Ok () ->
                    let%bind () =
                      if String.equal target_url "about:blank"
                      then return ()
                      else settle_page st
                    in
                    let%bind live_url, live_title = current_url_and_title st in
                    tab.url <- live_url;
                    tab.title <- live_title;
                    action_envelope
                      st
                      ~action:"tab_new"
                      ~prev_url
                      ~since_seq
                      ~extra:[ "tab", Ixprobe_cdp.Events.tab_to_yojson st.events tab ]
                      ()))
            | Ok _ ->
              err
                Ixprobe_core.Error_domain.Protocol
                "CDP_PROTOCOL_ERROR"
                "Unexpected Target.createTarget response.")))
  | Tab_close { target } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       (match st.cdp with
        | None ->
          err Ixprobe_core.Error_domain.Environment "BROWSER_NOT_CONNECTED" "No active browser connection."
        | Some cdp ->
          let%bind () =
            match%map fetch_page_targets cdp with
            | Ok infos -> Ixprobe_cdp.Events.sync_tabs st.events infos
            | Error _ -> ()
          in
          let tabs = Ixprobe_cdp.Events.tabs_list st.events in
          let target_tab_opt =
            match target with
            | Some tid -> Ixprobe_cdp.Events.find_tab st.events tid
            | None ->
              Option.bind (Ixprobe_cdp.Events.active_target_id st.events) ~f:(fun tid ->
                Ixprobe_cdp.Events.find_tab st.events tid)
          in
          (match target_tab_opt with
           | None ->
             err
               ~next:(sprintf "ixprobe tabs --session %s" slug_s)
               Ixprobe_core.Error_domain.Contract
               "UNKNOWN_TAB_ID"
               "Requested tab was not found."
           | Some tab ->
             if List.length tabs <= 1
             then
               err
                 ~next:(sprintf "ixprobe close --session %s" slug_s)
                 Ixprobe_core.Error_domain.Contract
                 "LAST_TAB"
                 "Cannot close the last open tab; use `ixprobe close` to close the session."
             else (
               let closing_active =
                 Option.equal
                   String.equal
                   (Ixprobe_cdp.Events.active_target_id st.events)
                   (Some tab.target_id)
               in
               let%bind _ =
                 Ixprobe_cdp.Client.call
                   cdp
                   ~method_:"Target.closeTarget"
                   ~params:(`Assoc [ "targetId", `String tab.target_id ])
               in
               Ixprobe_cdp.Events.remove_tab st.events ~target_id:tab.target_id;
               let remaining = Ixprobe_cdp.Events.tabs_list st.events in
               let%bind switched_to =
                 if not closing_active
                 then Deferred.return None
                 else (
                   match List.last remaining with
                   | None -> Deferred.return None
                   | Some next_tab ->
                     (match%map attach_to_target st cdp ~target_id:next_tab.target_id with
                      | Ok () -> Some next_tab
                      | Error _ -> None))
               in
               Deferred.return
                 (Ixprobe_core.Envelope.success
                    ~result:
                      (`Assoc
                        (List.filter_opt
                           [ Some ("closed_tab", `String tab.id)
                           ; Some ("remaining_tabs", `Int (List.length remaining))
                           ; Option.map switched_to ~f:(fun nt ->
                               "active_tab", Ixprobe_cdp.Events.tab_to_yojson st.events nt)
                           ]))
                    ())))))
  | Eval { js } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let prev_url = Ixprobe_cdp.Events.current_url st.events in
       let since_seq = Ixprobe_cdp.Events.seq st.events in
       (match%bind race_with_dialog st (eval_value st js) with
        | `Dialog _ ->
          action_envelope st ~action:"eval" ~prev_url ~since_seq ()
        | `Done (Error (d, c, m)) ->
          Deferred.return (Ixprobe_core.Envelope.failure ~domain:d ~code:c ~message:m ())
        | `Done (Ok value) ->
          let rendered = Yojson.Safe.to_string value in
          let bounded_value, truncated =
            if String.length rendered <= 16384
            then value, false
            else `String (Ixprobe_core.Utf8.truncate_bytes rendered ~max_bytes:16384), true
          in
          Deferred.return
            (Ixprobe_core.Envelope.success
               ~result:
                 (`Assoc [ "value", bounded_value; "truncated", `Bool truncated ])
               ())))
  | Check ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       (match%map eval_value st Ixprobe_probes.check_js with
        | Error (d, c, m) -> Ixprobe_core.Envelope.failure ~domain:d ~code:c ~message:m ()
        | Ok dom_check ->
          let c_errs, p_errs, net_errs = Ixprobe_cdp.Events.all_errors st.events in
          let dom_fields =
            match dom_check with
            | `Assoc f -> f
            | _ -> []
          in
          let list_len k =
            match assoc_find dom_fields k with
            | Some (`List xs) -> List.length xs
            | _ -> 0
          in
          let overflow =
            match assoc_find dom_fields "horizontal_overflow" with
            | Some (`Assoc hf) ->
              (match assoc_find hf "overflow" with
               | Some (`Bool b) -> b
               | _ -> false)
            | _ -> false
          in
          let broken_imgs = list_len "broken_images" in
          let occluded = list_len "occluded_interactives" in
          let zero_size = list_len "zero_size_interactives" in
          let unlabeled = list_len "missing_labels" in
          let passed =
            List.is_empty c_errs
            && List.is_empty p_errs
            && List.is_empty net_errs
            && (not overflow)
            && broken_imgs = 0
            && occluded = 0
            && zero_size = 0
            && unlabeled = 0
          in
          let result =
            `Assoc
              [ "passed", `Bool passed
              ; ( "summary"
                , `Assoc
                    [ "console_errors", `Int (List.length c_errs)
                    ; "page_errors", `Int (List.length p_errs)
                    ; "failed_requests", `Int (List.length net_errs)
                    ; "horizontal_overflow", `Bool overflow
                    ; "broken_images", `Int broken_imgs
                    ; "occluded_interactives", `Int occluded
                    ; "zero_size_interactives", `Int zero_size
                    ; "missing_labels", `Int unlabeled
                    ] )
              ; "dom", dom_check
              ; ( "console_errors"
                , `List (List.take c_errs 20 |> List.map ~f:(fun s -> `String s)) )
              ; ( "page_errors"
                , `List (List.take p_errs 20 |> List.map ~f:(fun s -> `String s)) )
              ; "failed_requests", `List (List.take net_errs 20)
              ]
          in
          Ixprobe_core.Envelope.success ~result ()))
  | Console { level; since_last; limit } ->
    let limit = Int.clamp_exn limit ~min:1 ~max:200 in
    let total, items = Ixprobe_cdp.Events.console_list st.events ~level ~since_last ~limit in
    Deferred.return
      (Ixprobe_core.Envelope.success
         ~result:
           (`Assoc
             [ "total", `Int total
             ; "returned", `Int (List.length items)
             ; "entries", `List items
             ])
         ())
  | Network { id; failed_only; since_last; limit; out_path; js } ->
    (match id with
     | None ->
       let limit = Int.clamp_exn limit ~min:1 ~max:200 in
       let total, items =
         Ixprobe_cdp.Events.network_list st.events ~failed_only ~since_last ~limit
       in
       Deferred.return
         (Ixprobe_core.Envelope.success
            ~result:
              (`Assoc
                [ "total", `Int total
                ; "returned", `Int (List.length items)
                ; "entries", `List items
                ])
            ())
     | Some target_id ->
       (match Ixprobe_cdp.Events.find_network st.events target_id with
        | None ->
          err
            ~next:(sprintf "ixprobe network --session %s" slug_s)
            Ixprobe_core.Error_domain.Contract
            "UNKNOWN_NETWORK_ID"
            (sprintf "Unknown network request id %S." target_id)
        | Some entry ->
          let%bind post_data_opt =
            match entry.post_data with
            | Some _ as pd -> Deferred.return pd
            | None when entry.has_post_data ->
              (match%map
                 page_call
                   st
                   ~method_:"Network.getRequestPostData"
                   ~params:(`Assoc [ "requestId", `String entry.request_id ])
               with
               | Ok (`Assoc pf) -> string_field pf "postData"
               | _ -> None)
            | None -> Deferred.return None
          in
          let%bind body_raw_opt, base64_encoded, body_error =
            match%map
              page_call
                st
                ~method_:"Network.getResponseBody"
                ~params:(`Assoc [ "requestId", `String entry.request_id ])
            with
            | Ok (`Assoc bf) ->
              let b = string_field bf "body" |> Option.value ~default:"" in
              let b64 = bool_field bf "base64Encoded" |> Option.value ~default:false in
              let decoded =
                if b64
                then Ixprobe_core.Base64.decode b |> Result.ok |> Option.value ~default:b
                else b
              in
              Some decoded, b64, None
            | Ok _ -> None, false, Some "Unexpected Network.getResponseBody response."
            | Error (_, _, msg) -> None, false, Some msg
          in
          let ext_for_mime mime =
            let m = String.lowercase mime in
            if String.is_substring m ~substring:"json"
            then "json"
            else if String.is_substring m ~substring:"html"
            then "html"
            else if String.is_substring m ~substring:"xml"
            then "xml"
            else if String.is_substring m ~substring:"javascript"
            then "js"
            else if String.is_substring m ~substring:"css"
            then "css"
            else if String.is_prefix m ~prefix:"text/"
            then "txt"
            else "bin"
          in
          let max_inline = 8192 in
          let body_bytes = Option.value_map body_raw_opt ~default:0 ~f:String.length in
          let body_truncated = body_bytes > max_inline in
          let body_path_res =
            match body_raw_opt, out_path with
            | Some raw, Some dest ->
              Or_error.try_with (fun () ->
                Core_unix.mkdir_p ~perm:0o700 (Filename.dirname dest);
                Out_channel.write_all dest ~data:raw;
                Some dest)
            | Some raw, None when body_truncated ->
              Or_error.try_with (fun () ->
                let dir = Paths.artifacts_dir ~slug:st.config.slug in
                Core_unix.mkdir_p ~perm:0o700 dir;
                let dest =
                  Filename.concat
                    dir
                    (sprintf
                       "network-%s-response.%s"
                       entry.id
                       (ext_for_mime entry.mime_type))
                in
                Out_channel.write_all dest ~data:raw;
                Some dest)
            | None, Some _ ->
              Error
                (Error.of_string
                   (Option.value body_error ~default:"Response body is unavailable."))
            | _ -> Ok None
          in
          (match body_path_res with
           | Error e ->
             err
               Ixprobe_core.Error_domain.Target
               "RESPONSE_BODY_UNAVAILABLE"
               (Error.to_string_hum e)
           | Ok body_path ->
             let%bind js_result_res =
               match js with
               | None -> Deferred.return (Ok None)
               | Some js_expr ->
                 (match body_raw_opt with
                  | None ->
                    Deferred.return
                      (Error
                         ( Ixprobe_core.Error_domain.Target
                         , "RESPONSE_BODY_UNAVAILABLE"
                         , Option.value body_error ~default:"Response body is unavailable." ))
                  | Some full_body ->
                    (match%bind
                       page_call
                         st
                         ~method_:"Runtime.evaluate"
                         ~params:
                           (`Assoc
                             [ "expression", `String "globalThis"
                             ; "returnByValue", `Bool false
                             ])
                     with
                     | Error _ as e -> Deferred.return e
                     | Ok (`Assoc gf) ->
                       let oid_opt =
                         match assoc_find gf "result" with
                         | Some (`Assoc rf) -> string_field rf "objectId"
                         | _ -> None
                       in
                       (match oid_opt with
                        | None ->
                          Deferred.return
                            (Error
                               ( Ixprobe_core.Error_domain.Protocol
                               , "CDP_PROTOCOL_ERROR"
                               , "Could not obtain globalThis objectId for --js evaluation." ))
                        | Some object_id ->
                          let fn_decl =
                            sprintf
                              "function(body, requestBody, status, mimeType) {\n\
                                 const json = (() => { try { return JSON.parse(body); } catch (_) { return null; } })();\n\
                                 return (%s);\n\
                               }"
                              js_expr
                          in
                          let args =
                            [ `Assoc [ "value", `String full_body ]
                            ; `Assoc
                                [ ( "value"
                                  , Option.value_map post_data_opt ~default:`Null ~f:(fun s ->
                                      `String s) )
                                ]
                            ; `Assoc [ "value", `Int entry.status ]
                            ; `Assoc [ "value", `String entry.mime_type ]
                            ]
                          in
                          (match%map call_function_on ~object_id ~args st fn_decl with
                           | Error _ as e -> e
                           | Ok value ->
                             let rendered = Yojson.Safe.to_string value in
                             let bounded, trunc =
                               if String.length rendered <= 16384
                               then value, false
                               else
                                 ( `String
                                     (Ixprobe_core.Utf8.truncate_bytes rendered ~max_bytes:16384)
                                 , true )
                             in
                             Ok (Some (bounded, trunc))))
                     | Ok _ ->
                       Deferred.return
                         (Error
                            ( Ixprobe_core.Error_domain.Protocol
                            , "CDP_PROTOCOL_ERROR"
                            , "Unexpected Runtime.evaluate response." ))))
             in
             (match js_result_res with
              | Error (d, c, m) -> err d c m
              | Ok js_out ->
                let post_preview_fields =
                  match post_data_opt with
                  | None -> []
                  | Some pd ->
                    let pd_trunc = String.length pd > max_inline in
                    let pd_path =
                      if pd_trunc
                      then (
                        let dir = Paths.artifacts_dir ~slug:st.config.slug in
                        Core_unix.mkdir_p ~perm:0o700 dir;
                        let p =
                          Filename.concat dir (sprintf "network-%s-request.txt" entry.id)
                        in
                        Out_channel.write_all p ~data:pd;
                        Some p)
                      else None
                    in
                    List.filter_opt
                      [ Some
                          ( "post_data"
                          , `String
                              (Ixprobe_core.Utf8.truncate_bytes pd ~max_bytes:max_inline) )
                      ; Some ("post_data_bytes", `Int (String.length pd))
                      ; Some ("post_data_truncated", `Bool pd_trunc)
                      ; Option.map pd_path ~f:(fun p -> "post_data_path", `String p)
                      ]
                in
                let body_preview_fields =
                  match body_raw_opt with
                  | None ->
                    List.filter_opt
                      [ Option.map body_error ~f:(fun e -> "body_error", `String e) ]
                  | Some raw ->
                    let preview_opt =
                      if base64_encoded && String.equal (ext_for_mime entry.mime_type) "bin"
                      then None
                      else
                        Some (Ixprobe_core.Utf8.truncate_bytes raw ~max_bytes:max_inline)
                    in
                    List.filter_opt
                      [ Option.map preview_opt ~f:(fun s -> "body", `String s)
                      ; Some ("body_bytes", `Int body_bytes)
                      ; Some ("body_truncated", `Bool body_truncated)
                      ; Some ("base64_encoded", `Bool base64_encoded)
                      ; Option.map body_path ~f:(fun p -> "body_path", `String p)
                      ]
                in
                let js_fields =
                  match js_out with
                  | None -> []
                  | Some (v, trunc) ->
                    [ "js_value", v; "js_truncated", `Bool trunc ]
                in
                Deferred.return
                  (Ixprobe_core.Envelope.success
                     ~result:
                       (`Assoc
                         ([ "id", `String entry.id
                          ; "seq", `Int entry.seq
                          ; "method", `String entry.method_
                          ; "url", `String entry.url
                          ; "status", `Int entry.status
                          ; "mime_type", `String entry.mime_type
                          ; "failed", `Bool entry.failed
                          ; "error", `String entry.error_text
                          ; ( "request"
                            , `Assoc
                                ([ "headers", Ixprobe_cdp.Events.headers_to_yojson entry.request_headers ]
                                 @ post_preview_fields) )
                          ; ( "response"
                            , `Assoc
                                ([ "headers", Ixprobe_cdp.Events.headers_to_yojson entry.response_headers ]
                                 @ body_preview_fields) )
                          ]
                          @ js_fields))
                     ())))))
  | Downloads { id; cancel; since_last; wait; count; timeout_ms; limit; out_path } ->
    let limit = Int.clamp_exn limit ~min:1 ~max:200 in
    let count = Int.clamp_exn count ~min:1 ~max:200 in
    let timeout_ms = Int.clamp_exn timeout_ms ~min:100 ~max:120000 in
    let dl_dir =
      Ixprobe_cdp.Events.downloads_dir st.events
      |> Option.value ~default:(Paths.downloads_dir ~slug:st.config.slug)
    in
    let copy_file ~src ~dst =
      Or_error.try_with (fun () ->
        let is_dir_target =
          String.is_suffix dst ~suffix:"/"
          ||
          match
            try Some (Core_unix.stat dst) with
            | Core_unix.Unix_error (Core_unix.ENOENT, _, _) -> None
          with
          | Some st_info -> Poly.equal st_info.st_kind Core_unix.S_DIR
          | None -> false
        in
        let final_dst =
          if is_dir_target
          then (
            Core_unix.mkdir_p ~perm:0o700 dst;
            Filename.concat dst (Filename.basename src))
          else (
            Core_unix.mkdir_p ~perm:0o700 (Filename.dirname dst);
            dst)
        in
        let buf = Bytes.create 65536 in
        In_channel.with_file ~binary:true src ~f:(fun ic ->
          Out_channel.with_file ~binary:true final_dst ~f:(fun oc ->
            let rec pump () =
              let n = In_channel.input ic ~buf ~pos:0 ~len:(Bytes.length buf) in
              if n > 0
              then (
                Out_channel.output oc ~buf ~pos:0 ~len:n;
                pump ())
            in
            pump ()));
        final_dst)
    in
    let is_dir_dest dest =
      String.is_suffix dest ~suffix:"/"
      ||
      match
        try Some (Core_unix.stat dest) with
        | Core_unix.Unix_error (Core_unix.ENOENT, _, _) -> None
      with
      | Some st_info -> Poly.equal st_info.st_kind Core_unix.S_DIR
      | None -> false
    in
    (match cancel with
     | Some target_id ->
       (match Ixprobe_cdp.Events.find_download st.events target_id with
        | None ->
          err
            ~next:(sprintf "ixprobe downloads --session %s" slug_s)
            Ixprobe_core.Error_domain.Contract
            "UNKNOWN_DOWNLOAD_ID"
            (sprintf "Unknown download id %S." target_id)
        | Some entry ->
          if not (String.equal entry.state "inProgress")
          then
            Deferred.return
              (Ixprobe_core.Envelope.success
                 ~result:
                   (`Assoc
                     [ "id", `String entry.id
                     ; "guid", `String entry.guid
                     ; "state", `String entry.state
                     ; "canceled", `Bool false
                     ; "already_finished", `Bool true
                     ; "entry", Ixprobe_cdp.Events.download_entry_to_yojson entry
                     ])
                 ())
          else (
            match st.cdp with
            | None ->
              err
                Ixprobe_core.Error_domain.Environment
                "BROWSER_NOT_CONNECTED"
                "No active browser connection."
            | Some cdp ->
              (match%bind
                 Ixprobe_cdp.Client.call
                   cdp
                   ~method_:"Browser.cancelDownload"
                   ~params:(`Assoc [ "guid", `String entry.guid ])
               with
               | Error (`Timeout msg) -> err Ixprobe_core.Error_domain.Timeout "CDP_TIMEOUT" msg
               | Error (`Protocol msg) ->
                 err Ixprobe_core.Error_domain.Protocol "CDP_PROTOCOL_ERROR" msg
               | Error (`Target msg) -> err Ixprobe_core.Error_domain.Target "CDP_ERROR" msg
               | Ok _ ->
                 let cancel_deadline =
                   Time_float.add (Time_float.now ()) (Time_float.Span.of_ms 1500.)
                 in
                 let rec wait_cancel () =
                   if not (String.equal entry.state "inProgress")
                   then return ()
                   else (
                     let rem = Time_float.diff cancel_deadline (Time_float.now ()) in
                     if Time_float.Span.( <= ) rem Time_float.Span.zero
                     then return ()
                     else (
                       match%bind
                         Ixprobe_cdp.Events.wait_download_change st.events ~timeout:rem
                       with
                       | `Timeout -> return ()
                       | `Changed -> wait_cancel ()))
                 in
                 let%map () = wait_cancel () in
                 Ixprobe_core.Envelope.success
                   ~result:
                     (`Assoc
                       [ "id", `String entry.id
                       ; "guid", `String entry.guid
                       ; "state", `String entry.state
                       ; "canceled", `Bool (String.equal entry.state "canceled")
                       ; "already_finished", `Bool false
                       ; "entry", Ixprobe_cdp.Events.download_entry_to_yojson entry
                       ])
                   ())))
     | None ->
       (match id with
        | Some target_id ->
          (match Ixprobe_cdp.Events.find_download st.events target_id with
           | None ->
             err
               ~next:(sprintf "ixprobe downloads --session %s" slug_s)
               Ixprobe_core.Error_domain.Contract
               "UNKNOWN_DOWNLOAD_ID"
               (sprintf "Unknown download id %S." target_id)
           | Some entry ->
             let%bind () =
               if not wait
               then return ()
               else (
                 let deadline =
                   Time_float.add
                     (Time_float.now ())
                     (Time_float.Span.of_ms (Float.of_int timeout_ms))
                 in
                 let rec wait_one () =
                   if not (String.equal entry.state "inProgress")
                   then return ()
                   else (
                     let rem = Time_float.diff deadline (Time_float.now ()) in
                     if Time_float.Span.( <= ) rem Time_float.Span.zero
                     then return ()
                     else (
                       match%bind
                         Ixprobe_cdp.Events.wait_download_change st.events ~timeout:rem
                       with
                       | `Timeout -> return ()
                       | `Changed -> wait_one ()))
                 in
                 wait_one ())
             in
             let entry_json = Ixprobe_cdp.Events.download_entry_to_yojson entry in
             (match out_path with
              | None ->
                Deferred.return
                  (Ixprobe_core.Envelope.success
                     ~result:
                       (`Assoc
                         [ "downloads_dir", `String dl_dir
                         ; "total", `Int 1
                         ; "returned", `Int 1
                         ; "entries", `List [ entry_json ]
                         ])
                     ())
              | Some dest ->
                if String.equal entry.state "inProgress"
                then
                  err
                    ~next:
                      (sprintf
                         "ixprobe downloads --id %s --wait --out %S --session %s"
                         entry.id
                         dest
                         slug_s)
                    Ixprobe_core.Error_domain.Target
                    "DOWNLOAD_IN_PROGRESS"
                    (sprintf "Download %s is still in progress." entry.id)
                else if String.equal entry.state "canceled"
                then
                  err
                    Ixprobe_core.Error_domain.Target
                    "DOWNLOAD_CANCELED"
                    (sprintf "Download %s was canceled." entry.id)
                else (
                  match entry.path with
                  | None ->
                    err
                      Ixprobe_core.Error_domain.Target
                      "DOWNLOAD_FILE_MISSING"
                      (sprintf "Download %s has no local file path." entry.id)
                  | Some src ->
                    (match copy_file ~src ~dst:dest with
                     | Error e ->
                       err
                         Ixprobe_core.Error_domain.Environment
                         "DOWNLOAD_COPY_FAILED"
                         (sprintf
                            "Failed to copy %s to %s: %s"
                            src
                            dest
                            (Error.to_string_hum e))
                     | Ok saved_to ->
                       Deferred.return
                         (Ixprobe_core.Envelope.success
                            ~result:
                              (`Assoc
                                [ "downloads_dir", `String dl_dir
                                ; "saved_to", `String saved_to
                                ; "saved_files", `List [ `String saved_to ]
                                ; "total", `Int 1
                                ; "returned", `Int 1
                                ; "entries", `List [ entry_json ]
                                ])
                            ())))))
        | None ->
          let%bind () =
            if not wait
            then return ()
            else (
              let min_seq =
                if since_last then Ixprobe_cdp.Events.last_downloads_seq st.events else 0
              in
              let deadline =
                Time_float.add
                  (Time_float.now ())
                  (Time_float.Span.of_ms (Float.of_int timeout_ms))
              in
              let rec wait_loop () =
                let in_prog = Ixprobe_cdp.Events.in_progress_downloads_count st.events in
                let matched = Ixprobe_cdp.Events.downloads_count_since st.events ~min_seq in
                if in_prog = 0 && matched >= count
                then return ()
                else (
                  let rem = Time_float.diff deadline (Time_float.now ()) in
                  if Time_float.Span.( <= ) rem Time_float.Span.zero
                  then return ()
                  else (
                    match%bind
                      Ixprobe_cdp.Events.wait_download_change st.events ~timeout:rem
                    with
                    | `Timeout -> return ()
                    | `Changed -> wait_loop ()))
              in
              wait_loop ())
          in
          let total, items, completed_entries =
            Ixprobe_cdp.Events.downloads_list st.events ~since_last ~limit
          in
          (match out_path with
           | None ->
             Deferred.return
               (Ixprobe_core.Envelope.success
                  ~result:
                    (`Assoc
                      [ "downloads_dir", `String dl_dir
                      ; "total", `Int total
                      ; "returned", `Int (List.length items)
                      ; "entries", `List items
                      ])
                  ())
           | Some dest ->
             if List.is_empty completed_entries
             then
               err
                 Ixprobe_core.Error_domain.Target
                 "NO_COMPLETED_DOWNLOAD"
                 "No completed download matched the query to save."
             else if is_dir_dest dest
             then (
               let copied =
                 List.fold_result completed_entries ~init:[] ~f:(fun acc entry ->
                   match entry.path with
                   | None -> Ok acc
                   | Some src ->
                     Result.map (copy_file ~src ~dst:dest) ~f:(fun saved -> saved :: acc))
                 |> Result.map ~f:List.rev
               in
               match copied with
               | Error e ->
                 err
                   Ixprobe_core.Error_domain.Environment
                   "DOWNLOAD_COPY_FAILED"
                   (sprintf "Failed to copy downloads to %s: %s" dest (Error.to_string_hum e))
               | Ok saved_files ->
                 let saved_to_field =
                   match List.last saved_files with
                   | Some last -> [ "saved_to", `String last ]
                   | None -> []
                 in
                 Deferred.return
                   (Ixprobe_core.Envelope.success
                      ~result:
                        (`Assoc
                          ([ "downloads_dir", `String dl_dir
                           ; "saved_files", `List (List.map saved_files ~f:(fun s -> `String s))
                           ; "total", `Int total
                           ; "returned", `Int (List.length items)
                           ; "entries", `List items
                           ]
                           @ saved_to_field))
                      ()))
             else (
               let entry = List.last_exn completed_entries in
               match entry.path with
               | None ->
                 err
                   Ixprobe_core.Error_domain.Target
                   "DOWNLOAD_FILE_MISSING"
                   "Completed download has no local file path."
               | Some src ->
                 (match copy_file ~src ~dst:dest with
                  | Error e ->
                    err
                      Ixprobe_core.Error_domain.Environment
                      "DOWNLOAD_COPY_FAILED"
                      (sprintf
                         "Failed to copy %s to %s: %s"
                         src
                         dest
                         (Error.to_string_hum e))
                  | Ok saved_to ->
                    Deferred.return
                      (Ixprobe_core.Envelope.success
                         ~result:
                           (`Assoc
                             [ "downloads_dir", `String dl_dir
                             ; "saved_to", `String saved_to
                             ; "saved_files", `List [ `String saved_to ]
                             ; "total", `Int total
                             ; "returned", `Int (List.length items)
                             ; "entries", `List items
                             ])
                         ()))))))
  | Screenshot { out_path; full_page; selector; annotate } ->
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       let%bind clip_res =
         match selector with
         | None -> Deferred.return (Ok None)
         | Some sel ->
           (match%bind resolve_target_object_id st sel with
            | Error _ as e -> Deferred.return e
            | Ok (object_id, _) ->
              let fn =
                {|function() {
                  this.scrollIntoView({block: "center", inline: "center", behavior: "instant"});
                  const r = this.getBoundingClientRect();
                  return {x: r.left, y: r.top, width: r.width, height: r.height};
                }|}
              in
              (match%map call_function_on ~object_id st fn with
               | Error _ as e -> e
               | Ok (`Assoc f) ->
                 (match float_field f "x", float_field f "y", float_field f "width", float_field f "height" with
                  | Some x, Some y, Some w, Some h when Float.(w > 0. && h > 0.) ->
                    Ok
                      (Some
                         (`Assoc
                           [ "x", `Float x
                           ; "y", `Float y
                           ; "width", `Float w
                           ; "height", `Float h
                           ; "scale", `Int 1
                           ]))
                  | _ ->
                    Error
                      ( Ixprobe_core.Error_domain.Target
                      , "ELEMENT_NOT_VISIBLE"
                      , "Target element has zero bounding box." ))
               | Ok _ ->
                 Error
                   ( Ixprobe_core.Error_domain.Protocol
                   , "CDP_PROTOCOL_ERROR"
                   , "Unexpected bounding box response." )))
       in
       (match clip_res with
        | Error (d, c, m) -> err d c m
        | Ok clip_opt ->
          let%bind annotated_count =
            if not annotate
            then Deferred.return 0
            else (
              let ref_pairs = Hashtbl.to_alist st.refs |> Fn.flip List.take 60 in
              let%bind boxes =
                Deferred.List.filter_map ref_pairs ~how:`Sequential ~f:(fun (ref_id, bid) ->
                  match%bind
                    page_call
                      st
                      ~method_:"DOM.resolveNode"
                      ~params:(`Assoc [ "backendNodeId", `Int bid ])
                  with
                  | Ok (`Assoc fields) ->
                    (match assoc_find fields "object" with
                     | Some (`Assoc obj) ->
                       (match string_field obj "objectId" with
                        | Some oid ->
                          (match%map
                             call_function_on
                               ~object_id:oid
                               st
                               "function() { const r = this.getBoundingClientRect(); return {x: r.left, y: r.top, w: r.width, h: r.height}; }"
                           with
                           | Ok (`Assoc bf) ->
                             (match float_field bf "x", float_field bf "y", float_field bf "w", float_field bf "h" with
                              | Some x, Some y, Some w, Some h when Float.(w > 0. && h > 0.) ->
                                Some
                                  (`Assoc
                                    [ "ref", `String ref_id
                                    ; "x", `Int (Float.iround_nearest_exn x)
                                    ; "y", `Int (Float.iround_nearest_exn y)
                                    ; "w", `Int (Float.iround_nearest_exn w)
                                    ; "h", `Int (Float.iround_nearest_exn h)
                                    ])
                              | _ -> None)
                           | _ -> None)
                        | None -> Deferred.return None)
                     | _ -> Deferred.return None)
                  | _ -> Deferred.return None)
              in
              let js = Ixprobe_probes.annotate_install_js (Yojson.Safe.to_string (`List boxes)) in
              let%map _ = eval_value ~await_promise:false st js in
              List.length boxes)
          in
          let capture_params =
            List.filter_opt
              [ Some ("format", `String "png")
              ; (if full_page then Some ("captureBeyondViewport", `Bool true) else None)
              ; Option.map clip_opt ~f:(fun c -> "clip", c)
              ]
          in
          let%bind cap_res =
            Monitor.protect
              ~finally:(fun () ->
                if annotate
                then (
                  let%map _ = eval_value ~await_promise:false st Ixprobe_probes.annotate_remove_js in
                  ())
                else return ())
              (fun () ->
                page_call
                  st
                  ~method_:"Page.captureScreenshot"
                  ~params:(`Assoc capture_params))
          in
          (match cap_res with
           | Error (d, c, m) -> err d c m
           | Ok (`Assoc fields) ->
             (match string_field fields "data" with
              | None ->
                err
                  Ixprobe_core.Error_domain.Protocol
                  "CDP_PROTOCOL_ERROR"
                  "Page.captureScreenshot omitted image data."
              | Some b64 ->
                (match Ixprobe_core.Base64.decode b64 with
                 | Error msg ->
                   err Ixprobe_core.Error_domain.Protocol "INVALID_SCREENSHOT_DATA" msg
                 | Ok png_bytes ->
                   let dest =
                     match out_path with
                     | Some p -> p
                     | None ->
                       let dir = Paths.artifacts_dir ~slug:st.config.slug in
                       Core_unix.mkdir_p ~perm:0o700 dir;
                       let ts =
                         Time_ns.now ()
                         |> Time_ns.to_int63_ns_since_epoch
                         |> Int63.to_int64
                         |> Int64.to_string
                       in
                       Filename.concat dir (sprintf "screenshot-%s.png" ts)
                   in
                   Core_unix.mkdir_p ~perm:0o700 (Filename.dirname dest);
                   Out_channel.write_all dest ~data:png_bytes;
                   let sha256 = Ixprobe_core.Sha256.hex png_bytes in
                   Deferred.return
                     (Ixprobe_core.Envelope.success
                        ~result:
                          (`Assoc
                            [ "path", `String dest
                            ; "bytes", `Int (String.length png_bytes)
                            ; "sha256", `String sha256
                            ; "annotated", `Bool annotate
                            ; "annotated_refs", `Int annotated_count
                            ; "full_page", `Bool full_page
                            ])
                        ())))
           | Ok _ ->
             err
               Ixprobe_core.Error_domain.Protocol
               "CDP_PROTOCOL_ERROR"
               "Unexpected Page.captureScreenshot response.")))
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
      ; session_opts = _
      } ->
    let%bind () =
      match st.browser with
      | Some (Managed _) when headed && not st.headed ->
        let%map () = stop_browser st in
        st.headed <- true
      | None when headed ->
        st.headed <- true;
        return ()
      | _ -> return ()
    in
    (match%bind ensure_browser st with
     | Error (d, c, m) -> err d c m
     | Ok () ->
       (match st.cdp with
        | None ->
          err
            Ixprobe_core.Error_domain.Environment
            "BROWSER_NOT_CONNECTED"
            "No active browser connection."
        | Some cdp ->
          render_on_cdp
            cdp
            ~ephemeral_context:false
            ~headed:st.headed
            ~session_name:(Some slug_s)
            ~restore_downloads_dir:(Ixprobe_cdp.Events.downloads_dir st.events)
            ~restore_active_target_id:(Ixprobe_cdp.Events.active_target_id st.events)
            ~url
            ~rendered_dom_path
            ~raw_response_path
            ~metadata_path
            ~public_only
            ~block_media
            ~max_requests
            ~max_artifact_bytes
            ~wait_ms))
  | Close { shutdown } ->
    let%bind () = stop_browser st in
    (match st.config.profile_mode with
     | Config.Ephemeral -> safe_remove_tree st.profile_dir
     | Config.Persistent | Config.Explicit _ -> ());
    st.awaiting_user <- false;
    st.handoff_reason <- None;
    st.handoff_url <- None;
    Hashtbl.clear st.refs;
    let will_shutdown = shutdown || not st.config.stay_alive in
    if will_shutdown then st.shutdown_requested <- true;
    let fields =
      [ "session", `String slug_s; "closed", `Bool true ]
      @ if not will_shutdown then [ "daemon_kept_alive", `Bool true ] else []
    in
    Deferred.return (Ixprobe_core.Envelope.success ~result:(`Assoc fields) ())
;;

let make_state (config : Config.t) =
  let profile_dir =
    match config.profile_mode with
    | Config.Persistent -> Paths.persistent_profile_dir ~slug:config.slug
    | Config.Ephemeral -> Paths.ephemeral_profile_dir ~slug:config.slug
    | Config.Explicit p -> p
  in
  { config
  ; profile_dir
  ; browser = None
  ; cdp = None
  ; target_session_id = None
  ; active_frame_id = None
  ; active_frame_context_id = None
  ; active_frame_label = "main"
  ; emulated_color_scheme = None
  ; emulated_reduced_motion = None
  ; headed = config.initial_headed
  ; viewport = config.viewport
  ; awaiting_user = false
  ; handoff_reason = None
  ; handoff_url = None
  ; last_activity = Time_float.now ()
  ; shutdown_requested = false
  ; refs = String.Table.create ()
  ; frames = String.Table.create ()
  ; events = Ixprobe_cdp.Events.create ()
  }
;;

let send_request_to_socket ~sock_path ?session ?(timeout = Time_float.Span.of_sec 60.) req =
  let where = Tcp.Where_to_connect.of_file sock_path in
  match%map
    Clock.with_timeout
      timeout
      (Monitor.try_with_or_error (fun () ->
         Tcp.with_connection where (fun _sock reader writer ->
           Writer.write_line
             writer
             (Yojson.Safe.to_string (Ixprobe_protocol.Request.to_yojson ?session req));
           let%bind () = Writer.flushed writer in
           match%map Reader.read_line reader with
           | `Eof -> failwith "Daemon closed connection before replying."
           | `Ok line -> line)))
  with
  | `Timeout -> Error `Timeout
  | `Result (Error err) -> Error (`Connect (Error.to_string_hum err))
  | `Result (Ok line) -> Ok line
;;

let send_request ~slug ?timeout req =
  send_request_to_socket ~sock_path:(Paths.socket_path ~slug) ?timeout req
;;

let send_host_request ?session ?timeout req =
  send_request_to_socket ~sock_path:(Paths.host_socket_path ()) ?session ?timeout req
;;

let wait_lock_free ~lock_path ?(timeout_ms = 10000) () =
  let deadline =
    Time_float.add (Time_float.now ()) (Time_float.Span.of_ms (Float.of_int timeout_ms))
  in
  let rec loop () =
    let is_free =
      try
        let fd =
          Core_unix.openfile lock_path ~mode:[ O_RDWR; O_CLOEXEC ] ~perm:0o600
        in
        let acquired =
          try Core_unix.flock fd Core_unix.Flock_command.lock_exclusive with
          | _ -> false
        in
        Core_unix.close fd;
        acquired
      with
      | Core_unix.Unix_error (Core_unix.ENOENT, _, _) -> true
      | _ -> true
    in
    if is_free || Time_float.( >= ) (Time_float.now ()) deadline
    then return ()
    else (
      let%bind () = Clock.after (Time_float.Span.of_ms 25.) in
      loop ())
  in
  loop ()
;;

let acquire_lock_with_retry ~lock_path ~sock_path =
  let lock_fd =
    Core_unix.openfile
      lock_path
      ~mode:[ O_RDWR; O_CREAT; O_CLOEXEC ]
      ~perm:0o600
  in
  let rec loop attempts =
    let locked =
      try Core_unix.flock lock_fd Core_unix.Flock_command.lock_exclusive with
      | _ -> false
    in
    if locked
    then Deferred.return (Some lock_fd)
    else if attempts <= 0
    then (
      Core_unix.close lock_fd;
      Deferred.return None)
    else (
      match%bind
        send_request_to_socket
          ~sock_path
          ~timeout:(Time_float.Span.of_ms 200.)
          Ixprobe_protocol.Request.Ping
      with
      | Ok _ ->
        Core_unix.close lock_fd;
        Deferred.return None
      | Error _ ->
        let%bind () = Clock.after (Time_float.Span.of_ms 50.) in
        loop (attempts - 1))
  in
  loop 40
;;

let run_daemon (config : Config.t) =
  let sdir = Paths.session_dir ~slug:config.slug in
  Core_unix.mkdir_p ~perm:0o700 sdir;
  let sock_path = Paths.socket_path ~slug:config.slug in
  match%bind
    acquire_lock_with_retry ~lock_path:(Paths.lock_path ~slug:config.slug) ~sock_path
  with
  | None -> Shutdown.exit 0
  | Some lock_fd ->
    (* Detach into a fresh POSIX session so closing the caller's PTY/shell never
       delivers SIGHUP to this daemon or to Chrome (which installs its own
       SIGHUP shutdown handler, overriding SIG_IGN). *)
    (try ignore (posix_setsid () : int) with
     | _ -> ());
    Stdlib.Sys.set_signal Stdlib.Sys.sighup Stdlib.Sys.Signal_ignore;
    (try Core_unix.unlink sock_path with _ -> ());
    let st = make_state config in
    let seq = Throttle.Sequencer.create ~continue_on_error:true () in
    let shutdown_ivar = Ivar.create () in
    let trigger_shutdown () = Ivar.fill_if_empty shutdown_ivar () in
    let%bind server =
      Tcp.Server.create
        ~on_handler_error:`Ignore
        (Tcp.Where_to_listen.of_file sock_path)
        (fun _addr reader writer ->
          match%bind Reader.read_line reader with
          | `Eof -> return ()
          | `Ok line ->
            let%bind response =
              Throttle.enqueue seq (fun () ->
                match Or_error.try_with (fun () -> Yojson.Safe.from_string line) with
                | Error _ ->
                  Deferred.return
                    (Ixprobe_core.Envelope.failure
                       ~domain:Ixprobe_core.Error_domain.Protocol
                       ~code:"INVALID_JSON"
                       ~message:"Daemon received invalid JSON request."
                       ())
                | Ok json ->
                  (match Ixprobe_protocol.Request.of_yojson json with
                   | Error msg ->
                     Deferred.return
                       (Ixprobe_core.Envelope.failure
                          ~domain:Ixprobe_core.Error_domain.Contract
                          ~code:"INVALID_REQUEST"
                          ~message:msg
                          ())
                   | Ok req -> handle_request st req))
            in
            Writer.write_line writer (Ixprobe_core.Envelope.render response);
            let%map () = Writer.flushed writer in
            if st.shutdown_requested then trigger_shutdown ())
    in
    Signal.handle [ Signal.term; Signal.int ] ~f:(fun _ -> trigger_shutdown ());
    if config.idle_timeout_sec > 0
    then (
      let limit = Time_float.Span.of_int_sec config.idle_timeout_sec in
      Clock.every' ~stop:(Ivar.read shutdown_ivar) (Time_float.Span.of_sec 5.) (fun () ->
        let idle = Time_float.diff (Time_float.now ()) st.last_activity in
        if Time_float.Span.( >= ) idle limit then trigger_shutdown ();
        return ()));
    let%bind () = Ivar.read shutdown_ivar in
    let%bind () = Tcp.Server.close server in
    let%bind () = stop_browser st in
    (match config.profile_mode with
     | Config.Ephemeral -> safe_remove_tree st.profile_dir
     | Config.Persistent | Config.Explicit _ -> ());
    (try Core_unix.unlink sock_path with _ -> ());
    Core_unix.close lock_fd;
    Shutdown.exit 0
;;

module Host_config = struct
  type t =
    { cdp_endpoint : string option
    ; browser_bin : string option
    ; default_headed : bool
    ; default_viewport : Ixprobe_core.Viewport.t
    ; default_session_idle_sec : int
    ; render_idle_sec : int
    }
end

let run_host_daemon (hcfg : Host_config.t) =
  let sroot = Paths.sessions_root () in
  Core_unix.mkdir_p ~perm:0o700 sroot;
  let sock_path = Paths.host_socket_path () in
  match%bind
    acquire_lock_with_retry ~lock_path:(Paths.host_lock_path ()) ~sock_path
  with
  | None -> Shutdown.exit 0
  | Some lock_fd ->
    (try ignore (posix_setsid () : int) with
     | _ -> ());
    Stdlib.Sys.set_signal Stdlib.Sys.sighup Stdlib.Sys.Signal_ignore;
    (try Core_unix.unlink sock_path with _ -> ());
    let sessions : (state * unit Throttle.Sequencer.t) String.Table.t =
      String.Table.create ()
    in
    let warm_render : (Ixprobe_cdp.Process_browser.t * Ixprobe_cdp.Client.t * string) option ref =
      ref None
    in
    let warm_render_last_used = ref (Time_float.now ()) in
    let warm_render_active = ref 0 in
    let warm_render_seq = Throttle.Sequencer.create ~continue_on_error:true () in
    let stop_warm_render_unlocked () =
      match !warm_render with
      | None -> return ()
      | Some (proc, cdp, profile_dir) ->
        warm_render := None;
        let%map () = Ixprobe_cdp.Process_browser.stop ~cdp proc in
        safe_remove_tree profile_dir
    in
    let acquire_warm_render () =
      Throttle.enqueue warm_render_seq (fun () ->
        match !warm_render with
        | Some (_, cdp, _) when not (Ixprobe_cdp.Client.is_closed cdp) ->
          Int.incr warm_render_active;
          warm_render_last_used := Time_float.now ();
          Deferred.return (Ok cdp)
        | _ ->
          let%bind () = stop_warm_render_unlocked () in
          (match Ixprobe_cdp.Browser_binary.resolve ?explicit:hcfg.browser_bin () with
           | Error msg ->
             Deferred.return
               (Error
                  (Ixprobe_core.Error_domain.Environment, "BROWSER_NOT_FOUND", msg, None))
           | Ok binary ->
             let ts =
               Time_ns.now ()
               |> Time_ns.to_int63_ns_since_epoch
               |> Int63.to_int64
               |> Int64.to_string
             in
             let profile_dir =
               Filename.concat
                 (Paths.sessions_root ())
                 (sprintf "warm-render-%d-%s" (Core_unix.getpid () |> Pid.to_int) ts)
             in
             let vp : Ixprobe_core.Viewport.t = { width = 1440; height = 900 } in
             (match%bind
                Ixprobe_cdp.Process_browser.launch
                  ~binary
                  ~profile_dir
                  ~headed:false
                  ~viewport:vp
                  ()
              with
              | Error e ->
                safe_remove_tree profile_dir;
                let msg = Error.to_string_hum e in
                let next =
                  if String.is_substring msg ~substring:"sandbox_extension_issue_file_to_process"
                     || String.is_substring msg ~substring:"Operation not permitted"
                     || String.is_substring msg ~substring:"Permission denied"
                  then
                    Some
                      "Chrome cannot launch inside a sandbox. Ask the user to start \
                       the host daemon outside the sandbox with `ixprobe serve`, then retry."
                  else None
                in
                Deferred.return
                  (Error
                     ( Ixprobe_core.Error_domain.Environment
                     , "BROWSER_LAUNCH_FAILED"
                     , msg
                     , next ))
              | Ok proc ->
                let ws_url = Ixprobe_cdp.Process_browser.ws_url proc in
                let events = Ixprobe_cdp.Events.create () in
                (match%bind Ixprobe_cdp.Client.connect ~ws_url ~events with
                 | Error e ->
                   let%bind () = Ixprobe_cdp.Process_browser.stop proc in
                   safe_remove_tree profile_dir;
                   Deferred.return
                     (Error
                        ( Ixprobe_core.Error_domain.Environment
                        , "CDP_CONNECT_FAILED"
                        , Error.to_string_hum e
                        , None ))
                 | Ok cdp ->
                   warm_render := Some (proc, cdp, profile_dir);
                   Int.incr warm_render_active;
                   warm_render_last_used := Time_float.now ();
                   Deferred.return (Ok cdp)))))
    in
    let shutdown_ivar = Ivar.create () in
    let trigger_shutdown () = Ivar.fill_if_empty shutdown_ivar () in
    let create_session_entry ~slug ~headed ?viewport ?session_opts () =
      let slug_s = Ixprobe_core.Slug.to_string slug in
      let sdir = Paths.session_dir ~slug in
      Core_unix.mkdir_p ~perm:0o700 sdir;
      let profile_mode, cdp_endpoint, browser_bin, idle_timeout_sec =
        match session_opts with
        | Some (o : Ixprobe_protocol.Request.session_opts) ->
          let pm =
            if o.ephemeral
            then Config.Ephemeral
            else (
              match o.profile_dir with
              | Some p -> Config.Explicit p
              | None -> Config.Persistent)
          in
          ( pm
          , Option.first_some o.cdp_endpoint hcfg.cdp_endpoint
          , Option.first_some o.browser_bin hcfg.browser_bin
          , o.idle_timeout_sec )
        | None ->
          ( Config.Persistent
          , hcfg.cdp_endpoint
          , hcfg.browser_bin
          , hcfg.default_session_idle_sec )
      in
      let cfg : Config.t =
        { slug
        ; profile_mode
        ; cdp_endpoint
        ; browser_bin
        ; initial_headed = Option.value headed ~default:hcfg.default_headed
        ; viewport = Option.value viewport ~default:hcfg.default_viewport
        ; idle_timeout_sec
        ; stay_alive = true
        }
      in
      let entry = make_state cfg, Throttle.Sequencer.create ~continue_on_error:true () in
      Hashtbl.set sessions ~key:slug_s ~data:entry;
      entry
    in
    let handle_host_line line =
      match Or_error.try_with (fun () -> Yojson.Safe.from_string line) with
      | Error _ ->
        Deferred.return
          ( Ixprobe_core.Envelope.failure
              ~domain:Ixprobe_core.Error_domain.Protocol
              ~code:"INVALID_JSON"
              ~message:"Host daemon received invalid JSON request."
              ()
          , false )
      | Ok json ->
        (match Ixprobe_protocol.Request.of_yojson_envelope json with
         | Error msg ->
           Deferred.return
             ( Ixprobe_core.Envelope.failure
                 ~domain:Ixprobe_core.Error_domain.Contract
                 ~code:"INVALID_REQUEST"
                 ~message:msg
                 ()
             , false )
         | Ok (_, Ping) ->
           Deferred.return
             ( Ixprobe_core.Envelope.success
                 ~result:(`Assoc [ "pong", `Bool true; "host", `Bool true ])
                 ()
             , false )
         | Ok (_, Host_status) ->
           let entries =
             Hashtbl.to_alist sessions
             |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
             |> List.map ~f:(fun (name, (st, _)) ->
               `Assoc
                 [ "session", `String name
                 ; "mode", `String (mode_string st)
                 ; "state", `String (if st.awaiting_user then "awaiting_user" else "ready")
                 ; "profile_mode", `String (profile_mode_string st)
                 ; "url", `String (Option.value st.handoff_url ~default:(Ixprobe_cdp.Events.current_url st.events))
                 ])
           in
           let warm_alive =
             match !warm_render with
             | Some (_, cdp, _) -> not (Ixprobe_cdp.Client.is_closed cdp)
             | None -> false
           in
           Deferred.return
             ( Ixprobe_core.Envelope.success
                 ~result:
                   (`Assoc
                     [ "host", `Bool true
                     ; "socket", `String sock_path
                     ; "active_sessions", `Int (List.length entries)
                     ; "sessions", `List entries
                     ; "warm_render_browser", `Bool warm_alive
                     ; "render_idle_timeout_sec", `Int hcfg.render_idle_sec
                     ])
                 ()
             , false )
         | Ok (_, Host_shutdown) ->
           Deferred.return
             ( Ixprobe_core.Envelope.success
                 ~result:(`Assoc [ "host", `Bool true; "stopped", `Bool true ])
                 ()
             , true )
         | Ok
             ( None
             , Render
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
                 } ) ->
           let cdp_endpoint =
             Option.first_some
               (Option.bind session_opts ~f:(fun o -> o.cdp_endpoint))
               hcfg.cdp_endpoint
           in
           let browser_bin =
             Option.first_some
               (Option.bind session_opts ~f:(fun o -> o.browser_bin))
               hcfg.browser_bin
           in
           let use_warm_pool =
             (not headed)
             && Option.is_none cdp_endpoint
             && Option.equal String.equal browser_bin hcfg.browser_bin
           in
           let%map resp =
             if use_warm_pool
             then (
               match%bind acquire_warm_render () with
               | Error (domain, code, message, next) ->
                 Deferred.return
                   (Ixprobe_core.Envelope.failure ?next ~domain ~code ~message ())
               | Ok cdp ->
                 Monitor.protect
                   ~finally:(fun () ->
                     Int.decr warm_render_active;
                     warm_render_last_used := Time_float.now ();
                     return ())
                   (fun () ->
                     render_on_cdp
                       cdp
                       ~ephemeral_context:true
                       ~headed:false
                       ~session_name:None
                       ~url
                       ~rendered_dom_path
                       ~raw_response_path
                       ~metadata_path
                       ~public_only
                       ~block_media
                       ~max_requests
                       ~max_artifact_bytes
                       ~wait_ms))
             else
               render_ephemeral_browser
                 ?cdp_endpoint
                 ?browser_bin
                 ~url
                 ~rendered_dom_path
                 ~raw_response_path
                 ~metadata_path
                 ~headed
                 ~public_only
                 ~block_media
                 ~max_requests
                 ~max_artifact_bytes
                 ~wait_ms
                 ()
           in
           resp, false
         | Ok (session_opt, req) ->
           let raw_slug = Option.value session_opt ~default:"default" in
           (match Ixprobe_core.Slug.of_string raw_slug with
            | Error msg ->
              Deferred.return
                ( Ixprobe_core.Envelope.failure
                    ~domain:Ixprobe_core.Error_domain.Contract
                    ~code:"INVALID_SESSION"
                    ~message:msg
                    ()
                , false )
            | Ok slug ->
              let slug_s = Ixprobe_core.Slug.to_string slug in
              (match Hashtbl.find sessions slug_s, req with
               | Some (st, seq), Close { shutdown = _ } ->
                 let%map resp =
                   Throttle.enqueue seq (fun () ->
                     let%map r = handle_request st (Close { shutdown = false }) in
                     Hashtbl.remove sessions slug_s;
                     r)
                 in
                 resp, false
               | Some (st, seq), _ ->
                 let%map resp =
                   Throttle.enqueue seq (fun () -> handle_request st req)
                 in
                 resp, false
               | None, Open { viewport; headed; session_opts; _ } ->
                 let st, seq =
                   create_session_entry ~slug ~headed ?viewport ?session_opts ()
                 in
                 let%map resp =
                   Throttle.enqueue seq (fun () -> handle_request st req)
                 in
                 resp, false
               | None, Handoff { session_opts; _ } ->
                 let st, seq =
                   create_session_entry ~slug ~headed:(Some true) ?session_opts ()
                 in
                 let%map resp =
                   Throttle.enqueue seq (fun () -> handle_request st req)
                 in
                 resp, false
               | None, Render { headed; session_opts; _ } ->
                 let st, seq =
                   create_session_entry ~slug ~headed:(Some headed) ?session_opts ()
                 in
                 let%map resp =
                   Throttle.enqueue seq (fun () -> handle_request st req)
                 in
                 resp, false
               | None, _ ->
                 Deferred.return
                   ( Ixprobe_core.Envelope.failure
                       ~next:(sprintf "ixprobe open <url> --session %s" slug_s)
                       ~domain:Ixprobe_core.Error_domain.Contract
                       ~code:"SESSION_NOT_RUNNING"
                       ~message:(sprintf "Session %S is not running." slug_s)
                       ()
                   , false ))))
    in
    let%bind server =
      Tcp.Server.create
        ~on_handler_error:`Ignore
        (Tcp.Where_to_listen.of_file sock_path)
        (fun _addr reader writer ->
          match%bind Reader.read_line reader with
          | `Eof -> return ()
          | `Ok line ->
            let%bind response, should_stop = handle_host_line line in
            Writer.write_line writer (Ixprobe_core.Envelope.render response);
            let%map () = Writer.flushed writer in
            if should_stop then trigger_shutdown ())
    in
    Signal.handle [ Signal.term; Signal.int ] ~f:(fun _ -> trigger_shutdown ());
    Clock.every' ~stop:(Ivar.read shutdown_ivar) (Time_float.Span.of_sec 15.) (fun () ->
      let now = Time_float.now () in
      let idle_sessions =
        Hashtbl.to_alist sessions
        |> List.filter_map ~f:(fun (name, (st, seq)) ->
          if st.config.idle_timeout_sec > 0 && not st.awaiting_user
          then (
            let limit = Time_float.Span.of_int_sec st.config.idle_timeout_sec in
            if Time_float.Span.( >= ) (Time_float.diff now st.last_activity) limit
            then Some (name, st, seq)
            else None)
          else None)
      in
      let%bind () =
        Deferred.List.iter idle_sessions ~how:`Sequential ~f:(fun (name, st, seq) ->
          Throttle.enqueue seq (fun () ->
            let%map () = stop_browser st in
            (match st.config.profile_mode with
             | Config.Ephemeral -> safe_remove_tree st.profile_dir
             | Config.Persistent | Config.Explicit _ -> ());
            Hashtbl.remove sessions name))
      in
      if hcfg.render_idle_sec > 0
         && !warm_render_active = 0
         && Option.is_some !warm_render
      then (
        let limit = Time_float.Span.of_int_sec hcfg.render_idle_sec in
        if Time_float.Span.( >= ) (Time_float.diff now !warm_render_last_used) limit
        then
          Throttle.enqueue warm_render_seq (fun () ->
            if !warm_render_active = 0
            then stop_warm_render_unlocked ()
            else return ())
        else return ())
      else return ());
    let%bind () = Ivar.read shutdown_ivar in
    let%bind () = Tcp.Server.close server in
    let%bind () =
      Throttle.enqueue warm_render_seq (fun () -> stop_warm_render_unlocked ())
    in
    let%bind () =
      Deferred.List.iter (Hashtbl.data sessions) ~how:`Sequential ~f:(fun (st, seq) ->
        Throttle.enqueue seq (fun () ->
          let%map () = stop_browser st in
          match st.config.profile_mode with
          | Config.Ephemeral -> safe_remove_tree st.profile_dir
          | Config.Persistent | Config.Explicit _ -> ()))
    in
    (try Core_unix.unlink sock_path with _ -> ());
    Core_unix.close lock_fd;
    Shutdown.exit 0
;;
