open! Core
open! Async

let version = "0.3.0"

let print_envelope_and_exit json =
  print_endline (Ixprobe_core.Envelope.render json);
  let ok =
    match json with
    | `Assoc fields ->
      (match List.Assoc.find fields "ok" ~equal:String.equal with
       | Some (`Bool true) -> true
       | _ -> false)
    | _ -> false
  in
  Shutdown.exit (if ok then 0 else 1)
;;

let fail ?next ~domain ~code ~message () =
  print_envelope_and_exit
    (Ixprobe_core.Envelope.failure ?next ~domain ~code ~message ())
;;

let with_slug raw f =
  match Ixprobe_core.Slug.of_string raw with
  | Ok s -> f s
  | Error msg ->
    fail
      ~domain:Ixprobe_core.Error_domain.Contract
      ~code:"INVALID_SESSION"
      ~message:msg
      ()
;;

let resolve_absolute_path path =
  if Filename.is_absolute path
  then path
  else Filename.concat (Sys_unix.getcwd ()) path
;;

let daemon_alive ~slug =
  match%map
    Ixprobe_daemon.send_request
      ~slug
      ~timeout:(Time_float.Span.of_sec 2.)
      Ixprobe_protocol.Request.Ping
  with
  | Ok _ -> true
  | Error _ -> false
;;

let host_alive () =
  match%map
    Ixprobe_daemon.send_host_request
      ~timeout:(Time_float.Span.of_sec 1.)
      Ixprobe_protocol.Request.Ping
  with
  | Ok _ -> true
  | Error _ -> false
;;

let read_log_hint log_file =
  match
    Or_error.try_with (fun () ->
      In_channel.read_lines log_file
      |> List.map ~f:String.strip
      |> List.filter ~f:(Fn.non String.is_empty))
  with
  | Ok (first :: _ as lines) ->
    let interesting =
      List.find lines ~f:(fun l ->
        String.is_substring l ~substring:"Unix_error"
        || String.is_substring l ~substring:"Operation not permitted"
        || String.is_substring l ~substring:"Permission denied")
      |> Option.value ~default:first
    in
    Some (Ixprobe_core.Utf8.truncate_bytes interesting ~max_bytes:200)
  | _ -> None
;;

let ensure_daemon
      ~slug
      ~ephemeral
      ~profile_dir
      ~cdp
      ~browser_bin
      ~headed
      ~viewport
      ~idle_timeout
      ?(stay_alive = false)
      ()
  =
  if%bind daemon_alive ~slug
  then Deferred.return (Ok ())
  else (
    let slug_s = Ixprobe_core.Slug.to_string slug in
    let sdir = Ixprobe_daemon.Paths.session_dir ~slug in
    match Or_error.try_with (fun () -> Core_unix.mkdir_p ~perm:0o700 sdir) with
    | Error err ->
      let next =
        "Set IXPROBE_STATE_DIR=<writable-dir>, or if running inside a sandbox \
         (e.g. srt), ask the user to start the host daemon outside the sandbox \
         with `ixprobe serve`."
      in
      Deferred.return
        (Error
           ( Ixprobe_core.Error_domain.Environment
           , "STATE_DIR_UNWRITABLE"
           , sprintf
               "Cannot create session directory %s: %s"
               sdir
               (Error.to_string_hum err)
           , Some next ))
    | Ok () ->
      let log_file = Ixprobe_daemon.Paths.log_path ~slug in
      let exe = Sys.executable_name in
      let daemon_args =
        List.concat
          [ [ "daemon-serve"
            ; "--session"
            ; slug_s
            ; "--viewport"
            ; sprintf "%dx%d" viewport.Ixprobe_core.Viewport.width viewport.height
            ; "--idle-timeout"
            ; Int.to_string idle_timeout
            ]
          ; (if ephemeral then [ "--ephemeral" ] else [])
          ; (if headed then [ "--headed" ] else [])
          ; (if stay_alive then [ "--stay-alive" ] else [])
          ; Option.value_map profile_dir ~default:[] ~f:(fun p ->
              [ "--profile-dir"; resolve_absolute_path p ])
          ; Option.value_map cdp ~default:[] ~f:(fun u -> [ "--cdp"; u ])
          ; Option.value_map browser_bin ~default:[] ~f:(fun b ->
              [ "--browser-bin"; b ])
          ]
      in
      let%bind spawned =
        Process.create
          ~env:(`Extend [ "IXPROBE_DAEMON_LOG", log_file ])
          ~prog:"/bin/sh"
          ~args:
            ([ "-c"
             ; "nohup \"$@\" </dev/null >>\"$IXPROBE_DAEMON_LOG\" 2>&1 &"
             ; "_"
             ; exe
             ]
             @ daemon_args)
          ()
      in
      (match spawned with
       | Error err ->
         Deferred.return
           (Error
              ( Ixprobe_core.Error_domain.Environment
              , "DAEMON_START_FAILED"
              , Error.to_string_hum err
              , None ))
       | Ok proc ->
         let%bind _ = Process.wait proc in
         let rec wait_ready attempts =
           if attempts <= 0
           then (
             let detail =
               match read_log_hint log_file with
               | Some hint -> sprintf " (%s)" hint
               | None -> ""
             in
             let next =
               "If running inside a sandbox (e.g. srt), ask the user to start \
                the host daemon outside the sandbox with `ixprobe serve`."
             in
             Deferred.return
               (Error
                  ( Ixprobe_core.Error_domain.Environment
                  , "DAEMON_START_TIMEOUT"
                  , sprintf
                      "Session daemon did not become ready%s. Inspect %s."
                      detail
                      log_file
                  , Some next )))
           else if%bind daemon_alive ~slug
           then Deferred.return (Ok ())
           else (
             let%bind () = Clock.after (Time_float.Span.of_ms 100.) in
             wait_ready (attempts - 1))
         in
         wait_ready 100))
;;

let ensure_host_daemon
      ~cdp
      ~browser_bin
      ~headed
      ~viewport
      ~idle_timeout
      ~render_idle_timeout
      ()
  =
  if%bind host_alive ()
  then Deferred.return (Ok ())
  else (
    let sroot = Ixprobe_daemon.Paths.sessions_root () in
    match Or_error.try_with (fun () -> Core_unix.mkdir_p ~perm:0o700 sroot) with
    | Error err ->
      Deferred.return
        (Error
           ( Ixprobe_core.Error_domain.Environment
           , "STATE_DIR_UNWRITABLE"
           , sprintf
               "Cannot create sessions directory %s: %s"
               sroot
               (Error.to_string_hum err)
           , Some
               "Run `ixprobe serve` outside any sandbox, or set \
                IXPROBE_STATE_DIR=<writable-dir>." ))
    | Ok () ->
      let log_file = Ixprobe_daemon.Paths.host_log_path () in
      let exe = Sys.executable_name in
      let host_args =
        List.concat
          [ [ "host-serve"
            ; "--viewport"
            ; sprintf "%dx%d" viewport.Ixprobe_core.Viewport.width viewport.height
            ; "--idle-timeout"
            ; Int.to_string idle_timeout
            ; "--render-idle-timeout"
            ; Int.to_string render_idle_timeout
            ]
          ; (if headed then [ "--headed" ] else [])
          ; Option.value_map cdp ~default:[] ~f:(fun u -> [ "--cdp"; u ])
          ; Option.value_map browser_bin ~default:[] ~f:(fun b ->
              [ "--browser-bin"; b ])
          ]
      in
      let%bind spawned =
        Process.create
          ~env:(`Extend [ "IXPROBE_DAEMON_LOG", log_file ])
          ~prog:"/bin/sh"
          ~args:
            ([ "-c"
             ; "nohup \"$@\" </dev/null >>\"$IXPROBE_DAEMON_LOG\" 2>&1 &"
             ; "_"
             ; exe
             ]
             @ host_args)
          ()
      in
      (match spawned with
       | Error err ->
         Deferred.return
           (Error
              ( Ixprobe_core.Error_domain.Environment
              , "DAEMON_START_FAILED"
              , Error.to_string_hum err
              , None ))
       | Ok proc ->
         let%bind _ = Process.wait proc in
         let rec wait_ready attempts =
           if attempts <= 0
           then (
             let detail =
               match read_log_hint log_file with
               | Some hint -> sprintf " (%s)" hint
               | None -> ""
             in
             Deferred.return
               (Error
                  ( Ixprobe_core.Error_domain.Environment
                  , "DAEMON_START_TIMEOUT"
                  , sprintf
                      "Host daemon did not become ready%s. Inspect %s."
                      detail
                      log_file
                  , None )))
           else if%bind host_alive ()
           then Deferred.return (Ok ())
           else (
             let%bind () = Clock.after (Time_float.Span.of_ms 100.) in
             wait_ready (attempts - 1))
         in
         wait_ready 100))
;;

let handle_daemon_reply ~slug_s = function
  | Ok line ->
    (match Or_error.try_with (fun () -> Yojson.Safe.from_string line) with
     | Ok json -> print_envelope_and_exit json
     | Error _ ->
       fail
         ~domain:Ixprobe_core.Error_domain.Protocol
         ~code:"INVALID_DAEMON_RESPONSE"
         ~message:"Daemon returned invalid JSON."
         ())
  | Error `Timeout ->
    fail
      ~domain:Ixprobe_core.Error_domain.Timeout
      ~code:"DAEMON_TIMEOUT"
      ~message:"Timed out waiting for session daemon response."
      ()
  | Error (`Connect _) ->
    fail
      ~next:(sprintf "ixprobe open <url> --session %s" slug_s)
      ~domain:Ixprobe_core.Error_domain.Contract
      ~code:"SESSION_NOT_RUNNING"
      ~message:(sprintf "Session %S is not running." slug_s)
      ()
;;

let send_or_fail ?timeout ~slug req =
  let slug_s = Ixprobe_core.Slug.to_string slug in
  if%bind host_alive ()
  then
    Ixprobe_daemon.send_host_request ?timeout ~session:slug_s req
    >>= handle_daemon_reply ~slug_s
  else
    Ixprobe_daemon.send_request ?timeout ~slug req
    >>= handle_daemon_reply ~slug_s
;;

let session_flag =
  Command.Param.(
    flag
      "--session"
      (optional_with_default "default" string)
      ~doc:"SLUG Session name (default: default)")
;;

let about_command =
  Command.async
    ~summary:"Print ixprobe name and version."
    (Command.Param.return (fun () ->
       print_envelope_and_exit
         (Ixprobe_core.Envelope.success
            ~result:
              (`Assoc
                [ "name", `String "ixprobe"; "version", `String version ])
            ())))
;;

let open_command =
  Command.async
    ~summary:"Open a URL in the session browser (auto-starts daemon)."
    (let%map_open.Command url = anon ("URL" %: string)
     and session = session_flag
     and viewport_raw =
       flag
         "--viewport"
         (optional string)
         ~doc:"WxH Viewport size or preset (desktop, mobile, default 1280x800)"
     and headed =
       flag "--headed" no_arg ~doc:"Launch or switch to a visible browser window"
     and headless =
       flag "--headless" no_arg ~doc:"Launch or switch to headless browser mode"
     and ephemeral =
       flag
         "--ephemeral"
         no_arg
         ~doc:"Use a clean throwaway profile deleted on close"
     and profile_dir =
       flag
         "--profile-dir"
         (optional string)
         ~doc:"PATH Explicit Chrome profile directory"
     and cdp =
       flag
         "--cdp"
         (optional string)
         ~doc:"URL Attach to existing Chrome CDP endpoint (http:// or ws://)"
     and browser_bin =
       flag
         "--browser-bin"
         (optional string)
         ~doc:"PATH Explicit Chrome/Chromium/Brave executable"
     and idle_timeout =
       flag
         "--idle-timeout"
         (optional_with_default 900 int)
         ~doc:"SEC Idle shutdown timeout in seconds (0 disables, default 900)"
     in
     fun () ->
       with_slug session (fun slug ->
       if ephemeral && Option.is_some profile_dir
       then
         fail
           ~domain:Ixprobe_core.Error_domain.Contract
           ~code:"CONFLICTING_PROFILE_FLAGS"
           ~message:"Specify at most one of --ephemeral and --profile-dir."
           ()
       else if headed && headless
       then
         fail
           ~domain:Ixprobe_core.Error_domain.Contract
           ~code:"CONFLICTING_MODE_FLAGS"
           ~message:"Specify at most one of --headed and --headless."
           ()
       else (
         let headed_opt =
           if headed then Some true else if headless then Some false else None
         in
         let viewport_res =
           match viewport_raw with
           | None -> Ok None
           | Some raw ->
             Ixprobe_core.Viewport.parse raw |> Result.map ~f:Option.some
         in
         match viewport_res with
         | Error msg ->
           fail
             ~domain:Ixprobe_core.Error_domain.Contract
             ~code:"INVALID_VIEWPORT"
             ~message:msg
             ()
         | Ok viewport ->
           let startup_vp =
             Option.value viewport ~default:Ixprobe_core.Viewport.default
           in
           let session_opts : Ixprobe_protocol.Request.session_opts =
             { ephemeral
             ; profile_dir = Option.map profile_dir ~f:resolve_absolute_path
             ; cdp_endpoint = cdp
             ; browser_bin
             ; idle_timeout_sec = idle_timeout
             }
           in
           let req =
             Ixprobe_protocol.Request.Open
               { url
               ; viewport
               ; headed = headed_opt
               ; session_opts = Some session_opts
               }
           in
           if%bind host_alive ()
           then send_or_fail ~slug req
           else (
             match%bind
               ensure_daemon
                 ~slug
                 ~ephemeral
                 ~profile_dir
                 ~cdp
                 ~browser_bin
                 ~headed
                 ~viewport:startup_vp
                 ~idle_timeout
                 ()
             with
             | Error (domain, code, message, next) -> fail ?next ~domain ~code ~message ()
             | Ok () -> send_or_fail ~slug req))))
;;

let handoff_command =
  Command.async
    ~summary:"Open a visible browser window on the session profile for user sign-in."
    (let%map_open.Command session = session_flag
     and url = flag "--url" (optional string) ~doc:"URL Optional login URL"
     and reason =
       flag
         "--reason"
         (optional string)
         ~doc:"TEXT Short reason shown in handoff response"
     and browser_bin =
       flag
         "--browser-bin"
         (optional string)
         ~doc:"PATH Explicit Chrome/Chromium/Brave executable"
     and cdp =
       flag
         "--cdp"
         (optional string)
         ~doc:"URL Attach to existing Chrome CDP endpoint"
     and idle_timeout =
       flag
         "--idle-timeout"
         (optional_with_default 900 int)
         ~doc:"SEC Idle shutdown timeout in seconds"
     in
     fun () ->
       with_slug session (fun slug ->
       let session_opts : Ixprobe_protocol.Request.session_opts =
         { ephemeral = false
         ; profile_dir = None
         ; cdp_endpoint = cdp
         ; browser_bin
         ; idle_timeout_sec = idle_timeout
         }
       in
       let req =
         Ixprobe_protocol.Request.Handoff
           { url; reason; session_opts = Some session_opts }
       in
       if%bind host_alive ()
       then send_or_fail ~slug req
       else (
         match%bind
           ensure_daemon
             ~slug
             ~ephemeral:false
             ~profile_dir:None
             ~cdp
             ~browser_bin
             ~headed:true
             ~viewport:Ixprobe_core.Viewport.default
             ~idle_timeout
             ()
         with
         | Error (domain, code, message, next) -> fail ?next ~domain ~code ~message ()
         | Ok () -> send_or_fail ~slug req)))
;;

let resume_command =
  Command.async
    ~summary:"Resume agent control after user login handoff (headless by default)."
    (let%map_open.Command session = session_flag
     and headed =
       flag
         "--headed"
         no_arg
         ~doc:"Keep a visible browser window instead of switching to headless"
     and headless =
       flag
         "--headless"
         no_arg
         ~doc:"Switch back to headless mode (default)"
     in
     fun () ->
       with_slug session (fun slug ->
       if headed && headless
       then
         fail
           ~domain:Ixprobe_core.Error_domain.Contract
           ~code:"CONFLICTING_MODE_FLAGS"
           ~message:"Specify at most one of --headed and --headless."
           ()
       else
         send_or_fail
           ~slug
           (Ixprobe_protocol.Request.Resume { headless = not headed })))
;;

let reload_command =
  Command.async
    ~summary:"Reload the current page."
    (let%map_open.Command session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug Ixprobe_protocol.Request.Reload))
;;

let resize_command =
  Command.async
    ~summary:"Resize the browser viewport."
    (let%map_open.Command viewport_raw = anon ("VIEWPORT" %: string)
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
       match Ixprobe_core.Viewport.parse viewport_raw with
       | Error msg ->
         fail
           ~domain:Ixprobe_core.Error_domain.Contract
           ~code:"INVALID_VIEWPORT"
           ~message:msg
           ()
       | Ok vp -> send_or_fail ~slug (Ixprobe_protocol.Request.Resize vp)))
;;

let snapshot_command =
  Command.async
    ~summary:"Capture compressed accessibility tree with short element refs."
    (let%map_open.Command session = session_flag
     and interactive_only =
       flag
         "--interactive-only"
         no_arg
         ~doc:"Emit only interactive controls"
     and max_nodes =
       flag
         "--max-nodes"
         (optional_with_default 400 int)
         ~doc:"INT Maximum emitted nodes (default 400)"
     and out_path =
       flag "--out" (optional string) ~doc:"PATH Write snapshot text to file"
     in
     fun () ->
       with_slug session (fun slug ->
       let out_path = Option.map out_path ~f:resolve_absolute_path in
       send_or_fail
         ~slug
         (Ixprobe_protocol.Request.Snapshot
            { interactive_only; max_nodes; out_path })))
;;

let inspect_command =
  Command.async
    ~summary:"Inspect element bounding box, overflow, computed styles, and matched CSS rules."
    (let%map_open.Command target = anon ("TARGET" %: string)
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug (Ixprobe_protocol.Request.Inspect { target })))
;;

let click_command =
  Command.async
    ~summary:"Click an element by snapshot ref (eN) or CSS selector."
    (let%map_open.Command target = anon ("TARGET" %: string)
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug (Ixprobe_protocol.Request.Click { target })))
;;

let hover_command =
  Command.async
    ~summary:"Hover over an element by snapshot ref (eN) or CSS selector (triggers :hover/tooltips)."
    (let%map_open.Command target = anon ("TARGET" %: string)
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug (Ixprobe_protocol.Request.Hover { target })))
;;

let fill_command =
  Command.async
    ~summary:"Fill a form control by snapshot ref (eN) or CSS selector."
    (let%map_open.Command target = anon ("TARGET" %: string)
     and value = anon ("VALUE" %: string)
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug (Ixprobe_protocol.Request.Fill { target; value })))
;;

let upload_command =
  Command.async
    ~summary:"Attach one or more local files to an <input type=\"file\"> by ref or CSS selector."
    (let%map_open.Command target = anon ("TARGET" %: string)
     and files = anon (non_empty_sequence_as_list ("FILE" %: string))
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         let validated =
           List.fold_result files ~init:[] ~f:(fun acc raw ->
             let abs = resolve_absolute_path raw in
             match Or_error.try_with (fun () -> Core_unix.stat abs) with
             | Error _ ->
               Error ("FILE_NOT_FOUND", sprintf "Upload file does not exist: %s" abs)
             | Ok st ->
               if Poly.equal st.st_kind Core_unix.S_REG
               then Ok (abs :: acc)
               else
                 Error
                   ( "INVALID_FILE_PATH"
                   , sprintf "Upload path is not a regular file: %s" abs ))
           |> Result.map ~f:List.rev
         in
         match validated with
         | Error (code, message) ->
           fail ~domain:Ixprobe_core.Error_domain.Contract ~code ~message ()
         | Ok resolved_files ->
           send_or_fail
             ~slug
             (Ixprobe_protocol.Request.Upload { target; files = resolved_files })))
;;

let press_command =
  Command.async
    ~summary:"Dispatch a keyboard key press."
    (let%map_open.Command key = anon ("KEY" %: string)
     and target =
       flag "--target" (optional string) ~doc:"TARGET Optional ref or CSS selector to focus first"
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug (Ixprobe_protocol.Request.Press { key; target })))
;;

let scroll_command =
  Command.async
    ~summary:"Scroll the page or a target element."
    (let%map_open.Command x =
       flag "--x" (optional_with_default 0 int) ~doc:"INT Horizontal scroll delta"
     and y =
       flag "--y" (optional_with_default 600 int) ~doc:"INT Vertical scroll delta"
     and target =
       flag "--target" (optional string) ~doc:"TARGET Optional ref or CSS selector"
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug (Ixprobe_protocol.Request.Scroll { x; y; target })))
;;

let dialog_command =
  Command.async
    ~summary:"Accept or dismiss an open JavaScript dialog (alert/confirm/prompt/beforeunload)."
    (let%map_open.Command action = anon ("ACTION" %: string)
     and prompt_text =
       flag
         "--prompt-text"
         (optional string)
         ~doc:"TEXT Text to submit when accepting a JavaScript prompt()"
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         match String.lowercase (String.strip action) with
         | "accept" | "ok" ->
           send_or_fail
             ~slug
             (Ixprobe_protocol.Request.Dialog { accept = true; prompt_text })
         | "dismiss" | "cancel" ->
           send_or_fail
             ~slug
             (Ixprobe_protocol.Request.Dialog { accept = false; prompt_text = None })
         | other ->
           fail
             ~domain:Ixprobe_core.Error_domain.Contract
             ~code:"INVALID_DIALOG_ACTION"
             ~message:
               (sprintf "Invalid dialog action %S (expected \"accept\" or \"dismiss\")." other)
             ()))
;;

let tabs_command =
  Command.async
    ~summary:"List open browser tabs in the session with short IDs (t1, t2, ...)."
    (let%map_open.Command session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug Ixprobe_protocol.Request.Tabs))
;;

let tab_command =
  Command.async
    ~summary:"Switch to a tab (tN), open a new tab (`new [URL]`), or close a tab (`close [tN]`)."
    (let%map_open.Command action_or_id = anon ("TAB_OR_ACTION" %: string)
     and arg = anon (maybe ("ARG" %: string))
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         match String.lowercase (String.strip action_or_id) with
         | "new" ->
           send_or_fail ~slug (Ixprobe_protocol.Request.Tab_new { url = arg })
         | "close" ->
           send_or_fail ~slug (Ixprobe_protocol.Request.Tab_close { target = arg })
         | _ ->
           send_or_fail
             ~slug
             (Ixprobe_protocol.Request.Tab_switch { target = String.strip action_or_id })))
;;

let wait_command =
  Command.async
    ~summary:"Wait until DOM selector, text, disappearance, or URL conditions are satisfied."
    (let%map_open.Command selector =
       flag "--selector" (optional string) ~doc:"CSS Wait until CSS selector matches an element"
     and text =
       flag "--text" (optional string) ~doc:"TEXT Wait until visible page text includes TEXT"
     and gone =
       flag "--gone" (optional string) ~doc:"CSS Wait until CSS selector is removed or hidden"
     and url_contains =
       flag "--url-contains" (optional string) ~doc:"SUBSTR Wait until location.href includes SUBSTR"
     and timeout_ms =
       flag
         "--timeout-ms"
         (optional_with_default 15000 int)
         ~doc:"MS Maximum wait time in milliseconds (default 15000)"
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         if Option.is_none selector
            && Option.is_none text
            && Option.is_none gone
            && Option.is_none url_contains
         then
           fail
             ~domain:Ixprobe_core.Error_domain.Contract
             ~code:"MISSING_WAIT_CONDITION"
             ~message:"Specify at least one of --selector, --text, --gone, or --url-contains."
             ()
         else (
           let sock_timeout =
             Time_float.Span.of_ms (Float.of_int (Int.max 60000 (timeout_ms + 15000)))
           in
           send_or_fail
             ~timeout:sock_timeout
             ~slug
             (Ixprobe_protocol.Request.Wait
                { selector; text; gone; url_contains; timeout_ms }))))
;;

let frames_command =
  Command.async
    ~summary:"List frames (main + iframes) in the active tab with short IDs (main, f1, f2, ...)."
    (let%map_open.Command session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug Ixprobe_protocol.Request.Frames))
;;

let frame_command =
  Command.async
    ~summary:"Switch command context to a frame (`main` or `f1`, `f2`, ...)."
    (let%map_open.Command target = anon ("FRAME" %: string)
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug (Ixprobe_protocol.Request.Frame_switch { target })))
;;

let emulate_command =
  Command.async
    ~summary:"Emulate CSS media features (prefers-color-scheme, prefers-reduced-motion)."
    (let%map_open.Command color_scheme =
       flag
         "--color-scheme"
         (optional string)
         ~doc:"MODE Color scheme: dark | light | auto"
     and reduced_motion =
       flag
         "--reduced-motion"
         (optional string)
         ~doc:"MODE Reduced motion: reduce | no-preference | auto"
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         let validate ~allowed ~code ~label = function
           | None -> Ok None
           | Some raw ->
             let v = String.lowercase (String.strip raw) in
             if List.mem allowed v ~equal:String.equal
             then Ok (Some v)
             else
               Error
                 ( code
                 , sprintf
                     "Invalid %s %S (expected one of: %s)."
                     label
                     raw
                     (String.concat ~sep:", " allowed) )
         in
         match
           ( validate
               ~allowed:[ "dark"; "light"; "auto" ]
               ~code:"INVALID_COLOR_SCHEME"
               ~label:"--color-scheme"
               color_scheme
           , validate
               ~allowed:[ "reduce"; "no-preference"; "auto" ]
               ~code:"INVALID_REDUCED_MOTION"
               ~label:"--reduced-motion"
               reduced_motion )
         with
         | Error (code, message), _ | _, Error (code, message) ->
           fail ~domain:Ixprobe_core.Error_domain.Contract ~code ~message ()
         | Ok None, Ok None ->
           fail
             ~domain:Ixprobe_core.Error_domain.Contract
             ~code:"MISSING_EMULATE_FLAG"
             ~message:"Specify at least one of --color-scheme or --reduced-motion."
             ()
         | Ok cs, Ok rm ->
           send_or_fail
             ~slug
             (Ixprobe_protocol.Request.Emulate
                { color_scheme = cs; reduced_motion = rm })))
;;

let eval_command =
  Command.async
    ~summary:"Evaluate JavaScript in the page and return bounded JSON."
    (let%map_open.Command js = anon ("JS" %: string)
     and session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug (Ixprobe_protocol.Request.Eval { js })))
;;

let check_command =
  Command.async
    ~summary:"Run deterministic layout, overflow, occlusion, image, a11y, console, and network checks."
    (let%map_open.Command session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug Ixprobe_protocol.Request.Check))
;;

let console_command =
  Command.async
    ~summary:"List captured browser console and pageerror entries."
    (let%map_open.Command session = session_flag
     and level =
       flag
         "--level"
         (optional_with_default "all" string)
         ~doc:"LEVEL Filter: all | warn | error"
     and since_last =
       flag
         "--since-last"
         no_arg
         ~doc:"Show only entries since the previous console query"
     and limit =
       flag "--limit" (optional_with_default 50 int) ~doc:"INT Max entries (1-200)"
     in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail
           ~slug
           (Ixprobe_protocol.Request.Console { level; since_last; limit })))
;;

let network_command =
  Command.async
    ~summary:"List captured network requests or inspect a specific request/response body by ID."
    (let%map_open.Command session = session_flag
     and id =
       flag
         "--id"
         (optional string)
         ~doc:"ID Inspect full headers, request payload, and response body for request ID (e.g. n3)"
     and failed_only =
       flag "--failed" no_arg ~doc:"Show only failed (>=400 or transport error) requests"
     and since_last =
       flag
         "--since-last"
         no_arg
         ~doc:"Show only requests since the previous network query"
     and limit =
       flag "--limit" (optional_with_default 50 int) ~doc:"INT Max entries (1-200)"
     and out_path =
       flag
         "--out"
         (optional string)
         ~doc:"PATH Write the full raw response body of --id to PATH"
     and js =
       flag
         "--js"
         (optional string)
         ~doc:"EXPR Evaluate JS over the full response body of --id (variables: body, json, requestBody, status, mimeType)"
     in
     fun () ->
       with_slug session (fun slug ->
         if Option.is_none id && (Option.is_some out_path || Option.is_some js)
         then
           fail
             ~domain:Ixprobe_core.Error_domain.Contract
             ~code:"MISSING_NETWORK_ID"
             ~message:"--out and --js require --id <nN>."
             ()
         else (
           let out_path = Option.map out_path ~f:resolve_absolute_path in
           send_or_fail
             ~slug
             (Ixprobe_protocol.Request.Network
                { id; failed_only; since_last; limit; out_path; js }))))
;;

let downloads_command =
  Command.async
    ~summary:"List, wait for, copy, or cancel files downloaded during the session."
    (let%map_open.Command session = session_flag
     and id =
       flag
         "--id"
         ~aliases:[ "--guid" ]
         (optional string)
         ~doc:"ID Inspect, wait for, or copy a specific download by short id (d1) or Chrome guid"
     and cancel =
       flag
         "--cancel"
         (optional string)
         ~doc:"ID Cancel an in-progress download by short id (d1) or Chrome guid"
     and since_last =
       flag
         "--since-last"
         no_arg
         ~doc:"Show only downloads created or updated since the previous downloads query"
     and wait =
       flag
         "--wait"
         no_arg
         ~doc:"Wait for active (or incoming) downloads to finish before returning"
     and count =
       flag
         "--count"
         (optional_with_default 1 int)
         ~doc:"INT Minimum matching downloads when --wait is set without --id (default 1)"
     and timeout_ms =
       flag
         "--timeout-ms"
         (optional_with_default 15000 int)
         ~doc:"MS Maximum wait time when --wait is set (default 15000)"
     and limit =
       flag "--limit" (optional_with_default 50 int) ~doc:"INT Max entries (1-200)"
     and out_path =
       flag
         "--out"
         (optional string)
         ~doc:"PATH Copy target download (or all completed downloads when PATH is a directory)"
     in
     fun () ->
       with_slug session (fun slug ->
         if Option.is_some cancel
            && (Option.is_some id || Option.is_some out_path || wait)
         then
           fail
             ~domain:Ixprobe_core.Error_domain.Contract
             ~code:"CONFLICTING_DOWNLOAD_FLAGS"
             ~message:"--cancel cannot be combined with --id, --out, or --wait."
             ()
         else (
           let out_path = Option.map out_path ~f:resolve_absolute_path in
           let sock_timeout =
             Time_float.Span.of_ms (Float.of_int (Int.max 60000 (timeout_ms + 15000)))
           in
           send_or_fail
             ~timeout:sock_timeout
             ~slug
             (Ixprobe_protocol.Request.Downloads
                { id; cancel; since_last; wait; count; timeout_ms; limit; out_path }))))
;;

let screenshot_command =
  Command.async
    ~summary:"Capture a PNG screenshot to disk and return its path and SHA-256."
    (let%map_open.Command session = session_flag
     and out_path = flag "--out" (optional string) ~doc:"PATH Output PNG path"
     and full_page =
       flag "--full-page" no_arg ~doc:"Capture beyond the current viewport"
     and selector =
       flag "--selector" (optional string) ~doc:"TARGET Capture a specific ref or CSS selector"
     and annotate =
       flag "--annotate" no_arg ~doc:"Overlay numbered snapshot ref badges before capture"
     in
     fun () ->
       with_slug session (fun slug ->
         let out_path = Option.map out_path ~f:resolve_absolute_path in
         send_or_fail
           ~slug
           (Ixprobe_protocol.Request.Screenshot
              { out_path; full_page; selector; annotate })))
;;

let render_command =
  Command.async
    ~summary:
      "Render a web page into DOM HTML, raw response HTML, and metadata JSON."
    (let%map_open.Command url = anon ("URL" %: string)
     and rendered_dom =
       flag
         "--rendered-dom"
         (required string)
         ~doc:"PATH Output path for rendered DOM HTML"
     and raw_response =
       flag
         "--raw-response"
         (optional string)
         ~doc:"PATH Optional output path for raw initial HTML response"
     and metadata =
       flag
         "--metadata"
         (required string)
         ~doc:"PATH Output path for browser metadata JSON"
     and session =
       flag
         "--session"
         (optional string)
         ~doc:"SLUG Optional persistent session (omit for clean ephemeral context)"
     and headed =
       flag
         "--headed"
         no_arg
         ~doc:"Render in a visible browser window (useful for bot-sensitive sites)"
     and public_only =
       flag
         "--public-only"
         no_arg
         ~doc:"Enforce public HTTP/HTTPS SSRF guard on URL, redirects, and subresources"
     and block_media =
       flag
         "--block-media"
         no_arg
         ~doc:"Block Image, Font, and Media subresources"
     and max_requests =
       flag
         "--max-requests"
         (optional_with_default 300 int)
         ~doc:"INT Maximum network requests per render (default 300)"
     and max_artifact_bytes =
       flag
         "--max-artifact-bytes"
         (optional_with_default (20 * 1024 * 1024) int)
         ~doc:"BYTES Maximum output artifact size (default 20 MiB)"
     and wait_ms =
       flag
         "--wait-ms"
         (optional_with_default 8000 int)
         ~doc:"MS Maximum settle wait after navigation (default 8000)"
     and cdp =
       flag
         "--cdp"
         (optional string)
         ~doc:"URL Attach to existing Chrome CDP endpoint"
     and browser_bin =
       flag
         "--browser-bin"
         (optional string)
         ~doc:"PATH Explicit Chrome/Chromium/Brave executable"
     and idle_timeout =
       flag
         "--idle-timeout"
         (optional_with_default 900 int)
         ~doc:"SEC Session idle timeout when --session is used"
     in
     fun () ->
       let rendered_dom_path = resolve_absolute_path rendered_dom in
       let raw_response_path = Option.map raw_response ~f:resolve_absolute_path in
       let metadata_path = resolve_absolute_path metadata in
       let session_opts : Ixprobe_protocol.Request.session_opts =
         { ephemeral = Option.is_none session
         ; profile_dir = None
         ; cdp_endpoint = cdp
         ; browser_bin
         ; idle_timeout_sec = idle_timeout
         }
       in
       let req =
         Ixprobe_protocol.Request.Render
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
           ; session_opts = Some session_opts
           }
       in
       match session with
       | Some raw_slug ->
         with_slug raw_slug (fun slug ->
           if%bind host_alive ()
           then send_or_fail ~slug req
           else (
             match%bind
               ensure_daemon
                 ~slug
                 ~ephemeral:false
                 ~profile_dir:None
                 ~cdp
                 ~browser_bin
                 ~headed
                 ~viewport:{ width = 1440; height = 900 }
                 ~idle_timeout
                 ()
             with
             | Error (domain, code, message, next) -> fail ?next ~domain ~code ~message ()
             | Ok () -> send_or_fail ~slug req))
       | None ->
         if%bind host_alive ()
         then
           Ixprobe_daemon.send_host_request ~timeout:(Time_float.Span.of_sec 120.) req
           >>= handle_daemon_reply ~slug_s:"ephemeral"
         else (
           let%bind envelope =
             Ixprobe_daemon.render_ephemeral_browser
               ?cdp_endpoint:cdp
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
           print_envelope_and_exit envelope))
;;

let status_command =
  Command.async
    ~summary:"Show active session status."
    (let%map_open.Command session = session_flag in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail ~slug Ixprobe_protocol.Request.Status))
;;

let close_command =
  Command.async
    ~summary:"Close the session browser and stop its daemon."
    (let%map_open.Command session = session_flag
     and shutdown =
       flag
         "--shutdown"
         no_arg
         ~doc:"Also stop a persistent host daemon started with `ixprobe serve`"
     in
     fun () ->
       with_slug session (fun slug ->
         let slug_s = Ixprobe_core.Slug.to_string slug in
         let req = Ixprobe_protocol.Request.Close { shutdown } in
         if%bind host_alive ()
         then
           Ixprobe_daemon.send_host_request ~session:slug_s req
           >>= handle_daemon_reply ~slug_s
         else (
           match%bind Ixprobe_daemon.send_request ~slug req with
           | Ok line ->
             (match Or_error.try_with (fun () -> Yojson.Safe.from_string line) with
              | Ok json ->
                let kept_alive =
                  match json with
                  | `Assoc fields ->
                    (match List.Assoc.find fields "result" ~equal:String.equal with
                     | Some (`Assoc rf) ->
                       (match List.Assoc.find rf "daemon_kept_alive" ~equal:String.equal with
                        | Some (`Bool true) -> true
                        | _ -> false)
                     | _ -> false)
                  | _ -> false
                in
                let%bind () =
                  if kept_alive
                  then return ()
                  else
                    Ixprobe_daemon.wait_lock_free
                      ~lock_path:(Ixprobe_daemon.Paths.lock_path ~slug)
                      ()
                in
                print_envelope_and_exit json
              | Error _ ->
                fail
                  ~domain:Ixprobe_core.Error_domain.Protocol
                  ~code:"INVALID_DAEMON_RESPONSE"
                  ~message:"Daemon returned invalid JSON."
                  ())
           | (Error _ as err) -> handle_daemon_reply ~slug_s err)))
;;

let daemon_command =
  Command.async
    ~summary:"Internal per-session daemon."
    (let%map_open.Command session = session_flag
     and ephemeral = flag "--ephemeral" no_arg ~doc:"Ephemeral profile"
     and profile_dir = flag "--profile-dir" (optional string) ~doc:"Explicit profile"
     and cdp = flag "--cdp" (optional string) ~doc:"External CDP endpoint"
     and browser_bin = flag "--browser-bin" (optional string) ~doc:"Browser binary"
     and headed = flag "--headed" no_arg ~doc:"Start headed"
     and stay_alive =
       flag
         "--stay-alive"
         no_arg
         ~doc:"Keep socket alive after `ixprobe close` (for host-side daemons)"
     and viewport_raw =
       flag "--viewport" (optional_with_default "1280x800" string) ~doc:"Viewport"
     and idle_timeout =
       flag "--idle-timeout" (optional_with_default 900 int) ~doc:"Idle timeout"
     in
     fun () ->
       with_slug session (fun slug ->
       let profile_mode =
         if ephemeral
         then Ixprobe_daemon.Config.Ephemeral
         else (
           match profile_dir with
           | Some p -> Ixprobe_daemon.Config.Explicit p
           | None -> Ixprobe_daemon.Config.Persistent)
       in
       let viewport =
         Ixprobe_core.Viewport.parse viewport_raw
         |> Result.ok
         |> Option.value ~default:Ixprobe_core.Viewport.default
       in
       Ixprobe_daemon.run_daemon
         { slug
         ; profile_mode
         ; cdp_endpoint = cdp
         ; browser_bin
         ; initial_headed = headed
         ; viewport
         ; idle_timeout_sec = idle_timeout
         ; stay_alive
         }))
;;

let host_daemon_command =
  Command.async
    ~summary:"Internal multi-session host daemon."
    (let%map_open.Command cdp = flag "--cdp" (optional string) ~doc:"Default CDP endpoint"
     and browser_bin = flag "--browser-bin" (optional string) ~doc:"Default browser binary"
     and headed = flag "--headed" no_arg ~doc:"Default headed mode"
     and viewport_raw =
       flag "--viewport" (optional_with_default "1280x800" string) ~doc:"Default viewport"
     and idle_timeout =
       flag
         "--idle-timeout"
         (optional_with_default 900 int)
         ~doc:"Per-session browser idle timeout in seconds"
     and render_idle_timeout =
       flag
         "--render-idle-timeout"
         (optional_with_default 180 int)
         ~doc:"Warm ephemeral render browser idle timeout in seconds (0 disables)"
     in
     fun () ->
       let viewport =
         Ixprobe_core.Viewport.parse viewport_raw
         |> Result.ok
         |> Option.value ~default:Ixprobe_core.Viewport.default
       in
       Ixprobe_daemon.run_host_daemon
         { cdp_endpoint = cdp
         ; browser_bin
         ; default_headed = headed
         ; default_viewport = viewport
         ; default_session_idle_sec = idle_timeout
         ; render_idle_sec = render_idle_timeout
         })
;;

let serve_command =
  Command.async
    ~summary:
      "Manage the multi-session host daemon (serves all --session names for sandboxed clients)."
    (let%map_open.Command stop =
       flag "--stop" no_arg ~doc:"Stop the running host daemon and all active browsers"
     and status =
       flag "--status" no_arg ~doc:"Show host daemon status and active sessions"
     and cdp = flag "--cdp" (optional string) ~doc:"Default CDP endpoint"
     and browser_bin = flag "--browser-bin" (optional string) ~doc:"Explicit browser binary"
     and headed = flag "--headed" no_arg ~doc:"Start browsers headed by default"
     and viewport_raw =
       flag "--viewport" (optional_with_default "1280x800" string) ~doc:"Default viewport"
     and idle_timeout =
       flag
         "--idle-timeout"
         (optional_with_default 900 int)
         ~doc:"SEC Per-session browser idle timeout in seconds (0 disables, default 900)"
     and render_idle_timeout =
       flag
         "--render-idle-timeout"
         (optional_with_default 180 int)
         ~doc:"SEC Warm ephemeral render browser idle timeout in seconds (0 disables, default 180)"
     and foreground =
       flag
         "--foreground"
         no_arg
         ~doc:"Run host daemon in the foreground instead of detaching"
     in
     fun () ->
       if stop && status
       then
         fail
           ~domain:Ixprobe_core.Error_domain.Contract
           ~code:"CONFLICTING_SERVE_FLAGS"
           ~message:"Specify at most one of --stop and --status."
           ()
       else if stop
       then (
         match%bind Ixprobe_daemon.send_host_request Ixprobe_protocol.Request.Host_shutdown with
         | Ok line ->
           (match Or_error.try_with (fun () -> Yojson.Safe.from_string line) with
            | Ok json ->
              let%bind () =
                Ixprobe_daemon.wait_lock_free
                  ~lock_path:(Ixprobe_daemon.Paths.host_lock_path ())
                  ()
              in
              print_envelope_and_exit json
            | Error _ ->
              fail
                ~domain:Ixprobe_core.Error_domain.Protocol
                ~code:"INVALID_DAEMON_RESPONSE"
                ~message:"Host daemon returned invalid JSON."
                ())
         | Error `Timeout ->
           fail
             ~domain:Ixprobe_core.Error_domain.Timeout
             ~code:"DAEMON_TIMEOUT"
             ~message:"Timed out waiting for host daemon shutdown."
             ()
         | Error (`Connect _) ->
           fail
             ~next:"ixprobe serve"
             ~domain:Ixprobe_core.Error_domain.Contract
             ~code:"HOST_NOT_RUNNING"
             ~message:"Host daemon is not running."
             ())
       else if status
       then (
         match%bind Ixprobe_daemon.send_host_request Ixprobe_protocol.Request.Host_status with
         | Ok line ->
           (match Or_error.try_with (fun () -> Yojson.Safe.from_string line) with
            | Ok json -> print_envelope_and_exit json
            | Error _ ->
              fail
                ~domain:Ixprobe_core.Error_domain.Protocol
                ~code:"INVALID_DAEMON_RESPONSE"
                ~message:"Host daemon returned invalid JSON."
                ())
         | Error `Timeout ->
           fail
             ~domain:Ixprobe_core.Error_domain.Timeout
             ~code:"DAEMON_TIMEOUT"
             ~message:"Timed out waiting for host daemon status."
             ()
         | Error (`Connect _) ->
           fail
             ~next:"ixprobe serve"
             ~domain:Ixprobe_core.Error_domain.Contract
             ~code:"HOST_NOT_RUNNING"
             ~message:"Host daemon is not running."
             ())
       else (
         match Ixprobe_core.Viewport.parse viewport_raw with
         | Error msg ->
           fail
             ~domain:Ixprobe_core.Error_domain.Contract
             ~code:"INVALID_VIEWPORT"
             ~message:msg
             ()
         | Ok viewport ->
           if foreground
           then
             Ixprobe_daemon.run_host_daemon
               { cdp_endpoint = cdp
               ; browser_bin
               ; default_headed = headed
               ; default_viewport = viewport
               ; default_session_idle_sec = idle_timeout
               ; render_idle_sec = render_idle_timeout
               }
           else (
             match%bind
               ensure_host_daemon
                 ~cdp
                 ~browser_bin
                 ~headed
                 ~viewport
                 ~idle_timeout
                 ~render_idle_timeout
                 ()
             with
             | Error (domain, code, message, next) -> fail ?next ~domain ~code ~message ()
             | Ok () ->
               print_envelope_and_exit
                 (Ixprobe_core.Envelope.success
                    ~result:
                      (`Assoc
                        [ "host", `Bool true
                        ; "socket", `String (Ixprobe_daemon.Paths.host_socket_path ())
                        ; "stay_alive", `Bool true
                        ])
                    ()))))
;;

let command =
  Command.group
    ~summary:"CDP-backed browser inspection and UI verification CLI for AI agents."
    [ "about", about_command
    ; "open", open_command
    ; "reload", reload_command
    ; "resize", resize_command
    ; "handoff", handoff_command
    ; "resume", resume_command
    ; "snapshot", snapshot_command
    ; "inspect", inspect_command
    ; "click", click_command
    ; "hover", hover_command
    ; "fill", fill_command
    ; "upload", upload_command
    ; "press", press_command
    ; "scroll", scroll_command
    ; "wait", wait_command
    ; "dialog", dialog_command
    ; "tabs", tabs_command
    ; "tab", tab_command
    ; "frames", frames_command
    ; "frame", frame_command
    ; "emulate", emulate_command
    ; "eval", eval_command
    ; "check", check_command
    ; "console", console_command
    ; "network", network_command
    ; "downloads", downloads_command
    ; "screenshot", screenshot_command
    ; "render", render_command
    ; "status", status_command
    ; "close", close_command
    ; "serve", serve_command
    ; "host-serve", host_daemon_command
    ; "daemon-serve", daemon_command
    ]
;;

let () = Command_unix.run ~version command
