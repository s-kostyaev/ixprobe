open! Core
open! Async

let version = "0.1.0"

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
        sprintf
          "Set IXPROBE_STATE_DIR=<writable-dir> or start a host daemon outside \
           the sandbox: ixprobe serve --session %s"
          slug_s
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
               sprintf
                 "If running inside a sandbox (e.g. srt), start the host daemon \
                  outside the sandbox: ixprobe serve --session %s"
                 slug_s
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

let send_or_fail ~slug req =
  let slug_s = Ixprobe_core.Slug.to_string slug in
  match%bind Ixprobe_daemon.send_request ~slug req with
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
           (match%bind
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
            | Ok () ->
              send_or_fail
                ~slug
                (Ixprobe_protocol.Request.Open { url; viewport; headed = headed_opt })))))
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
       | Ok () ->
         send_or_fail ~slug (Ixprobe_protocol.Request.Handoff { url; reason })))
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
    ~summary:"List captured network requests and failures."
    (let%map_open.Command session = session_flag
     and failed_only =
       flag "--failed" no_arg ~doc:"Show only failed (>=400 or transport error) requests"
     and since_last =
       flag
         "--since-last"
         no_arg
         ~doc:"Show only requests since the previous network query"
     and limit =
       flag "--limit" (optional_with_default 50 int) ~doc:"INT Max entries (1-200)"
     in
     fun () ->
       with_slug session (fun slug ->
         send_or_fail
           ~slug
           (Ixprobe_protocol.Request.Network { failed_only; since_last; limit })))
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
         send_or_fail ~slug (Ixprobe_protocol.Request.Close { shutdown })))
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

let serve_command =
  Command.async
    ~summary:
      "Start a persistent host-side session daemon (for sandboxed clients like srt)."
    (let%map_open.Command session = session_flag
     and ephemeral = flag "--ephemeral" no_arg ~doc:"Use a clean throwaway profile"
     and profile_dir = flag "--profile-dir" (optional string) ~doc:"Explicit Chrome profile"
     and cdp = flag "--cdp" (optional string) ~doc:"Attach to existing Chrome CDP endpoint"
     and browser_bin = flag "--browser-bin" (optional string) ~doc:"Explicit browser binary"
     and headed = flag "--headed" no_arg ~doc:"Start browser headed by default"
     and viewport_raw =
       flag "--viewport" (optional_with_default "1280x800" string) ~doc:"Default viewport"
     and idle_timeout =
       flag
         "--idle-timeout"
         (optional_with_default 0 int)
         ~doc:"SEC Idle shutdown timeout in seconds (default 0 = never)"
     and foreground =
       flag
         "--foreground"
         no_arg
         ~doc:"Run daemon in the foreground instead of detaching"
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
           then (
             let profile_mode =
               if ephemeral
               then Ixprobe_daemon.Config.Ephemeral
               else (
                 match profile_dir with
                 | Some p -> Ixprobe_daemon.Config.Explicit (resolve_absolute_path p)
                 | None -> Ixprobe_daemon.Config.Persistent)
             in
             Ixprobe_daemon.run_daemon
               { slug
               ; profile_mode
               ; cdp_endpoint = cdp
               ; browser_bin
               ; initial_headed = headed
               ; viewport
               ; idle_timeout_sec = idle_timeout
               ; stay_alive = true
               })
           else (
             match%bind
               ensure_daemon
                 ~slug
                 ~ephemeral
                 ~profile_dir
                 ~cdp
                 ~browser_bin
                 ~headed
                 ~viewport
                 ~idle_timeout
                 ~stay_alive:true
                 ()
             with
             | Error (domain, code, message, next) -> fail ?next ~domain ~code ~message ()
             | Ok () ->
               print_envelope_and_exit
                 (Ixprobe_core.Envelope.success
                    ~result:
                      (`Assoc
                        [ "session", `String (Ixprobe_core.Slug.to_string slug)
                        ; "socket", `String (Ixprobe_daemon.Paths.socket_path ~slug)
                        ; "stay_alive", `Bool true
                        ])
                    ())))) )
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
    ; "fill", fill_command
    ; "press", press_command
    ; "scroll", scroll_command
    ; "eval", eval_command
    ; "check", check_command
    ; "console", console_command
    ; "network", network_command
    ; "screenshot", screenshot_command
    ; "status", status_command
    ; "close", close_command
    ; "serve", serve_command
    ; "daemon-serve", daemon_command
    ]
;;

let () = Command_unix.run ~version command
