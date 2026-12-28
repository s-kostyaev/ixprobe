open! Core

let%expect_test "RFC 6455 Sec-WebSocket-Accept vector" =
  let accept =
    Ixprobe_core.Websocket.accept_key ~client_key:"dGhlIHNhbXBsZSBub25jZQ=="
  in
  print_endline accept;
  [%expect {| s3pPLMBiTxaQ9kYGzzhZRbK+xOo= |}]
;;

let%expect_test "Base64 roundtrip" =
  let sample = "ixprobe: \x00\x01\xff binary & text!" in
  let enc = Ixprobe_core.Base64.encode sample in
  let dec = Ixprobe_core.Base64.decode enc |> Result.ok_or_failwith in
  printf "%b %s\n" (String.equal sample dec) enc;
  [%expect {| true aXhwcm9iZTogAAH/IGJpbmFyeSAmIHRleHQh |}]
;;

let%expect_test "WebSocket frame encode/decode masked and medium length" =
  let payload = String.make 300 'a' in
  let raw =
    Ixprobe_core.Websocket.encode_frame
      ~mask:"\x12\x34\x56\x78"
      ~opcode:Text
      payload
  in
  (match Ixprobe_core.Websocket.decode_one raw with
   | Ok (`Frame (frame, rest)) ->
     printf
       "fin=%b len=%d eq=%b rest=%d\n"
       frame.fin
       (String.length frame.payload)
       (String.equal frame.payload payload)
       (String.length rest)
   | _ -> print_endline "unexpected");
  [%expect {| fin=true len=300 eq=true rest=0 |}]
;;

let%expect_test "Slug and Viewport validation" =
  let show_slug s =
    match Ixprobe_core.Slug.of_string s with
    | Ok v -> "ok:" ^ Ixprobe_core.Slug.to_string v
    | Error _ -> "err"
  in
  printf
    "%s %s %s %s\n"
    (show_slug "default")
    (show_slug "my-app-2")
    (show_slug "Bad_Slug")
    (show_slug "a--b");
  let show_vp s =
    match Ixprobe_core.Viewport.parse s with
    | Ok { width; height } -> sprintf "%dx%d" width height
    | Error _ -> "err"
  in
  printf
    "%s %s %s %s\n"
    (show_vp "desktop")
    (show_vp "mobile")
    (show_vp "1440x900")
    (show_vp "50x50");
  [%expect {|
    ok:default ok:my-app-2 err err
    1280x800 375x812 1440x900 err |}]
;;

let%expect_test "A11y tree compression assigns refs and skips ignored wrappers" =
  let ax =
    Yojson.Safe.from_string
      {|
      [
        {"nodeId":"1","ignored":false,"role":{"value":"RootWebArea"},"name":{"value":"App"},"childIds":["2","3"]},
        {"nodeId":"2","ignored":true,"role":{"value":"generic"},"childIds":["4"]},
        {"nodeId":"4","ignored":false,"role":{"value":"heading"},"name":{"value":"Welcome"},"backendDOMNodeId":10,"properties":[{"name":"level","value":{"value":1}}],"childIds":[]},
        {"nodeId":"3","ignored":false,"role":{"value":"button"},"name":{"value":"Sign in"},"backendDOMNodeId":20,"childIds":["5"]},
        {"nodeId":"5","ignored":false,"role":{"value":"StaticText"},"name":{"value":"Sign in"},"childIds":[]}
      ]
      |}
  in
  let snap = Ixprobe_core.A11y.compress ax in
  print_endline snap.outline;
  printf "refs=%d truncated=%b\n" (List.length snap.refs) snap.truncated;
  [%expect {|
    - heading "Welcome" [ref=e1] [level=1]
    - button "Sign in" [ref=e2]
    refs=2 truncated=false |}]
;;

let%expect_test "A11y tree compression preserves UTF-8 and escapes quotes" =
  let ax =
    Yojson.Safe.from_string
      {|
      [
        {"nodeId":"1","ignored":false,"role":{"value":"RootWebArea"},"name":{"value":"App"},"childIds":["2","3"]},
        {"nodeId":"2","ignored":false,"role":{"value":"link"},"name":{"value":"Привет — мир • © ⚡ \"ok\""},"backendDOMNodeId":30,"childIds":[]},
        {"nodeId":"3","ignored":false,"role":{"value":"textbox"},"name":{"value":"Поиск"},"value":{"value":"тест\\1"},"backendDOMNodeId":31,"childIds":[]}
      ]
      |}
  in
  let snap = Ixprobe_core.A11y.compress ~interactive_only:true ax in
  print_endline snap.outline;
  [%expect {|
    - link "Привет — мир • © ⚡ \"ok\"" [ref=e1]
    - textbox "Поиск" [ref=e2]: "тест\\1" |}]
;;

let%expect_test "Protocol request JSON roundtrip" =
  let reqs =
    [ Ixprobe_protocol.Request.Open
        { url = "http://localhost:5173"
        ; viewport = Some { width = 1280; height = 800 }
        ; headed = Some true
        ; session_opts = None
        }
    ; Handoff
        { url = Some "https://app.test/login"
        ; reason = Some "SSO"
        ; session_opts = None
        }
    ; Resume { headless = true }
    ; Click { target = "e2" }
    ; Dialog { accept = true; prompt_text = Some "Ada" }
    ; Tabs
    ; Tab_switch { target = "t2" }
    ; Tab_new { url = Some "https://example.com" }
    ; Tab_close { target = Some "t2" }
    ; Hover { target = "e2" }
    ; Wait
        { selector = Some ".toast"
        ; text = Some "Saved"
        ; gone = Some ".spinner"
        ; url_contains = Some "/app"
        ; timeout_ms = 5000
        }
    ; Frames
    ; Frame_switch { target = "f1" }
    ; Emulate
        { color_scheme = Some "dark"
        ; reduced_motion = Some "reduce"
        }
    ; Network
        { id = Some "n3"
        ; failed_only = false
        ; since_last = false
        ; limit = 50
        ; out_path = Some "/tmp/resp.json"
        ; js = Some "json.error"
        }
    ; Upload { target = "#file-input"; files = [ "/tmp/a.txt"; "/tmp/b.txt" ] }
    ; Downloads
        { id = Some "d1"
        ; cancel = None
        ; since_last = true
        ; wait = true
        ; count = 2
        ; timeout_ms = 5000
        ; limit = 20
        ; out_path = Some "/tmp/out.csv"
        }
    ; Downloads
        { id = None
        ; cancel = Some "d2"
        ; since_last = false
        ; wait = false
        ; count = 1
        ; timeout_ms = 15000
        ; limit = 50
        ; out_path = None
        }
    ; Screenshot
        { out_path = None
        ; full_page = true
        ; selector = Some "e1"
        ; annotate = true
        }
    ; Close { shutdown = true }
    ; Host_status
    ; Host_shutdown
    ]
  in
  List.iter reqs ~f:(fun r ->
    let json = Ixprobe_protocol.Request.to_yojson ~session:"demo" r in
    match Ixprobe_protocol.Request.of_yojson_envelope json with
    | Ok (Some "demo", _) -> print_endline "ok"
    | Ok _ -> print_endline "bad-session"
    | Error e -> printf "err: %s\n" e);
  [%expect {|
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    ok |}]
;;

let%expect_test "Public_host blocks private, loopback, metadata, and alternate IP literals" =
  let cases =
    [ "127.0.0.1"
    ; "127.1"
    ; "0x7f000001"
    ; "10.0.0.1"
    ; "172.16.0.5"
    ; "192.168.1.1"
    ; "169.254.169.254"
    ; "100.64.0.1"
    ; "::1"
    ; "fe80::1"
    ; "fc00::1"
    ; "::ffff:127.0.0.1"
    ; "2001:db8::1"
    ; "8.8.8.8"
    ; "2606:4700:4700::1111"
    ]
  in
  List.iter cases ~f:(fun ip ->
    printf "%-22s -> %b\n" ip (Ixprobe_core.Public_host.is_public_ip ip));
  [%expect {|
    127.0.0.1              -> false
    127.1                  -> false
    0x7f000001             -> false
    10.0.0.1               -> false
    172.16.0.5             -> false
    192.168.1.1            -> false
    169.254.169.254        -> false
    100.64.0.1             -> false
    ::1                    -> false
    fe80::1                -> false
    fc00::1                -> false
    ::ffff:127.0.0.1       -> false
    2001:db8::1            -> false
    8.8.8.8                -> true
    2606:4700:4700::1111   -> true |}]
;;

let%expect_test "Page_classifier classifies status codes and page gates" =
  let long_body = String.make 260 'a' in
  printf "%s\n" (Ixprobe_core.Page_classifier.classify ~status:401 long_body);
  printf "%s\n" (Ixprobe_core.Page_classifier.classify ~status:403 long_body);
  printf "%s\n" (Ixprobe_core.Page_classifier.classify ~status:200 "Please verify you are human");
  printf "%s\n" (Ixprobe_core.Page_classifier.classify ~status:200 "Sign in to continue");
  printf "%s\n" (Ixprobe_core.Page_classifier.classify ~status:200 "Subscribe to read the full article");
  printf "%s\n" (Ixprobe_core.Page_classifier.classify ~status:200 "short");
  printf "%s\n" (Ixprobe_core.Page_classifier.classify ~status:200 long_body);
  [%expect {|
    login-wall
    bot-challenge
    bot-challenge
    login-wall
    paywall
    empty
    content |}]
;;

let%expect_test "Filename_util sanitizes and suffixes download filenames safely" =
  let s = Ixprobe_core.Filename_util.sanitize ~fallback:"dl-1" in
  printf "%s\n" (s "../../etc/passwd");
  printf "%s\n" (s "C:\\temp\\report 2026.csv");
  printf "%s\n" (s "...hidden.txt");
  printf "%s\n" (s "..");
  printf "%s\n" (Ixprobe_core.Filename_util.with_suffix "report.csv" ~n:1);
  printf "%s\n" (Ixprobe_core.Filename_util.with_suffix "report.csv" ~n:2);
  printf "%s\n" (Ixprobe_core.Filename_util.with_suffix "README" ~n:3);
  [%expect {|
    passwd
    report 2026.csv
    hidden.txt
    dl-1
    report.csv
    report-2.csv
    README-3 |}]
;;
