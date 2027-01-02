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

let%expect_test "User_agent builds OS-appropriate frozen UA and matching CDP metadata" =
  let cases =
    [ "macos-arm64", "Unix", "Darwin", "arm64", "HeadlessChrome/136.0.7103.93"
    ; "macos-x86_64", "Unix", "Darwin", "x86_64", "Chrome/136.0.7103.93"
    ; "linux-x86_64", "Unix", "Linux", "x86_64", "HeadlessChrome/135.0.7049.52"
    ; "linux-arm64", "Unix", "Linux", "aarch64", "Chromium/135.0.7049.52"
    ; "linux-arm32", "Unix", "Linux", "armv7l", "Chromium/135.0.7049.52"
    ; "win-x86_64", "Win32", "", "AMD64", "Chrome"
    ; "cygwin-x86_64", "Cygwin", "CYGWIN_NT-10.0", "x86_64", "Chrome/136.0.0.0"
    ]
  in
  List.iter cases ~f:(fun (label, os_type, sysname, machine, version) ->
    let platform =
      Ixprobe_core.User_agent.platform_of_uname ~os_type ~sysname ~machine
    in
    let ov =
      Ixprobe_core.User_agent.build_override ~platform ~chromium_version:version ()
    in
    let serialized = Yojson.Safe.to_string ov.cdp_params in
    let has_headless =
      String.is_substring (String.lowercase serialized) ~substring:"headless"
    in
    printf "%s | headless=%b | nav=%s\n" label has_headless ov.navigator_platform;
    printf "  ua=%s\n" ov.user_agent;
    printf "  meta=%s\n" (Yojson.Safe.to_string ov.metadata));
  [%expect {|
    macos-arm64 | headless=false | nav=MacIntel
      ua=Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/136.0.0.0 Safari/537.36
      meta={"brands":[{"brand":"Chromium","version":"136"},{"brand":"Not(A:Brand","version":"99"},{"brand":"Google Chrome","version":"136"}],"fullVersionList":[{"brand":"Chromium","version":"136.0.7103.93"},{"brand":"Not(A:Brand","version":"99.0.0.0"},{"brand":"Google Chrome","version":"136.0.7103.93"}],"platform":"macOS","platformVersion":"15.0.0","architecture":"arm","bitness":"64","model":"","mobile":false,"wow64":false}
    macos-x86_64 | headless=false | nav=MacIntel
      ua=Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/136.0.0.0 Safari/537.36
      meta={"brands":[{"brand":"Chromium","version":"136"},{"brand":"Not(A:Brand","version":"99"},{"brand":"Google Chrome","version":"136"}],"fullVersionList":[{"brand":"Chromium","version":"136.0.7103.93"},{"brand":"Not(A:Brand","version":"99.0.0.0"},{"brand":"Google Chrome","version":"136.0.7103.93"}],"platform":"macOS","platformVersion":"15.0.0","architecture":"x86","bitness":"64","model":"","mobile":false,"wow64":false}
    linux-x86_64 | headless=false | nav=Linux x86_64
      ua=Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/135.0.0.0 Safari/537.36
      meta={"brands":[{"brand":"Chromium","version":"135"},{"brand":"Not(A:Brand","version":"99"},{"brand":"Google Chrome","version":"135"}],"fullVersionList":[{"brand":"Chromium","version":"135.0.7049.52"},{"brand":"Not(A:Brand","version":"99.0.0.0"},{"brand":"Google Chrome","version":"135.0.7049.52"}],"platform":"Linux","platformVersion":"6.5.0","architecture":"x86","bitness":"64","model":"","mobile":false,"wow64":false}
    linux-arm64 | headless=false | nav=Linux aarch64
      ua=Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/135.0.0.0 Safari/537.36
      meta={"brands":[{"brand":"Chromium","version":"135"},{"brand":"Not(A:Brand","version":"99"},{"brand":"Google Chrome","version":"135"}],"fullVersionList":[{"brand":"Chromium","version":"135.0.7049.52"},{"brand":"Not(A:Brand","version":"99.0.0.0"},{"brand":"Google Chrome","version":"135.0.7049.52"}],"platform":"Linux","platformVersion":"6.5.0","architecture":"arm","bitness":"64","model":"","mobile":false,"wow64":false}
    linux-arm32 | headless=false | nav=Linux armv7l
      ua=Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/135.0.0.0 Safari/537.36
      meta={"brands":[{"brand":"Chromium","version":"135"},{"brand":"Not(A:Brand","version":"99"},{"brand":"Google Chrome","version":"135"}],"fullVersionList":[{"brand":"Chromium","version":"135.0.7049.52"},{"brand":"Not(A:Brand","version":"99.0.0.0"},{"brand":"Google Chrome","version":"135.0.7049.52"}],"platform":"Linux","platformVersion":"6.5.0","architecture":"arm","bitness":"32","model":"","mobile":false,"wow64":false}
    win-x86_64 | headless=false | nav=Win32
      ua=Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/136.0.0.0 Safari/537.36
      meta={"brands":[{"brand":"Chromium","version":"136"},{"brand":"Not(A:Brand","version":"99"},{"brand":"Google Chrome","version":"136"}],"fullVersionList":[{"brand":"Chromium","version":"136.0.0.0"},{"brand":"Not(A:Brand","version":"99.0.0.0"},{"brand":"Google Chrome","version":"136.0.0.0"}],"platform":"Windows","platformVersion":"15.0.0","architecture":"x86","bitness":"64","model":"","mobile":false,"wow64":false}
    cygwin-x86_64 | headless=false | nav=Win32
      ua=Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/136.0.0.0 Safari/537.36
      meta={"brands":[{"brand":"Chromium","version":"136"},{"brand":"Not(A:Brand","version":"99"},{"brand":"Google Chrome","version":"136"}],"fullVersionList":[{"brand":"Chromium","version":"136.0.0.0"},{"brand":"Not(A:Brand","version":"99.0.0.0"},{"brand":"Google Chrome","version":"136.0.0.0"}],"platform":"Windows","platformVersion":"15.0.0","architecture":"x86","bitness":"64","model":"","mobile":false,"wow64":false} |}]
;;

let%expect_test "User_agent optionally includes acceptLanguage in CDP params" =
  let platform =
    Ixprobe_core.User_agent.platform_of_uname
      ~os_type:"Unix"
      ~sysname:"Darwin"
      ~machine:"arm64"
  in
  let without_lang =
    Ixprobe_core.User_agent.build_override
      ~platform
      ~chromium_version:"Chrome/136.0.0.0"
      ()
  in
  let with_lang =
    Ixprobe_core.User_agent.build_override
      ~accept_language:"en-US,en"
      ~platform
      ~chromium_version:"Chrome/136.0.0.0"
      ()
  in
  let get_lang = function
    | `Assoc fields ->
      (match List.Assoc.find fields "acceptLanguage" ~equal:String.equal with
       | Some (`String s) -> s
       | _ -> "none")
    | _ -> "none"
  in
  printf "without=%s with=%s\n" (get_lang without_lang.cdp_params) (get_lang with_lang.cdp_params);
  [%expect {| without=none with=en-US,en |}]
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

let%expect_test "Page_classifier detects login redirects without false-positiving explicit login URLs" =
  let long_body = String.make 260 'a' in
  let show label ~requested_url ~final_url ~has_password_input text =
    let cls =
      Ixprobe_core.Page_classifier.classify
        ~status:200
        ~requested_url
        ~final_url
        ~has_password_input
        text
    in
    printf "%-32s -> %s\n" label cls
  in
  show
    "reddit-redirect-pw"
    ~requested_url:"https://old.reddit.com/r/ocaml/"
    ~final_url:"https://old.reddit.com/login/?reason=lor2&dest=https%3A%2F%2Fold.reddit.com%2Fr%2Focaml%2F"
    ~has_password_input:true
    (long_body ^ " protected by reCAPTCHA");
  show
    "reddit-redirect-no-pw"
    ~requested_url:"https://old.reddit.com/r/ocaml/"
    ~final_url:"https://old.reddit.com/LOGIN/?reason=lor2&dest=x"
    ~has_password_input:false
    "short login";
  show
    "oauth-authorize-redirect"
    ~requested_url:"https://app.example.com/inbox"
    ~final_url:"https://auth.example.com/oauth/authorize?client_id=abc"
    ~has_password_input:false
    long_body;
  show
    "sso-login-redirect"
    ~requested_url:"https://app.example.com/dashboard"
    ~final_url:"https://corp.example.com/sso/login"
    ~has_password_input:true
    long_body;
  show
    "accounts-login-redirect"
    ~requested_url:"https://app.example.com/feed"
    ~final_url:"https://app.example.com/accounts/login/?next=/feed"
    ~has_password_input:true
    long_body;
  show
    "nested-login-with-pw"
    ~requested_url:"https://app.example.com/settings"
    ~final_url:"https://id.example.com/u/login/identifier"
    ~has_password_input:true
    long_body;
  show
    "subreddit-login-to-login-wall"
    ~requested_url:"https://old.reddit.com/r/login"
    ~final_url:"https://old.reddit.com/login/?reason=lor2"
    ~has_password_input:true
    long_body;
  show
    "docs-login-to-oauth"
    ~requested_url:"https://example.com/docs/login"
    ~final_url:"https://auth.example.com/oauth/authorize?client_id=1"
    ~has_password_input:false
    long_body;
  show
    "explicit-nested-login-prefix"
    ~requested_url:"https://id.example.com/u/login"
    ~final_url:"https://id.example.com/u/login/identifier"
    ~has_password_input:true
    long_body;
  show
    "explicit-login-url"
    ~requested_url:"https://old.reddit.com/login"
    ~final_url:"https://old.reddit.com/login/?reason=lor2"
    ~has_password_input:true
    long_body;
  show
    "explicit-signin-url"
    ~requested_url:"https://app.example.com/sign-in"
    ~final_url:"https://app.example.com/sign-in?next=%2F"
    ~has_password_input:true
    long_body;
  show
    "normal-page-with-pw-input"
    ~requested_url:"https://app.example.com/settings"
    ~final_url:"https://app.example.com/settings"
    ~has_password_input:true
    long_body;
  show
    "normal-blog-login-slug"
    ~requested_url:"https://example.com/old"
    ~final_url:"https://example.com/blog/login-security"
    ~has_password_input:false
    long_body;
  show
    "schemeless-query-url"
    ~requested_url:"/article"
    ~final_url:"/article?next=https://example.com/login"
    ~has_password_input:false
    long_body;
  [%expect {|
    reddit-redirect-pw               -> login-wall
    reddit-redirect-no-pw            -> login-wall
    oauth-authorize-redirect         -> login-wall
    sso-login-redirect               -> login-wall
    accounts-login-redirect          -> login-wall
    nested-login-with-pw             -> login-wall
    subreddit-login-to-login-wall    -> login-wall
    docs-login-to-oauth              -> login-wall
    explicit-nested-login-prefix     -> content
    explicit-login-url               -> content
    explicit-signin-url              -> content
    normal-page-with-pw-input        -> content
    normal-blog-login-slug           -> content
    schemeless-query-url             -> content |}]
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
