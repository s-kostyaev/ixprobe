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
    ok |}]
;;
