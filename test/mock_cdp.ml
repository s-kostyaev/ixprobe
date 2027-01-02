open! Core
open! Async

(* Offline mock CDP HTTP + RFC 6455 WebSocket server for deterministic CI cram tests. *)

let sample_png_b64 =
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="
;;

let assoc_find fields k = List.Assoc.find fields k ~equal:String.equal

let string_field fields k =
  match assoc_find fields k with
  | Some (`String s) -> s
  | _ -> ""
;;

let send_ws writer payload =
  let frame = Ixprobe_core.Websocket.encode_frame ~opcode:Text payload in
  Writer.write writer frame
;;

let send_cdp_result writer ~id ?session_id result =
  let fields =
    List.filter_opt
      [ Some ("id", `Int id)
      ; Option.map session_id ~f:(fun s -> "sessionId", `String s)
      ; Some ("result", result)
      ]
  in
  send_ws writer (Yojson.Safe.to_string (`Assoc fields))
;;

let send_cdp_event writer ?session_id ~method_ params =
  let fields =
    List.filter_opt
      [ Option.map session_id ~f:(fun s -> "sessionId", `String s)
      ; Some ("method", `String method_)
      ; Some ("params", params)
      ]
  in
  send_ws writer (Yojson.Safe.to_string (`Assoc fields))
;;

let log_rpc method_ params =
  match Sys.getenv "MOCK_CDP_LOG" with
  | Some path when not (String.is_empty (String.strip path)) ->
    let line =
      Yojson.Safe.to_string (`Assoc [ "method", `String method_; "params", `Assoc params ])
      ^ "\n"
    in
    Out_channel.with_file ~append:true (String.strip path) ~f:(fun oc ->
      Out_channel.output_string oc line)
  | _ -> ()
;;

let run ~port_file =
  let current_url = ref "about:blank" in
  let current_title = ref "Blank" in
  let listening_port = ref 0 in
  let download_dir = ref None in
  let last_clicked_object = ref "" in
  let pending_dialog_click : (int * string option) option ref = ref None in
  let extra_targets : (string * string * string) list ref = ref [] in
  let next_target_num = ref 1 in
  let%bind server =
    Tcp.Server.create
      ~on_handler_error:`Ignore
      Tcp.Where_to_listen.of_port_chosen_by_os
      (fun _addr reader writer ->
        let rec read_http_req acc =
          match%bind Reader.read_line reader with
          | `Eof -> return (List.rev acc)
          | `Ok line ->
            let clean = String.rstrip line ~drop:(Char.equal '\r') in
            if String.is_empty clean
            then return (List.rev acc)
            else read_http_req (clean :: acc)
        in
        match%bind read_http_req [] with
        | [] -> return ()
        | req_line :: headers ->
          let path =
            match String.split req_line ~on:' ' with
            | _ :: p :: _ -> p
            | _ -> "/"
          in
          let ws_key =
            List.find_map headers ~f:(fun h ->
              match String.lsplit2 h ~on:':' with
              | Some (k, v) when String.Caseless.equal (String.strip k) "sec-websocket-key" ->
                Some (String.strip v)
              | _ -> None)
          in
          (match ws_key with
           | None ->
             let port = !listening_port in
             let body =
               if String.equal path "/json/version"
               then
                 Yojson.Safe.to_string
                   (`Assoc
                     [ "Browser", `String "MockChrome/1.0"
                     ; "webSocketDebuggerUrl", `String (sprintf "ws://127.0.0.1:%d/devtools/browser/mock" port)
                     ])
               else "[]"
             in
             Writer.writef
               writer
               "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
               (String.length body)
               body;
             Writer.flushed writer
           | Some client_key ->
             let accept = Ixprobe_core.Websocket.accept_key ~client_key in
             Writer.writef
               writer
               "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: %s\r\n\r\n"
               accept;
             let%bind () = Writer.flushed writer in
             let read_buf = Buffer.create 4096 in
             let chunk = Bytes.create 65536 in
             let handle_rpc text =
               match Yojson.Safe.from_string text with
               | `Assoc fields ->
                 let id =
                   match assoc_find fields "id" with
                   | Some (`Int i) -> i
                   | _ -> 0
                 in
                 let sid =
                   match assoc_find fields "sessionId" with
                   | Some (`String s) -> Some s
                   | _ -> None
                 in
                 let method_ = string_field fields "method" in
                 let params =
                   match assoc_find fields "params" with
                   | Some (`Assoc pf) -> pf
                   | _ -> []
                 in
                 log_rpc method_ params;
                 (match method_ with
                  | "Target.getTargets" ->
                    let primary =
                      `Assoc
                        [ "targetId", `String "target-1"
                        ; "type", `String "page"
                        ; "url", `String !current_url
                        ; "title", `String !current_title
                        ]
                    in
                    let extras =
                      List.map !extra_targets ~f:(fun (tid, u, ttl) ->
                        `Assoc
                          [ "targetId", `String tid
                          ; "type", `String "page"
                          ; "url", `String u
                          ; "title", `String ttl
                          ])
                    in
                    send_cdp_result
                      writer
                      ~id
                      (`Assoc [ "targetInfos", `List (primary :: extras) ])
                  | "Target.createBrowserContext" ->
                    send_cdp_result
                      writer
                      ~id
                      (`Assoc [ "browserContextId", `String "ctx-1" ])
                  | "Target.createTarget" ->
                    Int.incr next_target_num;
                    let tid = sprintf "target-extra-%d" !next_target_num in
                    let u = string_field params "url" in
                    let is_ephemeral_ctx =
                      Option.is_some (assoc_find params "browserContextId")
                    in
                    if not is_ephemeral_ctx
                    then extra_targets := !extra_targets @ [ tid, u, "New Tab" ];
                    send_cdp_result
                      writer
                      ~id
                      (`Assoc [ "targetId", `String tid ])
                  | "Target.closeTarget" ->
                    let tid = string_field params "targetId" in
                    extra_targets :=
                      List.filter !extra_targets ~f:(fun (t, _, _) ->
                        not (String.equal t tid));
                    send_cdp_event
                      writer
                      ~method_:"Target.targetDestroyed"
                      (`Assoc [ "targetId", `String tid ]);
                    send_cdp_result writer ~id (`Assoc [ "success", `Bool true ])
                  | "Target.attachToTarget" ->
                    send_cdp_result writer ~id (`Assoc [ "sessionId", `String "sess-1" ])
                  | "Browser.getVersion" ->
                    send_cdp_result
                      writer
                      ~id
                      (`Assoc [ "product", `String "Chrome/136.0.0.0" ])
                  | "Browser.setDownloadBehavior" ->
                    let dir = string_field params "downloadPath" in
                    if not (String.is_empty dir) then download_dir := Some dir;
                    send_cdp_result writer ~id (`Assoc [])
                  | "Browser.cancelDownload" ->
                    let guid = string_field params "guid" in
                    send_cdp_event
                      writer
                      ~method_:"Browser.downloadProgress"
                      (`Assoc
                        [ "guid", `String guid
                        ; "totalBytes", `Int 100000
                        ; "receivedBytes", `Int 1024
                        ; "state", `String "canceled"
                        ]);
                    send_cdp_result writer ~id (`Assoc [])
                  | "DOM.setFileInputFiles" ->
                    send_cdp_result writer ~id ?session_id:sid (`Assoc [])
                  | "Page.getFrameTree" ->
                    send_cdp_result
                      writer
                      ~id
                      ?session_id:sid
                      (`Assoc
                        [ ( "frameTree"
                          , `Assoc
                              [ ( "frame"
                                , `Assoc
                                    [ "id", `String "frame-main"
                                    ; "name", `String ""
                                    ; "url", `String !current_url
                                    ] )
                              ; ( "childFrames"
                                , `List
                                    [ `Assoc
                                        [ ( "frame"
                                          , `Assoc
                                              [ "id", `String "frame-child-1"
                                              ; "name", `String "storybook-preview"
                                              ; "url", `String "http://localhost:5173/iframe.html"
                                              ] )
                                        ; "childFrames", `List []
                                        ]
                                    ] )
                              ] )
                        ])
                  | "Page.createIsolatedWorld" ->
                    send_cdp_result
                      writer
                      ~id
                      ?session_id:sid
                      (`Assoc [ "executionContextId", `Int 42 ])
                  | "DOM.getFrameOwner" ->
                    send_cdp_result
                      writer
                      ~id
                      ?session_id:sid
                      (`Assoc [ "backendNodeId", `Int 303 ])
                  | "Emulation.setEmulatedMedia" ->
                    send_cdp_result writer ~id ?session_id:sid (`Assoc [])
                  | "Page.handleJavaScriptDialog" ->
                    let accept =
                      match assoc_find params "accept" with
                      | Some (`Bool b) -> b
                      | _ -> true
                    in
                    let prompt_text = string_field params "promptText" in
                    send_cdp_event
                      writer
                      ?session_id:sid
                      ~method_:"Page.javascriptDialogClosed"
                      (`Assoc
                        [ "result", `Bool accept
                        ; "userInput", `String prompt_text
                        ]);
                    (match !pending_dialog_click with
                     | Some (cid, csid) ->
                       pending_dialog_click := None;
                       send_cdp_result writer ~id:cid ?session_id:csid (`Assoc [])
                     | None -> ());
                    send_cdp_result writer ~id ?session_id:sid (`Assoc [])
                  | "Page.navigate" ->
                    let requested = string_field params "url" in
                    let is_login_redirect =
                      String.is_substring requested ~substring:"/private-redirect"
                    in
                    let final_u =
                      if is_login_redirect
                      then "http://localhost:5173/login/?reason=lor2&dest=%2Fprivate-redirect"
                      else requested
                    in
                    current_url := final_u;
                    current_title := if is_login_redirect then "Log in" else "Mock Page";
                    if is_login_redirect
                    then (
                      send_cdp_event
                        writer
                        ?session_id:sid
                        ~method_:"Network.requestWillBeSent"
                        (`Assoc
                          [ "requestId", `String "doc-req-1"
                          ; "frameId", `String "f1"
                          ; "type", `String "Document"
                          ; "request", `Assoc [ "url", `String requested; "method", `String "GET" ]
                          ]);
                      send_cdp_event
                        writer
                        ?session_id:sid
                        ~method_:"Network.requestWillBeSent"
                        (`Assoc
                          [ "requestId", `String "doc-req-1"
                          ; "frameId", `String "f1"
                          ; "type", `String "Document"
                          ; "redirectResponse", `Assoc [ "url", `String requested; "status", `Int 302 ]
                          ; "request", `Assoc [ "url", `String final_u; "method", `String "GET" ]
                          ]))
                    else
                      send_cdp_event
                        writer
                        ?session_id:sid
                        ~method_:"Network.requestWillBeSent"
                        (`Assoc
                          [ "requestId", `String "doc-req-1"
                          ; "frameId", `String "f1"
                          ; "type", `String "Document"
                          ; "request", `Assoc [ "url", `String final_u; "method", `String "GET" ]
                          ]);
                    send_cdp_event
                      writer
                      ?session_id:sid
                      ~method_:"Network.responseReceived"
                      (`Assoc
                        [ "requestId", `String "doc-req-1"
                        ; "frameId", `String "f1"
                        ; "type", `String "Document"
                        ; ( "response"
                          , `Assoc
                              [ "url", `String final_u
                              ; "status", `Int 200
                              ; "mimeType", `String "text/html"
                              ] )
                        ]);
                    send_cdp_event
                      writer
                      ?session_id:sid
                      ~method_:"Network.loadingFinished"
                      (`Assoc [ "requestId", `String "doc-req-1" ]);
                    send_cdp_event
                      writer
                      ?session_id:sid
                      ~method_:"Page.frameNavigated"
                      (`Assoc [ "frame", `Assoc [ "url", `String final_u ] ]);
                    send_cdp_result writer ~id ?session_id:sid (`Assoc [ "frameId", `String "f1" ])
                  | "Network.getResponseBody" ->
                    let req_id = string_field params "requestId" in
                    let body =
                      if String.equal req_id "req-1"
                      then {|{"error":"validation_failed","fields":["email","name"],"count":2}|}
                      else "<html><body><main><h1>Raw Mock</h1></main></body></html>"
                    in
                    send_cdp_result
                      writer
                      ~id
                      ?session_id:sid
                      (`Assoc
                        [ "body", `String body
                        ; "base64Encoded", `Bool false
                        ])
                  | "Accessibility.getFullAXTree" ->
                    let nodes =
                      `List
                        [ `Assoc
                            [ "nodeId", `String "1"
                            ; "ignored", `Bool false
                            ; "role", `Assoc [ "value", `String "RootWebArea" ]
                            ; "name", `Assoc [ "value", `String !current_title ]
                            ; "childIds", `List [ `String "2"; `String "3" ]
                            ]
                        ; `Assoc
                            [ "nodeId", `String "2"
                            ; "ignored", `Bool false
                            ; "role", `Assoc [ "value", `String "heading" ]
                            ; "name", `Assoc [ "value", `String "Demo Dashboard" ]
                            ; "backendDOMNodeId", `Int 101
                            ; "properties", `List [ `Assoc [ "name", `String "level"; "value", `Assoc [ "value", `Int 1 ] ] ]
                            ; "childIds", `List []
                            ]
                        ; `Assoc
                            [ "nodeId", `String "3"
                            ; "ignored", `Bool false
                            ; "role", `Assoc [ "value", `String "button" ]
                            ; "name", `Assoc [ "value", `String "Save" ]
                            ; "backendDOMNodeId", `Int 202
                            ; "childIds", `List []
                            ]
                        ]
                    in
                    send_cdp_result writer ~id ?session_id:sid (`Assoc [ "nodes", nodes ])
                  | "DOM.resolveNode" ->
                    send_cdp_result
                      writer
                      ~id
                      ?session_id:sid
                      (`Assoc [ "object", `Assoc [ "objectId", `String "obj-202" ] ])
                  | "DOM.requestNode" ->
                    send_cdp_result writer ~id ?session_id:sid (`Assoc [ "nodeId", `Int 55 ])
                  | "CSS.getMatchedStylesForNode" ->
                    send_cdp_result
                      writer
                      ~id
                      ?session_id:sid
                      (`Assoc
                        [ ( "matchedCSSRules"
                          , `List
                              [ `Assoc
                                  [ ( "rule"
                                    , `Assoc
                                        [ "selectorList", `Assoc [ "text", `String ".btn-primary" ]
                                        ; "style", `Assoc [ "cssText", `String "display: inline-flex; padding: 8px 16px;" ]
                                        ] )
                                  ]
                              ] )
                        ])
                  | "Runtime.callFunctionOn" ->
                    let decl = string_field params "functionDeclaration" in
                    let obj_id = string_field params "objectId" in
                    let value =
                      if String.is_substring decl ~substring:"is_file"
                      then
                        if String.equal obj_id "obj-file"
                        then `Assoc [ "is_file", `Bool true; "multiple", `Bool false ]
                        else `Assoc [ "is_file", `Bool false; "multiple", `Bool false ]
                      else if String.is_substring decl ~substring:"function(body, requestBody, status, mimeType)"
                      then `List [ `String "email"; `String "name" ]
                      else if String.is_substring decl ~substring:"getBoundingClientRect" && String.is_substring decl ~substring:"computed"
                      then
                        `Assoc
                          [ "tag", `String "button"
                          ; "id", `String "save-btn"
                          ; "classes", `List [ `String "btn-primary" ]
                          ; "text", `String "Save"
                          ; "bbox", `Assoc [ "x", `Int 10; "y", `Int 20; "width", `Int 100; "height", `Int 36 ]
                          ; "in_viewport", `Bool true
                          ; "computed", `Assoc [ "display", `String "inline-flex" ]
                          ]
                      else if String.is_substring decl ~substring:"r.left + r.width / 2"
                      then (
                        last_clicked_object := obj_id;
                        `Assoc [ "x", `Float 60.; "y", `Float 38.; "width", `Float 100.; "height", `Float 36. ])
                      else if String.is_substring decl ~substring:"w: r.width"
                      then `Assoc [ "x", `Float 10.; "y", `Float 20.; "w", `Float 100.; "h", `Float 36. ]
                      else `Bool true
                    in
                    send_cdp_result writer ~id ?session_id:sid (`Assoc [ "result", `Assoc [ "value", value ] ])
                  | "Input.dispatchMouseEvent" ->
                    if String.equal (string_field params "type") "mouseReleased"
                    then (
                      if String.equal !last_clicked_object "obj-dl"
                      then (
                        let payload = "col1,col2\n1,2\n" in
                        Option.iter !download_dir ~f:(fun dir ->
                          Core_unix.mkdir_p ~perm:0o700 dir;
                          Out_channel.write_all (Filename.concat dir "dl-guid-1") ~data:payload);
                        send_cdp_event
                          writer
                          ?session_id:sid
                          ~method_:"Page.downloadWillBegin"
                          (`Assoc
                            [ "frameId", `String "f1"
                            ; "guid", `String "dl-guid-1"
                            ; "url", `String "http://localhost:5173/export/report.csv"
                            ; "suggestedFilename", `String "report.csv"
                            ]);
                        send_cdp_event
                          writer
                          ~method_:"Browser.downloadWillBegin"
                          (`Assoc
                            [ "frameId", `String "f1"
                            ; "guid", `String "dl-guid-1"
                            ; "url", `String "http://localhost:5173/export/report.csv"
                            ; "suggestedFilename", `String "report.csv"
                            ]);
                        send_cdp_event
                          writer
                          ~method_:"Browser.downloadProgress"
                          (`Assoc
                            [ "guid", `String "dl-guid-1"
                            ; "totalBytes", `Int (String.length payload)
                            ; "receivedBytes", `Int (String.length payload)
                            ; "state", `String "completed"
                            ]))
                      else if String.equal !last_clicked_object "obj-multi-dl"
                      then (
                        let files =
                          [ "dl-guid-2", "part1.csv", "a\n1\n"
                          ; "dl-guid-3", "part2.csv", "b\n2\n"
                          ]
                        in
                        List.iter files ~f:(fun (guid, name, payload) ->
                          Option.iter !download_dir ~f:(fun dir ->
                            Core_unix.mkdir_p ~perm:0o700 dir;
                            Out_channel.write_all (Filename.concat dir guid) ~data:payload);
                          send_cdp_event
                            writer
                            ~method_:"Browser.downloadWillBegin"
                            (`Assoc
                              [ "frameId", `String "f1"
                              ; "guid", `String guid
                              ; "url", `String ("http://localhost:5173/export/" ^ name)
                              ; "suggestedFilename", `String name
                              ]);
                          send_cdp_event
                            writer
                            ~method_:"Browser.downloadProgress"
                            (`Assoc
                              [ "guid", `String guid
                              ; "totalBytes", `Int (String.length payload)
                              ; "receivedBytes", `Int (String.length payload)
                              ; "state", `String "completed"
                              ])))
                      else if String.equal !last_clicked_object "obj-slow-dl"
                      then (
                        send_cdp_event
                          writer
                          ~method_:"Browser.downloadWillBegin"
                          (`Assoc
                            [ "frameId", `String "f1"
                            ; "guid", `String "dl-guid-slow"
                            ; "url", `String "http://localhost:5173/export/huge.bin"
                            ; "suggestedFilename", `String "huge.bin"
                            ]);
                        send_cdp_event
                          writer
                          ~method_:"Browser.downloadProgress"
                          (`Assoc
                            [ "guid", `String "dl-guid-slow"
                            ; "totalBytes", `Int 100000
                            ; "receivedBytes", `Int 1024
                            ; "state", `String "inProgress"
                            ]))
                      else if String.equal !last_clicked_object "obj-blank"
                      then (
                        let tid = "target-popup-1" in
                        let u = "http://localhost:5173/popup" in
                        extra_targets := !extra_targets @ [ tid, u, "Popup Page" ];
                        send_cdp_event
                          writer
                          ~method_:"Target.targetCreated"
                          (`Assoc
                            [ ( "targetInfo"
                              , `Assoc
                                  [ "targetId", `String tid
                                  ; "type", `String "page"
                                  ; "url", `String u
                                  ; "title", `String "Popup Page"
                                  ] )
                            ]))
                      else if String.equal !last_clicked_object "obj-confirm"
                      then (
                        (* Mirror real Chrome: hold Input.dispatchMouseEvent until
                           Page.handleJavaScriptDialog is invoked. *)
                        pending_dialog_click := Some (id, sid);
                        send_cdp_event
                          writer
                          ?session_id:sid
                          ~method_:"Page.javascriptDialogOpening"
                          (`Assoc
                            [ "url", `String !current_url
                            ; "message", `String "Delete item?"
                            ; "type", `String "confirm"
                            ; "hasBrowserHandler", `Bool true
                            ; "defaultPrompt", `String ""
                            ]))
                      else (
                        send_cdp_event
                          writer
                          ?session_id:sid
                          ~method_:"Runtime.consoleAPICalled"
                          (`Assoc
                            [ "type", `String "error"
                            ; "args", `List [ `Assoc [ "value", `String "Save handler threw TypeError" ] ]
                            ]);
                        send_cdp_event
                          writer
                          ?session_id:sid
                          ~method_:"Network.requestWillBeSent"
                          (`Assoc
                            [ "requestId", `String "req-1"
                            ; ( "request"
                              , `Assoc
                                  [ "url", `String "http://localhost:5173/api/save"
                                  ; "method", `String "POST"
                                  ; "postData", `String {|{"email":"bad"}|}
                                  ; ( "headers"
                                    , `Assoc
                                        [ "Content-Type", `String "application/json"
                                        ; "Authorization", `String "Bearer secret-token"
                                        ] )
                                  ] )
                            ]);
                        send_cdp_event
                          writer
                          ?session_id:sid
                          ~method_:"Network.responseReceived"
                          (`Assoc
                            [ "requestId", `String "req-1"
                            ; ( "response"
                              , `Assoc
                                  [ "url", `String "http://localhost:5173/api/save"
                                  ; "status", `Int 500
                                  ; "statusText", `String "Internal Server Error"
                                  ; "mimeType", `String "application/json"
                                  ; "headers", `Assoc [ "content-type", `String "application/json" ]
                                  ] )
                            ]);
                        send_cdp_event
                          writer
                          ?session_id:sid
                          ~method_:"Network.loadingFinished"
                          (`Assoc [ "requestId", `String "req-1" ])));
                    if not (Option.is_some !pending_dialog_click)
                    then send_cdp_result writer ~id ?session_id:sid (`Assoc [])
                  | "Runtime.evaluate" ->
                    let expr = string_field params "expression" in
                    if String.equal expr "globalThis"
                    then
                      send_cdp_result
                        writer
                        ~id
                        ?session_id:sid
                        (`Assoc [ "result", `Assoc [ "type", `String "object"; "objectId", `String "obj-global" ] ])
                    else if String.is_prefix expr ~prefix:"document.querySelector("
                    then (
                      let oid =
                        if String.is_substring expr ~substring:"#file-input"
                        then Some "obj-file"
                        else if String.is_substring expr ~substring:"#multi-download-btn"
                        then Some "obj-multi-dl"
                        else if String.is_substring expr ~substring:"#slow-download-btn"
                        then Some "obj-slow-dl"
                        else if String.is_substring expr ~substring:"#blank-link"
                        then Some "obj-blank"
                        else if String.is_substring expr ~substring:"#confirm-btn"
                        then Some "obj-confirm"
                        else if String.is_substring expr ~substring:"#download-btn"
                        then Some "obj-dl"
                        else None
                      in
                      let res =
                        match oid with
                        | Some id_s -> `Assoc [ "type", `String "object"; "objectId", `String id_s ]
                        | None -> `Assoc [ "type", `String "object"; "subtype", `String "null" ]
                      in
                      send_cdp_result writer ~id ?session_id:sid (`Assoc [ "result", res ]))
                    else (
                    let value =
                      if String.equal expr "location.href"
                      then `String !current_url
                      else if String.is_prefix expr ~prefix:"document.title"
                      then `String !current_title
                      else if String.equal expr "document.readyState"
                      then `String "complete"
                      else if String.is_substring expr ~substring:"window.scrollBy("
                      then
                        `Assoc
                          [ "x", `Int 0
                          ; "y", `Int 600
                          ; "scroll_width", `Int 1280
                          ; "scroll_height", `Int 2400
                          ]
                      else if String.is_substring expr ~substring:"scroll_height_before"
                      then
                        `Assoc
                          [ "x", `Int 0
                          ; "y", `Int 600
                          ; "viewport_width", `Int 1280
                          ; "viewport_height", `Int 800
                          ; "scroll_width", `Int 1280
                          ; "scroll_height", `Int 3200
                          ; "scroll_height_before", `Int 2400
                          ; "grew", `Bool true
                          ; "at_top", `Bool false
                          ; "at_bottom", `Bool false
                          ; "at_left", `Bool true
                          ; "at_right", `Bool true
                          ]
                      else if String.is_substring expr ~substring:"const sel =" && String.is_substring expr ~substring:"const gone ="
                      then `Bool true
                      else if String.is_substring expr ~substring:"outerHTML"
                      then
                        `String
                          "<!doctype html><html><head><title>Mock Page</title></head><body><main><h1>Rendered Article</h1><p>This rendered article contains plenty of real prose content so that the page classifier classifies it cleanly as content rather than empty or blocked.</p></main></body></html>"
                      else if String.is_substring expr ~substring:"input[type=\"password\"]"
                      then `Bool (String.is_substring !current_url ~substring:"/login")
                      else if String.is_substring expr ~substring:"innerText"
                      then
                        `String
                          "Rendered Article. This rendered article contains plenty of real prose content so that the page classifier classifies it cleanly as content rather than empty or blocked. Extra sentences ensure visible text exceeds two hundred characters comfortably."
                      else if String.is_substring expr ~substring:"horizontal_overflow"
                      then
                        `Assoc
                          [ "url", `String !current_url
                          ; "title", `String !current_title
                          ; "viewport", `Assoc [ "width", `Int 1280; "height", `Int 800 ]
                          ; ( "horizontal_overflow"
                            , `Assoc
                                [ "overflow", `Bool false
                                ; "scroll_width", `Int 1280
                                ; "client_width", `Int 1280
                                ; "overflow_px", `Int 0
                                ; "offenders", `List []
                                ] )
                          ; "broken_images", `List []
                          ; "occluded_interactives", `List []
                          ; "zero_size_interactives", `List []
                          ; "missing_labels", `List []
                          ]
                      else `String "eval-ok"
                    in
                    send_cdp_result writer ~id ?session_id:sid (`Assoc [ "result", `Assoc [ "value", value ] ]))
                  | "Page.captureScreenshot" ->
                    send_cdp_result writer ~id ?session_id:sid (`Assoc [ "data", `String sample_png_b64 ])
                  | _ -> send_cdp_result writer ~id ?session_id:sid (`Assoc []))
               | _ -> ()
             in
             let rec drain () =
               match Ixprobe_core.Websocket.decode_one (Buffer.contents read_buf) with
               | Ok (`Frame (frame, rest)) ->
                 Buffer.clear read_buf;
                 Buffer.add_string read_buf rest;
                 (match frame.opcode with
                  | Text -> handle_rpc frame.payload
                  | Ping ->
                    let pong = Ixprobe_core.Websocket.encode_frame ~opcode:Pong frame.payload in
                    Writer.write writer pong
                  | Close -> ()
                  | _ -> ());
                 drain ()
               | Ok `Need_more | Error _ -> ()
             in
             let rec loop () =
               match%bind Reader.read reader chunk with
               | `Eof -> return ()
               | `Ok n ->
                 Buffer.add_subbytes read_buf chunk ~pos:0 ~len:n;
                 drain ();
                 let%bind () = Writer.flushed writer in
                 loop ()
             in
             loop ()))
  in
  let port = Tcp.Server.listening_on server in
  listening_port := port;
  Out_channel.write_all port_file ~data:(Int.to_string port ^ "\n");
  Deferred.never ()
;;

let () =
  let port_file = (Sys.get_argv ()).(1) in
  don't_wait_for (run ~port_file);
  never_returns (Scheduler.go ())
;;
