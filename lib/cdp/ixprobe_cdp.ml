open! Core
open! Async

module Url_parts = struct
  type t =
    { scheme : string
    ; host : string
    ; port : int
    ; path : string
    }

  let parse raw =
    let trimmed = String.strip raw in
    let scheme, rest =
      if String.is_prefix trimmed ~prefix:"ws://"
      then "ws", String.drop_prefix trimmed 5
      else if String.is_prefix trimmed ~prefix:"http://"
      then "http", String.drop_prefix trimmed 7
      else "", ""
    in
    if String.is_empty scheme
    then Error (sprintf "Unsupported CDP URL %S (expected ws:// or http://)." raw)
    else (
      let host_port, path =
        match String.lsplit2 rest ~on:'/' with
        | Some (hp, p) -> hp, "/" ^ p
        | None -> rest, "/"
      in
      let host, port_opt =
        match String.rsplit2 host_port ~on:':' with
        | Some (h, p) -> h, Int.of_string_opt p
        | None -> host_port, Some 80
      in
      match port_opt with
      | Some port when (not (String.is_empty host)) && port > 0 && port <= 65535 ->
        Ok { scheme; host; port; path }
      | _ -> Error (sprintf "Invalid host or port in CDP URL %S." raw))
  ;;
end

let http_get ~host ~port ~path =
  let where = Tcp.Where_to_connect.of_host_and_port { Host_and_port.host; port } in
  Monitor.try_with_or_error (fun () ->
    Tcp.with_connection where (fun _sock reader writer ->
      Writer.writef
        writer
        "GET %s HTTP/1.1\r\nHost: %s:%d\r\nConnection: close\r\n\r\n"
        path
        host
        port;
      let%bind () = Writer.flushed writer in
      let%map raw = Reader.contents reader in
      match String.substr_index raw ~pattern:"\r\n\r\n" with
      | None -> failwith "Malformed HTTP response from CDP endpoint."
      | Some idx ->
        let head = String.prefix raw idx in
        let body = String.drop_prefix raw (idx + 4) in
        let status_line =
          String.split_lines head |> List.hd |> Option.value ~default:""
        in
        let ok = String.is_substring status_line ~substring:" 200 " in
        if not ok
        then failwithf "CDP HTTP %s returned: %s" path status_line ()
        else body))
;;

let discover_ws_url cdp_endpoint =
  let trimmed = String.strip cdp_endpoint in
  if String.is_prefix trimmed ~prefix:"ws://"
  then Deferred.Or_error.return trimmed
  else (
    match Url_parts.parse trimmed with
    | Error msg -> Deferred.Or_error.error_string msg
    | Ok { host; port; _ } ->
      let%bind body = http_get ~host ~port ~path:"/json/version" in
      (match body with
       | Error _ as err -> Deferred.return err
       | Ok body ->
         Deferred.return
           (Or_error.try_with (fun () ->
              match Yojson.Safe.from_string body with
              | `Assoc fields ->
                (match
                   List.Assoc.find
                     fields
                     "webSocketDebuggerUrl"
                     ~equal:String.equal
                 with
                 | Some (`String ws) -> ws
                 | _ ->
                   failwith "CDP /json/version omitted webSocketDebuggerUrl.")
              | _ -> failwith "CDP /json/version did not return a JSON object."))))
;;

module Browser_binary = struct
  let macos_candidates =
    [ "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
    ; "/Applications/Chromium.app/Contents/MacOS/Chromium"
    ; "/Applications/Brave Browser.app/Contents/MacOS/Brave Browser"
    ; "/Applications/Google Chrome Canary.app/Contents/MacOS/Google Chrome Canary"
    ]
  ;;

  let path_candidates =
    [ "google-chrome"
    ; "google-chrome-stable"
    ; "chromium"
    ; "chromium-browser"
    ; "brave-browser"
    ]
  ;;

  let is_executable path =
    match Core_unix.access path [ `Exists; `Exec ] with
    | Ok () -> true
    | Error _ -> false
  ;;

  let find_in_path name =
    let dirs =
      Sys.getenv "PATH"
      |> Option.value ~default:""
      |> String.split ~on:':'
      |> List.filter ~f:(Fn.non String.is_empty)
    in
    List.find_map dirs ~f:(fun dir ->
      let candidate = Filename.concat dir name in
      if is_executable candidate then Some candidate else None)
  ;;

  let resolve ?explicit () =
    let explicit_opt =
      Option.first_some
        explicit
        (Sys.getenv "IXPROBE_BROWSER_BIN"
         |> Option.bind ~f:(fun s ->
           let s = String.strip s in
           if String.is_empty s then None else Some s))
    in
    match explicit_opt with
    | Some p ->
      if is_executable p
      then Ok p
      else
        (match find_in_path p with
         | Some found -> Ok found
         | None ->
           Error
             (sprintf
                "Configured browser binary %S was not found or is not executable."
                p))
    | None ->
      (match List.find macos_candidates ~f:is_executable with
       | Some p -> Ok p
       | None ->
         (match List.find_map path_candidates ~f:find_in_path with
          | Some p -> Ok p
          | None ->
            Error
              "No system Chrome, Chromium, or Brave binary found. Install \
               Chrome/Chromium or pass --browser-bin / IXPROBE_BROWSER_BIN."))
  ;;
end

module Events = struct
  type console_entry =
    { seq : int
    ; kind : string
    ; level : string
    ; text : string
    }

  type inflight_entry =
    { url : string
    ; method_ : string
    ; status : int
    ; status_text : string
    ; mime_type : string
    ; post_data : string option
    ; has_post_data : bool
    ; request_headers : (string * string) list
    ; response_headers : (string * string) list
    }

  type network_entry =
    { id : string
    ; request_id : string
    ; seq : int
    ; url : string
    ; method_ : string
    ; status : int
    ; failed : bool
    ; error_text : string
    ; mime_type : string
    ; post_data : string option
    ; has_post_data : bool
    ; request_headers : (string * string) list
    ; response_headers : (string * string) list
    }

  type download_entry =
    { id : string
    ; seq : int
    ; mutable updated_seq : int
    ; guid : string
    ; url : string
    ; suggested_filename : string
    ; mutable state : string
    ; mutable total_bytes : int
    ; mutable received_bytes : int
    ; mutable path : string option
    }

  type dialog_info =
    { seq : int
    ; kind : string
    ; message : string
    ; default_prompt : string
    ; url : string
    }

  type tab_entry =
    { id : string
    ; target_id : string
    ; created_seq : int
    ; mutable url : string
    ; mutable title : string
    }

  type t =
    { mutable next_seq : int
    ; mutable next_network_id : int
    ; mutable next_download_id : int
    ; mutable next_tab_id : int
    ; console : console_entry Queue.t
    ; network : network_entry Queue.t
    ; network_by_id : (string, network_entry) Hashtbl.t
    ; network_by_req_id : (string, network_entry) Hashtbl.t
    ; downloads : download_entry Queue.t
    ; downloads_by_id : (string, download_entry) Hashtbl.t
    ; downloads_by_guid : (string, download_entry) Hashtbl.t
    ; tabs_by_id : (string, tab_entry) Hashtbl.t
    ; tabs_by_target : (string, tab_entry) Hashtbl.t
    ; mutable active_target_id : string option
    ; inflight : (string, inflight_entry) Hashtbl.t
    ; mutable current_url : string
    ; mutable last_console_seq : int
    ; mutable last_network_seq : int
    ; mutable last_downloads_seq : int
    ; mutable downloads_dir : string option
    ; mutable download_waiters : unit Ivar.t list
    ; mutable open_dialog : dialog_info option
    ; mutable dialog_waiters : dialog_info Ivar.t list
    ; mutable dialog_closed_waiters : unit Ivar.t list
    }

  let max_entries = 500

  let create () =
    { next_seq = 0
    ; next_network_id = 0
    ; next_download_id = 0
    ; next_tab_id = 0
    ; console = Queue.create ()
    ; network = Queue.create ()
    ; network_by_id = String.Table.create ()
    ; network_by_req_id = String.Table.create ()
    ; downloads = Queue.create ()
    ; downloads_by_id = String.Table.create ()
    ; downloads_by_guid = String.Table.create ()
    ; tabs_by_id = String.Table.create ()
    ; tabs_by_target = String.Table.create ()
    ; active_target_id = None
    ; inflight = String.Table.create ()
    ; current_url = "about:blank"
    ; last_console_seq = 0
    ; last_network_seq = 0
    ; last_downloads_seq = 0
    ; downloads_dir = None
    ; download_waiters = []
    ; open_dialog = None
    ; dialog_waiters = []
    ; dialog_closed_waiters = []
    }
  ;;

  let is_user_page_url url =
    not
      (String.is_prefix url ~prefix:"devtools://"
       || String.is_prefix url ~prefix:"chrome-extension://")
  ;;

  let alloc_tab_id t =
    t.next_tab_id <- t.next_tab_id + 1;
    sprintf "t%d" t.next_tab_id
  ;;

  let upsert_tab t ~target_id ~url ~title ~record_seq =
    match Hashtbl.find t.tabs_by_target target_id with
    | Some tab ->
      if not (String.is_empty url) then tab.url <- url;
      if not (String.is_empty title) then tab.title <- title;
      tab
    | None ->
      let id = alloc_tab_id t in
      let created_seq =
        if record_seq
        then (
          t.next_seq <- t.next_seq + 1;
          t.next_seq)
        else 0
      in
      let tab = { id; target_id; created_seq; url; title } in
      Hashtbl.set t.tabs_by_target ~key:target_id ~data:tab;
      Hashtbl.set t.tabs_by_id ~key:id ~data:tab;
      tab
  ;;

  let remove_tab t ~target_id =
    match Hashtbl.find_and_remove t.tabs_by_target target_id with
    | Some tab -> Hashtbl.remove t.tabs_by_id tab.id
    | None -> ()
  ;;

  let clear_tabs t =
    Hashtbl.clear t.tabs_by_target;
    Hashtbl.clear t.tabs_by_id;
    t.active_target_id <- None
  ;;

  let set_active_target_id t tid = t.active_target_id <- tid
  let active_target_id t = t.active_target_id

  let find_tab t id_or_target =
    match Hashtbl.find t.tabs_by_id id_or_target with
    | Some _ as hit -> hit
    | None -> Hashtbl.find t.tabs_by_target id_or_target
  ;;

  let sync_tabs t infos =
    let live = String.Hash_set.create () in
    List.iter infos ~f:(fun (target_id, url, title) ->
      if is_user_page_url url
      then (
        Hash_set.add live target_id;
        ignore (upsert_tab t ~target_id ~url ~title ~record_seq:false : tab_entry)));
    let stale =
      Hashtbl.keys t.tabs_by_target
      |> List.filter ~f:(fun tid -> not (Hash_set.mem live tid))
    in
    List.iter stale ~f:(fun target_id -> remove_tab t ~target_id)
  ;;

  let tab_to_yojson t (tab : tab_entry) =
    let active = Option.equal String.equal t.active_target_id (Some tab.target_id) in
    `Assoc
      [ "id", `String tab.id
      ; "target_id", `String tab.target_id
      ; "url", `String tab.url
      ; "title", `String tab.title
      ; "active", `Bool active
      ]
  ;;

  let tabs_list t =
    Hashtbl.data t.tabs_by_target
    |> List.sort ~compare:(fun a b ->
      let num s =
        if String.length s > 1
        then Int.of_string_opt (String.drop_prefix s 1) |> Option.value ~default:0
        else 0
      in
      Int.compare (num a.id) (num b.id))
  ;;

  let alloc_network_id t =
    t.next_network_id <- t.next_network_id + 1;
    sprintf "n%d" t.next_network_id
  ;;

  let find_network t id_or_req =
    match Hashtbl.find t.network_by_id id_or_req with
    | Some _ as hit -> hit
    | None -> Hashtbl.find t.network_by_req_id id_or_req
  ;;

  let is_sensitive_header name =
    match String.lowercase (String.strip name) with
    | "authorization" | "proxy-authorization" | "cookie" | "set-cookie" -> true
    | _ -> false
  ;;

  let parse_headers = function
    | Some (`Assoc fields) ->
      List.filter_map fields ~f:(fun (k, v) ->
        let value =
          if is_sensitive_header k
          then "[redacted]"
          else (
            match v with
            | `String s -> Ixprobe_core.Utf8.truncate_bytes s ~max_bytes:400
            | other -> Ixprobe_core.Utf8.truncate_bytes (Yojson.Safe.to_string other) ~max_bytes:400)
        in
        Some (k, value))
    | _ -> []
  ;;

  let headers_to_yojson hs =
    `Assoc (List.map hs ~f:(fun (k, v) -> k, `String v))
  ;;

  let open_dialog t = t.open_dialog

  let clear_open_dialog t =
    t.open_dialog <- None;
    let waiters = t.dialog_closed_waiters in
    t.dialog_closed_waiters <- [];
    List.iter waiters ~f:(fun iv -> Ivar.fill_if_empty iv ())
  ;;

  let dialog_to_yojson (d : dialog_info) =
    `Assoc
      ([ "type", `String d.kind
       ; "message", `String d.message
       ; "url", `String d.url
       ]
       @
       if String.is_empty d.default_prompt
       then []
       else [ "default_prompt", `String d.default_prompt ])
  ;;

  let wait_dialog_opened t =
    match t.open_dialog with
    | Some d -> Deferred.return d
    | None ->
      let iv = Ivar.create () in
      t.dialog_waiters <- iv :: t.dialog_waiters;
      Ivar.read iv
  ;;

  let wait_dialog_closed t ~timeout =
    match t.open_dialog with
    | None -> Deferred.return `Closed
    | Some _ ->
      let iv = Ivar.create () in
      t.dialog_closed_waiters <- iv :: t.dialog_closed_waiters;
      (match%map Clock.with_timeout timeout (Ivar.read iv) with
       | `Result () -> `Closed
       | `Timeout -> `Timeout)
  ;;

  let push_bounded q item =
    Queue.enqueue q item;
    while Queue.length q > max_entries do
      ignore (Queue.dequeue q)
    done
  ;;

  let alloc_download_id t =
    t.next_download_id <- t.next_download_id + 1;
    sprintf "d%d" t.next_download_id
  ;;

  let find_download t id_or_guid =
    match Hashtbl.find t.downloads_by_id id_or_guid with
    | Some _ as hit -> hit
    | None -> Hashtbl.find t.downloads_by_guid id_or_guid
  ;;

  let notify_download_waiters t =
    let waiters = t.download_waiters in
    t.download_waiters <- [];
    List.iter waiters ~f:(fun iv -> Ivar.fill_if_empty iv ())
  ;;

  let wait_download_change t ~timeout =
    let iv = Ivar.create () in
    t.download_waiters <- iv :: t.download_waiters;
    match%map Clock.with_timeout timeout (Ivar.read iv) with
    | `Result () -> `Changed
    | `Timeout -> `Timeout
  ;;

  let set_downloads_dir t dir = t.downloads_dir <- Some dir
  let downloads_dir t = t.downloads_dir
  let last_downloads_seq t = t.last_downloads_seq

  let in_progress_downloads_count t =
    Queue.count t.downloads ~f:(fun d -> String.equal d.state "inProgress")
  ;;

  let downloads_count_since t ~min_seq =
    Queue.count t.downloads ~f:(fun d -> d.updated_seq > min_seq)
  ;;

  let next_seq t =
    t.next_seq <- t.next_seq + 1;
    t.next_seq
  ;;

  let seq t = t.next_seq
  let inflight_count t = Hashtbl.length t.inflight
  let current_url t = t.current_url
  let set_current_url t url = t.current_url <- url

  let assoc_find fields k = List.Assoc.find fields k ~equal:String.equal

  let string_field fields k =
    match assoc_find fields k with
    | Some (`String s) -> s
    | _ -> ""
  ;;

  let int_field fields k =
    match assoc_find fields k with
    | Some (`Int i) -> i
    | Some (`Float f) -> Int.of_float f
    | _ -> 0
  ;;

  let file_exists path =
    match Core_unix.access path [ `Exists ] with
    | Ok () -> true
    | Error _ -> false
  ;;

  let file_size path =
    match Or_error.try_with (fun () -> (Core_unix.stat path).st_size |> Int64.to_int_exn) with
    | Ok sz -> Some sz
    | Error _ -> None
  ;;

  let unique_download_path ~dir ~suggested ~guid =
    let base = Ixprobe_core.Filename_util.sanitize ~fallback:guid suggested in
    let rec pick n =
      let name = Ixprobe_core.Filename_util.with_suffix base ~n in
      let candidate = Filename.concat dir name in
      if not (file_exists candidate) || n >= 1000
      then candidate
      else pick (n + 1)
    in
    pick 1
  ;;

  let finalize_download_file t (entry : download_entry) ~cdp_file_path =
    match t.downloads_dir with
    | None ->
      if not (String.is_empty cdp_file_path)
      then entry.path <- Some cdp_file_path
    | Some dir ->
      let src_opt =
        if (not (String.is_empty cdp_file_path)) && file_exists cdp_file_path
        then Some cdp_file_path
        else (
          let by_guid = Filename.concat dir entry.guid in
          if file_exists by_guid
          then Some by_guid
          else (
            let by_name =
              Filename.concat
                dir
                (Ixprobe_core.Filename_util.sanitize
                   ~fallback:entry.guid
                   entry.suggested_filename)
            in
            if file_exists by_name then Some by_name else None))
      in
      (match src_opt with
       | Some src ->
         let dst =
           match entry.path with
           | Some existing when file_exists existing -> existing
           | _ ->
             let target =
               unique_download_path
                 ~dir
                 ~suggested:entry.suggested_filename
                 ~guid:entry.guid
             in
             if String.equal src target
             then target
             else (
               match Or_error.try_with (fun () -> Core_unix.rename ~src ~dst:target) with
               | Ok () -> target
               | Error _ -> src)
         in
         entry.path <- Some dst;
         Option.iter (file_size dst) ~f:(fun sz -> entry.received_bytes <- sz)
       | None ->
         if Option.is_none entry.path
         then
           if not (String.is_empty cdp_file_path)
           then entry.path <- Some cdp_file_path
           else (
             let safe =
               Ixprobe_core.Filename_util.sanitize
                 ~fallback:entry.guid
                 entry.suggested_filename
             in
             entry.path <- Some (Filename.concat dir safe)))
  ;;

  let format_remote_object = function
    | `Assoc fields ->
      (match assoc_find fields "value" with
       | Some (`String s) -> s
       | Some (`Int i) -> Int.to_string i
       | Some (`Float f) -> Float.to_string f
       | Some (`Bool b) -> Bool.to_string b
       | Some `Null -> "null"
       | _ ->
         let desc = string_field fields "description" in
         if not (String.is_empty desc)
         then desc
         else string_field fields "type")
    | other -> Yojson.Safe.to_string other
  ;;

  let handle_event t ~method_ ~params =
    match params with
    | `Assoc fields ->
      (match method_ with
       | "Runtime.consoleAPICalled" ->
         let level =
           match string_field fields "type" with
           | "warning" -> "warn"
           | "" -> "log"
           | other -> other
         in
         let text =
           match assoc_find fields "args" with
           | Some (`List args) ->
             List.map args ~f:format_remote_object |> String.concat ~sep:" "
           | _ -> ""
         in
         let text = Ixprobe_core.Utf8.truncate_bytes text ~max_bytes:600 in
         let seq = next_seq t in
         push_bounded t.console { seq; kind = "console"; level; text }
       | "Runtime.exceptionThrown" ->
         let text =
           match assoc_find fields "exceptionDetails" with
           | Some (`Assoc ed) ->
             let base = string_field ed "text" in
             let exc_desc =
               match assoc_find ed "exception" with
               | Some (`Assoc ex) -> string_field ex "description"
               | _ -> ""
             in
             if String.is_empty exc_desc
             then base
             else if String.is_empty base
             then exc_desc
             else base ^ ": " ^ exc_desc
           | _ -> "Uncaught exception"
         in
         let text = Ixprobe_core.Utf8.truncate_bytes text ~max_bytes:600 in
         let seq = next_seq t in
         push_bounded t.console { seq; kind = "pageerror"; level = "error"; text }
       | "Network.requestWillBeSent" ->
         let req_id = string_field fields "requestId" in
         (match assoc_find fields "request" with
          | Some (`Assoc rf) when not (String.is_empty req_id) ->
            let url = string_field rf "url" in
            let meth =
              match string_field rf "method" with
              | "" -> "GET"
              | m -> m
            in
            let post_data =
              match assoc_find rf "postData" with
              | Some (`String s) -> Some s
              | _ -> None
            in
            let has_post_data =
              match assoc_find rf "hasPostData" with
              | Some (`Bool b) -> b
              | _ -> Option.is_some post_data
            in
            let request_headers = parse_headers (assoc_find rf "headers") in
            Hashtbl.set
              t.inflight
              ~key:req_id
              ~data:
                { url
                ; method_ = meth
                ; status = 0
                ; status_text = ""
                ; mime_type = ""
                ; post_data
                ; has_post_data
                ; request_headers
                ; response_headers = []
                }
          | _ -> ())
       | "Network.responseReceived" ->
         let req_id = string_field fields "requestId" in
         (match assoc_find fields "response" with
          | Some (`Assoc rf) when not (String.is_empty req_id) ->
            let status = int_field rf "status" in
            let url = string_field rf "url" in
            let status_text = string_field rf "statusText" in
            let mime_type = string_field rf "mimeType" in
            let response_headers = parse_headers (assoc_find rf "headers") in
            let prev = Hashtbl.find t.inflight req_id in
            let final_url =
              if not (String.is_empty url)
              then url
              else Option.value_map prev ~default:"" ~f:(fun p -> p.url)
            in
            let method_ = Option.value_map prev ~default:"GET" ~f:(fun p -> p.method_) in
            let post_data = Option.bind prev ~f:(fun p -> p.post_data) in
            let has_post_data =
              Option.value_map prev ~default:false ~f:(fun p -> p.has_post_data)
            in
            let request_headers =
              Option.value_map prev ~default:[] ~f:(fun p -> p.request_headers)
            in
            Hashtbl.set
              t.inflight
              ~key:req_id
              ~data:
                { url = final_url
                ; method_
                ; status
                ; status_text
                ; mime_type
                ; post_data
                ; has_post_data
                ; request_headers
                ; response_headers
                }
          | _ -> ())
       | "Network.loadingFinished" ->
         let req_id = string_field fields "requestId" in
         (match Hashtbl.find_and_remove t.inflight req_id with
          | Some info ->
            let seq = next_seq t in
            let id = alloc_network_id t in
            let failed = info.status >= 400 in
            let entry =
              { id
              ; request_id = req_id
              ; seq
              ; url = Ixprobe_core.Utf8.truncate_bytes info.url ~max_bytes:400
              ; method_ = info.method_
              ; status = info.status
              ; failed
              ; error_text = if failed then info.status_text else ""
              ; mime_type = info.mime_type
              ; post_data = info.post_data
              ; has_post_data = info.has_post_data
              ; request_headers = info.request_headers
              ; response_headers = info.response_headers
              }
            in
            push_bounded t.network entry;
            Hashtbl.set t.network_by_id ~key:id ~data:entry;
            Hashtbl.set t.network_by_req_id ~key:req_id ~data:entry
          | None -> ())
       | "Network.loadingFailed" ->
         let req_id = string_field fields "requestId" in
         let err = string_field fields "errorText" in
         let canceled =
           match assoc_find fields "canceled" with
           | Some (`Bool true) -> true
           | _ -> false
         in
         (match Hashtbl.find_and_remove t.inflight req_id with
          | Some info ->
            if not canceled
            then (
              let seq = next_seq t in
              let id = alloc_network_id t in
              let entry =
                { id
                ; request_id = req_id
                ; seq
                ; url = Ixprobe_core.Utf8.truncate_bytes info.url ~max_bytes:400
                ; method_ = info.method_
                ; status = info.status
                ; failed = true
                ; error_text = Ixprobe_core.Utf8.truncate_bytes err ~max_bytes:200
                ; mime_type = info.mime_type
                ; post_data = info.post_data
                ; has_post_data = info.has_post_data
                ; request_headers = info.request_headers
                ; response_headers = info.response_headers
                }
              in
              push_bounded t.network entry;
              Hashtbl.set t.network_by_id ~key:id ~data:entry;
              Hashtbl.set t.network_by_req_id ~key:req_id ~data:entry)
          | None -> ())
       | "Browser.downloadWillBegin" | "Page.downloadWillBegin" ->
         let guid = string_field fields "guid" in
         if not (String.is_empty guid)
         then (
           let url = Ixprobe_core.Utf8.truncate_bytes (string_field fields "url") ~max_bytes:400 in
           let suggested_filename =
             match string_field fields "suggestedFilename" with
             | "" -> guid
             | name -> name
           in
           match Hashtbl.find t.downloads_by_guid guid with
           | Some _ ->
             (* Chrome emits both Page.downloadWillBegin and Browser.downloadWillBegin
                for the same guid; deduplicate so only one entry is tracked. *)
             ()
           | None ->
             let seq = next_seq t in
             let id = alloc_download_id t in
             let entry =
               { id
               ; seq
               ; updated_seq = seq
               ; guid
               ; url
               ; suggested_filename
               ; state = "inProgress"
               ; total_bytes = 0
               ; received_bytes = 0
               ; path = None
               }
             in
             push_bounded t.downloads entry;
             Hashtbl.set t.downloads_by_id ~key:id ~data:entry;
             Hashtbl.set t.downloads_by_guid ~key:guid ~data:entry;
             notify_download_waiters t)
       | "Browser.downloadProgress" | "Page.downloadProgress" ->
         let guid = string_field fields "guid" in
         if not (String.is_empty guid)
         then (
           let total_bytes = int_field fields "totalBytes" in
           let received_bytes = int_field fields "receivedBytes" in
           let state =
             match string_field fields "state" with
             | "" -> "inProgress"
             | s -> s
           in
           let cdp_file_path = string_field fields "filePath" in
           let entry =
             match Hashtbl.find t.downloads_by_guid guid with
             | Some e -> e
             | None ->
               let seq = next_seq t in
               let id = alloc_download_id t in
               let e =
                 { id
                 ; seq
                 ; updated_seq = seq
                 ; guid
                 ; url = ""
                 ; suggested_filename = guid
                 ; state = "inProgress"
                 ; total_bytes
                 ; received_bytes
                 ; path = None
                 }
               in
               push_bounded t.downloads e;
               Hashtbl.set t.downloads_by_id ~key:id ~data:e;
               Hashtbl.set t.downloads_by_guid ~key:guid ~data:e;
               e
           in
           let already_terminal =
             String.equal entry.state "completed" || String.equal entry.state "canceled"
           in
           entry.total_bytes <- Int.max entry.total_bytes total_bytes;
           entry.received_bytes <- Int.max entry.received_bytes received_bytes;
           if not (already_terminal && String.equal state "inProgress")
           then (
             let changed =
               (not (String.equal entry.state state))
               || (not already_terminal)
             in
             entry.state <- state;
             if changed then entry.updated_seq <- next_seq t;
             if String.equal state "completed"
             then finalize_download_file t entry ~cdp_file_path;
             notify_download_waiters t))
       | "Target.targetCreated" ->
         (match assoc_find fields "targetInfo" with
          | Some (`Assoc tf) ->
            let kind = string_field tf "type" in
            let tid = string_field tf "targetId" in
            let url = string_field tf "url" in
            let title = string_field tf "title" in
            if String.equal kind "page"
               && (not (String.is_empty tid))
               && is_user_page_url url
            then ignore (upsert_tab t ~target_id:tid ~url ~title ~record_seq:true : tab_entry)
          | _ -> ())
       | "Target.targetInfoChanged" ->
         (match assoc_find fields "targetInfo" with
          | Some (`Assoc tf) ->
            let kind = string_field tf "type" in
            let tid = string_field tf "targetId" in
            let url = string_field tf "url" in
            let title = string_field tf "title" in
            if String.equal kind "page" && not (String.is_empty tid)
            then (
              match Hashtbl.find t.tabs_by_target tid with
              | Some tab ->
                if not (String.is_empty url) then tab.url <- url;
                if not (String.is_empty title) then tab.title <- title
              | None ->
                if is_user_page_url url
                then
                  ignore (upsert_tab t ~target_id:tid ~url ~title ~record_seq:true : tab_entry))
          | _ -> ())
       | "Target.targetDestroyed" ->
         let tid = string_field fields "targetId" in
         if not (String.is_empty tid) then remove_tab t ~target_id:tid
       | "Page.javascriptDialogOpening" ->
         let kind =
           match string_field fields "type" with
           | "" -> "alert"
           | k -> k
         in
         let message =
           Ixprobe_core.Utf8.truncate_bytes (string_field fields "message") ~max_bytes:1000
         in
         let default_prompt =
           Ixprobe_core.Utf8.truncate_bytes (string_field fields "defaultPrompt") ~max_bytes:400
         in
         let url =
           Ixprobe_core.Utf8.truncate_bytes (string_field fields "url") ~max_bytes:400
         in
         let seq = next_seq t in
         let info = { seq; kind; message; default_prompt; url } in
         t.open_dialog <- Some info;
         let waiters = t.dialog_waiters in
         t.dialog_waiters <- [];
         List.iter waiters ~f:(fun iv -> Ivar.fill_if_empty iv info)
       | "Page.javascriptDialogClosed" ->
         clear_open_dialog t
       | "Page.frameNavigated" ->
         (match assoc_find fields "frame" with
          | Some (`Assoc ff) ->
            let is_main =
              match assoc_find ff "parentId" with
              | None | Some `Null | Some (`String "") -> true
              | _ -> false
            in
            if is_main
            then (
              let url = string_field ff "url" in
              if not (String.is_empty url) then t.current_url <- url)
          | _ -> ())
       | _ -> ())
    | _ -> ()
  ;;

  let delta_since t ~since_seq =
    let console_errs = ref [] in
    let page_errs = ref [] in
    Queue.iter t.console ~f:(fun e ->
      if e.seq > since_seq && String.equal e.level "error"
      then
        if String.equal e.kind "pageerror"
        then page_errs := e.text :: !page_errs
        else console_errs := e.text :: !console_errs);
    let failed_reqs = ref [] in
    Queue.iter t.network ~f:(fun n ->
      if n.seq > since_seq && n.failed
      then
        failed_reqs :=
          `Assoc
            [ "id", `String n.id
            ; "method", `String n.method_
            ; "url", `String n.url
            ; "status", `Int n.status
            ; "error", `String n.error_text
            ]
          :: !failed_reqs);
    let console_errs = List.rev !console_errs in
    let page_errs = List.rev !page_errs in
    let failed_reqs = List.rev !failed_reqs in
    let new_dls = ref [] in
    Queue.iter t.downloads ~f:(fun d ->
      if d.updated_seq > since_seq
      then
        new_dls :=
          `Assoc
            (List.filter_opt
               [ Some ("id", `String d.id)
               ; Some ("guid", `String d.guid)
               ; Some ("filename", `String d.suggested_filename)
               ; Some ("state", `String d.state)
               ; Some ("bytes", `Int d.received_bytes)
               ; Option.map d.path ~f:(fun p -> "path", `String p)
               ])
          :: !new_dls);
    let new_dls = List.rev !new_dls in
    let new_tabs =
      tabs_list t
      |> List.filter ~f:(fun tab ->
        tab.created_seq > since_seq
        && not (Option.equal String.equal t.active_target_id (Some tab.target_id)))
      |> List.map ~f:(fun tab ->
        `Assoc
          [ "id", `String tab.id
          ; "url", `String tab.url
          ; "title", `String tab.title
          ])
    in
    `Assoc
      ([ "new_console_errors", `Int (List.length console_errs)
       ; "new_page_errors", `Int (List.length page_errs)
       ; "new_failed_requests", `Int (List.length failed_reqs)
       ; ( "console_error_previews"
         , `List (List.take console_errs 5 |> List.map ~f:(fun s -> `String s)) )
       ; ( "page_error_previews"
         , `List (List.take page_errs 5 |> List.map ~f:(fun s -> `String s)) )
       ; "failed_request_previews", `List (List.take failed_reqs 5)
       ]
       @
       (if List.is_empty new_dls
        then []
        else
          [ "new_downloads", `Int (List.length new_dls)
          ; "download_previews", `List (List.take new_dls 5)
          ])
       @
       (if List.is_empty new_tabs
        then []
        else
          [ "new_tabs", `Int (List.length new_tabs)
          ; "tab_previews", `List (List.take new_tabs 5)
          ])
       @
       match t.open_dialog with
       | Some d -> [ "dialog_open", dialog_to_yojson d ]
       | None -> [])
  ;;

  let console_list t ~level ~since_last ~limit =
    let min_seq = if since_last then t.last_console_seq else 0 in
    let matches_level l =
      match String.lowercase level with
      | "all" | "" -> true
      | "error" -> String.equal l "error"
      | "warn" -> String.equal l "warn" || String.equal l "error"
      | other -> String.equal l other
    in
    let items =
      Queue.to_list t.console
      |> List.filter ~f:(fun e -> e.seq > min_seq && matches_level e.level)
    in
    t.last_console_seq <- t.next_seq;
    let total = List.length items in
    let kept =
      if total <= limit then items else List.drop items (total - limit)
    in
    ( total
    , List.map kept ~f:(fun e ->
        `Assoc
          [ "seq", `Int e.seq
          ; "kind", `String e.kind
          ; "level", `String e.level
          ; "text", `String e.text
          ]) )
  ;;

  let network_list t ~failed_only ~since_last ~limit =
    let min_seq = if since_last then t.last_network_seq else 0 in
    let items =
      Queue.to_list t.network
      |> List.filter ~f:(fun n -> n.seq > min_seq && ((not failed_only) || n.failed))
    in
    t.last_network_seq <- t.next_seq;
    let total = List.length items in
    let kept =
      if total <= limit then items else List.drop items (total - limit)
    in
    ( total
    , List.map kept ~f:(fun n ->
        `Assoc
          [ "id", `String n.id
          ; "seq", `Int n.seq
          ; "method", `String n.method_
          ; "url", `String n.url
          ; "status", `Int n.status
          ; "mime_type", `String n.mime_type
          ; "failed", `Bool n.failed
          ; "error", `String n.error_text
          ]) )
  ;;

  let download_entry_to_yojson (d : download_entry) =
    `Assoc
      (List.filter_opt
         [ Some ("id", `String d.id)
         ; Some ("seq", `Int d.seq)
         ; Some ("guid", `String d.guid)
         ; Some ("url", `String d.url)
         ; Some ("filename", `String d.suggested_filename)
         ; Some ("state", `String d.state)
         ; Some ("total_bytes", `Int d.total_bytes)
         ; Some ("received_bytes", `Int d.received_bytes)
         ; Option.map d.path ~f:(fun p -> "path", `String p)
         ])
  ;;

  let downloads_list t ~since_last ~limit =
    let min_seq = if since_last then t.last_downloads_seq else 0 in
    let items =
      Queue.to_list t.downloads
      |> List.filter ~f:(fun d -> d.updated_seq > min_seq)
    in
    t.last_downloads_seq <- t.next_seq;
    let total = List.length items in
    let kept =
      if total <= limit then items else List.drop items (total - limit)
    in
    let completed =
      List.filter kept ~f:(fun d ->
        String.equal d.state "completed" && Option.is_some d.path)
    in
    total, List.map kept ~f:download_entry_to_yojson, completed
  ;;

  let all_errors t =
    let c_errs =
      Queue.to_list t.console
      |> List.filter ~f:(fun e ->
        String.equal e.level "error" && String.equal e.kind "console")
      |> List.map ~f:(fun e -> e.text)
    in
    let p_errs =
      Queue.to_list t.console
      |> List.filter ~f:(fun e -> String.equal e.kind "pageerror")
      |> List.map ~f:(fun e -> e.text)
    in
    let net_errs =
      Queue.to_list t.network
      |> List.filter ~f:(fun n -> n.failed)
      |> List.map ~f:(fun n ->
        `Assoc
          [ "id", `String n.id
          ; "method", `String n.method_
          ; "url", `String n.url
          ; "status", `Int n.status
          ; "error", `String n.error_text
          ])
    in
    c_errs, p_errs, net_errs
  ;;
end

module Client = struct
  type listener =
    { session_id : string option
    ; callback : method_:string -> params:Yojson.Safe.t -> unit
    }

  type t =
    { writer : Writer.t
    ; mutable closed : bool
    ; mutable next_id : int
    ; mutable next_listener_id : int
    ; pending : (int, (Yojson.Safe.t, string) Result.t Ivar.t) Hashtbl.t
    ; listeners : (int, listener) Hashtbl.t
    ; events : Events.t
    ; closed_ivar : unit Ivar.t
    }

  let add_listener ?session_id t ~f =
    t.next_listener_id <- t.next_listener_id + 1;
    let id = t.next_listener_id in
    Hashtbl.set t.listeners ~key:id ~data:{ session_id; callback = f };
    id
  ;;

  let remove_listener t id = Hashtbl.remove t.listeners id

  let random_mask () =
    let b = Bytes.create 4 in
    for i = 0 to 3 do
      Bytes.set b i (Char.of_int_exn (Random.int 256))
    done;
    Bytes.to_string b
  ;;

  let random_ws_key () =
    let b = Bytes.create 16 in
    for i = 0 to 15 do
      Bytes.set b i (Char.of_int_exn (Random.int 256))
    done;
    Ixprobe_core.Base64.encode (Bytes.to_string b)
  ;;

  let fail_all_pending t reason =
    Hashtbl.iter t.pending ~f:(fun iv -> Ivar.fill_if_empty iv (Error reason));
    Hashtbl.clear t.pending;
    t.closed <- true;
    Ivar.fill_if_empty t.closed_ivar ()
  ;;

  let send_frame t ~opcode payload =
    if t.closed || Writer.is_closed t.writer
    then ()
    else (
      let frame =
        Ixprobe_core.Websocket.encode_frame ~mask:(random_mask ()) ~opcode payload
      in
      Writer.write t.writer frame)
  ;;

  let handle_text_message t text =
    match Or_error.try_with (fun () -> Yojson.Safe.from_string text) with
    | Error _ -> ()
    | Ok (`Assoc fields) ->
      let assoc_find k = List.Assoc.find fields k ~equal:String.equal in
      (match assoc_find "id" with
       | Some (`Int id) ->
         (match Hashtbl.find_and_remove t.pending id with
          | None -> ()
          | Some iv ->
            (match assoc_find "error" with
             | Some err ->
               let msg =
                 match err with
                 | `Assoc ef ->
                   (match List.Assoc.find ef "message" ~equal:String.equal with
                    | Some (`String m) -> m
                    | _ -> Yojson.Safe.to_string err)
                 | _ -> Yojson.Safe.to_string err
               in
               Ivar.fill_if_empty iv (Error msg)
             | None ->
               let result = assoc_find "result" |> Option.value ~default:(`Assoc []) in
               Ivar.fill_if_empty iv (Ok result)))
       | _ ->
         (match assoc_find "method" with
          | Some (`String method_) ->
            let params = assoc_find "params" |> Option.value ~default:(`Assoc []) in
            let event_sid =
              match assoc_find "sessionId" with
              | Some (`String s) -> Some s
              | _ -> None
            in
            Hashtbl.iter t.listeners ~f:(fun { session_id; callback } ->
              let matches =
                match session_id with
                | None -> true
                | Some want -> Option.equal String.equal (Some want) event_sid
              in
              if matches then callback ~method_ ~params);
            Events.handle_event t.events ~method_ ~params
          | _ -> ()))
    | Ok _ -> ()
  ;;

  let read_headers reader =
    let buf = Buffer.create 512 in
    let rec loop () =
      match%bind Reader.read_line reader with
      | `Eof -> return (Error "EOF while reading WebSocket handshake.")
      | `Ok line ->
        let clean = String.rstrip line ~drop:(Char.equal '\r') in
        if String.is_empty clean
        then return (Ok (Buffer.contents buf))
        else (
          Buffer.add_string buf clean;
          Buffer.add_char buf '\n';
          if Buffer.length buf > 16384
          then return (Error "WebSocket handshake headers too large.")
          else loop ())
    in
    loop ()
  ;;

  let connect ~ws_url ~events =
    match Url_parts.parse ws_url with
    | Error msg -> Deferred.Or_error.error_string msg
    | Ok { scheme; host; port; path } ->
      if not (String.equal scheme "ws")
      then Deferred.Or_error.errorf "Expected ws:// URL, got %S" ws_url
      else (
        let where =
          Tcp.Where_to_connect.of_host_and_port { Host_and_port.host; port }
        in
        match%bind
          Monitor.try_with_or_error (fun () -> Tcp.connect where)
        with
        | Error _ as err -> Deferred.return err
        | Ok (_sock, reader, writer) ->
          let key = random_ws_key () in
          let expected_accept = Ixprobe_core.Websocket.accept_key ~client_key:key in
          Writer.writef
            writer
            "GET %s HTTP/1.1\r\n\
             Host: %s:%d\r\n\
             Upgrade: websocket\r\n\
             Connection: Upgrade\r\n\
             Sec-WebSocket-Key: %s\r\n\
             Sec-WebSocket-Version: 13\r\n\r\n"
            path
            host
            port
            key;
          let%bind () = Writer.flushed writer in
          (match%bind read_headers reader with
           | Error msg ->
             let%bind () = Writer.close writer in
             let%map () = Reader.close reader in
             Or_error.error_string msg
           | Ok headers ->
             let lines = String.split_lines headers in
             let status_ok =
               match lines with
               | first :: _ -> String.is_substring first ~substring:" 101"
               | [] -> false
             in
             let accept_ok =
               List.exists lines ~f:(fun line ->
                 match String.lsplit2 line ~on:':' with
                 | Some (k, v) ->
                   String.Caseless.equal (String.strip k) "sec-websocket-accept"
                   && String.equal (String.strip v) expected_accept
                 | None -> false)
             in
             if not (status_ok && accept_ok)
             then (
               let%bind () = Writer.close writer in
               let%map () = Reader.close reader in
               Or_error.errorf "WebSocket handshake rejected by %s" ws_url)
             else (
               let t =
                 { writer
                 ; closed = false
                 ; next_id = 0
                 ; next_listener_id = 0
                 ; pending = Int.Table.create ()
                 ; listeners = Int.Table.create ()
                 ; events
                 ; closed_ivar = Ivar.create ()
                 }
               in
               let read_buf = Buffer.create 4096 in
               let frag_buf = Buffer.create 4096 in
               let in_frag = ref false in
               let chunk = Bytes.create 65536 in
               let rec drain_frames () =
                 let data = Buffer.contents read_buf in
                 match Ixprobe_core.Websocket.decode_one data with
                 | Error err -> fail_all_pending t err
                 | Ok `Need_more -> ()
                 | Ok (`Frame (frame, rest)) ->
                   Buffer.clear read_buf;
                   Buffer.add_string read_buf rest;
                   (match frame.opcode with
                    | Ping -> send_frame t ~opcode:Pong frame.payload
                    | Pong -> ()
                    | Close -> fail_all_pending t "CDP WebSocket closed by browser."
                    | Text | Binary ->
                      if frame.fin && not !in_frag
                      then handle_text_message t frame.payload
                      else (
                        Buffer.clear frag_buf;
                        Buffer.add_string frag_buf frame.payload;
                        in_frag := true;
                        if frame.fin
                        then (
                          in_frag := false;
                          handle_text_message t (Buffer.contents frag_buf);
                          Buffer.clear frag_buf))
                    | Continuation ->
                      if !in_frag
                      then (
                        Buffer.add_string frag_buf frame.payload;
                        if frame.fin
                        then (
                          in_frag := false;
                          handle_text_message t (Buffer.contents frag_buf);
                          Buffer.clear frag_buf)));
                   if not t.closed then drain_frames ()
               in
               let rec read_loop () =
                 if t.closed
                 then return ()
                 else (
                   match%bind Reader.read reader chunk with
                   | `Eof ->
                     fail_all_pending t "CDP WebSocket connection closed.";
                     return ()
                   | `Ok n ->
                     Buffer.add_subbytes read_buf chunk ~pos:0 ~len:n;
                     drain_frames ();
                     read_loop ())
               in
               don't_wait_for
                 (Monitor.protect
                    ~finally:(fun () ->
                      fail_all_pending t "CDP WebSocket closed.";
                      let%bind () = Writer.close writer in
                      Reader.close reader)
                    read_loop);
               Deferred.Or_error.return t)))
  ;;

  let call ?session_id ?(timeout = Time_float.Span.of_sec 30.) t ~method_ ~params =
    if t.closed
    then Deferred.return (Error (`Protocol "CDP connection is closed."))
    else (
      t.next_id <- t.next_id + 1;
      let id = t.next_id in
      let iv = Ivar.create () in
      Hashtbl.set t.pending ~key:id ~data:iv;
      let fields =
        List.filter_opt
          [ Some ("id", `Int id)
          ; Some ("method", `String method_)
          ; Some ("params", params)
          ; Option.map session_id ~f:(fun sid -> "sessionId", `String sid)
          ]
      in
      send_frame t ~opcode:Text (Yojson.Safe.to_string (`Assoc fields));
      match%map Clock.with_timeout timeout (Ivar.read iv) with
      | `Timeout ->
        Hashtbl.remove t.pending id;
        Error (`Timeout (sprintf "CDP call %s timed out." method_))
      | `Result (Ok json) -> Ok json
      | `Result (Error msg) -> Error (`Target msg))
  ;;

  let close t =
    if t.closed
    then return ()
    else (
      send_frame t ~opcode:Close "";
      fail_all_pending t "CDP client closed.";
      Writer.close t.writer)
  ;;

  let is_closed t = t.closed
  let events t = t.events
end

module Process_browser = struct
  type t =
    { process : Process.t
    ; ws_url : string
    ; headed : bool
    }

  let ws_url t = t.ws_url
  let headed t = t.headed

  let extract_ws_url line =
    match String.substr_index line ~pattern:"DevTools listening on " with
    | None -> None
    | Some idx ->
      let rest =
        String.drop_prefix line (idx + String.length "DevTools listening on ")
        |> String.strip
      in
      if String.is_prefix rest ~prefix:"ws://" then Some rest else None
  ;;

  let launch ~binary ~profile_dir ~headed ~viewport ?initial_url () =
    let { Ixprobe_core.Viewport.width; height } = viewport in
    Core_unix.mkdir_p ~perm:0o700 profile_dir;
    let base_args =
      [ "--remote-debugging-port=0"
      ; "--user-data-dir=" ^ profile_dir
      ; "--no-first-run"
      ; "--no-default-browser-check"
      ; "--disable-background-networking"
      ; "--disable-sync"
      ; "--metrics-recording-only"
      ; "--disable-component-update"
      ; "--password-store=basic"
      ; sprintf "--window-size=%d,%d" width height
      ]
    in
    let mode_args = if headed then [] else [ "--headless=new" ] in
    let url_args =
      match initial_url with
      | Some u when not (String.is_empty u) -> [ u ]
      | _ -> [ "about:blank" ]
    in
    match%bind
      Process.create ~prog:binary ~args:(base_args @ mode_args @ url_args) ()
    with
    | Error _ as err -> Deferred.return err
    | Ok process ->
      let stderr = Process.stderr process in
      let stdout = Process.stdout process in
      don't_wait_for (Reader.drain stdout);
      let ws_ivar = Ivar.create () in
      let recent_stderr = Queue.create () in
      let rec read_stderr () =
        match%bind Reader.read_line stderr with
        | `Eof ->
          let msg = Queue.to_list recent_stderr |> String.concat ~sep:" | " in
          Ivar.fill_if_empty
            ws_ivar
            (Error
               (if String.is_empty msg
                then "Browser exited before exposing a CDP WebSocket URL."
                else "Browser exited before CDP ready: " ^ msg));
          return ()
        | `Ok line ->
          if Queue.length recent_stderr >= 10
          then ignore (Queue.dequeue recent_stderr);
          Queue.enqueue recent_stderr (Ixprobe_core.Utf8.truncate_bytes line ~max_bytes:200);
          (match extract_ws_url line with
           | Some ws -> Ivar.fill_if_empty ws_ivar (Ok ws)
           | None -> ());
          read_stderr ()
      in
      don't_wait_for (read_stderr ());
      (match%bind
         Clock.with_timeout (Time_float.Span.of_sec 15.) (Ivar.read ws_ivar)
       with
       | `Timeout ->
         Process.send_signal process Signal.term;
         Deferred.Or_error.error_string
           "Timed out waiting for browser to expose a CDP WebSocket URL."
       | `Result (Error msg) -> Deferred.Or_error.error_string msg
       | `Result (Ok ws_url) -> Deferred.Or_error.return { process; ws_url; headed })
  ;;

  let stop ?cdp t =
    let%bind () =
      match cdp with
      | Some client when not (Client.is_closed client) ->
        let%bind _ =
          Client.call
            ~timeout:(Time_float.Span.of_sec 3.)
            client
            ~method_:"Browser.close"
            ~params:(`Assoc [])
        in
        Client.close client
      | _ -> return ()
    in
    let exited = Process.wait t.process in
    match%bind Clock.with_timeout (Time_float.Span.of_sec 3.) exited with
    | `Result _ -> return ()
    | `Timeout ->
      Process.send_signal t.process Signal.term;
      (match%bind Clock.with_timeout (Time_float.Span.of_sec 2.) exited with
       | `Result _ -> return ()
       | `Timeout ->
         Process.send_signal t.process Signal.kill;
         let%map _ = exited in
         ())
  ;;
end

module Plain_browser = struct
  type t =
    { process : Process.t
    ; exited : Core_unix.Exit_or_signal.t Deferred.t
    }

  let is_exited t = Deferred.is_determined t.exited

  let launch ~binary ~profile_dir ~viewport ?initial_url () =
    let { Ixprobe_core.Viewport.width; height } = viewport in
    Core_unix.mkdir_p ~perm:0o700 profile_dir;
    let base_args =
      [ "--user-data-dir=" ^ profile_dir
      ; "--no-first-run"
      ; "--no-default-browser-check"
      ; "--password-store=basic"
      ; sprintf "--window-size=%d,%d" width height
      ]
    in
    let url_args =
      match initial_url with
      | Some u when not (String.is_empty u) -> [ u ]
      | _ -> [ "about:blank" ]
    in
    match%bind Process.create ~prog:binary ~args:(base_args @ url_args) () with
    | Error _ as err -> Deferred.return err
    | Ok process ->
      don't_wait_for (Reader.drain (Process.stdout process));
      don't_wait_for (Reader.drain (Process.stderr process));
      let exited = Process.wait process in
      let%map () = Clock.after (Time_float.Span.of_ms 300.) in
      if Deferred.is_determined exited
      then Or_error.error_string "Browser exited immediately after launch."
      else Ok { process; exited }
  ;;

  let stop t =
    if Deferred.is_determined t.exited
    then return ()
    else (
      Process.send_signal t.process Signal.term;
      match%bind Clock.with_timeout (Time_float.Span.of_sec 5.) t.exited with
      | `Result _ -> return ()
      | `Timeout ->
        Process.send_signal t.process Signal.kill;
        let%map _ = t.exited in
        ())
  ;;
end

module Host_guard = struct
  type t = { cache : bool String.Table.t }

  let create () = { cache = String.Table.create () }

  let proxy_configured ~scheme =
    let vars =
      if String.Caseless.equal scheme "https"
      then [ "HTTPS_PROXY"; "https_proxy"; "ALL_PROXY"; "all_proxy" ]
      else [ "HTTP_PROXY"; "http_proxy"; "ALL_PROXY"; "all_proxy" ]
    in
    List.exists vars ~f:(fun v ->
      match Sys.getenv v with
      | Some s when not (String.is_empty (String.strip s)) -> true
      | _ -> false)
  ;;

  let is_public_host t ~scheme host =
    let key = String.lowercase scheme ^ ":" ^ String.lowercase host in
    match Hashtbl.find t.cache key with
    | Some res -> Deferred.return res
    | None ->
      let%map res =
        match Ixprobe_core.Public_host.classify_host host with
        | `Non_public -> Deferred.return false
        | `Public_literal -> Deferred.return true
        | `Needs_dns h ->
          (match%map
             Monitor.try_with_or_error (fun () ->
               Unix.Addr_info.get
                 ~host:h
                 [ Unix.Addr_info.AI_SOCKTYPE Unix.SOCK_STREAM ])
           with
           | Error _ -> proxy_configured ~scheme
           | Ok [] -> proxy_configured ~scheme
           | Ok infos ->
             List.for_all infos ~f:(fun info ->
               match info.ai_addr with
               | Unix.ADDR_INET (inet, _) ->
                 Ixprobe_core.Public_host.is_public_ip (Unix.Inet_addr.to_string inet)
               | Unix.ADDR_UNIX _ -> false))
      in
      Hashtbl.set t.cache ~key ~data:res;
      res
  ;;

  let is_public_http_url t raw =
    match Ixprobe_core.Public_host.parse_http_url raw with
    | Error _ -> Deferred.return false
    | Ok { scheme; host } -> is_public_host t ~scheme host
  ;;
end
