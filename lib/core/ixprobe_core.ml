open! Core

module Utf8 = struct
  let truncate_bytes text ~max_bytes =
    if String.length text <= max_bytes
    then text
    else if max_bytes <= 0
    then ""
    else (
      let rec safe_prefix i =
        if i <= 0
        then 0
        else if Char.to_int text.[i] land 0xC0 = 0x80
        then safe_prefix (i - 1)
        else i
      in
      let cut = safe_prefix max_bytes in
      String.prefix text cut)
  ;;
end

module Slug = struct
  type t = string [@@deriving sexp, compare, equal]

  let is_alnum = function
    | 'a' .. 'z' | '0' .. '9' -> true
    | _ -> false
  ;;

  let of_string raw =
    let s = String.strip raw in
    let len = String.length s in
    if len < 1 || len > 63
    then Error "Session name must be between 1 and 63 bytes."
    else if not (is_alnum s.[0] && is_alnum s.[len - 1])
    then Error "Session name must start and end with [a-z0-9]."
    else (
      let rec check i prev_hyphen =
        if i >= len
        then Ok s
        else (
          match s.[i] with
          | c when is_alnum c -> check (i + 1) false
          | '-' when not prev_hyphen -> check (i + 1) true
          | '-' -> Error "Session name must not contain consecutive hyphens."
          | _ ->
            Error
              "Session name may contain only lowercase ASCII letters, digits, \
               and single hyphens.")
      in
      check 0 false)
  ;;

  let to_string t = t
end

module Viewport = struct
  type t =
    { width : int
    ; height : int
    }
  [@@deriving sexp, compare, equal]

  let default = { width = 1280; height = 800 }
  let mobile = { width = 375; height = 812 }

  let parse raw =
    match String.lowercase (String.strip raw) with
    | "desktop" -> Ok default
    | "mobile" -> Ok mobile
    | s ->
      (match String.split s ~on:'x' with
       | [ w; h ] ->
         (match Int.of_string_opt w, Int.of_string_opt h with
          | Some width, Some height
            when width >= 200
                 && width <= 3840
                 && height >= 200
                 && height <= 4320 -> Ok { width; height }
          | _ ->
            Error
              "Viewport dimensions must be WxH integers within 200..3840 x \
               200..4320 (or 'desktop' / 'mobile').")
       | _ ->
         Error
           "Viewport must be WxH (e.g. 1280x800) or a preset ('desktop', \
            'mobile').")
  ;;

  let to_yojson { width; height } =
    `Assoc [ "width", `Int width; "height", `Int height ]
  ;;
end

module Error_domain = struct
  type t =
    | Contract
    | Environment
    | Target
    | Timeout
    | Protocol
  [@@deriving sexp, compare, equal]

  let to_string = function
    | Contract -> "contract"
    | Environment -> "environment"
    | Target -> "target"
    | Timeout -> "timeout"
    | Protocol -> "protocol"
  ;;

  let of_string = function
    | "contract" -> Some Contract
    | "environment" -> Some Environment
    | "target" -> Some Target
    | "timeout" -> Some Timeout
    | "protocol" -> Some Protocol
    | _ -> None
  ;;
end

module Envelope = struct
  let success ?next ~result () =
    let fields = [ "ok", `Bool true; "result", result ] in
    let fields =
      match next with
      | None -> fields
      | Some n -> fields @ [ "next", `String n ]
    in
    `Assoc fields
  ;;

  let failure ?next ~domain ~code ~message () =
    let error =
      `Assoc
        [ "domain", `String (Error_domain.to_string domain)
        ; "code", `String code
        ; "message", `String (Utf8.truncate_bytes message ~max_bytes:1000)
        ]
    in
    let fields = [ "ok", `Bool false; "error", error ] in
    let fields =
      match next with
      | None -> fields
      | Some n -> fields @ [ "next", `String n ]
    in
    `Assoc fields
  ;;

  let render json = Yojson.Safe.to_string json
end

module Base64 = struct
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  ;;

  let encode input =
    let len = String.length input in
    let buf = Buffer.create (((len + 2) / 3) * 4) in
    let rec loop i =
      if i >= len
      then ()
      else (
        let b0 = Char.to_int input.[i] in
        let has1 = i + 1 < len in
        let has2 = i + 2 < len in
        let b1 = if has1 then Char.to_int input.[i + 1] else 0 in
        let b2 = if has2 then Char.to_int input.[i + 2] else 0 in
        let triple = (b0 lsl 16) lor (b1 lsl 8) lor b2 in
        Buffer.add_char buf alphabet.[(triple lsr 18) land 0x3F];
        Buffer.add_char buf alphabet.[(triple lsr 12) land 0x3F];
        Buffer.add_char
          buf
          (if has1 then alphabet.[(triple lsr 6) land 0x3F] else '=');
        Buffer.add_char buf (if has2 then alphabet.[triple land 0x3F] else '=');
        loop (i + 3))
    in
    loop 0;
    Buffer.contents buf
  ;;

  let decode_val = function
    | 'A' .. 'Z' as c -> Some (Char.to_int c - Char.to_int 'A')
    | 'a' .. 'z' as c -> Some (Char.to_int c - Char.to_int 'a' + 26)
    | '0' .. '9' as c -> Some (Char.to_int c - Char.to_int '0' + 52)
    | '+' -> Some 62
    | '/' -> Some 63
    | _ -> None
  ;;

  let decode input =
    let len = String.length input in
    let buf = Buffer.create ((len * 3) / 4) in
    let acc = ref 0 in
    let bits = ref 0 in
    let ok = ref true in
    let padding_seen = ref false in
    for i = 0 to len - 1 do
      if !ok
      then (
        match input.[i] with
        | ' ' | '\t' | '\r' | '\n' -> ()
        | '=' -> padding_seen := true
        | c ->
          if !padding_seen
          then ok := false
          else (
            match decode_val c with
            | None -> ok := false
            | Some v ->
              acc := (!acc lsl 6) lor v;
              bits := !bits + 6;
              if !bits >= 8
              then (
                bits := !bits - 8;
                Buffer.add_char buf (Char.of_int_exn ((!acc lsr !bits) land 0xFF)))))
    done;
    if !ok then Ok (Buffer.contents buf) else Error "Invalid base64 input."
  ;;
end

module Sha1 = struct
  let rotl32 x n =
    Int32.bit_or (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n))
  ;;

  let digest_bytes input =
    let msg_len = String.length input in
    let bit_len = Int64.(of_int msg_len * 8L) in
    let pad_len =
      let rem = (msg_len + 9) mod 64 in
      if rem = 0 then 0 else 64 - rem
    in
    let total = msg_len + 1 + pad_len + 8 in
    let data = Bytes.make total '\000' in
    Bytes.From_string.blit ~src:input ~src_pos:0 ~dst:data ~dst_pos:0 ~len:msg_len;
    Bytes.set data msg_len '\x80';
    for i = 0 to 7 do
      let shift = (7 - i) * 8 in
      let byte = Int64.to_int_exn (Int64.bit_and (Int64.shift_right_logical bit_len shift) 0xFFL) in
      Bytes.set data (total - 8 + i) (Char.of_int_exn byte)
    done;
    let h0 = ref 0x67452301l in
    let h1 = ref 0xEFCDAB89l in
    let h2 = ref 0x98BADCFEl in
    let h3 = ref 0x10325476l in
    let h4 = ref 0xC3D2E1F0l in
    let w = Array.create ~len:80 0l in
    let read_be32 pos =
      let b0 = Int32.of_int_exn (Char.to_int (Bytes.get data pos)) in
      let b1 = Int32.of_int_exn (Char.to_int (Bytes.get data (pos + 1))) in
      let b2 = Int32.of_int_exn (Char.to_int (Bytes.get data (pos + 2))) in
      let b3 = Int32.of_int_exn (Char.to_int (Bytes.get data (pos + 3))) in
      Int32.(
        bit_or
          (bit_or (shift_left b0 24) (shift_left b1 16))
          (bit_or (shift_left b2 8) b3))
    in
    let num_chunks = total / 64 in
    for chunk = 0 to num_chunks - 1 do
      let base = chunk * 64 in
      for i = 0 to 15 do
        w.(i) <- read_be32 (base + (i * 4))
      done;
      for i = 16 to 79 do
        let w3 = w.(i - 3)
        and w8 = w.(i - 8)
        and w14 = w.(i - 14)
        and w16 = w.(i - 16) in
        let x = Int32.(bit_xor (bit_xor w3 w8) (bit_xor w14 w16)) in
        w.(i) <- rotl32 x 1
      done;
      let a = ref !h0 in
      let b = ref !h1 in
      let c = ref !h2 in
      let d = ref !h3 in
      let e = ref !h4 in
      for i = 0 to 79 do
        let f, k =
          if i < 20
          then
            Int32.(bit_or (bit_and !b !c) (bit_and (bit_not !b) !d)), 0x5A827999l
          else if i < 40
          then Int32.(bit_xor (bit_xor !b !c) !d), 0x6ED9EBA1l
          else if i < 60
          then
            ( Int32.(
                bit_or
                  (bit_or (bit_and !b !c) (bit_and !b !d))
                  (bit_and !c !d))
            , 0x8F1BBCDCl )
          else Int32.(bit_xor (bit_xor !b !c) !d), 0xCA62C1D6l
        in
        let temp = Int32.(rotl32 !a 5 + f + !e + k + w.(i)) in
        e := !d;
        d := !c;
        c := rotl32 !b 30;
        b := !a;
        a := temp
      done;
      h0 := Int32.(!h0 + !a);
      h1 := Int32.(!h1 + !b);
      h2 := Int32.(!h2 + !c);
      h3 := Int32.(!h3 + !d);
      h4 := Int32.(!h4 + !e)
    done;
    let out = Bytes.create 20 in
    let write_be32 pos v =
      Bytes.set out pos (Char.of_int_exn (Int32.to_int_exn (Int32.bit_and (Int32.shift_right_logical v 24) 0xFFl)));
      Bytes.set out (pos + 1) (Char.of_int_exn (Int32.to_int_exn (Int32.bit_and (Int32.shift_right_logical v 16) 0xFFl)));
      Bytes.set out (pos + 2) (Char.of_int_exn (Int32.to_int_exn (Int32.bit_and (Int32.shift_right_logical v 8) 0xFFl)));
      Bytes.set out (pos + 3) (Char.of_int_exn (Int32.to_int_exn (Int32.bit_and v 0xFFl)))
    in
    write_be32 0 !h0;
    write_be32 4 !h1;
    write_be32 8 !h2;
    write_be32 12 !h3;
    write_be32 16 !h4;
    Bytes.to_string out
  ;;
end

module Sha256 = struct
  let rotr32 x n =
    Int32.bit_or (Int32.shift_right_logical x n) (Int32.shift_left x (32 - n))
  ;;

  let k =
    [| 0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l
     ; 0x3956c25bl; 0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l
     ; 0xd807aa98l; 0x12835b01l; 0x243185bel; 0x550c7dc3l
     ; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l; 0xc19bf174l
     ; 0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl
     ; 0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal
     ; 0x983e5152l; 0xa831c66dl; 0xb00327c8l; 0xbf597fc7l
     ; 0xc6e00bf3l; 0xd5a79147l; 0x06ca6351l; 0x14292967l
     ; 0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl; 0x53380d13l
     ; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l
     ; 0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l
     ; 0xd192e819l; 0xd6990624l; 0xf40e3585l; 0x106aa070l
     ; 0x19a4c116l; 0x1e376c08l; 0x2748774cl; 0x34b0bcb5l
     ; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl; 0x682e6ff3l
     ; 0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l
     ; 0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l
    |]
  ;;

  let hex input =
    let msg_len = String.length input in
    let bit_len = Int64.(of_int msg_len * 8L) in
    let pad_len =
      let rem = (msg_len + 9) mod 64 in
      if rem = 0 then 0 else 64 - rem
    in
    let total = msg_len + 1 + pad_len + 8 in
    let data = Bytes.make total '\000' in
    Bytes.From_string.blit ~src:input ~src_pos:0 ~dst:data ~dst_pos:0 ~len:msg_len;
    Bytes.set data msg_len '\x80';
    for i = 0 to 7 do
      let shift = (7 - i) * 8 in
      let byte =
        Int64.to_int_exn (Int64.bit_and (Int64.shift_right_logical bit_len shift) 0xFFL)
      in
      Bytes.set data (total - 8 + i) (Char.of_int_exn byte)
    done;
    let h =
      [| 0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al
       ; 0x510e527fl; 0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l
      |]
    in
    let w = Array.create ~len:64 0l in
    let read_be32 pos =
      let b0 = Int32.of_int_exn (Char.to_int (Bytes.get data pos)) in
      let b1 = Int32.of_int_exn (Char.to_int (Bytes.get data (pos + 1))) in
      let b2 = Int32.of_int_exn (Char.to_int (Bytes.get data (pos + 2))) in
      let b3 = Int32.of_int_exn (Char.to_int (Bytes.get data (pos + 3))) in
      Int32.(
        bit_or
          (bit_or (shift_left b0 24) (shift_left b1 16))
          (bit_or (shift_left b2 8) b3))
    in
    for chunk = 0 to (total / 64) - 1 do
      let base = chunk * 64 in
      for i = 0 to 15 do
        w.(i) <- read_be32 (base + (i * 4))
      done;
      for i = 16 to 63 do
        let w15 = w.(i - 15)
        and w2 = w.(i - 2)
        and w16 = w.(i - 16)
        and w7 = w.(i - 7) in
        let s0 =
          Int32.(bit_xor (bit_xor (rotr32 w15 7) (rotr32 w15 18)) (shift_right_logical w15 3))
        in
        let s1 =
          Int32.(bit_xor (bit_xor (rotr32 w2 17) (rotr32 w2 19)) (shift_right_logical w2 10))
        in
        w.(i) <- Int32.(w16 + s0 + w7 + s1)
      done;
      let a = ref h.(0)
      and b = ref h.(1)
      and c = ref h.(2)
      and d = ref h.(3)
      and e = ref h.(4)
      and f = ref h.(5)
      and g = ref h.(6)
      and hh = ref h.(7) in
      for i = 0 to 63 do
        let s1 = Int32.(bit_xor (bit_xor (rotr32 !e 6) (rotr32 !e 11)) (rotr32 !e 25)) in
        let ch = Int32.(bit_xor (bit_and !e !f) (bit_and (bit_not !e) !g)) in
        let temp1 = Int32.(!hh + s1 + ch + k.(i) + w.(i)) in
        let s0 = Int32.(bit_xor (bit_xor (rotr32 !a 2) (rotr32 !a 13)) (rotr32 !a 22)) in
        let maj = Int32.(bit_xor (bit_xor (bit_and !a !b) (bit_and !a !c)) (bit_and !b !c)) in
        let temp2 = Int32.(s0 + maj) in
        hh := !g;
        g := !f;
        f := !e;
        e := Int32.(!d + temp1);
        d := !c;
        c := !b;
        b := !a;
        a := Int32.(temp1 + temp2)
      done;
      h.(0) <- Int32.(h.(0) + !a);
      h.(1) <- Int32.(h.(1) + !b);
      h.(2) <- Int32.(h.(2) + !c);
      h.(3) <- Int32.(h.(3) + !d);
      h.(4) <- Int32.(h.(4) + !e);
      h.(5) <- Int32.(h.(5) + !f);
      h.(6) <- Int32.(h.(6) + !g);
      h.(7) <- Int32.(h.(7) + !hh)
    done;
    let buf = Buffer.create 64 in
    Array.iter h ~f:(fun v ->
      for i = 0 to 3 do
        let shift = (3 - i) * 8 in
        let byte =
          Int32.to_int_exn (Int32.bit_and (Int32.shift_right_logical v shift) 0xFFl)
        in
        Buffer.add_string buf (sprintf "%02x" byte)
      done);
    Buffer.contents buf
  ;;
end

module Websocket = struct
  let magic_guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

  let accept_key ~client_key =
    Sha1.digest_bytes (client_key ^ magic_guid) |> Base64.encode
  ;;

  type opcode =
    | Continuation
    | Text
    | Binary
    | Close
    | Ping
    | Pong
  [@@deriving sexp, compare, equal]

  type frame =
    { fin : bool
    ; opcode : opcode
    ; payload : string
    }
  [@@deriving sexp, compare, equal]

  let opcode_to_int = function
    | Continuation -> 0x0
    | Text -> 0x1
    | Binary -> 0x2
    | Close -> 0x8
    | Ping -> 0x9
    | Pong -> 0xA
  ;;

  let opcode_of_int = function
    | 0x0 -> Ok Continuation
    | 0x1 -> Ok Text
    | 0x2 -> Ok Binary
    | 0x8 -> Ok Close
    | 0x9 -> Ok Ping
    | 0xA -> Ok Pong
    | n -> Error (sprintf "Unsupported WebSocket opcode 0x%x" n)
  ;;

  let encode_frame ?(fin = true) ?mask ~opcode payload =
    let len = String.length payload in
    let buf = Buffer.create (len + 14) in
    let b0 = (if fin then 0x80 else 0x00) lor opcode_to_int opcode in
    Buffer.add_char buf (Char.of_int_exn b0);
    let mask_bit = if Option.is_some mask then 0x80 else 0x00 in
    if len < 126
    then Buffer.add_char buf (Char.of_int_exn (mask_bit lor len))
    else if len <= 0xFFFF
    then (
      Buffer.add_char buf (Char.of_int_exn (mask_bit lor 126));
      Buffer.add_char buf (Char.of_int_exn ((len lsr 8) land 0xFF));
      Buffer.add_char buf (Char.of_int_exn (len land 0xFF)))
    else (
      Buffer.add_char buf (Char.of_int_exn (mask_bit lor 127));
      let len64 = Int64.of_int len in
      for i = 0 to 7 do
        let shift = (7 - i) * 8 in
        let byte =
          Int64.to_int_exn
            (Int64.bit_and (Int64.shift_right_logical len64 shift) 0xFFL)
        in
        Buffer.add_char buf (Char.of_int_exn byte)
      done);
    match mask with
    | None ->
      Buffer.add_string buf payload;
      Buffer.contents buf
    | Some m ->
      assert (String.length m = 4);
      Buffer.add_string buf m;
      for i = 0 to len - 1 do
        let c = Char.to_int payload.[i] lxor Char.to_int m.[i mod 4] in
        Buffer.add_char buf (Char.of_int_exn c)
      done;
      Buffer.contents buf
  ;;

  let decode_one ?(max_payload_bytes = 64 * 1024 * 1024) data =
    let total = String.length data in
    if total < 2
    then Ok `Need_more
    else (
      let b0 = Char.to_int data.[0] in
      let b1 = Char.to_int data.[1] in
      let fin = b0 land 0x80 <> 0 in
      let rsv = b0 land 0x70 in
      if rsv <> 0
      then Error "Unsupported WebSocket RSV bits set."
      else (
        match opcode_of_int (b0 land 0x0F) with
        | Error _ as err -> err
        | Ok opcode ->
          let masked = b1 land 0x80 <> 0 in
          let len7 = b1 land 0x7F in
          let header_len_res =
            if len7 < 126
            then Ok (2, len7)
            else if len7 = 126
            then
              if total < 4
              then Ok (-1, 0)
              else (
                let l =
                  (Char.to_int data.[2] lsl 8) lor Char.to_int data.[3]
                in
                Ok (4, l))
            else if total < 10
            then Ok (-1, 0)
            else (
              let len64 = ref 0L in
              for i = 0 to 7 do
                len64 :=
                  Int64.bit_or
                    (Int64.shift_left !len64 8)
                    (Int64.of_int (Char.to_int data.[2 + i]))
              done;
              if Int64.(!len64 < 0L || !len64 > of_int max_payload_bytes)
              then Error "WebSocket frame exceeds maximum payload size."
              else Ok (10, Int64.to_int_exn !len64))
          in
          (match header_len_res with
           | Error _ as err -> err
           | Ok (-1, _) -> Ok `Need_more
           | Ok (pos, payload_len) ->
             if payload_len > max_payload_bytes
             then Error "WebSocket frame exceeds maximum payload size."
             else (
               let mask_len = if masked then 4 else 0 in
               let frame_end = pos + mask_len + payload_len in
               if total < frame_end
               then Ok `Need_more
               else (
                 let payload =
                   if not masked
                   then String.sub data ~pos ~len:payload_len
                   else (
                     let out = Bytes.create payload_len in
                     for i = 0 to payload_len - 1 do
                       let m = Char.to_int data.[pos + (i mod 4)] in
                       let c = Char.to_int data.[pos + 4 + i] lxor m in
                       Bytes.set out i (Char.of_int_exn c)
                     done;
                     Bytes.to_string out)
                 in
                 let rest =
                   String.sub data ~pos:frame_end ~len:(total - frame_end)
                 in
                 Ok (`Frame ({ fin; opcode; payload }, rest)))))))
  ;;
end

module A11y = struct
  type ref_entry =
    { ref_id : string
    ; backend_node_id : int
    ; role : string
    ; name : string
    }
  [@@deriving sexp, compare, equal]

  type snapshot =
    { outline : string
    ; refs : ref_entry list
    ; total_nodes : int
    ; emitted_nodes : int
    ; truncated : bool
    }

  let interactive_roles =
    String.Set.of_list
      [ "link"
      ; "button"
      ; "textbox"
      ; "searchbox"
      ; "combobox"
      ; "listbox"
      ; "checkbox"
      ; "radio"
      ; "tab"
      ; "menuitem"
      ; "menuitemcheckbox"
      ; "menuitemradio"
      ; "switch"
      ; "slider"
      ; "spinbutton"
      ; "option"
      ; "treeitem"
      ]
  ;;

  let structural_roles =
    String.Set.of_list
      [ "heading"
      ; "main"
      ; "navigation"
      ; "banner"
      ; "contentinfo"
      ; "complementary"
      ; "form"
      ; "dialog"
      ; "alertdialog"
      ; "alert"
      ; "status"
      ; "region"
      ; "table"
      ; "list"
      ; "listitem"
      ; "img"
      ]
  ;;

  let assoc_find fields key =
    List.Assoc.find fields key ~equal:String.equal
  ;;

  let value_to_string = function
    | `Assoc fields ->
      (match assoc_find fields "value" with
       | Some (`String s) -> Some s
       | Some (`Int i) -> Some (Int.to_string i)
       | Some (`Float f) -> Some (Float.to_string f)
       | Some (`Bool b) -> Some (Bool.to_string b)
       | _ -> None)
    | _ -> None
  ;;

  let compact_ws s =
    s
    |> String.split_on_chars ~on:[ ' '; '\t'; '\n'; '\r' ]
    |> List.filter ~f:(Fn.non String.is_empty)
    |> String.concat ~sep:" "
  ;;

  type ax_node =
    { node_id : string
    ; ignored : bool
    ; role : string
    ; name : string
    ; value : string option
    ; backend_node_id : int option
    ; child_ids : string list
    ; props : (string * string) list
    }

  let parse_node = function
    | `Assoc fields ->
      let node_id =
        match assoc_find fields "nodeId" with
        | Some (`String s) -> Some s
        | _ -> None
      in
      Option.map node_id ~f:(fun node_id ->
        let ignored =
          match assoc_find fields "ignored" with
          | Some (`Bool b) -> b
          | _ -> false
        in
        let role =
          assoc_find fields "role"
          |> Option.bind ~f:value_to_string
          |> Option.value ~default:""
        in
        let name =
          assoc_find fields "name"
          |> Option.bind ~f:value_to_string
          |> Option.map ~f:compact_ws
          |> Option.value ~default:""
        in
        let value =
          assoc_find fields "value"
          |> Option.bind ~f:value_to_string
          |> Option.map ~f:compact_ws
          |> Option.bind ~f:(fun s -> if String.is_empty s then None else Some s)
        in
        let backend_node_id =
          match assoc_find fields "backendDOMNodeId" with
          | Some (`Int i) -> Some i
          | _ -> None
        in
        let child_ids =
          match assoc_find fields "childIds" with
          | Some (`List xs) ->
            List.filter_map xs ~f:(function
              | `String s -> Some s
              | _ -> None)
          | _ -> []
        in
        let props =
          match assoc_find fields "properties" with
          | Some (`List ps) ->
            List.filter_map ps ~f:(function
              | `Assoc pf ->
                (match assoc_find pf "name", assoc_find pf "value" with
                 | Some (`String k), Some v ->
                   Option.map (value_to_string v) ~f:(fun vs -> k, vs)
                 | _ -> None)
              | _ -> None)
          | _ -> []
        in
        { node_id
        ; ignored
        ; role
        ; name
        ; value
        ; backend_node_id
        ; child_ids
        ; props
        })
    | _ -> None
  ;;

  let interesting_props props =
    List.filter_map props ~f:(fun (k, v) ->
      match k, v with
      | "level", l -> Some ("level=" ^ l)
      | "disabled", "true" -> Some "disabled"
      | "checked", "true" -> Some "checked"
      | "selected", "true" -> Some "selected"
      | "expanded", (("true" | "false") as e) -> Some ("expanded=" ^ e)
      | "required", "true" -> Some "required"
      | "focused", "true" -> Some "focused"
      | "url", u when not (String.is_empty u) ->
        Some ("url=" ^ Utf8.truncate_bytes u ~max_bytes:120)
      | _ -> None)
  ;;

  let quote_utf8 s = Yojson.Safe.to_string (`String s)

  let compress ?(interactive_only = false) ?(max_nodes = 400) nodes_json =
    let parsed =
      match nodes_json with
      | `List items -> List.filter_map items ~f:parse_node
      | _ -> []
    in
    let by_id = String.Table.create () in
    List.iter parsed ~f:(fun n -> Hashtbl.set by_id ~key:n.node_id ~data:n);
    let lines = ref [] in
    let refs = ref [] in
    let next_ref = ref 0 in
    let emitted = ref 0 in
    let truncated = ref false in
    let visited = String.Hash_set.create () in
    let rec walk depth node_id =
      if !emitted >= max_nodes
      then truncated := true
      else if Hash_set.mem visited node_id
      then ()
      else (
        Hash_set.add visited node_id;
        match Hashtbl.find by_id node_id with
        | None -> ()
        | Some n ->
          let is_interactive = Set.mem interactive_roles n.role in
          let is_structural = Set.mem structural_roles n.role in
          let is_text = String.equal n.role "StaticText" && not (String.is_empty n.name) in
          let should_emit =
            (not n.ignored)
            &&
            if interactive_only
            then is_interactive
            else
              is_interactive
              || is_text
              || (is_structural
                  && ((not (String.is_empty n.name))
                      || not (List.is_empty n.child_ids)))
          in
          let next_depth =
            if not should_emit
            then depth
            else (
              Int.incr emitted;
              let ref_tag =
                match n.backend_node_id with
                | Some bid when is_interactive || String.equal n.role "heading" ->
                  Int.incr next_ref;
                  let ref_id = sprintf "e%d" !next_ref in
                  refs :=
                    { ref_id; backend_node_id = bid; role = n.role; name = n.name }
                    :: !refs;
                  Some ref_id
                | _ -> None
              in
              let indent = String.make (min depth 8 * 2) ' ' in
              let name_part =
                if String.is_empty n.name
                then ""
                else " " ^ quote_utf8 (Utf8.truncate_bytes n.name ~max_bytes:140)
              in
              let prop_tags =
                let ps = interesting_props n.props in
                match ref_tag with
                | Some r -> ("ref=" ^ r) :: ps
                | None -> ps
              in
              let tags_part =
                if List.is_empty prop_tags
                then ""
                else
                  " ["
                  ^ String.concat ~sep:"] [" prop_tags
                  ^ "]"
              in
              let value_part =
                match n.value with
                | Some v when is_interactive ->
                  ": " ^ quote_utf8 (Utf8.truncate_bytes v ~max_bytes:100)
                | _ -> ""
              in
              let line =
                if String.equal n.role "StaticText"
                then sprintf "%s- text: %s" indent (Utf8.truncate_bytes n.name ~max_bytes:200)
                else sprintf "%s- %s%s%s%s" indent n.role name_part tags_part value_part
              in
              lines := line :: !lines;
              if interactive_only then depth else depth + 1)
          in
          (* For interactive leaf controls whose text is already captured as accessible name,
             avoid duplicating child StaticText lines. *)
          let skip_children =
            should_emit
            && is_interactive
            && List.mem
                 [ "button"; "link"; "tab"; "menuitem"; "option"; "textbox"; "searchbox" ]
                 n.role
                 ~equal:String.equal
          in
          if not skip_children
          then List.iter n.child_ids ~f:(fun cid -> walk next_depth cid))
    in
    (match parsed with
     | root :: _ -> walk 0 root.node_id
     | [] -> ());
    { outline = String.concat ~sep:"\n" (List.rev !lines)
    ; refs = List.rev !refs
    ; total_nodes = List.length parsed
    ; emitted_nodes = !emitted
    ; truncated = !truncated
    }
  ;;
end

module Public_host = struct
  let non_public_suffixes =
    [ ".localhost"; ".local"; ".internal"; ".home.arpa"; ".localdomain" ]
  ;;

  let is_public_ipv4_tuple (a, b, c, _d) =
    not
      (a = 0
       || a = 10
       || (a = 100 && b >= 64 && b <= 127)
       || a = 127
       || (a = 169 && b = 254)
       || (a = 172 && b >= 16 && b <= 31)
       || (a = 192 && b = 0 && (c = 0 || c = 2))
       || (a = 192 && b = 168)
       || (a = 198 && (b = 18 || b = 19))
       || (a = 198 && b = 51 && c = 100)
       || (a = 203 && b = 0 && c = 113)
       || a >= 224)
  ;;

  let parse_c_int_part s =
    if String.is_empty s
    then None
    else if String.is_prefix s ~prefix:"0x" || String.is_prefix s ~prefix:"0X"
    then (
      let rest = String.drop_prefix s 2 in
      if String.is_empty rest || not (String.for_all rest ~f:Char.is_hex_digit)
      then None
      else Int64.of_string_opt ("0x" ^ rest))
    else if String.length s > 1 && Char.equal s.[0] '0'
    then (
      if not (String.for_all s ~f:(fun c -> Char.(c >= '0' && c <= '7')))
      then None
      else Int64.of_string_opt ("0o" ^ s))
    else if String.for_all s ~f:Char.is_digit
    then Int64.of_string_opt s
    else None
  ;;

  (* Parses standard dotted decimal and legacy inet_aton forms (127.1, 0x7f000001, etc.). *)
  let parse_ipv4_literal s =
    let parts = String.split s ~on:'.' in
    let open Option.Let_syntax in
    match parts with
    | [ p1 ] ->
      let%bind v = parse_c_int_part p1 in
      if Int64.(v < 0L || v > 0xFFFFFFFFL)
      then None
      else
        Some
          ( Int64.to_int_exn (Int64.shift_right_logical v 24) land 0xFF
          , Int64.to_int_exn (Int64.shift_right_logical v 16) land 0xFF
          , Int64.to_int_exn (Int64.shift_right_logical v 8) land 0xFF
          , Int64.to_int_exn v land 0xFF )
    | [ p1; p2 ] ->
      let%bind a = parse_c_int_part p1 in
      let%bind b = parse_c_int_part p2 in
      if Int64.(a < 0L || a > 255L || b < 0L || b > 0xFFFFFFL)
      then None
      else
        Some
          ( Int64.to_int_exn a
          , Int64.to_int_exn (Int64.shift_right_logical b 16) land 0xFF
          , Int64.to_int_exn (Int64.shift_right_logical b 8) land 0xFF
          , Int64.to_int_exn b land 0xFF )
    | [ p1; p2; p3 ] ->
      let%bind a = parse_c_int_part p1 in
      let%bind b = parse_c_int_part p2 in
      let%bind c = parse_c_int_part p3 in
      if Int64.(a < 0L || a > 255L || b < 0L || b > 255L || c < 0L || c > 0xFFFFL)
      then None
      else
        Some
          ( Int64.to_int_exn a
          , Int64.to_int_exn b
          , Int64.to_int_exn (Int64.shift_right_logical c 8) land 0xFF
          , Int64.to_int_exn c land 0xFF )
    | [ p1; p2; p3; p4 ] ->
      let%bind a = parse_c_int_part p1 in
      let%bind b = parse_c_int_part p2 in
      let%bind c = parse_c_int_part p3 in
      let%bind d = parse_c_int_part p4 in
      if Int64.(
           a < 0L || a > 255L || b < 0L || b > 255L || c < 0L || c > 255L || d < 0L || d > 255L)
      then None
      else Some (Int64.to_int_exn a, Int64.to_int_exn b, Int64.to_int_exn c, Int64.to_int_exn d)
    | _ -> None
  ;;

  let parse_ipv6_literal raw =
    let s =
      raw
      |> String.chop_prefix_if_exists ~prefix:"["
      |> String.chop_suffix_if_exists ~suffix:"]"
    in
    let s =
      match String.lsplit2 s ~on:'%' with
      | Some (addr, _) -> addr
      | None -> s
    in
    if not (String.contains s ':')
    then None
    else (
      let parse_group g =
        if String.is_empty g || String.length g > 4 || not (String.for_all g ~f:Char.is_hex_digit)
        then None
        else Int.of_string_opt ("0x" ^ g)
      in
      let parse_side side =
        if String.is_empty side
        then Some []
        else (
          let parts = String.split side ~on:':' in
          let rec loop acc = function
            | [] -> Some (List.rev acc)
            | [ last ] when String.contains last '.' ->
              (match parse_ipv4_literal last with
               | None -> None
               | Some (a, b, c, d) ->
                 let hi = (a lsl 8) lor b in
                 let lo = (c lsl 8) lor d in
                 Some (List.rev (lo :: hi :: acc)))
            | g :: tl ->
              (match parse_group g with
               | None -> None
               | Some v -> loop (v :: acc) tl)
          in
          loop [] parts)
      in
      let groups_opt =
        match String.substr_index_all s ~may_overlap:false ~pattern:"::" with
        | [] ->
          (match parse_side s with
           | Some gs when List.length gs = 8 -> Some gs
           | _ -> None)
        | [ idx ] ->
          let left_s = String.prefix s idx in
          let right_s = String.drop_prefix s (idx + 2) in
          (match parse_side left_s, parse_side right_s with
           | Some l, Some r ->
             let missing = 8 - (List.length l + List.length r) in
             if missing < 1
             then None
             else Some (l @ List.init missing ~f:(fun _ -> 0) @ r)
           | _ -> None)
        | _ -> None
      in
      Option.map groups_opt ~f:Array.of_list)
  ;;

  let is_public_ipv6_groups (g : int array) =
    if Array.length g <> 8
    then false
    else if g.(0) = 0 && g.(1) = 0 && g.(2) = 0 && g.(3) = 0 && g.(4) = 0 && g.(5) = 0xFFFF
    then (
      let a = (g.(6) lsr 8) land 0xFF in
      let b = g.(6) land 0xFF in
      let c = (g.(7) lsr 8) land 0xFF in
      let d = g.(7) land 0xFF in
      is_public_ipv4_tuple (a, b, c, d))
    else (
      let b0 = (g.(0) lsr 8) land 0xFF in
      (* Global unicast 2000::/3, excluding 2001:db8::/32 (documentation). *)
      let is_global_unicast = b0 land 0xE0 = 0x20 in
      let is_doc = g.(0) = 0x2001 && g.(1) = 0x0DB8 in
      is_global_unicast && not is_doc)
  ;;

  let is_public_ip ip =
    match parse_ipv4_literal ip with
    | Some tup -> is_public_ipv4_tuple tup
    | None ->
      (match parse_ipv6_literal ip with
       | Some groups -> is_public_ipv6_groups groups
       | None -> false)
  ;;

  type parsed_url =
    { scheme : string
    ; host : string
    }

  let parse_http_url raw =
    let trimmed = String.strip raw in
    let scheme, rest =
      if String.Caseless.is_prefix trimmed ~prefix:"http://"
      then Some "http", String.drop_prefix trimmed 7
      else if String.Caseless.is_prefix trimmed ~prefix:"https://"
      then Some "https", String.drop_prefix trimmed 8
      else None, ""
    in
    match scheme with
    | None -> Error "URL must use http:// or https://."
    | Some scheme ->
      let authority =
        match String.lfindi rest ~f:(fun _ c -> Char.equal c '/' || Char.equal c '?' || Char.equal c '#') with
        | Some i -> String.prefix rest i
        | None -> rest
      in
      if String.is_empty authority
      then Error "URL is missing a hostname."
      else if String.contains authority '@'
      then Error "URL must not contain embedded credentials."
      else (
        let host =
          if String.is_prefix authority ~prefix:"["
          then (
            match String.index authority ']' with
            | Some idx -> String.prefix authority (idx + 1)
            | None -> "")
          else (
            match String.lsplit2 authority ~on:':' with
            | Some (h, _) -> h
            | None -> authority)
        in
        let normalized = String.rstrip host ~drop:(Char.equal '.') |> String.lowercase in
        if String.is_empty normalized
        then Error "URL is missing a hostname."
        else Ok { scheme; host = normalized })
  ;;

  let classify_host host =
    let h = String.rstrip host ~drop:(Char.equal '.') |> String.lowercase in
    if String.is_empty h
       || String.equal h "localhost"
       || List.exists non_public_suffixes ~f:(fun suffix -> String.is_suffix h ~suffix)
    then `Non_public
    else (
      match parse_ipv4_literal h with
      | Some tup -> if is_public_ipv4_tuple tup then `Public_literal else `Non_public
      | None ->
        (match parse_ipv6_literal h with
         | Some groups -> if is_public_ipv6_groups groups then `Public_literal else `Non_public
         | None ->
           if not (String.contains h '.') then `Non_public else `Needs_dns h))
  ;;
end

module User_agent = struct
  type os =
    | Macos
    | Linux
    | Windows
  [@@deriving sexp, compare, equal]

  type arch =
    | Arm64
    | Arm32
    | X86_64
  [@@deriving sexp, compare, equal]

  type host_platform =
    { os : os
    ; arch : arch
    }
  [@@deriving sexp, compare, equal]

  type override =
    { user_agent : string
    ; navigator_platform : string
    ; metadata : Yojson.Safe.t
    ; cdp_params : Yojson.Safe.t
    }

  let platform_of_uname ~os_type ~sysname ~machine =
    let os_t = String.lowercase (String.strip os_type) in
    let sys = String.lowercase (String.strip sysname) in
    let mach = String.lowercase (String.strip machine) in
    let os =
      if String.equal os_t "win32"
         || String.equal os_t "cygwin"
         || String.is_prefix sys ~prefix:"mingw"
         || String.is_prefix sys ~prefix:"msys"
         || String.is_prefix sys ~prefix:"cygwin"
         || String.is_prefix sys ~prefix:"windows"
      then Windows
      else if String.equal sys "darwin"
      then Macos
      else Linux
    in
    let arch =
      if String.equal mach "arm64" || String.equal mach "aarch64"
      then Arm64
      else if String.is_prefix mach ~prefix:"arm"
      then Arm32
      else X86_64
    in
    { os; arch }
  ;;

  let parse_chromium_version raw =
    let rest =
      match String.substr_index raw ~pattern:"/" with
      | Some idx -> String.drop_prefix raw (idx + 1)
      | None -> raw
    in
    let trimmed = String.strip rest in
    let parts = String.split trimmed ~on:'.' in
    let all_digits s = (not (String.is_empty s)) && String.for_all s ~f:Char.is_digit in
    match parts with
    | maj :: _ when all_digits maj ->
      let full =
        if List.length parts = 4 && List.for_all parts ~f:all_digits
        then trimmed
        else sprintf "%s.0.0.0" maj
      in
      maj, full
    | _ -> "136", "136.0.0.0"
  ;;

  let ua_os_token = function
    | Macos -> "Macintosh; Intel Mac OS X 10_15_7"
    | Linux -> "X11; Linux x86_64"
    | Windows -> "Windows NT 10.0; Win64; x64"
  ;;

  let navigator_platform_of { os; arch } =
    match os, arch with
    | Macos, _ -> "MacIntel"
    | Windows, _ -> "Win32"
    | Linux, Arm64 -> "Linux aarch64"
    | Linux, Arm32 -> "Linux armv7l"
    | Linux, X86_64 -> "Linux x86_64"
  ;;

  let metadata_platform_of = function
    | Macos -> "macOS", "15.0.0"
    | Linux -> "Linux", "6.5.0"
    | Windows -> "Windows", "15.0.0"
  ;;

  let metadata_arch_of = function
    | Arm64 | Arm32 -> "arm"
    | X86_64 -> "x86"
  ;;

  let metadata_bitness_of = function
    | Arm32 -> "32"
    | Arm64 | X86_64 -> "64"
  ;;

  let build_override ?accept_language ~platform ~chromium_version () =
    let major, full_version = parse_chromium_version chromium_version in
    let user_agent =
      sprintf
        "Mozilla/5.0 (%s) AppleWebKit/537.36 (KHTML, like Gecko) \
         Chrome/%s.0.0.0 Safari/537.36"
        (ua_os_token platform.os)
        major
    in
    let navigator_platform = navigator_platform_of platform in
    let ch_platform, ch_platform_version = metadata_platform_of platform.os in
    let ch_arch = metadata_arch_of platform.arch in
    let ch_bitness = metadata_bitness_of platform.arch in
    let brand_entry brand version =
      `Assoc [ "brand", `String brand; "version", `String version ]
    in
    let brands =
      `List
        [ brand_entry "Chromium" major
        ; brand_entry "Not(A:Brand" "99"
        ; brand_entry "Google Chrome" major
        ]
    in
    let full_version_list =
      `List
        [ brand_entry "Chromium" full_version
        ; brand_entry "Not(A:Brand" "99.0.0.0"
        ; brand_entry "Google Chrome" full_version
        ]
    in
    let metadata =
      `Assoc
        [ "brands", brands
        ; "fullVersionList", full_version_list
        ; "platform", `String ch_platform
        ; "platformVersion", `String ch_platform_version
        ; "architecture", `String ch_arch
        ; "bitness", `String ch_bitness
        ; "model", `String ""
        ; "mobile", `Bool false
        ; "wow64", `Bool false
        ]
    in
    let cdp_params =
      `Assoc
        (List.filter_opt
           [ Some ("userAgent", `String user_agent)
           ; Option.map accept_language ~f:(fun lang ->
               "acceptLanguage", `String lang)
           ; Some ("platform", `String navigator_platform)
           ; Some ("userAgentMetadata", metadata)
           ])
    in
    { user_agent; navigator_platform; metadata; cdp_params }
  ;;
end

module Page_classifier = struct
  let compact_lower text =
    text
    |> String.split_on_chars ~on:[ ' '; '\t'; '\n'; '\r' ]
    |> List.filter ~f:(Fn.non String.is_empty)
    |> String.concat ~sep:" "
    |> String.lowercase
  ;;

  let contains_any haystack needles =
    List.exists needles ~f:(fun n -> String.is_substring haystack ~substring:n)
  ;;

  let scheme_delim_index trimmed =
    match String.substr_index trimmed ~pattern:"://" with
    | Some idx when idx > 0 ->
      let prefix = String.prefix trimmed idx in
      if String.exists prefix ~f:(fun c ->
           Char.equal c '/' || Char.equal c '?' || Char.equal c '#')
      then None
      else Some idx
    | _ -> None
  ;;

  let url_path_segments raw =
    let trimmed = String.strip raw in
    let after_authority =
      match scheme_delim_index trimmed with
      | Some idx ->
        let rest = String.drop_prefix trimmed (idx + 3) in
        (match
           String.lfindi rest ~f:(fun _ c ->
             Char.equal c '/' || Char.equal c '?' || Char.equal c '#')
         with
         | Some p when Char.equal rest.[p] '/' -> String.drop_prefix rest p
         | _ -> "/")
      | None -> trimmed
    in
    let path_only =
      match
        String.lfindi after_authority ~f:(fun _ c -> Char.equal c '?' || Char.equal c '#')
      with
      | Some p -> String.prefix after_authority p
      | None -> after_authority
    in
    path_only
    |> String.lowercase
    |> String.split ~on:'/'
    |> List.filter ~f:(Fn.non String.is_empty)
  ;;

  let is_locale_segment s =
    let len = String.length s in
    if len = 2
    then String.for_all s ~f:Char.is_alpha
    else if len = 5 && (Char.equal s.[2] '-' || Char.equal s.[2] '_')
    then
      Char.is_alpha s.[0]
      && Char.is_alpha s.[1]
      && Char.is_alpha s.[3]
      && Char.is_alpha s.[4]
    else false
  ;;

  let strip_leading_locale = function
    | loc :: (_ :: _ as rest) when is_locale_segment loc -> rest
    | segs -> segs
  ;;

  let is_login_leaf = function
    | "login" | "signin" | "sign-in" | "sign_in" | "log-in" | "log_in" -> true
    | _ -> false
  ;;

  let is_clear_login_segments segs =
    match strip_leading_locale segs with
    | [ leaf ] when is_login_leaf leaf -> true
    | [ ("auth" | "accounts" | "account" | "users" | "user" | "sso" | "saml" | "oauth" | "oauth2")
      ; leaf
      ]
      when is_login_leaf leaf -> true
    | [ ("oauth" | "oauth2"); "authorize" ] -> true
    | [ ("session" | "sessions"); "new" ] -> true
    | [ "i"; "flow"; "login" ] -> true
    | _ -> false
  ;;

  let is_auth_login_segments segs =
    is_clear_login_segments segs
    || List.exists segs ~f:(fun s -> is_login_leaf s || String.equal s "authenticate")
  ;;

  let is_prefix_segments ~prefix segs =
    List.length prefix <= List.length segs
    && List.equal String.equal prefix (List.take segs (List.length prefix))
  ;;

  let redirected_to_login ~requested_url ~final_url ~has_password_input =
    match requested_url, final_url with
    | Some req, Some fin ->
      let req_segs = url_path_segments req in
      let fin_segs = url_path_segments fin in
      if is_clear_login_segments req_segs
         || List.equal String.equal req_segs fin_segs
         || (is_auth_login_segments req_segs && is_prefix_segments ~prefix:req_segs fin_segs)
      then false
      else if is_clear_login_segments fin_segs
      then true
      else if has_password_input && is_auth_login_segments fin_segs
      then true
      else false
    | _ -> false
  ;;

  let challenge_needles =
    [ "captcha"
    ; "verify you are human"
    ; "verify that you are human"
    ; "verify you are a human"
    ; "verify that you are a human"
    ; "automated process"
    ; "unusual traffic"
    ; "access denied"
    ; "request blocked"
    ; "request was blocked"
    ; "security challenge"
    ; "checking your browser"
    ; "just a moment"
    ]
  ;;

  let login_needles =
    [ "sign in to continue"; "log in to continue"; "authentication required" ]
  ;;

  let paywall_needles =
    [ "subscribe to continue"
    ; "subscribe to read"
    ; "subscription required"
    ; "purchase this article"
    ; "institutional access"
    ; "access through your institution"
    ]
  ;;

  let classify ?status ?requested_url ?final_url ?(has_password_input = false) text =
    match status with
    | Some 401 -> "login-wall"
    | Some 402 -> "paywall"
    | Some (403 | 429) -> "bot-challenge"
    | Some code when code >= 400 -> "http-error"
    | _ ->
      if redirected_to_login ~requested_url ~final_url ~has_password_input
      then "login-wall"
      else (
        let compact = compact_lower text in
        let len = String.length compact in
        if len < 4000 && contains_any compact challenge_needles
        then "bot-challenge"
        else if len < 3000 && contains_any compact login_needles
        then "login-wall"
        else if len < 5000 && contains_any compact paywall_needles
        then "paywall"
        else if len < 200
        then "empty"
        else "content")
  ;;
end

module Filename_util = struct
  let is_forbidden_char = function
    | '/' | '\\' | '\x00' .. '\x1f' | '\x7f' -> true
    | _ -> false
  ;;

  let sanitize ~fallback raw =
    let base =
      String.split_on_chars raw ~on:[ '/'; '\\' ]
      |> List.filter ~f:(Fn.non String.is_empty)
      |> List.last
      |> Option.value ~default:""
      |> String.strip
    in
    let cleaned =
      String.map base ~f:(fun c -> if is_forbidden_char c then '_' else c)
      |> String.lstrip ~drop:(fun c -> Char.equal c '.' || Char.is_whitespace c)
      |> String.rstrip ~drop:Char.is_whitespace
    in
    let candidate =
      if String.is_empty cleaned
         || String.equal cleaned "."
         || String.equal cleaned ".."
      then fallback
      else cleaned
    in
    if String.length candidate <= 180
    then candidate
    else (
      match String.rsplit2 candidate ~on:'.' with
      | Some (stem, ext)
        when (not (String.is_empty stem))
             && String.length ext >= 1
             && String.length ext <= 16 ->
        let max_stem = Int.max 1 (180 - String.length ext - 1) in
        Utf8.truncate_bytes stem ~max_bytes:max_stem ^ "." ^ ext
      | _ -> Utf8.truncate_bytes candidate ~max_bytes:180)
  ;;

  let with_suffix name ~n =
    if n <= 1
    then name
    else (
      match String.rsplit2 name ~on:'.' with
      | Some (stem, ext)
        when (not (String.is_empty stem))
             && String.length ext >= 1
             && String.length ext <= 16 ->
        sprintf "%s-%d.%s" stem n ext
      | _ -> sprintf "%s-%d" name n)
  ;;
end
