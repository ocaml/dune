module Status = struct
  type code =
    | Ok
    | Cancelled
    | Unknown
    | Invalid_argument
    | Deadline_exceeded
    | Not_found
    | Already_exists
    | Permission_denied
    | Resource_exhausted
    | Failed_precondition
    | Aborted
    | Out_of_range
    | Unimplemented
    | Internal
    | Unavailable
    | Data_loss
    | Unauthenticated
    | Other of int

  type t =
    { code : code
    ; message : string
    }

  let code_of_int = function
    | 0 -> Ok
    | 1 -> Cancelled
    | 2 -> Unknown
    | 3 -> Invalid_argument
    | 4 -> Deadline_exceeded
    | 5 -> Not_found
    | 6 -> Already_exists
    | 7 -> Permission_denied
    | 8 -> Resource_exhausted
    | 9 -> Failed_precondition
    | 10 -> Aborted
    | 11 -> Out_of_range
    | 12 -> Unimplemented
    | 13 -> Internal
    | 14 -> Unavailable
    | 15 -> Data_loss
    | 16 -> Unauthenticated
    | n -> Other n
  ;;

  let int_of_code = function
    | Ok -> 0
    | Cancelled -> 1
    | Unknown -> 2
    | Invalid_argument -> 3
    | Deadline_exceeded -> 4
    | Not_found -> 5
    | Already_exists -> 6
    | Permission_denied -> 7
    | Resource_exhausted -> 8
    | Failed_precondition -> 9
    | Aborted -> 10
    | Out_of_range -> 11
    | Unimplemented -> 12
    | Internal -> 13
    | Unavailable -> 14
    | Data_loss -> 15
    | Unauthenticated -> 16
    | Other n -> n
  ;;

  let code_to_string = function
    | Ok -> "OK"
    | Cancelled -> "CANCELLED"
    | Unknown -> "UNKNOWN"
    | Invalid_argument -> "INVALID_ARGUMENT"
    | Deadline_exceeded -> "DEADLINE_EXCEEDED"
    | Not_found -> "NOT_FOUND"
    | Already_exists -> "ALREADY_EXISTS"
    | Permission_denied -> "PERMISSION_DENIED"
    | Resource_exhausted -> "RESOURCE_EXHAUSTED"
    | Failed_precondition -> "FAILED_PRECONDITION"
    | Aborted -> "ABORTED"
    | Out_of_range -> "OUT_OF_RANGE"
    | Unimplemented -> "UNIMPLEMENTED"
    | Internal -> "INTERNAL"
    | Unavailable -> "UNAVAILABLE"
    | Data_loss -> "DATA_LOSS"
    | Unauthenticated -> "UNAUTHENTICATED"
    | Other n -> Printf.sprintf "CODE(%d)" n
  ;;

  let is_ok { code; message = _ } =
    match code with
    | Ok -> true
    | _ -> false
  ;;

  let to_string { code; message } =
    if String.length message = 0
    then code_to_string code
    else Printf.sprintf "%s: %s" (code_to_string code) message
  ;;

  let hex_digit = function
    | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
    | 'A' .. 'F' as c -> Some (Char.code c - Char.code 'A' + 10)
    | _ -> None
  ;;

  let percent_decode s =
    if not (String.contains s '%')
    then s
    else (
      let len = String.length s in
      let buf = Buffer.create len in
      let rec loop i =
        if i >= len
        then Buffer.contents buf
        else if s.[i] = '%' && i + 2 < len
        then (
          match hex_digit s.[i + 1], hex_digit s.[i + 2] with
          | Some hi, Some lo ->
            Buffer.add_char buf (Char.chr ((hi lsl 4) lor lo));
            loop (i + 3)
          | _ ->
            Buffer.add_char buf s.[i];
            loop (i + 1))
        else (
          Buffer.add_char buf s.[i];
          loop (i + 1))
      in
      loop 0)
  ;;

  let of_headers headers =
    (* Last match wins so HTTP/2 trailers override any earlier headers. *)
    let status, message =
      List.fold_left
        (fun (st, msg) (k, v) ->
           match String.lowercase_ascii k with
           | "grpc-status" -> Some v, msg
           | "grpc-message" -> st, Some v
           | _ -> st, msg)
        (None, None)
        headers
    in
    match status with
    | None -> None
    | Some raw ->
      let code =
        match int_of_string_opt (String.trim raw) with
        | Some n -> code_of_int n
        | None -> Unknown
      in
      let message =
        match message with
        | None -> ""
        | Some m -> percent_decode m
      in
      Some { code; message }
  ;;
end

let percent_decode = Status.percent_decode

let percent_encode s =
  let len = String.length s in
  let buf = Buffer.create len in
  for i = 0 to len - 1 do
    let c = s.[i] in
    let code = Char.code c in
    if code >= 0x20 && code <= 0x7E && c <> '%'
    then Buffer.add_char buf c
    else Printf.bprintf buf "%%%02X" code
  done;
  Buffer.contents buf
;;

let encode payload =
  let len = String.length payload in
  let buf = Bytes.create (5 + len) in
  Bytes.set buf 0 '\000';
  Bytes.set_int32_be buf 1 (Int32.of_int len);
  Bytes.blit_string payload 0 buf 5 len;
  Bytes.unsafe_to_string buf
;;

module Decoder = struct
  type t =
    { mutable buf : bytes
    ; mutable pos : int
    ; mutable len : int
    }

  (* Cap individual gRPC frames at 64 MiB (safe on both 32-bit and 64-bit). *)
  let max_frame_size = min (64 * 1024 * 1024) (Sys.max_string_length - 5)
  let create () = { buf = Bytes.empty; pos = 0; len = 0 }

  let compact t =
    if t.pos > 0
    then (
      let remaining = t.len - t.pos in
      if remaining > 0 then Bytes.blit t.buf t.pos t.buf 0 remaining;
      t.pos <- 0;
      t.len <- remaining)
  ;;

  let ensure_capacity t extra =
    let avail = Bytes.length t.buf - t.len in
    if avail < extra
    then (
      compact t;
      let avail = Bytes.length t.buf - t.len in
      if avail < extra
      then (
        let needed = t.len + extra in
        if needed > Sys.max_string_length
        then failwith "gRPC decoder buffer exceeds maximum string length";
        let rec grow cap =
          if cap >= needed
          then cap
          else if cap > Sys.max_string_length / 2
          then Sys.max_string_length
          else grow (cap * 2)
        in
        let next = Bytes.create (grow (max 1024 (Bytes.length t.buf))) in
        if t.len > 0 then Bytes.blit t.buf 0 next 0 t.len;
        t.buf <- next))
  ;;

  let feed_sub t chunk off n =
    if n > 0
    then (
      ensure_capacity t n;
      Bytes.blit_string chunk off t.buf t.len n;
      t.len <- t.len + n)
  ;;

  let feed t chunk = feed_sub t chunk 0 (String.length chunk)

  let decode_header ~compressed ~raw_len =
    if compressed <> 0
    then Error (Printf.sprintf "unsupported gRPC compression flag: %d" compressed)
    else (
      match Int32.unsigned_to_int raw_len with
      | Some msg_len when msg_len <= max_frame_size -> Ok msg_len
      | _ ->
        let len64 = Int64.logand (Int64.of_int32 raw_len) 0xFFFF_FFFFL in
        Error (Printf.sprintf "gRPC frame size %Ld exceeds limit" len64))
  ;;

  let drain_iter t ~f =
    let rec loop () =
      let avail = t.len - t.pos in
      if avail < 5
      then (
        if avail = 0
        then (
          t.pos <- 0;
          t.len <- 0);
        Ok ())
      else (
        let compressed = Char.code (Bytes.get t.buf t.pos) in
        let raw_len = Bytes.get_int32_be t.buf (t.pos + 1) in
        match decode_header ~compressed ~raw_len with
        | Error _ as e -> e
        | Ok msg_len ->
          if avail < 5 + msg_len
          then Ok ()
          else (
            let msg = Bytes.sub_string t.buf (t.pos + 5) msg_len in
            t.pos <- t.pos + 5 + msg_len;
            match f msg with
            | Ok () -> loop ()
            | Error _ as e -> e))
    in
    loop ()
  ;;

  let take_messages t =
    let acc = ref [] in
    match
      drain_iter t ~f:(fun msg ->
        acc := msg :: !acc;
        Ok ())
    with
    | Ok () -> Ok (List.rev !acc)
    | Error _ as e -> e
  ;;

  let feed_iter t chunk ~f =
    let chunk_len = String.length chunk in
    if chunk_len = 0
    then Ok ()
    else if t.pos = t.len
    then (
      (* Zero-buffer fast path: slice complete frames directly from [chunk]. *)
      t.pos <- 0;
      t.len <- 0;
      let rec loop off =
        let avail = chunk_len - off in
        if avail = 0
        then Ok ()
        else if avail < 5
        then (
          feed_sub t chunk off avail;
          Ok ())
        else (
          let compressed = Char.code chunk.[off] in
          let raw_len = String.get_int32_be chunk (off + 1) in
          match decode_header ~compressed ~raw_len with
          | Error _ as e -> e
          | Ok msg_len ->
            if avail < 5 + msg_len
            then (
              feed_sub t chunk off avail;
              Ok ())
            else (
              let msg = String.sub chunk (off + 5) msg_len in
              match f msg with
              | Ok () -> loop (off + 5 + msg_len)
              | Error _ as e -> e))
      in
      loop 0)
    else (
      feed_sub t chunk 0 chunk_len;
      drain_iter t ~f)
  ;;

  let has_trailing_bytes t = t.len - t.pos > 0
end
