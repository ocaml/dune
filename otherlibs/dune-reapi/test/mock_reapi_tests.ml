open Lwt.Syntax
module Grpc_frame = Dune_reapi.Grpc_frame
module Digest = Dune_reapi.Digest
module Merkle = Dune_reapi.Merkle
module Reapi_client = Dune_reapi.Reapi_client
module Re = Dune_reapi_proto.Remote_execution.Build.Bazel.Remote.Execution.V2
module Bs = Dune_reapi_proto.Bytestream.Google.Bytestream
module Ops = Dune_reapi_proto.Operations.Google.Longrunning
module Rpc_status = Dune_reapi_proto.Status.Google.Rpc.Status
module Remote_action = Dune_rpc.Private.Remote_action

(* Self-contained minimal HTTP/2 cleartext (h2c) fault-injection server with
   zero external HTTP/2 dependencies. Tests wire edge cases that a healthy
   local NativeLink instance cannot deterministically trigger:
   - custom HTTP/2 auth metadata header propagation
   - multi-frame Operation streaming (done=false -> done=true) + inline
     stdout_raw combined with CAS stderr_digest
   - BatchReadBlobs UNIMPLEMENTED -> ByteStream.Read fallback (cached)
   - stale ActionCache hit (missing CAS output) -> Execute(skip_cache_lookup)
   - gRPC UNAVAILABLE, non-zero ExecuteResponse.status, and DEADLINE_EXCEEDED *)

module Hpack = struct
  (* RFC 7541 Appendix B Huffman codes for printable ASCII 32..126
     (bit_len, msb_aligned_int32). *)
  let huff_ascii : (int * int32) array =
    [| 6, 0x50000000l
     ; 10, 0xFE000000l
     ; 10, 0xFE400000l
     ; 12, 0xFFA00000l
     ; 13, 0xFFC80000l
     ; 6, 0x54000000l
     ; 8, 0xF8000000l
     ; 11, 0xFF400000l
     ; 10, 0xFE800000l
     ; 10, 0xFEC00000l
     ; 8, 0xF9000000l
     ; 11, 0xFF600000l
     ; 8, 0xFA000000l
     ; 6, 0x58000000l
     ; 6, 0x5C000000l
     ; 6, 0x60000000l
     ; 5, 0x0l
     ; 5, 0x8000000l
     ; 5, 0x10000000l
     ; 6, 0x64000000l
     ; 6, 0x68000000l
     ; 6, 0x6C000000l
     ; 6, 0x70000000l
     ; 6, 0x74000000l
     ; 6, 0x78000000l
     ; 6, 0x7C000000l
     ; 7, 0xB8000000l
     ; 8, 0xFB000000l
     ; 15, 0xFFF80000l
     ; 6, 0x80000000l
     ; 12, 0xFFB00000l
     ; 10, 0xFF000000l
     ; 13, 0xFFD00000l
     ; 6, 0x84000000l
     ; 7, 0xBA000000l
     ; 7, 0xBC000000l
     ; 7, 0xBE000000l
     ; 7, 0xC0000000l
     ; 7, 0xC2000000l
     ; 7, 0xC4000000l
     ; 7, 0xC6000000l
     ; 7, 0xC8000000l
     ; 7, 0xCA000000l
     ; 7, 0xCC000000l
     ; 7, 0xCE000000l
     ; 7, 0xD0000000l
     ; 7, 0xD2000000l
     ; 7, 0xD4000000l
     ; 7, 0xD6000000l
     ; 7, 0xD8000000l
     ; 7, 0xDA000000l
     ; 7, 0xDC000000l
     ; 7, 0xDE000000l
     ; 7, 0xE0000000l
     ; 7, 0xE2000000l
     ; 7, 0xE4000000l
     ; 8, 0xFC000000l
     ; 7, 0xE6000000l
     ; 8, 0xFD000000l
     ; 13, 0xFFD80000l
     ; 19, 0xFFFE0000l
     ; 13, 0xFFE00000l
     ; 14, 0xFFF00000l
     ; 6, 0x88000000l
     ; 15, 0xFFFA0000l
     ; 5, 0x18000000l
     ; 6, 0x8C000000l
     ; 5, 0x20000000l
     ; 6, 0x90000000l
     ; 5, 0x28000000l
     ; 6, 0x94000000l
     ; 6, 0x98000000l
     ; 6, 0x9C000000l
     ; 5, 0x30000000l
     ; 7, 0xE8000000l
     ; 7, 0xEA000000l
     ; 6, 0xA0000000l
     ; 6, 0xA4000000l
     ; 6, 0xA8000000l
     ; 5, 0x38000000l
     ; 6, 0xAC000000l
     ; 7, 0xEC000000l
     ; 6, 0xB0000000l
     ; 5, 0x40000000l
     ; 5, 0x48000000l
     ; 6, 0xB4000000l
     ; 7, 0xEE000000l
     ; 7, 0xF0000000l
     ; 7, 0xF2000000l
     ; 7, 0xF4000000l
     ; 7, 0xF6000000l
     ; 15, 0xFFFC0000l
     ; 11, 0xFF800000l
     ; 14, 0xFFF40000l
     ; 13, 0xFFE80000l
    |]
  ;;

  type trie =
    | Empty
    | Leaf of char
    | Node of trie * trie

  let huff_root =
    let rec insert sym bits code idx t =
      if idx = bits
      then Leaf (Char.chr sym)
      else (
        let bit = Int32.logand (Int32.shift_right_logical code (31 - idx)) 1l <> 0l in
        let l, r =
          match t with
          | Node (l, r) -> l, r
          | _ -> Empty, Empty
        in
        if bit
        then Node (l, insert sym bits code (idx + 1) r)
        else Node (insert sym bits code (idx + 1) l, r))
    in
    let root = ref Empty in
    Array.iteri
      (fun idx (bits, code) -> root := insert (32 + idx) bits code 0 !root)
      huff_ascii;
    !root
  ;;

  let huff_decode s =
    let buf = Buffer.create (String.length s) in
    let node = ref huff_root in
    for i = 0 to String.length s - 1 do
      let byte = Char.code s.[i] in
      for b = 7 downto 0 do
        let bit = (byte lsr b) land 1 <> 0 in
        (match !node with
         | Node (l, r) -> node := if bit then r else l
         | _ -> ());
        match !node with
        | Leaf c ->
          Buffer.add_char buf c;
          node := huff_root
        | _ -> ()
      done
    done;
    Buffer.contents buf
  ;;

  let static_table : (string * string) array =
    [| "", ""
     ; ":authority", ""
     ; ":method", "GET"
     ; ":method", "POST"
     ; ":path", "/"
     ; ":path", "/index.html"
     ; ":scheme", "http"
     ; ":scheme", "https"
     ; ":status", "200"
     ; ":status", "204"
     ; ":status", "206"
     ; ":status", "304"
     ; ":status", "400"
     ; ":status", "404"
     ; ":status", "500"
     ; "accept-charset", ""
     ; "accept-encoding", "gzip, deflate"
     ; "accept-language", ""
     ; "accept-ranges", ""
     ; "accept", ""
     ; "access-control-allow-origin", ""
     ; "age", ""
     ; "allow", ""
     ; "authorization", ""
     ; "cache-control", ""
     ; "content-disposition", ""
     ; "content-encoding", ""
     ; "content-language", ""
     ; "content-length", ""
     ; "content-location", ""
     ; "content-range", ""
     ; "content-type", ""
     ; "cookie", ""
     ; "date", ""
     ; "etag", ""
     ; "expect", ""
     ; "expires", ""
     ; "from", ""
     ; "host", ""
     ; "if-match", ""
     ; "if-modified-since", ""
     ; "if-none-match", ""
     ; "if-range", ""
     ; "if-unmodified-since", ""
     ; "last-modified", ""
     ; "link", ""
     ; "location", ""
     ; "max-forwards", ""
     ; "proxy-authenticate", ""
     ; "proxy-authorization", ""
     ; "range", ""
     ; "referer", ""
     ; "refresh", ""
     ; "retry-after", ""
     ; "server", ""
     ; "set-cookie", ""
     ; "strict-transport-security", ""
     ; "transfer-encoding", ""
     ; "user-agent", ""
     ; "vary", ""
     ; "via", ""
     ; "www-authenticate", ""
    |]
  ;;

  let decode_int buf pos prefix_bits =
    let mask = (1 lsl prefix_bits) - 1 in
    let v = Char.code buf.[!pos] land mask in
    incr pos;
    if v < mask
    then v
    else (
      let rec loop acc shift =
        let b = Char.code buf.[!pos] in
        incr pos;
        let acc = acc + ((b land 0x7f) lsl shift) in
        if b land 0x80 <> 0 then loop acc (shift + 7) else acc
      in
      loop v 0)
  ;;

  let decode_string buf pos =
    let huff = Char.code buf.[!pos] land 0x80 <> 0 in
    let len = decode_int buf pos 7 in
    let raw = String.sub buf !pos len in
    pos := !pos + len;
    if huff then huff_decode raw else raw
  ;;

  let decode_headers dyn buf =
    let lookup idx =
      if idx >= 1 && idx <= 61
      then static_table.(idx)
      else (
        let d_idx = idx - 62 in
        if d_idx >= 0 && d_idx < List.length !dyn then List.nth !dyn d_idx else "", "")
    in
    let pos = ref 0 in
    let len = String.length buf in
    let acc = ref [] in
    while !pos < len do
      let b = Char.code buf.[!pos] in
      if b land 0x80 <> 0
      then acc := lookup (decode_int buf pos 7) :: !acc
      else if b land 0x40 <> 0
      then (
        let idx = decode_int buf pos 6 in
        let name = if idx = 0 then decode_string buf pos else fst (lookup idx) in
        let value = decode_string buf pos in
        dyn := (name, value) :: !dyn;
        acc := (name, value) :: !acc)
      else if b land 0x20 <> 0
      then (if decode_int buf pos 5 = 0 then dyn := [])
      else (
        let idx = decode_int buf pos 4 in
        let name = if idx = 0 then decode_string buf pos else fst (lookup idx) in
        let value = decode_string buf pos in
        acc := (name, value) :: !acc)
    done;
    List.rev !acc
  ;;

  let encode_int buf prefix_byte prefix_bits value =
    let mask = (1 lsl prefix_bits) - 1 in
    if value < mask
    then Buffer.add_char buf (Char.chr (prefix_byte lor value))
    else (
      Buffer.add_char buf (Char.chr (prefix_byte lor mask));
      let rec loop v =
        if v >= 128
        then (
          Buffer.add_char buf (Char.chr (v land 0x7f lor 0x80));
          loop (v lsr 7))
        else Buffer.add_char buf (Char.chr v)
      in
      loop (value - mask))
  ;;

  let encode_headers headers =
    let buf = Buffer.create 64 in
    List.iter
      (fun (k, v) ->
         Buffer.add_char buf '\x00';
         encode_int buf 0x00 7 (String.length k);
         Buffer.add_string buf k;
         encode_int buf 0x00 7 (String.length v);
         Buffer.add_string buf v)
      headers;
    Buffer.contents buf
  ;;
end

let read_exact ic n =
  let buf = Bytes.create n in
  let rec loop off =
    if off >= n
    then Lwt.return_some (Bytes.unsafe_to_string buf)
    else
      let* r = Lwt_io.read_into ic buf off (n - off) in
      if r = 0 then Lwt.return_none else loop (off + r)
  in
  loop 0
;;

let write_frame oc ~ftype ~flags ~stream_id payload =
  let len = String.length payload in
  let hdr = Bytes.create 9 in
  Bytes.set hdr 0 (Char.chr ((len lsr 16) land 0xff));
  Bytes.set hdr 1 (Char.chr ((len lsr 8) land 0xff));
  Bytes.set hdr 2 (Char.chr (len land 0xff));
  Bytes.set hdr 3 (Char.chr ftype);
  Bytes.set hdr 4 (Char.chr flags);
  Bytes.set_int32_be hdr 5 (Int32.of_int (stream_id land 0x7fffffff));
  let* () = Lwt_io.write oc (Bytes.unsafe_to_string hdr) in
  let* () = Lwt_io.write oc payload in
  Lwt_io.flush oc
;;

let send_window_update oc ~stream_id increment =
  if increment <= 0
  then Lwt.return_unit
  else (
    let buf = Bytes.create 4 in
    Bytes.set_int32_be buf 0 (Int32.of_int (increment land 0x7fffffff));
    write_frame oc ~ftype:0x8 ~flags:0x0 ~stream_id (Bytes.unsafe_to_string buf))
;;

let send_grpc_response oc ~stream_id ~status frames =
  let hdr_block =
    Hpack.encode_headers [ ":status", "200"; "content-type", "application/grpc" ]
  in
  let* () = write_frame oc ~ftype:0x1 ~flags:0x4 ~stream_id hdr_block in
  let payload = String.concat "" (List.map Grpc_frame.encode frames) in
  let rec send_data off =
    let total = String.length payload in
    if off >= total
    then Lwt.return_unit
    else (
      let n = min 16384 (total - off) in
      let* () =
        write_frame oc ~ftype:0x0 ~flags:0x0 ~stream_id (String.sub payload off n)
      in
      send_data (off + n))
  in
  let* () = send_data 0 in
  let trailers =
    Hpack.encode_headers
      [ ( "grpc-status"
        , Int.to_string (Grpc_frame.Status.int_of_code status.Grpc_frame.Status.code) )
      ; "grpc-message", Grpc_frame.percent_encode status.message
      ]
  in
  write_frame oc ~ftype:0x1 ~flags:0x5 ~stream_id trailers
;;

let strip_padding ~flags ~has_priority payload =
  let off = ref 0 in
  let pad =
    if flags land 0x8 <> 0
    then (
      let p = Char.code payload.[0] in
      incr off;
      p)
    else 0
  in
  if has_priority && flags land 0x20 <> 0 then off := !off + 5;
  String.sub payload !off (String.length payload - !off - pad)
;;

let wrap_exec_response exec_resp =
  Google_types.Any.Google.Protobuf.Any.make
    ~type_url:"type.googleapis.com/build.bazel.remote.execution.v2.ExecuteResponse"
    ~value:(Bytes.of_string (Merkle.encode_proto Re.ExecuteResponse.to_proto exec_resp))
    ()
;;

let ok_status = { Grpc_frame.Status.code = Ok; message = "" }

let decode_exn from_proto bytes =
  match Ocaml_protoc_plugin.Reader.create bytes |> from_proto with
  | Ok v -> v
  | Error e -> failwith (Ocaml_protoc_plugin.Result.show_error e)
;;

type execute_mode =
  | Stream_progress_and_mixed_streams
  | Zstd_outputs of
      { batch_out : string
      ; stream_out : string
      }
  | Grpc_error of Grpc_frame.Status.t
  | Exec_response_status of int * string
  | Operation_error of int * string

type server_state =
  { received_headers : (string * string) list ref
  ; mode : execute_mode ref
  ; advertise_zstd : bool ref
  ; max_batch_bytes : int ref
  ; corrupt_zstd_read : bool ref
  ; zstd_batch_uploads : int ref
  ; zstd_batch_reads : int ref
  ; zstd_bytestream_writes : int ref
  ; zstd_bytestream_reads : int ref
  ; batch_read_unimplemented : bool ref
  ; batch_read_calls : int ref
  ; bytestream_read_calls : int ref
  ; stale_ac_hit : bool ref
  ; last_execute_skip_cache : bool ref
  }

let start_fault_server () =
  let cas : string Digest.Tbl.t = Digest.Tbl.create 16 in
  let st =
    { received_headers = ref []
    ; mode = ref Stream_progress_and_mixed_streams
    ; advertise_zstd = ref false
    ; max_batch_bytes = ref 131072
    ; corrupt_zstd_read = ref false
    ; zstd_batch_uploads = ref 0
    ; zstd_batch_reads = ref 0
    ; zstd_bytestream_writes = ref 0
    ; zstd_bytestream_reads = ref 0
    ; batch_read_unimplemented = ref false
    ; batch_read_calls = ref 0
    ; bytestream_read_calls = ref 0
    ; stale_ac_hit = ref false
    ; last_execute_skip_cache = ref false
    }
  in
  let handle_rpc ~target ~frames =
    match target, frames with
    | "/build.bazel.remote.execution.v2.Capabilities/GetCapabilities", _ ->
      let compressors =
        if !(st.advertise_zstd) then [ Re.Compressor.Value.ZSTD; IDENTITY ] else []
      in
      let caps =
        Re.ServerCapabilities.make
          ~cache_capabilities:
            (Re.CacheCapabilities.make
               ~digest_functions:[ SHA256 ]
               ~max_batch_total_size_bytes:!(st.max_batch_bytes)
               ~supported_compressors:compressors
               ~supported_batch_update_compressors:compressors
               ())
          ~execution_capabilities:
            (Re.ExecutionCapabilities.make ~digest_function:SHA256 ~exec_enabled:true ())
          ()
      in
      ok_status, [ Merkle.encode_proto Re.ServerCapabilities.to_proto caps ]
    | "/build.bazel.remote.execution.v2.ActionCache/GetActionResult", _ ->
      if !(st.stale_ac_hit)
      then (
        (* Return an ActionResult whose stderr_digest is missing from CAS. *)
        let ghost = Digest.of_string "evicted-from-cas" in
        let ar =
          Re.ActionResult.make ~exit_code:0 ~stderr_digest:(Digest.to_proto ghost) ()
        in
        ok_status, [ Merkle.encode_proto Re.ActionResult.to_proto ar ])
      else { Grpc_frame.Status.code = Not_found; message = "cache miss" }, []
    | ( "/build.bazel.remote.execution.v2.ContentAddressableStorage/FindMissingBlobs"
      , frame :: _ ) ->
      let msg = decode_exn Re.FindMissingBlobsRequest.from_proto frame in
      let missing_blob_digests =
        List.filter
          (fun d -> not (Digest.Tbl.mem cas (Digest.of_proto d)))
          msg.blob_digests
      in
      let resp = Re.FindMissingBlobsResponse.make ~missing_blob_digests () in
      ok_status, [ Merkle.encode_proto Re.FindMissingBlobsResponse.to_proto resp ]
    | ( "/build.bazel.remote.execution.v2.ContentAddressableStorage/BatchUpdateBlobs"
      , frame :: _ ) ->
      let msg = decode_exn Re.BatchUpdateBlobsRequest.from_proto frame in
      let responses =
        List.map
          (fun ({ Re.BatchUpdateBlobsRequest.Request.digest; data; compressor } :
                 Re.BatchUpdateBlobsRequest.Request.t) ->
             let d = Option.get digest in
             let digest_t = Digest.of_proto d in
             let raw =
               match compressor with
               | Re.Compressor.Value.ZSTD ->
                 incr st.zstd_batch_uploads;
                 Zstd.decompress digest_t.size_bytes (Bytes.to_string data)
               | IDENTITY | DEFLATE | BROTLI -> Bytes.to_string data
             in
             if not (Digest.equal (Digest.of_string raw) digest_t)
             then failwith "mock BatchUpdateBlobs digest mismatch";
             Digest.Tbl.replace cas digest_t raw;
             Re.BatchUpdateBlobsResponse.Response.make
               ~digest:d
               ~status:(Rpc_status.make ~code:0 ())
               ())
          msg.requests
      in
      ( ok_status
      , [ Merkle.encode_proto
            Re.BatchUpdateBlobsResponse.to_proto
            (Re.BatchUpdateBlobsResponse.make ~responses ())
        ] )
    | "/google.bytestream.ByteStream/Write", frames ->
      let reqs = List.map (decode_exn Bs.WriteRequest.from_proto) frames in
      (match reqs with
       | [] -> { Grpc_frame.Status.code = Invalid_argument; message = "empty write" }, []
       | first :: _ ->
         let buf = Buffer.create 4096 in
         List.iter (fun (r : Bs.WriteRequest.t) -> Buffer.add_bytes buf r.data) reqs;
         let payload = Buffer.contents buf in
         let parts = String.split_on_char '/' first.resource_name in
         let rev = List.rev parts in
         (match rev with
          | size_s :: hash :: "zstd" :: "compressed-blobs" :: _ ->
            incr st.zstd_bytestream_writes;
            let d = { Digest.hash; size_bytes = int_of_string size_s } in
            let raw = Zstd.decompress d.size_bytes payload in
            if not (Digest.equal (Digest.of_string raw) d)
            then
              ( { Grpc_frame.Status.code = Invalid_argument; message = "digest mismatch" }
              , [] )
            else (
              Digest.Tbl.replace cas d raw;
              let resp = Bs.WriteResponse.make ~committed_size:(-1) () in
              ok_status, [ Merkle.encode_proto Bs.WriteResponse.to_proto resp ])
          | size_s :: hash :: "blobs" :: _ ->
            let d = { Digest.hash; size_bytes = int_of_string size_s } in
            Digest.Tbl.replace cas d payload;
            let resp = Bs.WriteResponse.make ~committed_size:(String.length payload) () in
            ok_status, [ Merkle.encode_proto Bs.WriteResponse.to_proto resp ]
          | _ ->
            ( { Grpc_frame.Status.code = Invalid_argument; message = "bad write resource" }
            , [] )))
    | ( "/build.bazel.remote.execution.v2.ContentAddressableStorage/BatchReadBlobs"
      , frame :: _ ) ->
      incr st.batch_read_calls;
      if !(st.batch_read_unimplemented)
      then { Grpc_frame.Status.code = Unimplemented; message = "no batch read" }, []
      else (
        let msg = decode_exn Re.BatchReadBlobsRequest.from_proto frame in
        let allow_zstd =
          !(st.advertise_zstd)
          && List.mem Re.Compressor.Value.ZSTD msg.acceptable_compressors
        in
        let responses =
          List.map
            (fun d ->
               match Digest.Tbl.find_opt cas (Digest.of_proto d) with
               | Some data ->
                 let compressor, payload =
                   if allow_zstd
                   then (
                     incr st.zstd_batch_reads;
                     let compressed =
                       if !(st.corrupt_zstd_read)
                       then "not-valid-zstd-frame"
                       else Zstd.compress ~level:3 data
                     in
                     Re.Compressor.Value.ZSTD, compressed)
                   else Re.Compressor.Value.IDENTITY, data
                 in
                 Re.BatchReadBlobsResponse.Response.make
                   ~digest:d
                   ~data:(Bytes.of_string payload)
                   ~compressor
                   ~status:(Rpc_status.make ~code:0 ())
                   ()
               | None ->
                 Re.BatchReadBlobsResponse.Response.make
                   ~digest:d
                   ~status:(Rpc_status.make ~code:5 ~message:"not found" ())
                   ())
            msg.digests
        in
        ( ok_status
        , [ Merkle.encode_proto
              Re.BatchReadBlobsResponse.to_proto
              (Re.BatchReadBlobsResponse.make ~responses ())
          ] ))
    | "/google.bytestream.ByteStream/Read", frame :: _ ->
      incr st.bytestream_read_calls;
      let req = decode_exn Bs.ReadRequest.from_proto frame in
      let parts = String.split_on_char '/' req.resource_name in
      let rev = List.rev parts in
      (match rev with
       | size_s :: hash :: "zstd" :: "compressed-blobs" :: _ ->
         incr st.zstd_bytestream_reads;
         let d = { Digest.hash; size_bytes = int_of_string size_s } in
         (match Digest.Tbl.find_opt cas d with
          | Some data ->
            let payload =
              if !(st.corrupt_zstd_read)
              then "not-valid-zstd-frame"
              else Zstd.compress ~level:3 data
            in
            let resp = Bs.ReadResponse.make ~data:(Bytes.of_string payload) () in
            ok_status, [ Merkle.encode_proto Bs.ReadResponse.to_proto resp ]
          | None -> { Grpc_frame.Status.code = Not_found; message = "not found" }, [])
       | size_s :: hash :: _ ->
         let d = { Digest.hash; size_bytes = int_of_string size_s } in
         (match Digest.Tbl.find_opt cas d with
          | Some data ->
            let resp = Bs.ReadResponse.make ~data:(Bytes.of_string data) () in
            ok_status, [ Merkle.encode_proto Bs.ReadResponse.to_proto resp ]
          | None -> { Grpc_frame.Status.code = Not_found; message = "not found" }, [])
       | _ -> { Grpc_frame.Status.code = Invalid_argument; message = "bad resource" }, [])
    | "/build.bazel.remote.execution.v2.Execution/Execute", frame :: _ ->
      let req = decode_exn Re.ExecuteRequest.from_proto frame in
      st.last_execute_skip_cache := req.skip_cache_lookup;
      (match !(st.mode) with
       | Grpc_error status -> status, []
       | Operation_error (code, message) ->
         let op =
           Ops.Operation.make
             ~name:"op-err"
             ~done':true
             ~result:(`Error (Rpc_status.make ~code ~message ()))
             ()
         in
         ok_status, [ Merkle.encode_proto Ops.Operation.to_proto op ]
       | Exec_response_status (code, message) ->
         let exec_resp =
           Re.ExecuteResponse.make
             ~status:(Rpc_status.make ~code ~message ())
             ~message:"worker failed"
             ()
         in
         let op =
           Ops.Operation.make
             ~name:"op-err"
             ~done':true
             ~result:(`Response (wrap_exec_response exec_resp))
             ()
         in
         ok_status, [ Merkle.encode_proto Ops.Operation.to_proto op ]
       | Zstd_outputs { batch_out; stream_out } ->
         let d_batch = Digest.of_string batch_out in
         let d_stream = Digest.of_string stream_out in
         Digest.Tbl.replace cas d_batch batch_out;
         Digest.Tbl.replace cas d_stream stream_out;
         let action_result =
           Re.ActionResult.make
             ~exit_code:0
             ~output_files:
               [ Re.OutputFile.make
                   ~path:"batch.out"
                   ~digest:(Digest.to_proto d_batch)
                   ~is_executable:false
                   ()
               ; Re.OutputFile.make
                   ~path:"stream.out"
                   ~digest:(Digest.to_proto d_stream)
                   ~is_executable:false
                   ()
               ]
             ()
         in
         let exec_resp =
           Re.ExecuteResponse.make
             ~result:action_result
             ~cached_result:false
             ~status:(Rpc_status.make ~code:0 ())
             ()
         in
         let op_done =
           Ops.Operation.make
             ~name:"op-zstd"
             ~done':true
             ~result:(`Response (wrap_exec_response exec_resp))
             ()
         in
         ok_status, [ Merkle.encode_proto Ops.Operation.to_proto op_done ]
       | Stream_progress_and_mixed_streams ->
         let stderr_content = "stderr-via-cas" in
         let stderr_digest = Digest.of_string stderr_content in
         Digest.Tbl.replace cas stderr_digest stderr_content;
         let action_result =
           Re.ActionResult.make
             ~exit_code:0
             ~stdout_raw:(Bytes.of_string "inline-stdout")
             ~stderr_digest:(Digest.to_proto stderr_digest)
             ()
         in
         let exec_resp =
           Re.ExecuteResponse.make
             ~result:action_result
             ~cached_result:false
             ~status:(Rpc_status.make ~code:0 ())
             ()
         in
         let op_progress = Ops.Operation.make ~name:"op-1" ~done':false () in
         let op_done =
           Ops.Operation.make
             ~name:"op-1"
             ~done':true
             ~result:(`Response (wrap_exec_response exec_resp))
             ()
         in
         ( ok_status
         , [ Merkle.encode_proto Ops.Operation.to_proto op_progress
           ; Merkle.encode_proto Ops.Operation.to_proto op_done
           ] ))
    | other, _ -> { Grpc_frame.Status.code = Unimplemented; message = other }, []
  in
  let serve_client client_fd =
    let out_fd = Lwt_unix.dup client_fd in
    let ic = Lwt_io.of_fd ~mode:Lwt_io.Input client_fd in
    let oc = Lwt_io.of_fd ~mode:Lwt_io.Output out_fd in
    Lwt.finalize
      (fun () ->
         let* preface = read_exact ic 24 in
         match preface with
         | Some "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" ->
           let* () =
             write_frame oc ~ftype:0x4 ~flags:0x0 ~stream_id:0 "\x00\x01\x00\x00\x00\x00"
           in
           let dyn = ref [] in
           let streams
             : ( int
                 , (string * string) list * Grpc_frame.Decoder.t * string list ref )
                 Hashtbl.t
             =
             Hashtbl.create 8
           in
           let rec frame_loop () =
             let* hdr_opt = read_exact ic 9 in
             match hdr_opt with
             | None -> Lwt.return_unit
             | Some hdr ->
               let len =
                 (Char.code hdr.[0] lsl 16)
                 lor (Char.code hdr.[1] lsl 8)
                 lor Char.code hdr.[2]
               in
               let ftype = Char.code hdr.[3] in
               let flags = Char.code hdr.[4] in
               let stream_id = Int32.to_int (String.get_int32_be hdr 5) land 0x7fffffff in
               let* payload_opt = read_exact ic len in
               (match payload_opt with
                | None -> Lwt.return_unit
                | Some payload ->
                  let* () =
                    match ftype with
                    | 0x4 when flags land 0x1 = 0 ->
                      write_frame oc ~ftype:0x4 ~flags:0x1 ~stream_id:0 ""
                    | 0x6 when flags land 0x1 = 0 ->
                      write_frame oc ~ftype:0x6 ~flags:0x1 ~stream_id:0 payload
                    | 0x1 ->
                      let block = strip_padding ~flags ~has_priority:true payload in
                      let hdrs = Hpack.decode_headers dyn block in
                      st.received_headers := hdrs;
                      let dec = Grpc_frame.Decoder.create () in
                      let msgs = ref [] in
                      Hashtbl.replace streams stream_id (hdrs, dec, msgs);
                      if flags land 0x1 <> 0
                      then (
                        Hashtbl.remove streams stream_id;
                        let target =
                          Option.value ~default:"" (List.assoc_opt ":path" hdrs)
                        in
                        let status, resp = handle_rpc ~target ~frames:[] in
                        send_grpc_response oc ~stream_id ~status resp)
                      else Lwt.return_unit
                    | 0x0 ->
                      let* () = send_window_update oc ~stream_id:0 len in
                      let* () = send_window_update oc ~stream_id len in
                      (match Hashtbl.find_opt streams stream_id with
                       | None -> Lwt.return_unit
                       | Some (hdrs, dec, msgs) ->
                         let data = strip_padding ~flags ~has_priority:false payload in
                         Grpc_frame.Decoder.feed dec data;
                         (match Grpc_frame.Decoder.take_messages dec with
                          | Ok xs -> List.iter (fun m -> msgs := m :: !msgs) xs
                          | Error _ -> ());
                         if flags land 0x1 <> 0
                         then (
                           Hashtbl.remove streams stream_id;
                           let target =
                             Option.value ~default:"" (List.assoc_opt ":path" hdrs)
                           in
                           let status, resp =
                             handle_rpc ~target ~frames:(List.rev !msgs)
                           in
                           send_grpc_response oc ~stream_id ~status resp)
                         else Lwt.return_unit)
                    | _ -> Lwt.return_unit
                  in
                  frame_loop ())
           in
           frame_loop ()
         | _ -> Lwt.return_unit)
      (fun () ->
         let* () = Lwt.catch (fun () -> Lwt_io.close ic) (fun _ -> Lwt.return_unit) in
         Lwt.catch (fun () -> Lwt_io.close oc) (fun _ -> Lwt.return_unit))
  in
  let listen_sock = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt listen_sock Unix.SO_REUSEADDR true;
  let* () = Lwt_unix.bind listen_sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen listen_sock 16;
  let port =
    match Lwt_unix.getsockname listen_sock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> failwith "unexpected address"
  in
  let stopped = ref false in
  let client_tasks = ref [] in
  let rec accept_loop () =
    if !stopped
    then Lwt.return_unit
    else
      Lwt.catch
        (fun () ->
           let* client_fd, _client_addr = Lwt_unix.accept listen_sock in
           let t =
             Lwt.catch (fun () -> serve_client client_fd) (fun _ -> Lwt.return_unit)
           in
           client_tasks := t :: !client_tasks;
           accept_loop ())
        (fun _ -> Lwt.return_unit)
  in
  let accept_task = accept_loop () in
  let close () =
    stopped := true;
    Lwt.cancel accept_task;
    List.iter Lwt.cancel !client_tasks;
    Lwt.catch (fun () -> Lwt_unix.close listen_sock) (fun _ -> Lwt.return_unit)
  in
  Lwt.return (port, st, close)
;;

let with_temp_dir f =
  let base = Filename.temp_file "dune-reapi-mock-" "" in
  Sys.remove base;
  Unix.mkdir base 0o755;
  Lwt.finalize
    (fun () -> f base)
    (fun () ->
       let rec rm p =
         match (Unix.lstat p).st_kind with
         | Unix.S_DIR ->
           Array.iter (fun e -> rm (Filename.concat p e)) (Sys.readdir p);
           Unix.rmdir p
         | _ -> Unix.unlink p
       in
       (try rm base with
        | _ -> ());
       Lwt.return_unit)
;;

let%expect_test "reapi wire edge cases: auth headers, streaming, fallbacks, faults" =
  Lwt_main.run
    (let* port, st, close_server = start_fault_server () in
     let make_client ~skip_cache_lookup ~do_not_cache =
       Reapi_client.create
         ~trace:Dune_reapi.Trace.disabled
         { Reapi_client.endpoint = { scheme = `Grpc; host = "127.0.0.1"; port }
         ; instance_name = "test-inst"
         ; headers = [ "x-buildbuddy-api-key", "tok_test" ]
         ; platform = [ "OSFamily", "linux" ]
         ; ca_cert = None
         ; skip_cache_lookup
         ; do_not_cache
         }
     in
     let client = make_client ~skip_cache_lookup:true ~do_not_cache:true in
     Lwt.finalize
       (fun () ->
          with_temp_dir (fun tmp ->
            (* 1. Verify custom auth metadata header lands on the HTTP/2 wire *)
            let* caps = Reapi_client.get_capabilities client in
            let has_key =
              List.exists
                (fun (k, v) ->
                   String.equal k "x-buildbuddy-api-key" && String.equal v "tok_test")
                !(st.received_headers)
            in
            Printf.printf "caps_ok=%b auth_header=%b\n" (Result.is_ok caps) has_key;
            let out_root = Filename.concat tmp "out" in
            Result.get_ok
              (Merkle.write_file_under
                 ~root:out_root
                 ~rel_path:"default/in.ml"
                 ~executable:false
                 "let a = 1\n");
            let req =
              { Remote_action.Request.Exec_rule.run_id = 0
              ; rule_digest = "r1"
              ; output_root = out_root
              ; working_dir = "default"
              ; prog = "/usr/bin/tool"
              ; args = [ "in.ml" ]
              ; env = [ "PATH", "/usr/bin" ]
              ; input_files = [ "default/in.ml" ]
              ; input_dirs = [ "default" ]
              ; input_copies = []
              ; input_inlines = []
              ; stdout_to = Capture
              ; stderr_to = Output Capture
              ; output_files = []
              ; output_directories = []
              ; do_not_cache = true
              ; skip_cache_lookup = true
              }
            in
            (* 2. Multi-frame Operation streaming + inline stdout + CAS stderr *)
            st.mode := Stream_progress_and_mixed_streams;
            let* o1 = Reapi_client.execute_rule client req in
            (match o1 with
             | Completed { exit_code; stdout; stderr; cached; _ } ->
               Printf.printf
                 "stream: exit=%d cached=%b stdout=%S stderr=%S\n"
                 exit_code
                 cached
                 stdout
                 stderr
             | Failed msg -> Printf.printf "stream failed: %s\n" msg
             | Cancelled | Timed_out _ -> Printf.printf "stream unexpected\n");
            (* 3. BatchReadBlobs UNIMPLEMENTED -> ByteStream.Read fallback (cached) *)
            st.batch_read_unimplemented := true;
            st.batch_read_calls := 0;
            st.bytestream_read_calls := 0;
            let* o_fb1 = Reapi_client.execute_rule client req in
            let* o_fb2 = Reapi_client.execute_rule client req in
            let fb_ok =
              match o_fb1, o_fb2 with
              | Completed { stderr = s1; _ }, Completed { stderr = s2; _ } ->
                String.equal s1 "stderr-via-cas" && String.equal s2 "stderr-via-cas"
              | _ -> false
            in
            Printf.printf
              "batch_fallback: ok=%b batch_calls=%d bytestream_calls=%d\n"
              fb_ok
              !(st.batch_read_calls)
              !(st.bytestream_read_calls);
            (* 4. Stale ActionCache hit -> automatic Execute(skip_cache_lookup=true) *)
            st.batch_read_unimplemented := false;
            st.stale_ac_hit := true;
            st.last_execute_skip_cache := false;
            let ac_client = make_client ~skip_cache_lookup:false ~do_not_cache:false in
            let* o_stale =
              Reapi_client.execute_rule
                ac_client
                { req with do_not_cache = false; skip_cache_lookup = false }
            in
            let stale_ok =
              match o_stale with
              | Completed { cached = false; stderr = "stderr-via-cas"; _ } -> true
              | _ -> false
            in
            Printf.printf
              "stale_ac_retry: ok=%b skip_cache_lookup=%b\n"
              stale_ok
              !(st.last_execute_skip_cache);
            st.stale_ac_hit := false;
            let* () = Reapi_client.close ac_client in
            (* 5. gRPC UNAVAILABLE error propagation *)
            st.mode := Grpc_error { code = Unavailable; message = "worker overloaded" };
            let* o2 = Reapi_client.execute_rule client req in
            (match o2 with
             | Failed msg -> Printf.printf "grpc_err: %s\n" msg
             | Completed _ | Cancelled | Timed_out _ ->
               Printf.printf "grpc_err unexpected\n");
            (* 6. Non-zero ExecuteResponse.status error propagation *)
            st.mode := Exec_response_status (13, "sandbox failure");
            let* o3 = Reapi_client.execute_rule client req in
            (match o3 with
             | Failed msg -> Printf.printf "status_err: %s\n" msg
             | Completed _ | Cancelled | Timed_out _ ->
               Printf.printf "status_err unexpected\n");
            (* 7. DEADLINE_EXCEEDED on ExecuteResponse AND Operation.Error -> Timed_out *)
            st.mode := Exec_response_status (4, "deadline exceeded");
            let* o4 = Reapi_client.execute_rule client req in
            st.mode := Operation_error (4, "operation deadline");
            let* o5 = Reapi_client.execute_rule client req in
            (match o4, o5 with
             | Timed_out _, Timed_out _ -> Printf.printf "deadline: both timed_out\n"
             | _ -> Printf.printf "deadline unexpected\n");
            Lwt.return_unit))
       (fun () ->
          let* () = Reapi_client.close client in
          close_server ()));
  [%expect
    {|
    caps_ok=true auth_header=true
    stream: exit=0 cached=false stdout="inline-stdout" stderr="stderr-via-cas"
    batch_fallback: ok=true batch_calls=1 bytestream_calls=2
    stale_ac_retry: ok=true skip_cache_lookup=true
    grpc_err: gRPC error UNAVAILABLE: worker overloaded
    status_err: remote execution status error (code 13): sandbox failure worker failed
    deadline: both timed_out
    |}]
;;

let%expect_test "reapi zstd blob compression: batch, bytestream, and corrupt rejection" =
  Lwt_main.run
    (let* port, st, close_server = start_fault_server () in
     st.advertise_zstd := true;
     st.max_batch_bytes := 8192;
     let trace_path = Filename.temp_file "dune-reapi-trace-" ".csexp" in
     let trace_fd =
       Unix.openfile
         trace_path
         [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND; Unix.O_CLOEXEC ]
         0o644
     in
     let trace = Dune_reapi.Trace.create ~runner_name:"mock-reapi" trace_fd in
     let client =
       Reapi_client.create
         ~trace
         { Reapi_client.endpoint = { scheme = `Grpc; host = "127.0.0.1"; port }
         ; instance_name = "test-inst"
         ; headers = []
         ; platform = []
         ; ca_cert = None
         ; skip_cache_lookup = true
         ; do_not_cache = true
         }
     in
     Lwt.finalize
       (fun () ->
          with_temp_dir (fun out_root ->
            let batch_in = String.make 4096 'a' in
            let stream_in = String.make 12288 'b' in
            let batch_out = String.make 4096 'x' in
            let stream_out = String.make 12288 'y' in
            Result.get_ok
              (Merkle.write_file_under
                 ~root:out_root
                 ~rel_path:"default/small.in"
                 ~executable:false
                 batch_in);
            Result.get_ok
              (Merkle.write_file_under
                 ~root:out_root
                 ~rel_path:"default/large.in"
                 ~executable:false
                 stream_in);
            st.mode := Zstd_outputs { batch_out; stream_out };
            let req =
              { Remote_action.Request.Exec_rule.run_id = 0
              ; rule_digest = "r-zstd"
              ; output_root = out_root
              ; working_dir = "default"
              ; prog = "/usr/bin/tool"
              ; args = []
              ; env = []
              ; input_files = [ "default/small.in"; "default/large.in" ]
              ; input_dirs = [ "default" ]
              ; input_copies = []
              ; input_inlines = []
              ; stdout_to = Capture
              ; stderr_to = Output Capture
              ; output_files = [ "default/batch.out"; "default/stream.out" ]
              ; output_directories = []
              ; do_not_cache = true
              ; skip_cache_lookup = true
              }
            in
            let* o1 = Reapi_client.execute_rule client req in
            let read_file path =
              let ic = open_in_bin path in
              Fun.protect
                ~finally:(fun () -> close_in_noerr ic)
                (fun () -> really_input_string ic (in_channel_length ic))
            in
            let roundtrip_ok =
              match o1 with
              | Completed { exit_code = 0; _ } ->
                String.equal
                  (read_file (Filename.concat out_root "default/batch.out"))
                  batch_out
                && String.equal
                     (read_file (Filename.concat out_root "default/stream.out"))
                     stream_out
              | _ -> false
            in
            Printf.printf
              "zstd_roundtrip: ok=%b batch_up=%b bs_up=%b batch_down=%b bs_down=%b\n"
              roundtrip_ok
              (!(st.zstd_batch_uploads) >= 1)
              (!(st.zstd_bytestream_writes) >= 1)
              (!(st.zstd_batch_reads) >= 1)
              (!(st.zstd_bytestream_reads) >= 1);
            st.corrupt_zstd_read := true;
            let* o_bad = Reapi_client.execute_rule client req in
            let bad_rejected =
              match o_bad with
              | Failed msg ->
                String.length msg >= 24
                && Base.String.is_substring msg ~substring:"zstd decompression failed"
              | _ -> false
            in
            Printf.printf "zstd_corrupt_rejected=%b\n" bad_rejected;
            Dune_reapi.Trace.close trace;
            let trace_sexps =
              let ic = open_in_bin trace_path in
              Fun.protect
                ~finally:(fun () -> close_in_noerr ic)
                (fun () ->
                   let rec loop acc =
                     match Csexp.input_opt ic with
                     | Ok (Some s) -> loop (s :: acc)
                     | Ok None | Error _ -> List.rev acc
                   in
                   loop [])
            in
            let event_names =
              List.filter_map
                (function
                  | Csexp.List (Atom "action" :: Atom name :: _) -> Some name
                  | _ -> None)
                trace_sexps
            in
            let has name = List.mem name event_names in
            Printf.printf
              "trace: caps=%b merkle=%b upload=%b exec=%b down=%b mat=%b\n"
              (has "reapi-capabilities")
              (has "reapi-merkle")
              (has "reapi-cas-upload")
              (has "reapi-execute")
              (has "reapi-cas-download")
              (has "reapi-materialize");
            Lwt.return_unit))
       (fun () ->
          let* () = Reapi_client.close client in
          Dune_reapi.Trace.close trace;
          (try Sys.remove trace_path with
           | _ -> ());
          close_server ()));
  [%expect
    {|
    zstd_roundtrip: ok=true batch_up=true bs_up=true batch_down=true bs_down=true
    zstd_corrupt_rejected=true
    trace: caps=true merkle=true upload=true exec=true down=true mat=true
    |}]
;;
