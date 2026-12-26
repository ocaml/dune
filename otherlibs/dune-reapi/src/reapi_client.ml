open Lwt.Syntax

let ( let*! ) = Lwt.bind
let ( let+! ) x f = Lwt.map f x

module Re = Dune_reapi_proto.Remote_execution.Build.Bazel.Remote.Execution.V2
module Bs = Dune_reapi_proto.Bytestream.Google.Bytestream
module Ops = Dune_reapi_proto.Operations.Google.Longrunning
module Rpc_status = Dune_reapi_proto.Status.Google.Rpc.Status
module Remote_action = Dune_rpc.Private.Remote_action

type config =
  { endpoint : Grpc_client.endpoint
  ; instance_name : string
  ; headers : (string * string) list
  ; platform : (string * string) list
  ; ca_cert : string option
  ; skip_cache_lookup : bool
  ; do_not_cache : bool
  }

module Known_cas = struct
  type t =
    { mutable curr : unit Digest.Tbl.t
    ; mutable prev : unit Digest.Tbl.t
    }

  let max_entries = 131072
  let create () = { curr = Digest.Tbl.create 4096; prev = Digest.Tbl.create 0 }

  let clear t =
    Digest.Tbl.clear t.curr;
    Digest.Tbl.clear t.prev
  ;;

  let add t d =
    if Digest.Tbl.length t.curr >= max_entries
    then (
      t.prev <- t.curr;
      t.curr <- Digest.Tbl.create 4096);
    Digest.Tbl.replace t.curr d ()
  ;;

  let mem t d =
    if Digest.Tbl.mem t.curr d
    then true
    else if Digest.Tbl.mem t.prev d
    then (
      add t d;
      true)
    else false
  ;;
end

type t =
  { config : config
  ; instance_prefix : string
  ; platform : Re.Platform.t option
  ; grpc : Grpc_client.t
  ; trace : Trace.t
  ; caps_mutex : Lwt_mutex.t
  ; digest_cache : Merkle.Digest_cache.t
  ; known_present : Known_cas.t
  ; in_flight_uploads : (unit, string) result Lwt.t Digest.Tbl.t
  ; mutable max_batch_bytes : int option
  ; mutable batch_read_supported : bool
  ; mutable zstd_bytestream : bool
  ; mutable zstd_batch_update : bool
  ; mutable caps_traced : bool
  }

type xfer_stats =
  { mutable blobs : int
  ; mutable raw_bytes : int
  ; mutable wire_bytes : int
  ; mutable zstd : bool
  }

let create_xfer_stats () = { blobs = 0; raw_bytes = 0; wire_bytes = 0; zstd = false }

let record_xfer stats ~raw ~wire ~zstd =
  stats.blobs <- stats.blobs + 1;
  stats.raw_bytes <- stats.raw_bytes + raw;
  stats.wire_bytes <- stats.wire_bytes + wire;
  if zstd then stats.zstd <- true
;;

let endpoint_to_string ({ Grpc_client.scheme; host; port } : Grpc_client.endpoint) =
  let scheme_str =
    match scheme with
    | `Grpc -> "grpc"
    | `Grpcs -> "grpcs"
  in
  Printf.sprintf "%s://%s:%d" scheme_str host port
;;

let ts_diff_ns
      (a : Google_types.Timestamp.Google.Protobuf.Timestamp.t option)
      (b : Google_types.Timestamp.Google.Protobuf.Timestamp.t option)
  =
  match a, b with
  | Some { seconds = s1; nanos = n1 }, Some { seconds = s2; nanos = n2 } ->
    let d = ((s2 - s1) * 1_000_000_000) + (n2 - n1) in
    if d >= 0 then Some d else None
  | _ -> None
;;

let default_max_batch_bytes = 4 * 1024 * 1024
let hard_max_batch_bytes = 16 * 1024 * 1024
let bytestream_chunk_size = 256 * 1024
let find_missing_batch_size = 4000
let direct_upload_threshold = 64 * 1024
let zstd_level = 3
let zstd_min_bytes = 1024
let zstd_max_bytestream_bytes = 64 * 1024 * 1024
let max_concurrent_transfers = 4
let rng_state = lazy (Random.State.make_self_init ())

let normalize_instance_name name =
  let len = String.length name in
  let rec left i = if i < len && name.[i] = '/' then left (i + 1) else i in
  let rec right j = if j > 0 && name.[j - 1] = '/' then right (j - 1) else j in
  let l = left 0 in
  let r = right len in
  if l >= r then "" else String.sub name l (r - l)
;;

let make_platform props =
  match props with
  | [] -> None
  | _ ->
    let sorted =
      List.sort
        (fun (k1, v1) (k2, v2) ->
           match String.compare k1 k2 with
           | 0 -> String.compare v1 v2
           | c -> c)
        props
    in
    let properties =
      List.map (fun (name, value) -> Re.Platform.Property.make ~name ~value ()) sorted
    in
    Some (Re.Platform.make ~properties ())
;;

let create ~trace config =
  let min_threads, max_threads = Lwt_preemptive.get_bounds () in
  if max_threads < 16 then Lwt_preemptive.set_bounds (min_threads, 16);
  let grpc =
    Grpc_client.create
      ~endpoint:config.endpoint
      ~headers:config.headers
      ~ca_cert:config.ca_cert
  in
  let inst = normalize_instance_name config.instance_name in
  let instance_prefix = if String.length inst = 0 then "" else inst ^ "/" in
  { config
  ; instance_prefix
  ; platform = make_platform config.platform
  ; grpc
  ; trace
  ; caps_mutex = Lwt_mutex.create ()
  ; digest_cache = Merkle.Digest_cache.create ()
  ; known_present = Known_cas.create ()
  ; in_flight_uploads = Digest.Tbl.create 64
  ; max_batch_bytes = None
  ; batch_read_supported = true
  ; zstd_bytestream = false
  ; zstd_batch_update = false
  ; caps_traced = false
  }
;;

let close t =
  Trace.flush t.trace;
  Grpc_client.close t.grpc
;;

let clear_path_cache t = Merkle.Digest_cache.clear_paths t.digest_cache

let decode_proto from_proto bytes =
  match Ocaml_protoc_plugin.Reader.create bytes |> from_proto with
  | Ok v -> Ok v
  | Error err ->
    Error
      (Printf.sprintf
         "protobuf decode error: %s"
         (Ocaml_protoc_plugin.Result.show_error err))
;;

let unary_rpc_raw t ~path ~to_proto ~from_proto req =
  let payload = Merkle.encode_proto to_proto req in
  let+ res = Grpc_client.unary t.grpc ~path ~request:payload in
  match res with
  | Error err -> Error (`Grpc err)
  | Ok resp_bytes ->
    (match decode_proto from_proto resp_bytes with
     | Ok v -> Ok v
     | Error msg -> Error (`Proto msg))
;;

let rpc_error_to_string = function
  | `Grpc err -> Grpc_client.error_to_string err
  | `Proto msg -> msg
;;

let unary_rpc t ~path ~to_proto ~from_proto req =
  let+ res = unary_rpc_raw t ~path ~to_proto ~from_proto req in
  Result.map_error rpc_error_to_string res
;;

let get_capabilities t =
  let req = Re.GetCapabilitiesRequest.make ~instance_name:t.config.instance_name () in
  let+ res =
    unary_rpc
      t
      ~path:"/build.bazel.remote.execution.v2.Capabilities/GetCapabilities"
      ~to_proto:Re.GetCapabilitiesRequest.to_proto
      ~from_proto:Re.ServerCapabilities.from_proto
      req
  in
  (match res with
   | Ok
       { cache_capabilities =
           Some
             { max_batch_total_size_bytes
             ; supported_compressors
             ; supported_batch_update_compressors
             ; _
             }
       ; _
       } ->
     let effective =
       if max_batch_total_size_bytes > 0
       then min max_batch_total_size_bytes hard_max_batch_bytes
       else default_max_batch_bytes
     in
     t.max_batch_bytes <- Some effective;
     t.zstd_bytestream <- List.mem Re.Compressor.Value.ZSTD supported_compressors;
     t.zstd_batch_update
     <- List.mem Re.Compressor.Value.ZSTD supported_batch_update_compressors;
     if not t.caps_traced
     then (
       t.caps_traced <- true;
       Trace.emit_capabilities
         t.trace
         ~endpoint:(endpoint_to_string t.config.endpoint)
         ~instance_name:t.config.instance_name
         ~max_batch_bytes:effective
         ~zstd_bytestream:t.zstd_bytestream
         ~zstd_batch_update:t.zstd_batch_update)
   | Ok { cache_capabilities = None; _ } ->
     t.max_batch_bytes <- Some default_max_batch_bytes;
     t.zstd_bytestream <- false;
     t.zstd_batch_update <- false;
     if not t.caps_traced
     then (
       t.caps_traced <- true;
       Trace.emit_capabilities
         t.trace
         ~endpoint:(endpoint_to_string t.config.endpoint)
         ~instance_name:t.config.instance_name
         ~max_batch_bytes:default_max_batch_bytes
         ~zstd_bytestream:false
         ~zstd_batch_update:false)
   | Error _ -> ());
  res
;;

let effective_max_batch_bytes t =
  match t.max_batch_bytes with
  | Some n -> Lwt.return n
  | None ->
    Lwt_mutex.with_lock t.caps_mutex (fun () ->
      match t.max_batch_bytes with
      | Some n -> Lwt.return n
      | None ->
        let+ _ = get_capabilities t in
        (match t.max_batch_bytes with
         | Some n -> n
         | None ->
           t.max_batch_bytes <- Some default_max_batch_bytes;
           default_max_batch_bytes))
;;

let take_n n xs =
  let rec loop k acc rest =
    if k <= 0
    then List.rev acc, rest
    else (
      match rest with
      | [] -> List.rev acc, []
      | x :: xs -> loop (k - 1) (x :: acc) xs)
  in
  loop n [] xs
;;

let partition_and_batch ~max_batch ~size_of items =
  (* Leave headroom for protobuf envelope overhead without exceeding the
     server's advertised max_batch_total_size_bytes. *)
  let headroom = min 65536 (max_batch / 4) in
  let batch_limit = max 0 (max_batch - headroom) in
  let large, small = List.partition (fun x -> size_of x + 128 > batch_limit) items in
  let rec pack batches acc acc_bytes = function
    | [] ->
      let batches = if acc = [] then batches else List.rev acc :: batches in
      List.rev batches
    | x :: rest ->
      let sz = size_of x + 128 in
      if acc <> [] && acc_bytes + sz > batch_limit
      then pack (List.rev acc :: batches) [ x ] sz rest
      else pack batches (x :: acc) (acc_bytes + sz) rest
  in
  large, pack [] [] 0 small
;;

let iter_concurrent_result ~limit items f =
  match items with
  | [] -> Lwt.return_ok ()
  | [ single ] -> f single
  | _ ->
    let queue = Queue.create () in
    List.iter (fun x -> Queue.add x queue) items;
    let first_err = ref None in
    let rec worker () =
      match !first_err with
      | Some _ -> Lwt.return_unit
      | None ->
        (match Queue.take_opt queue with
         | None -> Lwt.return_unit
         | Some item ->
           let* r = f item in
           (match r with
            | Ok () -> worker ()
            | Error e ->
              if Option.is_none !first_err then first_err := Some e;
              Lwt.return_unit))
    in
    let n = min limit (List.length items) in
    let+ () = Lwt.join (List.init n (fun _ -> worker ())) in
    (match !first_err with
     | None -> Ok ()
     | Some e -> Error e)
;;

let find_missing_blobs t digests =
  let open Lwt_result.Syntax in
  let rec loop acc = function
    | [] -> Lwt.return_ok (List.rev acc)
    | rest ->
      let batch, remaining = take_n find_missing_batch_size rest in
      let req =
        Re.FindMissingBlobsRequest.make
          ~instance_name:t.config.instance_name
          ~blob_digests:(List.map Digest.to_proto batch)
          ~digest_function:SHA256
          ()
      in
      let* (missing_blob_digests : Re.FindMissingBlobsResponse.t) =
        unary_rpc
          t
          ~path:
            "/build.bazel.remote.execution.v2.ContentAddressableStorage/FindMissingBlobs"
          ~to_proto:Re.FindMissingBlobsRequest.to_proto
          ~from_proto:Re.FindMissingBlobsResponse.from_proto
          req
      in
      let acc =
        List.fold_left (fun a d -> Digest.of_proto d :: a) acc missing_blob_digests
      in
      loop acc remaining
  in
  loop [] digests
;;

let read_file_bytes path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
       let len = in_channel_length ic in
       really_input_string ic len)
;;

let blob_bytes ({ Merkle.source; _ } : Merkle.blob) =
  match source with
  | In_memory s -> s
  | On_disk path -> read_file_bytes path
;;

let generate_uuid_v4 () =
  let st = Lazy.force rng_state in
  let b = Bytes.init 16 (fun _ -> Char.chr (Random.State.bits st land 0xff)) in
  Bytes.set b 6 (Char.chr (Char.code (Bytes.get b 6) land 0x0f lor 0x40));
  Bytes.set b 8 (Char.chr (Char.code (Bytes.get b 8) land 0x3f lor 0x80));
  let buf = Buffer.create 36 in
  for i = 0 to 15 do
    if i = 4 || i = 6 || i = 8 || i = 10 then Buffer.add_char buf '-';
    Printf.bprintf buf "%02x" (Char.code (Bytes.get b i))
  done;
  Buffer.contents buf
;;

let maybe_zstd_compress raw =
  let len = String.length raw in
  if len < zstd_min_bytes
  then Re.Compressor.Value.IDENTITY, raw
  else (
    let compressed = Zstd.compress ~level:zstd_level raw in
    if String.length compressed < len
    then Re.Compressor.Value.ZSTD, compressed
    else Re.Compressor.Value.IDENTITY, raw)
;;

let bytestream_write_resource ~zstd t (digest : Digest.t) =
  if zstd
  then
    Printf.sprintf
      "%suploads/%s/compressed-blobs/zstd/%s/%d"
      t.instance_prefix
      (generate_uuid_v4 ())
      digest.hash
      digest.size_bytes
  else
    Printf.sprintf
      "%suploads/%s/blobs/%s/%d"
      t.instance_prefix
      (generate_uuid_v4 ())
      digest.hash
      digest.size_bytes
;;

let bytestream_read_resource ~zstd t (digest : Digest.t) =
  if zstd
  then
    Printf.sprintf
      "%scompressed-blobs/zstd/%s/%d"
      t.instance_prefix
      digest.hash
      digest.size_bytes
  else Printf.sprintf "%sblobs/%s/%d" t.instance_prefix digest.hash digest.size_bytes
;;

let upload_via_bytestream t ~stats (blob : Merkle.blob) =
  let uncompressed_total = blob.digest.size_bytes in
  let run_stream ~zstd ~stream_total ~read_chunk =
    let resource_name = bytestream_write_resource ~zstd t blob.digest in
    let offset = ref 0 in
    let finished = ref false in
    let next_request () =
      if !finished
      then None
      else if stream_total = 0
      then (
        finished := true;
        let req =
          Bs.WriteRequest.make
            ~resource_name
            ~write_offset:0
            ~finish_write:true
            ~data:Bytes.empty
            ()
        in
        Some (Merkle.encode_proto Bs.WriteRequest.to_proto req))
      else (
        let off = !offset in
        let max_len = min bytestream_chunk_size (stream_total - off) in
        let chunk, n = read_chunk ~off ~max_len in
        let finish_write = n = 0 || off + n >= stream_total in
        offset := off + n;
        if finish_write then finished := true;
        let req =
          Bs.WriteRequest.make
            ~resource_name:(if off = 0 then resource_name else "")
            ~write_offset:off
            ~finish_write
            ~data:chunk
            ()
        in
        Some (Merkle.encode_proto Bs.WriteRequest.to_proto req))
    in
    let+ res =
      Grpc_client.client_streaming
        t.grpc
        ~path:"/google.bytestream.ByteStream/Write"
        ~next_request
    in
    match res with
    | Error err -> Error (Grpc_client.error_to_string err)
    | Ok resp_bytes ->
      (match decode_proto Bs.WriteResponse.from_proto resp_bytes with
       | Error _ as e -> e
       | Ok (committed_size : Bs.WriteResponse.t) ->
         let ok =
           if zstd
           then
             committed_size = -1
             || committed_size = stream_total
             || committed_size = uncompressed_total
           else committed_size = uncompressed_total
         in
         if ok
         then (
           record_xfer stats ~raw:uncompressed_total ~wire:stream_total ~zstd;
           Ok ())
         else
           Error
             (Printf.sprintf
                "ByteStream.Write short commit for %s: expected %d, got %d"
                (Digest.to_string blob.digest)
                uncompressed_total
                committed_size))
  in
  let stream_string ~zstd data =
    let stream_total = String.length data in
    let buf = Bytes.create (min bytestream_chunk_size (max 1 stream_total)) in
    run_stream ~zstd ~stream_total ~read_chunk:(fun ~off ~max_len ->
      Bytes.blit_string data off buf 0 max_len;
      let chunk = if max_len = Bytes.length buf then buf else Bytes.sub buf 0 max_len in
      chunk, max_len)
  in
  if
    t.zstd_bytestream
    && uncompressed_total >= zstd_min_bytes
    && uncompressed_total <= zstd_max_bytestream_bytes
  then
    let* compressor, payload =
      Lwt_preemptive.detach (fun () -> maybe_zstd_compress (blob_bytes blob)) ()
    in
    let zstd =
      match compressor with
      | Re.Compressor.Value.ZSTD -> true
      | _ -> false
    in
    stream_string ~zstd payload
  else (
    match blob.source with
    | In_memory data -> stream_string ~zstd:false data
    | On_disk path ->
      let ic = open_in_bin path in
      let buf = Bytes.create (min bytestream_chunk_size (max 1 uncompressed_total)) in
      Lwt.finalize
        (fun () ->
           run_stream
             ~zstd:false
             ~stream_total:uncompressed_total
             ~read_chunk:(fun ~off:_ ~max_len ->
               let n = input ic buf 0 max_len in
               let chunk = if n = Bytes.length buf then buf else Bytes.sub buf 0 n in
               chunk, n))
        (fun () ->
           close_in_noerr ic;
           Lwt.return_unit))
;;

let upload_batch t ~stats blobs =
  let open Lwt_result.Syntax in
  let requests =
    List.map
      (fun (blob : Merkle.blob) ->
         let raw = blob_bytes blob in
         let compressor, payload =
           if t.zstd_batch_update
           then maybe_zstd_compress raw
           else Re.Compressor.Value.IDENTITY, raw
         in
         let zstd =
           match compressor with
           | Re.Compressor.Value.ZSTD -> true
           | _ -> false
         in
         record_xfer stats ~raw:(String.length raw) ~wire:(String.length payload) ~zstd;
         (* Read-only view: protobuf Writer never mutates [data]. *)
         let data = Bytes.unsafe_of_string payload in
         Re.BatchUpdateBlobsRequest.Request.make
           ~digest:(Digest.to_proto blob.digest)
           ~data
           ~compressor
           ())
      blobs
  in
  let req =
    Re.BatchUpdateBlobsRequest.make
      ~instance_name:t.config.instance_name
      ~requests
      ~digest_function:SHA256
      ()
  in
  let* (responses : Re.BatchUpdateBlobsResponse.t) =
    unary_rpc
      t
      ~path:"/build.bazel.remote.execution.v2.ContentAddressableStorage/BatchUpdateBlobs"
      ~to_proto:Re.BatchUpdateBlobsRequest.to_proto
      ~from_proto:Re.BatchUpdateBlobsResponse.from_proto
      req
  in
  let failed =
    List.find_map
      (fun ({ Re.BatchUpdateBlobsResponse.Response.digest; status } :
             Re.BatchUpdateBlobsResponse.Response.t) ->
         match status with
         | Some { Rpc_status.code; message; _ } when code <> 0 ->
           let d =
             match digest with
             | Some d -> Digest.to_string (Digest.of_proto d)
             | None -> "<unknown>"
           in
           Some
             (Printf.sprintf
                "BatchUpdateBlobs failed for %s (code %d): %s"
                d
                code
                message)
         | _ -> None)
      responses
  in
  match failed with
  | None -> Lwt.return_ok ()
  | Some msg -> Lwt.return_error msg
;;

let upload_blobs t ~digest ~blobs_tbl ~extra_blobs =
  let open Lwt_result.Syntax in
  let unseen : Merkle.blob Digest.Tbl.t = Digest.Tbl.create 32 in
  let in_flight : (unit, string) result Lwt.t list ref = ref [] in
  let consider (b : Merkle.blob) =
    if
      (not (Known_cas.mem t.known_present b.digest))
      && not (Digest.Tbl.mem unseen b.digest)
    then (
      match Digest.Tbl.find_opt t.in_flight_uploads b.digest with
      | Some promise -> in_flight := promise :: !in_flight
      | None -> Digest.Tbl.add unseen b.digest b)
  in
  List.iter consider extra_blobs;
  Digest.Tbl.iter (fun _ b -> consider b) blobs_tbl;
  let wait_in_flight () =
    let rec loop = function
      | [] -> Lwt.return_ok ()
      | p :: rest ->
        let* () = p in
        loop rest
    in
    loop !in_flight
  in
  if Digest.Tbl.length unseen = 0
  then wait_in_flight ()
  else (
    let start = Stdune.Time.now () in
    let stats = create_xfer_stats () in
    let blobs_checked = ref 0 in
    let* max_batch = Lwt_result.ok (effective_max_batch_bytes t) in
    let unseen_list = Digest.Tbl.fold (fun _ b acc -> b :: acc) unseen [] in
    let unseen_total_bytes =
      List.fold_left
        (fun acc (b : Merkle.blob) -> acc + b.digest.size_bytes + 128)
        0
        unseen_list
    in
    let headroom = min 65536 (max_batch / 4) in
    let batch_limit = max 0 (max_batch - headroom) in
    let* to_upload =
      if unseen_total_bytes <= min direct_upload_threshold batch_limit
      then
        (* Small unseen set (typically Command + Action + changed Directory
           protos): upload directly with idempotent BatchUpdateBlobs and skip
           the FindMissingBlobs round trip. *)
        Lwt.return_ok unseen_list
      else (
        let digests = List.map (fun (b : Merkle.blob) -> b.digest) unseen_list in
        blobs_checked := List.length digests;
        let* missing_digests = find_missing_blobs t digests in
        let missing_set : unit Digest.Tbl.t =
          Digest.Tbl.create (List.length missing_digests)
        in
        List.iter (fun d -> Digest.Tbl.replace missing_set d ()) missing_digests;
        let missing_blobs = ref [] in
        List.iter
          (fun (b : Merkle.blob) ->
             if Digest.Tbl.mem missing_set b.digest
             then missing_blobs := b :: !missing_blobs
             else Known_cas.add t.known_present b.digest)
          unseen_list;
        Lwt.return_ok !missing_blobs)
    in
    (* Re-check in_flight_uploads after the async FindMissingBlobs yield so
       concurrent rules don't duplicate uploads of the same missing blob. *)
    let mine = ref [] in
    List.iter
      (fun (b : Merkle.blob) ->
         if not (Known_cas.mem t.known_present b.digest)
         then (
           match Digest.Tbl.find_opt t.in_flight_uploads b.digest with
           | Some promise -> in_flight := promise :: !in_flight
           | None -> mine := b :: !mine))
      to_upload;
    let* () =
      match !mine with
      | [] -> Lwt.return_ok ()
      | blobs ->
        let large, small_batches =
          partition_and_batch
            ~max_batch
            ~size_of:(fun (b : Merkle.blob) -> b.digest.size_bytes)
            blobs
        in
        let track_group group_blobs action =
          let p, u = Lwt.wait () in
          List.iter
            (fun (b : Merkle.blob) -> Digest.Tbl.replace t.in_flight_uploads b.digest p)
            group_blobs;
          let cleanup () =
            List.iter
              (fun (b : Merkle.blob) -> Digest.Tbl.remove t.in_flight_uploads b.digest)
              group_blobs
          in
          let+! res =
            Lwt.catch
              (fun () ->
                 let+! r = action () in
                 (match r with
                  | Ok () ->
                    List.iter
                      (fun (b : Merkle.blob) -> Known_cas.add t.known_present b.digest)
                      group_blobs
                  | Error _ -> ());
                 cleanup ();
                 Lwt.wakeup_later u r;
                 r)
              (fun exn ->
                 cleanup ();
                 let r = Error (Printexc.to_string exn) in
                 Lwt.wakeup_later u r;
                 Lwt.fail exn)
          in
          res
        in
        let upload_small_task =
          iter_concurrent_result
            ~limit:max_concurrent_transfers
            small_batches
            (fun batch -> track_group batch (fun () -> upload_batch t ~stats batch))
        in
        let upload_large_task =
          iter_concurrent_result ~limit:max_concurrent_transfers large (fun b ->
            track_group [ b ] (fun () -> upload_via_bytestream t ~stats b))
        in
        let* () = upload_small_task in
        upload_large_task
    in
    let* () = wait_in_flight () in
    if !blobs_checked > 0 || stats.blobs > 0
    then
      Trace.emit_cas_upload
        t.trace
        ~digest
        ~start
        ~dur:(Stdune.Time.diff (Stdune.Time.now ()) start)
        ~blobs_checked:!blobs_checked
        ~blobs_uploaded:stats.blobs
        ~raw_bytes:stats.raw_bytes
        ~wire_bytes:stats.wire_bytes
        ~zstd:stats.zstd;
    Lwt.return_ok ())
;;

type fetch_error =
  | Cas_not_found of string
  | Other of string

let fetch_error_to_string = function
  | Cas_not_found msg | Other msg -> msg
;;

let verify_blob_digest ~expected data =
  let actual = Digest.of_string data in
  if Digest.equal actual expected
  then Ok data
  else
    Error
      (Other
         (Printf.sprintf
            "CAS digest mismatch: expected %s, got %s"
            (Digest.to_string expected)
            (Digest.to_string actual)))
;;

let decompress_zstd ~expected_size compressed =
  try Ok (Zstd.decompress expected_size compressed) with
  | Zstd.Error msg -> Error (Other (Printf.sprintf "zstd decompression failed: %s" msg))
;;

let download_via_bytestream t ~stats (digest : Digest.t) =
  let zstd = t.zstd_bytestream && digest.size_bytes >= zstd_min_bytes in
  let resource_name = bytestream_read_resource ~zstd t digest in
  let req = Bs.ReadRequest.make ~resource_name ~read_offset:0 ~read_limit:0 () in
  let payload = Merkle.encode_proto Bs.ReadRequest.to_proto req in
  let expected = digest.size_bytes in
  let direct =
    ref (if (not zstd) && expected > 0 then Some (Bytes.create expected) else None)
  in
  let direct_off = ref 0 in
  let overflow = ref None in
  let append_chunk (data : bytes) =
    let n = Bytes.length data in
    if n = 0
    then ()
    else (
      match !direct with
      | Some dst when !direct_off + n <= Bytes.length dst ->
        Bytes.blit data 0 dst !direct_off n;
        direct_off := !direct_off + n
      | Some dst ->
        let buf = Buffer.create (!direct_off + n) in
        Buffer.add_subbytes buf dst 0 !direct_off;
        Buffer.add_bytes buf data;
        direct := None;
        overflow := Some buf
      | None ->
        let buf =
          match !overflow with
          | Some b -> b
          | None ->
            let b = Buffer.create (max 64 n) in
            overflow := Some b;
            b
        in
        Buffer.add_bytes buf data)
  in
  let* res =
    Grpc_client.server_streaming
      t.grpc
      ~path:"/google.bytestream.ByteStream/Read"
      ~request:payload
      ~on_message:(fun msg ->
        match decode_proto Bs.ReadResponse.from_proto msg with
        | Ok (data : Bs.ReadResponse.t) ->
          append_chunk data;
          Ok ()
        | Error _ as e -> e)
  in
  match res with
  | Error (Grpc_client.Grpc_status { code = Not_found; _ } as err) ->
    Lwt.return_error (Cas_not_found (Grpc_client.error_to_string err))
  | Error err -> Lwt.return_error (Other (Grpc_client.error_to_string err))
  | Ok () ->
    let raw =
      match !direct, !overflow with
      | Some dst, None when !direct_off = Bytes.length dst -> Bytes.unsafe_to_string dst
      | Some dst, None -> Bytes.sub_string dst 0 !direct_off
      | None, Some buf -> Buffer.contents buf
      | None, None -> ""
      | Some _, Some buf -> Buffer.contents buf
    in
    let wire_len = String.length raw in
    let+ verified =
      if zstd
      then
        Lwt_preemptive.detach
          (fun () ->
             match decompress_zstd ~expected_size:expected raw with
             | Error _ as e -> e
             | Ok content -> verify_blob_digest ~expected:digest content)
          ()
      else Lwt.return (verify_blob_digest ~expected:digest raw)
    in
    (match verified with
     | Ok content ->
       record_xfer stats ~raw:(String.length content) ~wire:wire_len ~zstd;
       Ok content
     | Error _ as e -> e)
;;

let download_blobs_batch t ~digest ~action_digest (digests : Digest.t list) =
  let open Lwt_result.Syntax in
  let results : string Digest.Tbl.t = Digest.Tbl.create (List.length digests) in
  let unique : unit Digest.Tbl.t = Digest.Tbl.create (List.length digests) in
  let to_fetch = ref [] in
  let rec dedup = function
    | [] -> Ok ()
    | (d : Digest.t) :: rest ->
      if Digest.Tbl.mem unique d
      then dedup rest
      else (
        Digest.Tbl.add unique d ();
        if d.size_bytes = 0
        then
          if Digest.equal d Digest.empty
          then (
            Digest.Tbl.replace results d "";
            dedup rest)
          else
            Error
              (Other
                 (Printf.sprintf
                    "CAS digest mismatch: expected %s, got %s"
                    (Digest.to_string d)
                    (Digest.to_string Digest.empty)))
        else (
          to_fetch := d :: !to_fetch;
          dedup rest))
  in
  match dedup digests with
  | Error _ as e -> Lwt.return e
  | Ok () ->
    (match !to_fetch with
     | [] -> Lwt.return_ok results
     | pending ->
       let start = Stdune.Time.now () in
       let stats = create_xfer_stats () in
       let* max_batch = Lwt_result.ok (effective_max_batch_bytes t) in
       let large, small_batches =
         if t.batch_read_supported
         then
           partition_and_batch
             ~max_batch
             ~size_of:(fun (d : Digest.t) -> d.size_bytes)
             pending
         else pending, []
       in
       let fetch_bytestream_list ds =
         iter_concurrent_result ~limit:max_concurrent_transfers ds (fun d ->
           let+ data = download_via_bytestream t ~stats d in
           Digest.Tbl.replace results d data)
       in
       let fetch_one_batch batch =
         let req =
           Re.BatchReadBlobsRequest.make
             ~instance_name:t.config.instance_name
             ~digests:(List.map Digest.to_proto batch)
             ~acceptable_compressors:
               (if t.zstd_bytestream || t.zstd_batch_update
                then [ Re.Compressor.Value.ZSTD; IDENTITY ]
                else [ Re.Compressor.Value.IDENTITY ])
             ~digest_function:SHA256
             ()
         in
         let*! res =
           unary_rpc_raw
             t
             ~path:
               "/build.bazel.remote.execution.v2.ContentAddressableStorage/BatchReadBlobs"
             ~to_proto:Re.BatchReadBlobsRequest.to_proto
             ~from_proto:Re.BatchReadBlobsResponse.from_proto
             req
         in
         match res with
         | Error (`Grpc (Grpc_client.Grpc_status { code = Unimplemented; _ })) ->
           if t.batch_read_supported
           then (
             t.batch_read_supported <- false;
             Trace.emit_retry t.trace ~digest ~reason:"batch_read_fallback" ~action_digest);
           fetch_bytestream_list batch
         | Error (`Grpc (Grpc_client.Grpc_status { code = Invalid_argument; _ })) ->
           fetch_bytestream_list batch
         | Error (`Grpc (Grpc_client.Grpc_status { code = Not_found; _ }) as err) ->
           Lwt.return_error (Cas_not_found (rpc_error_to_string err))
         | Error err -> Lwt.return_error (Other (rpc_error_to_string err))
         | Ok (responses : Re.BatchReadBlobsResponse.t) ->
           let rec process = function
             | [] -> Ok ()
             | ({ Re.BatchReadBlobsResponse.Response.digest; data; compressor; status } :
                 Re.BatchReadBlobsResponse.Response.t)
               :: rest ->
               (match digest with
                | None -> Error (Other "BatchReadBlobs response missing digest")
                | Some proto_d ->
                  let d = Digest.of_proto proto_d in
                  (match status with
                   | Some { Rpc_status.code; message; _ } when code <> 0 ->
                     let msg =
                       Printf.sprintf
                         "BatchReadBlobs failed for %s (code %d): %s"
                         (Digest.to_string d)
                         code
                         message
                     in
                     if code = 5 then Error (Cas_not_found msg) else Error (Other msg)
                   | _ ->
                     (* Freshly allocated by protobuf decoder; never mutated. *)
                     let payload = Bytes.unsafe_to_string data in
                     let wire_len = String.length payload in
                     let zstd =
                       match compressor with
                       | Re.Compressor.Value.ZSTD -> true
                       | _ -> false
                     in
                     let decompressed =
                       match compressor with
                       | Re.Compressor.Value.IDENTITY -> Ok payload
                       | ZSTD -> decompress_zstd ~expected_size:d.size_bytes payload
                       | DEFLATE | BROTLI ->
                         Error
                           (Other
                              (Printf.sprintf
                                 "BatchReadBlobs returned unsupported compressor for %s"
                                 (Digest.to_string d)))
                     in
                     (match decompressed with
                      | Error _ as e -> e
                      | Ok content ->
                        (match verify_blob_digest ~expected:d content with
                         | Error _ as e -> e
                         | Ok verified ->
                           record_xfer
                             stats
                             ~raw:(String.length verified)
                             ~wire:wire_len
                             ~zstd;
                           Digest.Tbl.replace results d verified;
                           process rest))))
           in
           (match process responses with
            | Error _ as e -> Lwt.return e
            | Ok () ->
              (match List.find_opt (fun d -> not (Digest.Tbl.mem results d)) batch with
               | None -> Lwt.return_ok ()
               | Some d ->
                 Lwt.return_error
                   (Cas_not_found
                      (Printf.sprintf
                         "BatchReadBlobs omitted requested blob %s"
                         (Digest.to_string d)))))
       in
       let small_task =
         iter_concurrent_result
           ~limit:max_concurrent_transfers
           small_batches
           fetch_one_batch
       in
       let large_task = fetch_bytestream_list large in
       let* () = small_task in
       let* () = large_task in
       if stats.blobs > 0
       then
         Trace.emit_cas_download
           t.trace
           ~digest
           ~start
           ~dur:(Stdune.Time.diff (Stdune.Time.now ()) start)
           ~blobs:stats.blobs
           ~raw_bytes:stats.raw_bytes
           ~wire_bytes:stats.wire_bytes
           ~zstd:stats.zstd;
       Lwt.return_ok results)
;;

let download_blob t ~digest ~action_digest (blob_digest : Digest.t) =
  let open Lwt_result.Syntax in
  let* tbl = download_blobs_batch t ~digest ~action_digest [ blob_digest ] in
  match Digest.Tbl.find_opt tbl blob_digest with
  | Some data -> Lwt.return_ok data
  | None ->
    Lwt.return_error
      (Cas_not_found
         (Printf.sprintf "CAS download missing blob %s" (Digest.to_string blob_digest)))
;;

let get_action_result t action_digest =
  let req =
    Re.GetActionResultRequest.make
      ~instance_name:t.config.instance_name
      ~action_digest:(Digest.to_proto action_digest)
      ~inline_stdout:true
      ~inline_stderr:true
      ~digest_function:SHA256
      ()
  in
  let+ res =
    unary_rpc_raw
      t
      ~path:"/build.bazel.remote.execution.v2.ActionCache/GetActionResult"
      ~to_proto:Re.GetActionResultRequest.to_proto
      ~from_proto:Re.ActionResult.from_proto
      req
  in
  match res with
  | Error (`Grpc (Grpc_client.Grpc_status { code = Not_found; _ })) -> Ok None
  | Error err -> Error (rpc_error_to_string err)
  | Ok ar -> Ok (Some ar)
;;

type execute_outcome =
  | Exec_response of Re.ExecuteResponse.t
  | Exec_timed_out
  | Exec_failed_precondition of string

let execute t ~skip_cache_lookup ~action_digest =
  let req =
    Re.ExecuteRequest.make
      ~instance_name:t.config.instance_name
      ~skip_cache_lookup
      ~action_digest:(Digest.to_proto action_digest)
      ~digest_function:SHA256
      ~inline_stdout:true
      ~inline_stderr:true
      ()
  in
  let payload = Merkle.encode_proto Re.ExecuteRequest.to_proto req in
  let final_op = ref None in
  let+ res =
    Grpc_client.server_streaming
      t.grpc
      ~path:"/build.bazel.remote.execution.v2.Execution/Execute"
      ~request:payload
      ~on_message:(fun msg ->
        match decode_proto Ops.Operation.from_proto msg with
        | Ok op ->
          final_op := Some op;
          Ok ()
        | Error _ as e -> e)
  in
  match res with
  | Error (Grpc_client.Grpc_status { code = Failed_precondition; _ } as err) ->
    Ok (Exec_failed_precondition (Grpc_client.error_to_string err))
  | Error (Grpc_client.Grpc_status { code = Deadline_exceeded; _ }) -> Ok Exec_timed_out
  | Error err -> Error (Grpc_client.error_to_string err)
  | Ok () ->
    (match !final_op with
     | None -> Error "Execution.Execute stream ended without an Operation message"
     | Some { Ops.Operation.done'; result; name; _ } ->
       if not done'
       then
         Error
           (Printf.sprintf "Execution.Execute operation %S ended before completion" name)
       else (
         match result with
         | `not_set ->
           Error (Printf.sprintf "Operation %S completed with empty result" name)
         | `Error { Rpc_status.code = 4; _ } -> Ok Exec_timed_out
         | `Error { Rpc_status.code = 9; message; _ } ->
           Ok
             (Exec_failed_precondition
                (Printf.sprintf "Operation %S failed (code 9): %s" name message))
         | `Error { Rpc_status.code; message; _ } ->
           Error (Printf.sprintf "Operation %S failed (code %d): %s" name code message)
         | `Response { Google_types.Any.Google.Protobuf.Any.value; _ } ->
           Result.map
             (fun r -> Exec_response r)
             (decode_proto Re.ExecuteResponse.from_proto (Bytes.unsafe_to_string value))))
;;

let relative_path ~from_dir ~target =
  let from = Stdune.Path.Local.of_string from_dir in
  let to_ = Stdune.Path.Local.of_string target in
  let rel = Stdune.Path.Local.reach to_ ~from in
  if String.equal rel "." || Stdune.String.starts_with ~prefix:".." rel
  then rel
  else "./" ^ rel
;;

let strip_dir_prefix ~working_dir path =
  let wd = Stdune.Path.Local.of_string working_dir in
  let p = Stdune.Path.Local.of_string path in
  match Stdune.Path.Local.descendant p ~of_:wd with
  | None -> None
  | Some d ->
    Some (if Stdune.Path.Local.is_root d then "" else Stdune.Path.Local.to_string d)
;;

let record_action_result_in_cas t (ar : Re.ActionResult.t) =
  List.iter
    (fun ({ Re.OutputFile.digest; _ } : Re.OutputFile.t) ->
       Option.iter (fun d -> Known_cas.add t.known_present (Digest.of_proto d)) digest)
    ar.output_files;
  List.iter
    (fun ({ Re.OutputDirectory.tree_digest; root_directory_digest; _ } :
           Re.OutputDirectory.t) ->
       Option.iter
         (fun d -> Known_cas.add t.known_present (Digest.of_proto d))
         tree_digest;
       Option.iter
         (fun d -> Known_cas.add t.known_present (Digest.of_proto d))
         root_directory_digest)
    ar.output_directories;
  Option.iter
    (fun d -> Known_cas.add t.known_present (Digest.of_proto d))
    ar.stdout_digest;
  Option.iter
    (fun d -> Known_cas.add t.known_present (Digest.of_proto d))
    ar.stderr_digest
;;

let fetch_stream_from_cache ~prefetched ~raw ~digest =
  if Bytes.length raw > 0
  then Ok (Bytes.unsafe_to_string raw)
  else (
    match digest with
    | None -> Ok ""
    | Some proto_d ->
      let d = Digest.of_proto proto_d in
      if d.size_bytes = 0
      then Ok ""
      else (
        match Digest.Tbl.find_opt prefetched d with
        | Some data -> Ok data
        | None ->
          Error
            (Cas_not_found
               (Printf.sprintf "missing prefetched stream blob %s" (Digest.to_string d)))))
;;

type prepared_dir =
  { rel_path : string
  ; tree : Re.Tree.t
  ; dirs : Re.Directory.t Digest.Tbl.t
  ; blobs : string Digest.Tbl.t
  }

let prepare_output_directories
      t
      ~digest
      ~action_digest
      ~prefetched
      (ods : Re.OutputDirectory.t list)
  =
  let open Lwt_result.Syntax in
  let fetch_directory d =
    let* bytes = download_blob t ~digest ~action_digest d in
    match decode_proto Re.Directory.from_proto bytes with
    | Ok dir -> Lwt.return_ok dir
    | Error msg -> Lwt.return_error (Other msg)
  in
  let rec loop acc = function
    | [] -> Lwt.return_ok (List.rev acc)
    | ({ Re.OutputDirectory.path; tree_digest; root_directory_digest; _ } :
        Re.OutputDirectory.t)
      :: rest ->
      let* tree_opt =
        match tree_digest with
        | Some proto_d ->
          let d = Digest.of_proto proto_d in
          (match Digest.Tbl.find_opt prefetched d with
           | None ->
             Lwt.return_error
               (Cas_not_found
                  (Printf.sprintf "missing prefetched Tree blob %s" (Digest.to_string d)))
           | Some bytes ->
             (match decode_proto Re.Tree.from_proto bytes with
              | Ok tree -> Lwt.return_ok (Some tree)
              | Error msg -> Lwt.return_error (Other msg)))
        | None ->
          (match root_directory_digest with
           | None -> Lwt.return_ok None
           | Some proto_d ->
             let d = Digest.of_proto proto_d in
             (match Digest.Tbl.find_opt prefetched d with
              | None ->
                Lwt.return_error
                  (Cas_not_found
                     (Printf.sprintf
                        "missing prefetched Directory blob %s"
                        (Digest.to_string d)))
              | Some bytes ->
                (match decode_proto Re.Directory.from_proto bytes with
                 | Ok root -> Lwt.return_ok (Some (Re.Tree.make ~root ~children:[] ()))
                 | Error msg -> Lwt.return_error (Other msg))))
      in
      (match tree_opt with
       | None ->
         let empty = Re.Tree.make ~children:[] () in
         loop
           ({ rel_path = path
            ; tree = empty
            ; dirs = Digest.Tbl.create 0
            ; blobs = Digest.Tbl.create 0
            }
            :: acc)
           rest
       | Some tree ->
         let*! collected = Merkle.collect_tree_file_digests ~fetch_directory tree in
         (match collected with
          | Error (`Proto msg) -> Lwt.return_error (Other msg)
          | Error (`Fetch e) -> Lwt.return_error e
          | Ok (file_digests, dirs) ->
            let* blobs = download_blobs_batch t ~digest ~action_digest file_digests in
            List.iter (Known_cas.add t.known_present) file_digests;
            loop ({ rel_path = path; tree; dirs; blobs } :: acc) rest))
  in
  loop [] ods
;;

let write_outputs_sync
      ~digest_cache
      ~output_root
      ~work_base
      ~prefetched
      ~prepared_dirs
      ~stdout_to
      ~stderr_to
      ~stdout
      ~stderr
      (result : Re.ActionResult.t)
  =
  let ( let* ) = Result.bind in
  let verified_dirs = Stdune.String.Table.create 16 in
  let bytes_written = ref 0 in
  let rec write_files = function
    | [] -> Ok ()
    | ({ Re.OutputFile.path; digest; is_executable; contents; _ } : Re.OutputFile.t)
      :: rest ->
      let* data, digest_opt =
        if Bytes.length contents > 0
        then (
          let s = Bytes.unsafe_to_string contents in
          let d = Option.map Digest.of_proto digest in
          Ok (s, d))
        else (
          match digest with
          | None -> Ok ("", Some Digest.empty)
          | Some proto_d ->
            let d = Digest.of_proto proto_d in
            (match Digest.Tbl.find_opt prefetched d with
             | Some data -> Ok (data, Some d)
             | None ->
               Error
                 (Printf.sprintf "missing prefetched output blob %s" (Digest.to_string d))))
      in
      bytes_written := !bytes_written + String.length data;
      let* () =
        Merkle.write_file_under
          ~verified_dirs
          ~digest_cache
          ?digest:digest_opt
          ~root:work_base
          ~rel_path:path
          ~executable:is_executable
          data
      in
      write_files rest
  in
  let rec write_dirs = function
    | [] -> Ok ()
    | { rel_path; tree; dirs; blobs } :: rest ->
      Digest.Tbl.iter
        (fun _ data -> bytes_written := !bytes_written + String.length data)
        blobs;
      let* dest_dir = Merkle.ensure_dir_under ~root:work_base ~rel_path in
      let* () = Merkle.materialize_tree_sync ~digest_cache ~dest_dir ~dirs ~blobs tree in
      write_dirs rest
  in
  let rec write_symlinks = function
    | [] -> Ok ()
    | ({ Re.OutputSymlink.path; target; _ } : Re.OutputSymlink.t) :: rest ->
      let* () =
        Merkle.write_symlink_under ~digest_cache ~root:work_base ~rel_path:path ~target
      in
      write_symlinks rest
  in
  let symlinks =
    match result.output_symlinks with
    | [] ->
      (result.output_file_symlinks [@alert "-protobuf"])
      @ (result.output_directory_symlinks [@alert "-protobuf"])
    | syms -> syms
  in
  let* () = write_files result.output_files in
  let* () = write_dirs prepared_dirs in
  let* () = write_symlinks symlinks in
  let write_redirect ~path ~executable content =
    bytes_written := !bytes_written + String.length content;
    Merkle.write_file_under
      ~verified_dirs
      ~digest_cache
      ~digest:(Digest.of_string content)
      ~root:output_root
      ~rel_path:path
      ~executable
      content
  in
  let* stdout_returned =
    match stdout_to with
    | Remote_action.Output_target.Capture ->
      (match stderr_to with
       | Remote_action.Stderr_target.Same_as_stdout -> Ok (stdout ^ stderr)
       | _ -> Ok stdout)
    | Ignore -> Ok ""
    | File { path; executable } ->
      let content =
        match stderr_to with
        | Remote_action.Stderr_target.Same_as_stdout -> stdout ^ stderr
        | _ -> stdout
      in
      Result.map (fun () -> "") (write_redirect ~path ~executable content)
  in
  let* stderr_returned =
    match stderr_to with
    | Remote_action.Stderr_target.Output Capture -> Ok stderr
    | Output Ignore | Same_as_stdout -> Ok ""
    | Output (File { path; executable }) ->
      Result.map (fun () -> "") (write_redirect ~path ~executable stderr)
  in
  Ok (stdout_returned, stderr_returned, List.length symlinks, !bytes_written)
;;

let collect_prefetch_digests (ar : Re.ActionResult.t) =
  let acc = ref [] in
  List.iter
    (fun ({ Re.OutputFile.contents; digest; _ } : Re.OutputFile.t) ->
       if Bytes.length contents = 0
       then Option.iter (fun d -> acc := Digest.of_proto d :: !acc) digest)
    ar.output_files;
  List.iter
    (fun ({ Re.OutputDirectory.tree_digest; root_directory_digest; _ } :
           Re.OutputDirectory.t) ->
       match tree_digest with
       | Some d -> acc := Digest.of_proto d :: !acc
       | None ->
         Option.iter (fun d -> acc := Digest.of_proto d :: !acc) root_directory_digest)
    ar.output_directories;
  if Bytes.length ar.stdout_raw = 0
  then Option.iter (fun d -> acc := Digest.of_proto d :: !acc) ar.stdout_digest;
  if Bytes.length ar.stderr_raw = 0
  then Option.iter (fun d -> acc := Digest.of_proto d :: !acc) ar.stderr_digest;
  !acc
;;

let materialize_action_result
      t
      ~digest
      ~output_root
      ~work_base
      ~stdout_to
      ~stderr_to
      ~action_digest
      ~input_root_digest
      ~cached
      (action_result : Re.ActionResult.t)
  =
  let open Lwt_result.Syntax in
  let action_digest_str = Digest.to_string action_digest in
  let prefetch_digests = collect_prefetch_digests action_result in
  let* prefetched =
    download_blobs_batch t ~digest ~action_digest:action_digest_str prefetch_digests
  in
  let* prepared_dirs =
    prepare_output_directories
      t
      ~digest
      ~action_digest:action_digest_str
      ~prefetched
      action_result.output_directories
  in
  let* stdout =
    Lwt.return
      (fetch_stream_from_cache
         ~prefetched
         ~raw:action_result.stdout_raw
         ~digest:action_result.stdout_digest)
  in
  let* stderr =
    Lwt.return
      (fetch_stream_from_cache
         ~prefetched
         ~raw:action_result.stderr_raw
         ~digest:action_result.stderr_digest)
  in
  record_action_result_in_cas t action_result;
  let mat_start = Stdune.Time.now () in
  let*! write_res =
    Lwt_preemptive.detach
      (fun () ->
         write_outputs_sync
           ~digest_cache:t.digest_cache
           ~output_root
           ~work_base
           ~prefetched
           ~prepared_dirs
           ~stdout_to
           ~stderr_to
           ~stdout
           ~stderr
           action_result)
      ()
  in
  match write_res with
  | Error msg -> Lwt.return_error (Other msg)
  | Ok (stdout_returned, stderr_returned, symlinks, bytes) ->
    Trace.emit_materialize
      t.trace
      ~digest
      ~start:mat_start
      ~dur:(Stdune.Time.diff (Stdune.Time.now ()) mat_start)
      ~files:(List.length action_result.output_files)
      ~dirs:(List.length prepared_dirs)
      ~symlinks
      ~bytes;
    Lwt.return_ok
      (Remote_action.Request.Exec_rule.Completed
         { Remote_action.Request.Exec_rule.Completed.exit_code = action_result.exit_code
         ; stdout = stdout_returned
         ; stderr = stderr_returned
         ; cached
         ; trace_args =
             [ "reapi_action_digest", action_digest_str
             ; "reapi_input_root_digest", Digest.to_string input_root_digest
             ]
         })
;;

let execute_rule t (req : Remote_action.Request.Exec_rule.t) =
  let fail msg = Lwt.return (Remote_action.Request.Exec_rule.Failed msg) in
  Lwt.finalize
    (fun () ->
       Lwt.catch
         (fun () ->
            let { Remote_action.Request.Exec_rule.output_root
                ; working_dir
                ; prog
                ; args
                ; env
                ; input_files
                ; input_dirs
                ; input_copies
                ; input_inlines
                ; stdout_to
                ; stderr_to
                ; output_files
                ; output_directories
                ; do_not_cache = req_do_not_cache
                ; skip_cache_lookup = req_skip_cache_lookup
                ; run_id = _
                ; rule_digest
                }
              =
              req
            in
            let do_not_cache = t.config.do_not_cache || req_do_not_cache in
            let skip_cache_lookup = t.config.skip_cache_lookup || req_skip_cache_lookup in
            let to_working_rel ~allow_empty paths =
              let rec loop acc = function
                | [] -> Ok (List.sort_uniq String.compare acc)
                | p :: rest ->
                  (match strip_dir_prefix ~working_dir p with
                   | Some rel when allow_empty || not (String.equal rel "") ->
                     loop (rel :: acc) rest
                   | _ ->
                     Error
                       (Printf.sprintf
                          "output path %S is outside working directory %S"
                          p
                          working_dir))
              in
              loop [] paths
            in
            match
              ( to_working_rel ~allow_empty:false output_files
              , to_working_rel ~allow_empty:true output_directories )
            with
            | Error msg, _ | _, Error msg -> fail msg
            | Ok rel_files, Ok rel_dirs ->
              let merkle_start = Stdune.Time.now () in
              let* merkle_res, local_digest_cache_hit =
                match
                  Merkle.try_build_of_inputs_cached
                    ~digest_cache:t.digest_cache
                    ~output_root
                    ~input_dirs
                    ~input_files
                    ~input_copies
                    ~input_inlines
                with
                | Some res -> Lwt.return (res, true)
                | None ->
                  let+ res =
                    Lwt_preemptive.detach
                      (fun () ->
                         Merkle.build_of_inputs
                           ~digest_cache:t.digest_cache
                           ~output_root
                           ~input_dirs
                           ~input_files
                           ~input_copies
                           ~input_inlines)
                      ()
                  in
                  res, false
              in
              (match merkle_res with
               | Error msg -> fail msg
               | Ok merkle ->
                 let merkle_dur = Stdune.Time.diff (Stdune.Time.now ()) merkle_start in
                 let input_count =
                   List.length input_files
                   + List.length input_copies
                   + List.length input_inlines
                 in
                 Trace.emit_merkle
                   t.trace
                   ~digest:rule_digest
                   ~start:merkle_start
                   ~dur:merkle_dur
                   ~inputs:input_count
                   ~blobs:(Digest.Tbl.length merkle.blobs_tbl)
                   ~local_digest_cache_hit;
                 let argv0 =
                   if String.length prog > 0 && prog.[0] = '/'
                   then prog
                   else relative_path ~from_dir:working_dir ~target:prog
                 in
                 let environment_variables =
                   List.sort (fun (a, _) (b, _) -> String.compare a b) env
                   |> List.map (fun (name, value) ->
                     Re.Command.EnvironmentVariable.make ~name ~value ())
                 in
                 let output_paths =
                   List.sort_uniq String.compare (rel_files @ rel_dirs)
                 in
                 let command =
                   Re.Command.make
                     ~arguments:(argv0 :: args)
                     ~environment_variables
                     ~output_files:rel_files
                     ~output_directories:rel_dirs
                     ~output_paths
                     ~working_directory:working_dir
                     ?platform:t.platform
                     ()
                 in
                 let command_bytes = Merkle.encode_proto Re.Command.to_proto command in
                 let command_digest = Digest.of_string command_bytes in
                 let action =
                   Re.Action.make
                     ~command_digest:(Digest.to_proto command_digest)
                     ~input_root_digest:(Digest.to_proto merkle.root_digest)
                     ~do_not_cache
                     ?platform:t.platform
                     ()
                 in
                 let action_bytes = Merkle.encode_proto Re.Action.to_proto action in
                 let action_digest = Digest.of_string action_bytes in
                 let action_digest_str = Digest.to_string action_digest in
                 let work_base =
                   if String.equal working_dir ""
                   then output_root
                   else Filename.concat output_root working_dir
                 in
                 let materialize ~cached action_result =
                   materialize_action_result
                     t
                     ~digest:rule_digest
                     ~output_root
                     ~work_base
                     ~stdout_to
                     ~stderr_to
                     ~action_digest
                     ~input_root_digest:merkle.root_digest
                     ~cached
                     action_result
                 in
                 let* ac_outcome =
                   if skip_cache_lookup || do_not_cache
                   then Lwt.return (`Miss false)
                   else (
                     let ac_start = Stdune.Time.now () in
                     let* ac_res = get_action_result t action_digest in
                     let ac_dur = Stdune.Time.diff (Stdune.Time.now ()) ac_start in
                     match ac_res with
                     | Ok (Some action_result) ->
                       let+ res = materialize ~cached:true action_result in
                       (match res with
                        | Ok outcome ->
                          Trace.emit_ac_lookup
                            t.trace
                            ~digest:rule_digest
                            ~start:ac_start
                            ~dur:ac_dur
                            ~action_digest:action_digest_str
                            ~hit:true
                            ~stale:false;
                          `Hit outcome
                        | Error (Cas_not_found _) ->
                          Trace.emit_ac_lookup
                            t.trace
                            ~digest:rule_digest
                            ~start:ac_start
                            ~dur:ac_dur
                            ~action_digest:action_digest_str
                            ~hit:true
                            ~stale:true;
                          Trace.emit_retry
                            t.trace
                            ~digest:rule_digest
                            ~reason:"stale_ac_hit"
                            ~action_digest:action_digest_str;
                          `Miss true
                        | Error (Other msg) ->
                          Trace.emit_ac_lookup
                            t.trace
                            ~digest:rule_digest
                            ~start:ac_start
                            ~dur:ac_dur
                            ~action_digest:action_digest_str
                            ~hit:true
                            ~stale:false;
                          `Error msg)
                     | Ok None | Error _ ->
                       Trace.emit_ac_lookup
                         t.trace
                         ~digest:rule_digest
                         ~start:ac_start
                         ~dur:ac_dur
                         ~action_digest:action_digest_str
                         ~hit:false
                         ~stale:false;
                       Lwt.return (`Miss false))
                 in
                 (match ac_outcome with
                  | `Hit outcome -> Lwt.return outcome
                  | `Error msg -> fail msg
                  | `Miss stale_cache_hit ->
                    let extra_blobs =
                      [ { Merkle.digest = command_digest
                        ; source = In_memory command_bytes
                        }
                      ; { Merkle.digest = action_digest; source = In_memory action_bytes }
                      ]
                    in
                    let rec upload_and_execute ~retry_precondition =
                      let* upload_res =
                        upload_blobs
                          t
                          ~digest:rule_digest
                          ~blobs_tbl:merkle.blobs_tbl
                          ~extra_blobs
                      in
                      match upload_res with
                      | Error msg -> fail msg
                      | Ok () ->
                        let exec_start = Stdune.Time.now () in
                        let* exec_res =
                          execute
                            t
                            ~skip_cache_lookup:(skip_cache_lookup || stale_cache_hit)
                            ~action_digest
                        in
                        let exec_dur = Stdune.Time.diff (Stdune.Time.now ()) exec_start in
                        let emit_exec
                              ~cached
                              ~exit_code
                              (ar_opt : Re.ActionResult.t option)
                          =
                          let worker, queue_ns, input_fetch_ns, exec_ns, output_upload_ns =
                            match ar_opt with
                            | Some { execution_metadata = Some m; _ } ->
                              ( m.worker
                              , ts_diff_ns m.queued_timestamp m.worker_start_timestamp
                              , ts_diff_ns
                                  m.input_fetch_start_timestamp
                                  m.input_fetch_completed_timestamp
                              , ts_diff_ns
                                  m.execution_start_timestamp
                                  m.execution_completed_timestamp
                              , ts_diff_ns
                                  m.output_upload_start_timestamp
                                  m.output_upload_completed_timestamp )
                            | _ -> "", None, None, None, None
                          in
                          Trace.emit_execute
                            t.trace
                            ~digest:rule_digest
                            ~start:exec_start
                            ~dur:exec_dur
                            ~action_digest:action_digest_str
                            ~cached
                            ~exit_code
                            ~worker
                            ~queue_ns
                            ~input_fetch_ns
                            ~exec_ns
                            ~output_upload_ns
                        in
                        (match exec_res with
                         | Error msg ->
                           emit_exec ~cached:false ~exit_code:None None;
                           fail msg
                         | Ok (Exec_failed_precondition msg) ->
                           emit_exec ~cached:false ~exit_code:None None;
                           if retry_precondition
                           then (
                             Trace.emit_retry
                               t.trace
                               ~digest:rule_digest
                               ~reason:"failed_precondition"
                               ~action_digest:action_digest_str;
                             Known_cas.clear t.known_present;
                             upload_and_execute ~retry_precondition:false)
                           else fail msg
                         | Ok Exec_timed_out ->
                           emit_exec ~cached:false ~exit_code:None None;
                           Lwt.return
                             (Remote_action.Request.Exec_rule.Timed_out
                                { stdout = ""; stderr = "" })
                         | Ok
                             (Exec_response
                                { Re.ExecuteResponse.result
                                ; cached_result
                                ; status
                                ; message
                                ; _
                                }) ->
                           let exit_code =
                             Option.map
                               (fun (ar : Re.ActionResult.t) -> ar.exit_code)
                               result
                           in
                           emit_exec ~cached:cached_result ~exit_code result;
                           (match status with
                            | Some { Rpc_status.code = 4; _ } ->
                              let* stdout, stderr =
                                match result with
                                | None -> Lwt.return ("", "")
                                | Some ar ->
                                  let fetch raw digest =
                                    if Bytes.length raw > 0
                                    then Lwt.return (Bytes.unsafe_to_string raw)
                                    else (
                                      match digest with
                                      | None -> Lwt.return ""
                                      | Some proto_d ->
                                        let d = Digest.of_proto proto_d in
                                        if d.size_bytes = 0
                                        then Lwt.return ""
                                        else
                                          let+ r =
                                            download_blob
                                              t
                                              ~digest:rule_digest
                                              ~action_digest:action_digest_str
                                              d
                                          in
                                          Result.value ~default:"" r)
                                  in
                                  let* so = fetch ar.stdout_raw ar.stdout_digest in
                                  let+ se = fetch ar.stderr_raw ar.stderr_digest in
                                  so, se
                              in
                              Lwt.return
                                (Remote_action.Request.Exec_rule.Timed_out
                                   { stdout; stderr })
                            | Some { Rpc_status.code = 9; message = st_msg; _ }
                              when retry_precondition ->
                              ignore st_msg;
                              Trace.emit_retry
                                t.trace
                                ~digest:rule_digest
                                ~reason:"failed_precondition"
                                ~action_digest:action_digest_str;
                              Known_cas.clear t.known_present;
                              upload_and_execute ~retry_precondition:false
                            | Some { Rpc_status.code; message = st_msg; _ } when code <> 0
                              ->
                              fail
                                (Printf.sprintf
                                   "remote execution status error (code %d): %s %s"
                                   code
                                   st_msg
                                   message)
                            | _ ->
                              (match result with
                               | None -> fail "ExecuteResponse missing ActionResult"
                               | Some action_result ->
                                 let+ res =
                                   materialize ~cached:cached_result action_result
                                 in
                                 (match res with
                                  | Ok outcome -> outcome
                                  | Error e ->
                                    Remote_action.Request.Exec_rule.Failed
                                      (fetch_error_to_string e)))))
                    in
                    upload_and_execute ~retry_precondition:true)))
         (function
           | Lwt.Canceled -> Lwt.fail Lwt.Canceled
           | exn -> fail (Printexc.to_string exn)))
    (fun () ->
       Trace.flush t.trace;
       Lwt.return_unit)
;;
