open Stdune

type active =
  { fd : Unix.file_descr
  ; mutable closed : bool
  ; buf : Stdlib.Buffer.t
  ; runner_suffix : string
  }

type t = active option

let disabled : t = None
let is_enabled = Option.is_some

(* Keep each O_APPEND write below 4 KiB so concurrent writes from Dune and
   dune-reapi stay atomic on POSIX filesystems. *)
let flush_threshold = 3072

let add_atom buf s =
  Stdlib.Buffer.add_string buf (Int.to_string (String.length s));
  Stdlib.Buffer.add_char buf ':';
  Stdlib.Buffer.add_string buf s
;;

let add_int_atom buf n = add_atom buf (Int.to_string n)
let add_bool_atom buf b = Stdlib.Buffer.add_string buf (if b then "4:true" else "5:false")

let add_kv_str buf k v =
  Stdlib.Buffer.add_char buf '(';
  add_atom buf k;
  add_atom buf v;
  Stdlib.Buffer.add_char buf ')'
;;

let add_kv_int buf k v =
  Stdlib.Buffer.add_char buf '(';
  add_atom buf k;
  add_int_atom buf v;
  Stdlib.Buffer.add_char buf ')'
;;

let add_kv_bool buf k v =
  Stdlib.Buffer.add_char buf '(';
  add_atom buf k;
  add_bool_atom buf v;
  Stdlib.Buffer.add_char buf ')'
;;

let add_kv_int_opt buf k = function
  | None -> ()
  | Some v -> add_kv_int buf k v
;;

let create ~runner_name fd : t =
  let tmp = Stdlib.Buffer.create 64 in
  add_kv_str tmp "action_runner" runner_name;
  Stdlib.Buffer.add_char tmp ')';
  Some
    { fd
    ; closed = false
    ; buf = Stdlib.Buffer.create 4096
    ; runner_suffix = Stdlib.Buffer.contents tmp
    }
;;

let write_all fd s =
  let len = String.length s in
  let rec loop off =
    if off < len
    then (
      match Unix.write_substring fd s off (len - off) with
      | n -> loop (off + n)
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop off
      | exception Unix.Unix_error _ -> ())
  in
  loop 0
;;

let flush_active a =
  if (not a.closed) && Stdlib.Buffer.length a.buf > 0
  then (
    let data = Stdlib.Buffer.contents a.buf in
    Stdlib.Buffer.clear a.buf;
    write_all a.fd data)
;;

let flush = function
  | None -> ()
  | Some a -> flush_active a
;;

let close = function
  | None -> ()
  | Some a ->
    if not a.closed
    then (
      flush_active a;
      a.closed <- true;
      try Unix.close a.fd with
      | Unix.Unix_error _ -> ())
;;

let begin_span a ~name ~start ~dur =
  if Stdlib.Buffer.length a.buf >= flush_threshold then flush_active a;
  let buf = a.buf in
  Stdlib.Buffer.add_string buf "(6:action";
  add_atom buf name;
  Stdlib.Buffer.add_char buf '(';
  add_int_atom buf (Time.to_ns start);
  add_int_atom buf (Time.Span.to_ns dur);
  Stdlib.Buffer.add_char buf ')'
;;

let begin_instant a ~name ~ts =
  if Stdlib.Buffer.length a.buf >= flush_threshold then flush_active a;
  let buf = a.buf in
  Stdlib.Buffer.add_string buf "(6:action";
  add_atom buf name;
  add_int_atom buf (Time.to_ns ts)
;;

let finish_event a = Stdlib.Buffer.add_string a.buf a.runner_suffix

let emit_capabilities
      t
      ~endpoint
      ~instance_name
      ~max_batch_bytes
      ~zstd_bytestream
      ~zstd_batch_update
  =
  match t with
  | None -> ()
  | Some a ->
    if not a.closed
    then (
      begin_instant a ~name:"reapi-capabilities" ~ts:(Time.now ());
      add_kv_str a.buf "endpoint" endpoint;
      add_kv_str a.buf "instance_name" instance_name;
      add_kv_int a.buf "max_batch_bytes" max_batch_bytes;
      add_kv_bool a.buf "zstd_bytestream" zstd_bytestream;
      add_kv_bool a.buf "zstd_batch_update" zstd_batch_update;
      finish_event a;
      flush_active a)
;;

let emit_retry t ~digest ~reason ~action_digest =
  match t with
  | None -> ()
  | Some a ->
    if not a.closed
    then (
      begin_instant a ~name:"reapi-retry" ~ts:(Time.now ());
      if not (String.is_empty digest) then add_kv_str a.buf "digest" digest;
      add_kv_str a.buf "reason" reason;
      if not (String.is_empty action_digest)
      then add_kv_str a.buf "action_digest" action_digest;
      finish_event a)
;;

let emit_merkle t ~digest ~start ~dur ~inputs ~blobs ~local_digest_cache_hit =
  match t with
  | None -> ()
  | Some a ->
    if not a.closed
    then (
      begin_span a ~name:"reapi-merkle" ~start ~dur;
      add_kv_str a.buf "digest" digest;
      add_kv_int a.buf "inputs" inputs;
      add_kv_int a.buf "blobs" blobs;
      add_kv_bool a.buf "local_digest_cache_hit" local_digest_cache_hit;
      finish_event a)
;;

let emit_ac_lookup t ~digest ~start ~dur ~action_digest ~hit ~stale =
  match t with
  | None -> ()
  | Some a ->
    if not a.closed
    then (
      begin_span a ~name:"reapi-ac-lookup" ~start ~dur;
      add_kv_str a.buf "digest" digest;
      add_kv_str a.buf "action_digest" action_digest;
      add_kv_bool a.buf "hit" hit;
      add_kv_bool a.buf "stale" stale;
      finish_event a)
;;

let emit_cas_upload
      t
      ~digest
      ~start
      ~dur
      ~blobs_checked
      ~blobs_uploaded
      ~raw_bytes
      ~wire_bytes
      ~zstd
  =
  match t with
  | None -> ()
  | Some a ->
    if not a.closed
    then (
      begin_span a ~name:"reapi-cas-upload" ~start ~dur;
      add_kv_str a.buf "digest" digest;
      add_kv_int a.buf "blobs_checked" blobs_checked;
      add_kv_int a.buf "blobs_uploaded" blobs_uploaded;
      add_kv_int a.buf "raw_bytes" raw_bytes;
      add_kv_int a.buf "wire_bytes" wire_bytes;
      add_kv_bool a.buf "zstd" zstd;
      finish_event a)
;;

let emit_execute
      t
      ~digest
      ~start
      ~dur
      ~action_digest
      ~cached
      ~exit_code
      ~worker
      ~queue_ns
      ~input_fetch_ns
      ~exec_ns
      ~output_upload_ns
  =
  match t with
  | None -> ()
  | Some a ->
    if not a.closed
    then (
      begin_span a ~name:"reapi-execute" ~start ~dur;
      add_kv_str a.buf "digest" digest;
      add_kv_str a.buf "action_digest" action_digest;
      add_kv_bool a.buf "cached" cached;
      add_kv_int_opt a.buf "exit_code" exit_code;
      if not (String.is_empty worker) then add_kv_str a.buf "worker" worker;
      add_kv_int_opt a.buf "queue_ns" queue_ns;
      add_kv_int_opt a.buf "input_fetch_ns" input_fetch_ns;
      add_kv_int_opt a.buf "exec_ns" exec_ns;
      add_kv_int_opt a.buf "output_upload_ns" output_upload_ns;
      finish_event a)
;;

let emit_cas_download t ~digest ~start ~dur ~blobs ~raw_bytes ~wire_bytes ~zstd =
  match t with
  | None -> ()
  | Some a ->
    if not a.closed
    then (
      begin_span a ~name:"reapi-cas-download" ~start ~dur;
      add_kv_str a.buf "digest" digest;
      add_kv_int a.buf "blobs" blobs;
      add_kv_int a.buf "raw_bytes" raw_bytes;
      add_kv_int a.buf "wire_bytes" wire_bytes;
      add_kv_bool a.buf "zstd" zstd;
      finish_event a)
;;

let emit_materialize t ~digest ~start ~dur ~files ~dirs ~symlinks ~bytes =
  match t with
  | None -> ()
  | Some a ->
    if not a.closed
    then (
      begin_span a ~name:"reapi-materialize" ~start ~dur;
      add_kv_str a.buf "digest" digest;
      add_kv_int a.buf "files" files;
      add_kv_int a.buf "dirs" dirs;
      add_kv_int a.buf "symlinks" symlinks;
      add_kv_int a.buf "bytes" bytes;
      finish_event a)
;;
