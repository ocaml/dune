open Stdune

type active =
  { fd : Fd.t
  ; buf : Stdlib.Buffer.t
  ; runner_arg : Csexp.t
  }

type t = active option

let disabled : t = None
let is_enabled = Option.is_some

(* Keep each O_APPEND write below 4 KiB so concurrent writes from Dune and
   dune-reapi stay atomic on POSIX filesystems. *)
let flush_threshold = 3072
let kv_str k v : Csexp.t = List [ Atom k; Atom v ]
let kv_int k v : Csexp.t = List [ Atom k; Atom (Int.to_string v) ]
let kv_bool k v : Csexp.t = List [ Atom k; Atom (Bool.to_string v) ]

let create ~runner_name fd : t =
  Some
    { fd
    ; buf = Stdlib.Buffer.create 4096
    ; runner_arg = kv_str "action_runner" runner_name
    }
;;

let flush_active a =
  if (not (Fd.is_closed a.fd)) && Stdlib.Buffer.length a.buf > 0
  then (
    let data = Stdlib.Buffer.contents a.buf in
    Stdlib.Buffer.clear a.buf;
    ignore (Io.write_fd a.fd data : (unit, exn) result))
;;

let flush = function
  | None -> ()
  | Some a -> flush_active a
;;

let close = function
  | None -> ()
  | Some a ->
    if not (Fd.is_closed a.fd)
    then (
      flush_active a;
      try Fd.close a.fd with
      | Unix.Unix_error _ -> ())
;;

let write_event a sexp =
  if not (Fd.is_closed a.fd)
  then (
    if Stdlib.Buffer.length a.buf >= flush_threshold then flush_active a;
    Csexp.to_buffer a.buf sexp)
;;

let emit_span t ~name ~start ~dur args =
  match t with
  | None -> ()
  | Some a ->
    let ts : Csexp.t =
      List
        [ Atom (Int.to_string (Time.to_ns start))
        ; Atom (Int.to_string (Time.Span.to_ns dur))
        ]
    in
    write_event a (List (Atom "action" :: Atom name :: ts :: (args @ [ a.runner_arg ])))
;;

let emit_instant t ~name ~ts args =
  match t with
  | None -> ()
  | Some a ->
    let ts : Csexp.t = Atom (Int.to_string (Time.to_ns ts)) in
    write_event a (List (Atom "action" :: Atom name :: ts :: (args @ [ a.runner_arg ])))
;;

let cons_non_empty k v acc = if String.is_empty v then acc else kv_str k v :: acc

let cons_int_opt k v acc =
  match v with
  | None -> acc
  | Some n -> kv_int k n :: acc
;;

let emit_capabilities
      t
      ~endpoint
      ~instance_name
      ~max_batch_bytes
      ~zstd_bytestream
      ~zstd_batch_update
  =
  emit_instant
    t
    ~name:"reapi-capabilities"
    ~ts:(Time.now ())
    [ kv_str "endpoint" endpoint
    ; kv_str "instance_name" instance_name
    ; kv_int "max_batch_bytes" max_batch_bytes
    ; kv_bool "zstd_bytestream" zstd_bytestream
    ; kv_bool "zstd_batch_update" zstd_batch_update
    ];
  flush t
;;

let emit_retry t ~digest ~reason ~action_digest =
  let args =
    []
    |> cons_non_empty "action_digest" action_digest
    |> List.cons (kv_str "reason" reason)
    |> cons_non_empty "digest" digest
  in
  emit_instant t ~name:"reapi-retry" ~ts:(Time.now ()) args
;;

let emit_merkle t ~digest ~start ~dur ~inputs ~blobs ~local_digest_cache_hit =
  emit_span
    t
    ~name:"reapi-merkle"
    ~start
    ~dur
    [ kv_str "digest" digest
    ; kv_int "inputs" inputs
    ; kv_int "blobs" blobs
    ; kv_bool "local_digest_cache_hit" local_digest_cache_hit
    ]
;;

let emit_ac_lookup t ~digest ~start ~dur ~action_digest ~hit ~stale =
  emit_span
    t
    ~name:"reapi-ac-lookup"
    ~start
    ~dur
    [ kv_str "digest" digest
    ; kv_str "action_digest" action_digest
    ; kv_bool "hit" hit
    ; kv_bool "stale" stale
    ]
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
  emit_span
    t
    ~name:"reapi-cas-upload"
    ~start
    ~dur
    [ kv_str "digest" digest
    ; kv_int "blobs_checked" blobs_checked
    ; kv_int "blobs_uploaded" blobs_uploaded
    ; kv_int "raw_bytes" raw_bytes
    ; kv_int "wire_bytes" wire_bytes
    ; kv_bool "zstd" zstd
    ]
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
  let args =
    []
    |> cons_int_opt "output_upload_ns" output_upload_ns
    |> cons_int_opt "exec_ns" exec_ns
    |> cons_int_opt "input_fetch_ns" input_fetch_ns
    |> cons_int_opt "queue_ns" queue_ns
    |> cons_non_empty "worker" worker
    |> cons_int_opt "exit_code" exit_code
    |> List.cons (kv_bool "cached" cached)
    |> List.cons (kv_str "action_digest" action_digest)
    |> List.cons (kv_str "digest" digest)
  in
  emit_span t ~name:"reapi-execute" ~start ~dur args
;;

let emit_cas_download t ~digest ~start ~dur ~blobs ~raw_bytes ~wire_bytes ~zstd =
  emit_span
    t
    ~name:"reapi-cas-download"
    ~start
    ~dur
    [ kv_str "digest" digest
    ; kv_int "blobs" blobs
    ; kv_int "raw_bytes" raw_bytes
    ; kv_int "wire_bytes" wire_bytes
    ; kv_bool "zstd" zstd
    ]
;;

let emit_materialize t ~digest ~start ~dur ~files ~dirs ~symlinks ~bytes =
  emit_span
    t
    ~name:"reapi-materialize"
    ~start
    ~dur
    [ kv_str "digest" digest
    ; kv_int "files" files
    ; kv_int "dirs" dirs
    ; kv_int "symlinks" symlinks
    ; kv_int "bytes" bytes
    ]
;;
