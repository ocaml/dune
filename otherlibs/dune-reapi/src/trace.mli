(** Lean buffered csexp trace emitter for Dune's inherited [--trace-fd].

    Writes complete Dune trace events directly into a reusable buffer and
    flushes in atomic [O_APPEND] writes so sub-spans align with Dune's
    [remote-rule] timeline with negligible overhead. *)

type t

val disabled : t
val create : runner_name:string -> Unix.file_descr -> t
val is_enabled : t -> bool
val flush : t -> unit
val close : t -> unit

val emit_capabilities
  :  t
  -> endpoint:string
  -> instance_name:string
  -> max_batch_bytes:int
  -> zstd_bytestream:bool
  -> zstd_batch_update:bool
  -> unit

val emit_retry : t -> digest:string -> reason:string -> action_digest:string -> unit

val emit_merkle
  :  t
  -> digest:string
  -> start:Stdune.Time.t
  -> dur:Stdune.Time.Span.t
  -> inputs:int
  -> blobs:int
  -> local_digest_cache_hit:bool
  -> unit

val emit_ac_lookup
  :  t
  -> digest:string
  -> start:Stdune.Time.t
  -> dur:Stdune.Time.Span.t
  -> action_digest:string
  -> hit:bool
  -> stale:bool
  -> unit

val emit_cas_upload
  :  t
  -> digest:string
  -> start:Stdune.Time.t
  -> dur:Stdune.Time.Span.t
  -> blobs_checked:int
  -> blobs_uploaded:int
  -> raw_bytes:int
  -> wire_bytes:int
  -> zstd:bool
  -> unit

val emit_execute
  :  t
  -> digest:string
  -> start:Stdune.Time.t
  -> dur:Stdune.Time.Span.t
  -> action_digest:string
  -> cached:bool
  -> exit_code:int option
  -> worker:string
  -> queue_ns:int option
  -> input_fetch_ns:int option
  -> exec_ns:int option
  -> output_upload_ns:int option
  -> unit

val emit_cas_download
  :  t
  -> digest:string
  -> start:Stdune.Time.t
  -> dur:Stdune.Time.Span.t
  -> blobs:int
  -> raw_bytes:int
  -> wire_bytes:int
  -> zstd:bool
  -> unit

val emit_materialize
  :  t
  -> digest:string
  -> start:Stdune.Time.t
  -> dur:Stdune.Time.Span.t
  -> files:int
  -> dirs:int
  -> symlinks:int
  -> bytes:int
  -> unit
