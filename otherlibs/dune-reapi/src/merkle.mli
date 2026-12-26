(** REAPI v2 Merkle tree construction and output directory materialization. *)

module Re = Dune_reapi_proto.Remote_execution.Build.Bazel.Remote.Execution.V2

type blob_source =
  | In_memory of string
  | On_disk of string

type blob =
  { digest : Digest.t
  ; source : blob_source
  }

type tree =
  { root_digest : Digest.t
  ; blobs_tbl : blob Digest.Tbl.t
  }

val blobs : tree -> blob list

(** Serialize a protobuf message using [ocaml-protoc-plugin]. *)
val encode_proto : ('a -> Ocaml_protoc_plugin.Writer.t) -> 'a -> string

(** Thread-safe two-generation in-memory file digest cache keyed by
    [(st_dev, st_ino, st_mtime, st_size)] so unchanged sandbox inputs and
    freshly downloaded outputs are hashed once per build. *)
module Digest_cache : sig
  type t

  val create : unit -> t
  val length : t -> int
  val record : t -> Unix.stats -> Digest.t -> unit
  val clear_paths : t -> unit
end

(** Fast-path Merkle tree builder that succeeds without any filesystem syscalls
    when every entry in [input_files] and [input_copies] is already present in
    [digest_cache]'s per-build path cache. Returns [None] on any cache miss. *)
val try_build_of_inputs_cached
  :  digest_cache:Digest_cache.t
  -> output_root:string
  -> input_dirs:string list
  -> input_files:string list
  -> input_copies:(string * string) list
  -> input_inlines:Dune_rpc.Private.Remote_action.Inline_file.t list
  -> (tree, string) result option

(** Build a REAPI v2 Merkle tree from flat virtual input lists without
    materializing a host sandbox directory.

    [input_files] resolve under [output_root] (regular files or directory
    targets), [input_dirs] ensure empty directories exist, [input_copies] map
    [(virtual_rel_path, abs_host_source)] overrides, and [input_inlines] place
    inline file overrides. All directory entries are sorted lexicographically
    by name per the REAPI v2 spec. *)
val build_of_inputs
  :  digest_cache:Digest_cache.t
  -> output_root:string
  -> input_dirs:string list
  -> input_files:string list
  -> input_copies:(string * string) list
  -> input_inlines:Dune_rpc.Private.Remote_action.Inline_file.t list
  -> (tree, string) result

(** Safely write a file at relative path [rel_path] under [root], rejecting
    path traversal and refusing to traverse symlinks outside [root].
    If [digest_cache] and [digest] are provided, records the written file's
    [Unix.fstat] metadata in [digest_cache]. *)
val write_file_under
  :  ?verified_dirs:unit Stdune.String.Table.t
  -> ?digest_cache:Digest_cache.t
  -> ?digest:Digest.t
  -> root:string
  -> rel_path:string
  -> executable:bool
  -> string
  -> (unit, string) result

(** Safely create a symlink at relative path [rel_path] under [root], rejecting
    path traversal and refusing to traverse symlinks outside [root]. *)
val write_symlink_under
  :  digest_cache:Digest_cache.t
  -> root:string
  -> rel_path:string
  -> target:string
  -> (unit, string) result

(** Safely ensure a directory at relative path [rel_path] under [root] exists,
    rejecting path traversal and symlink traversal. *)
val ensure_dir_under : root:string -> rel_path:string -> (string, string) result

(** Collect all file digests referenced by [tree] (including [tree.root] and
    [tree.children]), validating entry names and guarding against cycles. *)
val collect_tree_file_digests
  :  fetch_directory:(Digest.t -> (Re.Directory.t, 'e) result Lwt.t)
  -> Re.Tree.t
  -> ( Digest.t list * Re.Directory.t Digest.Tbl.t
       , [ `Proto of string | `Fetch of 'e ] )
       result
       Lwt.t

(** Materialize a validated REAPI [Tree] under [dest_dir] using already-fetched
    [dirs] and [blobs]. *)
val materialize_tree_sync
  :  ?digest_cache:Digest_cache.t
  -> dest_dir:string
  -> dirs:Re.Directory.t Digest.Tbl.t
  -> blobs:string Digest.Tbl.t
  -> Re.Tree.t
  -> (unit, string) result

(** Convenience wrapper: fetch any missing subdirectories and all file blobs in
    batches via [fetch_blobs], then materialize [tree] under [dest_dir]. *)
val materialize_tree
  :  ?digest_cache:Digest_cache.t
  -> dest_dir:string
  -> fetch_blobs:(Digest.t list -> (string Digest.Tbl.t, string) result Lwt.t)
  -> Re.Tree.t
  -> (unit, string) result Lwt.t
