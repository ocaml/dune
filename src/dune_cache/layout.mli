(** The layout of the Dune cache storage, used by local and cloud build caches. *)

open Stdune
module Digest := Dune_digest

(** The directory containing the build cache.
    Set to [Dune_util.cache_root_dir/db]. *)
val build_cache_dir : Path.t Lazy.t

(** Create a few subdirectories in [root_dir]. We expose this function because
    we don't want to modify the file system when the cache is disabled.

    Returns whether creation has succeeded or in the case of error which directory
    could not be created. *)
val create_cache_directories : unit -> (unit, Path.t * Unix.error) result

(** Directory storing cache metadata files. *)
val metadata_storage_dir : Path.t Lazy.t

(** Path to the metadata file corresponding to a build action or rule with the
    given [rule_or_action_digest]. *)
val metadata_path : rule_or_action_digest:Digest.t -> Path.t

(** Directory storing cached artifact files. *)
val file_storage_dir : Path.t Lazy.t

(** Path to the artifact corresponding to a given [file_digest]. *)
val file_path : file_digest:Digest.t -> Path.t

(** This directory contains temporary files used for atomic file operations
    needed when storing new artifacts in the cache. See [write_atomically]. *)
val temp_dir : Path.t Lazy.t

(** The legacy cache directory (pre-3.22), which stored files directly under
    [Dune_util.cache_root_dir] without the [db/] subdirectory. *)
val legacy_cache_dir : Path.t Lazy.t

module type Versioned = sig
  val metadata_storage_dir : Version.Metadata.t -> Path.t Lazy.t
  val file_storage_dir : Version.File.t -> Path.t Lazy.t
  val file_path : Version.File.t -> file_digest:Digest.t -> Path.t

  (** List all metadata entries currently stored in the cache. Note that there
      is no guarantee that the result is up-to-date, since files can be added or
      removed concurrently by other processes. *)
  val list_metadata_entries : Version.Metadata.t -> Path.t Seq.t

  (** Like [list_metadata_entries] but for file entries. *)
  val list_file_entries : Version.File.t -> Path.t Seq.t
end

(** Support for all versions of the layout, used by the cache trimmer. The
    functions provided by the top module are obtained by a partial application
    of the corresponding function defined here to a suitable current version. *)
module Legacy : Versioned

module Versioned : Versioned
