(** Basic functionality for trimming Dune cache. *)

(* CR-someday amokhov: Reuse the testsuite and cache telemetry functionality
   from Jenga's trimmer. *)

module Trimming_result : sig
  type t =
    { trimmed_bytes : int64
    ; number_of_files_removed : int
    }
end

(** Trim the cache by removing a set of unused files so that either the total
    freed space is at least the specified amount ([`By]), or the remaining
    overhead size is at most the specified size ([`To]), in bytes. A cached
    file is "unused" if it is a regular file with no hard links to it from
    build directories.

    Unused files are removed in the order of last status change ([ctime]), i.e.
    we first remove the one with the oldest [ctime].

    We also remove all metadata files whose file references got broken during
    the trimming. *)
val trim : goal:[ `By of int64 | `To of int64 ] -> Trimming_result.t

(** Compute the "overhead size" of the cache, that is, the total size of files
    in the cache that are not hardlinked from any build directory. *)
val overhead_size : unit -> int64

val clear : unit -> unit
