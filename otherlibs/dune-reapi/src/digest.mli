(** SHA-256 content digests per the REAPI v2 specification. *)

module Re = Dune_reapi_proto.Remote_execution.Build.Bazel.Remote.Execution.V2

type t =
  { hash : string
  ; size_bytes : int
  }

module Tbl : Hashtbl.S with type key = t

val equal : t -> t -> bool
val empty : t
val of_string : string -> t
val of_file : string -> t
val to_proto : t -> Re.Digest.t
val of_proto : Re.Digest.t -> t
val to_string : t -> string
