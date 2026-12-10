open Import

(** The name under which a tool is locked and built: the name of a tool group,
    or the package name of a builtin dev tool. It names directories, so it
    follows the opam package name rules. *)

type t

val of_package_name : Package_name.t -> t
val equal : t -> t -> bool
val hash : t -> int

include Stringlike with type t := t
include Comparable_intf.S with type key := t
