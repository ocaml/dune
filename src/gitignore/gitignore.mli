open Stdune

module Status : sig
  type t =
    | Ignored
    | Unignored
    | Unmatched

  val repr : t Repr.t
  val to_dyn : t -> Dyn.t
  val equal : t -> t -> bool
end

(** A parsed and compiled [.gitignore] file. The entire file is compiled into a
    single [Re.t] regular expression. *)
type t

val empty : t
val is_empty : t -> bool
val repr : t Repr.t
val to_dyn : t -> Dyn.t
val equal : t -> t -> bool

(** Parse the contents of a [.gitignore] file and compile it into a single
    [Re.t]. *)
val parse : string -> t

(** Return the single [Re.t] representing the entire [.gitignore] file. *)
val to_re : t -> Re.t

(** Match a single relative path (using '/' separators, with no leading or
    trailing '/') directly against this [.gitignore] file, without checking
    ancestor directories. *)
val match_entry : t -> path:string -> is_dir:bool -> Status.t

(** Check whether a relative path (using '/' separators, with no leading or
    trailing '/') is ignored by this [.gitignore] file, accounting for ancestor
    directories (an entry inside an ignored parent directory is always ignored,
    even if a negation rule matches the entry itself). *)
val is_ignored : t -> path:string -> is_dir:bool -> bool

(** Hierarchical stack of [.gitignore] files for walking a directory tree
    top-down. Innermost [.gitignore] files take precedence over outer ones. *)
module Stack : sig
  type gitignore := t
  type t

  val empty : t
  val is_empty : t -> bool

  (** Push a [.gitignore] file discovered in the current directory. *)
  val add : t -> gitignore -> t

  (** Descend into an immediate subdirectory [dir]. *)
  val descend : t -> dir:string -> t

  (** Returns [true] iff immediate child [name] in the current directory is
      ignored by the stack. *)
  val is_ignored : t -> name:string -> is_dir:bool -> bool
end
