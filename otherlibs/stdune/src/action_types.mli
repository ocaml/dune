module Diff : sig
  module Mode : sig
    type t =
      | Binary (** no diffing, just raw comparison *)
      | Text (** diffing after newline normalization *)

    val repr : t Repr.t
  end

  type nonrec ('path, 'target) t =
    { optional : bool
    ; mode : Mode.t
    ; directory_diffs : bool
    ; promote : bool
      (** Whether a mismatch registers a promotion. When [false], a mismatch
          only fails. *)
    ; file1 : 'path
    ; file2 : 'target
    }

  val to_dyn : ('path -> Dyn.t) -> ('target -> Dyn.t) -> ('path, 'target) t -> Dyn.t
  val map : ('p, 't) t -> path:('p -> 'a) -> target:('t -> 'b) -> ('a, 'b) t
end

module Outputs : sig
  type t =
    | Stdout
    | Stderr
    | Outputs (** Both Stdout and Stderr *)

  val repr : t Repr.t
  val to_string : t -> string
end

module Inputs : sig
  type t = Stdin

  val repr : t Repr.t
  val to_string : t -> string
end

module File_perm : sig
  (** File mode, for when creating files. We only allow what Dune takes into
      account when memoizing commands. *)

  type t =
    | Normal
    | Executable

  val repr : t Repr.t
  val suffix : t -> string
  val to_unix_perm : t -> Permissions.Mode.t
end

module Action_output_on_success : sig
  (** How to deal with the output (stdout/stderr) of actions when they succeed. *)
  type t =
    | Print (** Print it to the terminal. *)
    | Swallow
    (** Completely ignore it. There is no way for the user to access it but
        the output of Dune is clean. *)
    | Must_be_empty
    (** Require it to be empty. Treat the action as failed if it is not. *)

  val all : (string * t) list
  val equal : t -> t -> bool
  val hash : t -> int
  val repr : t Repr.t
  val to_dyn : t -> Dyn.t
  val for_digest : t -> int
end
