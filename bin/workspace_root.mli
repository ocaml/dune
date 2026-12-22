(** Finding the root of the workspace *)

module Kind : sig
  type t =
    | Explicit
    | Dune_workspace
    | Dune_project
    | Cwd
end

type t =
  { dir : string
  ; to_cwd : string list (** How to reach the cwd from the root *)
  ; reach_from_root_prefix : string
    (** Prefix filenames with this to reach them from the root *)
  ; kind : Kind.t
  }

(** Resolve a command-line path relative to the invocation directory (or
    explicit root), and require it to be inside the workspace. For absolute
    paths, [Path.set_root] must already have been called for this workspace. *)
val source_path : t -> string -> Stdune.Path.Source.t

val create
  :  from:string
  -> default_is_cwd:bool
  -> specified_by_user:string option
  -> unit
  -> t option

val create_exn
  :  from:string
  -> default_is_cwd:bool
  -> specified_by_user:string option
  -> unit
  -> t
