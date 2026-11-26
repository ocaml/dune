(** First stage of evaluating a dune file. Handles [include], [subdir]
    and the various directory status stanzas. *)

open Import

val statically_evaluated_stanzas : string list
val fname : Filename.t

type kind =
  | Plain
  | Ocaml_script

type t

val to_dyn : t -> Dyn.t

(** The contents of the dune file without the OCaml syntax *)
val get_static_sexp : t -> Dune_lang.Ast.t list

val kind : t -> kind

(** The dune file in the workspace or a mount, if any. If [kind t = Ocaml_script],
    [file t] is always [Some _]. *)
val file : t -> Source_tree_file.File.t option

val sub_dir_status : t -> Source_dir_status.Spec.t

(** The location of the (dirs ...) stanza if present *)
val dirs_stanza_loc : t -> Loc.t option

module Files : sig
  type t

  val default : t

  val eval
    :  t
    -> gitignore:Gitignore.Stack.t
    -> files:Filename.Array.Set.t
    -> Filename.Array.Set.t
end

val files : t -> Files.t

(** Directories introduced via [(subdir ..)] *)
val sub_dirnames : t -> Filename.Array.Set.t

val load
  :  dir:Source_tree_file.Dir.t
  -> Source_dir_status.t
  -> Dune_project.t
  -> gitignore:Gitignore.Stack.t
  -> files:Filename.Array.Set.t
  -> parent:t option
  -> t option Memo.t
