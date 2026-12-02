(** The evaluation of a dune file *)

open Import

(** A fully evaluated dune file *)
type t

val dir : t -> Path.Local.t
val loaded_project : t -> Loaded_project.t
val output_dir : t -> Path.Build.t
val stanzas : t -> Stanza.t list Memo.t
val static_stanzas : t -> Stanza.t list
val project : t -> Dune_project.t
val to_dyn : t -> Dyn.t
val find_stanzas : t -> 'a Stanza.Key.t -> 'a list Memo.t
val fold_static_stanzas : t list -> init:'acc -> f:(t -> Stanza.t -> 'acc -> 'acc) -> 'acc

module Eval_input : sig
  type t =
    { project : Dune_project.t
    ; source_dir : Source_tree.Dir.t
    ; dune_file : Source.Dune_file.t
    ; stanza_mask : Package.Name.Set.t option
    ; vendored_warnings : bool
    }
end

val eval
  :  Eval_input.t Appendable_list.t
  -> (Context_name.t -> Loaded_project.t Path.Local.Map.t -> t list Memo.t) Memo.t

module Memo_fold : sig
  val fold_static_stanzas
    :  t list
    -> init:'acc
    -> f:(t -> Stanza.t -> 'acc -> 'acc Memo.t)
    -> 'acc Memo.t
end
