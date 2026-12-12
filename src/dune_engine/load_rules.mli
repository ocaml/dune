(** Loading build rules *)

open Import

(** A way to determine the [Loc.t] of the current rule. Set by [Build_system]. *)
val set_current_rule_loc : (unit -> Loc.t option Memo.t) -> unit

module Loaded : sig
  module File_target : sig
    type t =
      | Rule of Rule.t
      | Source_file_copy of Path.t
      (** The backing file, which may itself be a build target. *)
  end

  type rules_here =
    { by_file_targets : File_target.t Filename.Map.t
    ; by_directory_targets : Rule.t Filename.Map.t
    }

  type build =
    { allowed_subdirs : Path.Unspecified.w Dir_set.t
    ; rules_here : rules_here
    ; aliases : (Loc.t * Rules.Dir_rules.Alias_spec.item) list Alias.Name.Map.t
    }

  type t =
    | Build of build
    | Under_directory_target of { directory_target_ancestor : Path.Build.t }
end

(** Load the rules for a build directory. *)
val load_build_dir : dir:Path.Build.t -> Loaded.t Memo.t

(** Return the target that produces the given build path, if any. *)
val get_target : Path.Build.t -> Loaded.File_target.t option Memo.t

(** Return the rule that has the given file has target, if any *)
val get_rule : Path.Build.t -> Rule.t option Memo.t

(** Return the definition of an alias. *)
val get_alias_definition
  :  Alias.t
  -> (Loc.t * Rules.Dir_rules.Alias_spec.item) list Memo.t

type target_type =
  | File
  | Directory

type is_target =
  | No
  | Yes of target_type
  | Under_directory_target_so_cannot_say

val is_target : Path.Build.t -> is_target Memo.t

(** [is_under_directory_target p] returns [true] iff [p] is a descendant of one.
    Returns [true] if [p] is a directory target itself.

    This is similar to:

    {[
      is_target p
      >>= function
      | No | Yes File -> false
      | Yes Directory | under_directory_target_so_cannot_say -> true
    ]}

    Except that it forces less rules to be computed, thus creating less
    opportunities for creating computation cycles. *)
val is_under_directory_target : Path.Build.t -> bool Memo.t

(** Return the target that produces the given build path, raising a user error
    if none exists. *)
val get_target_exn : Path.Build.t -> Loaded.File_target.t Memo.t
