(** A context augmented with the ability to add rules that respect the env
    stanza.

    Avoid adding new code here. This module doesn't have a specific purpose and
    is essentially a grab of random stuff. It will eventually be eliminated. *)

open Import

type t

val all : t Context_name.Map.t Memo.Lazy.t

(** In order to break circular dependencies within [all], some initialization is
    deferred *)
val all_init_deferred : unit -> unit Memo.t

(** Find a super context by name. *)
val find : Context_name.t -> t option Memo.t

(** Find a super context by name. *)
val find_exn : Context_name.t -> t Memo.t

val to_dyn : t -> Dyn.t
val context : t -> Context.t
val env_node : t -> dir:Path.Build.t -> Env_node.t Memo.t

(** Context env with additional variables computed from packages. Only the
    lockdir packages visible to the dir (through depends on the owning package)
    are on PATH. *)
val context_env_by_dir : t -> dir:Path.Build.t -> Env.t Memo.t

(** [context_env_by_dir] with [package_bin_dirs] on [PATH], behind the
    binaries the dir binds explicitly and ahead of the lockdir packages. *)
val program_env_by_dir
  :  t
  -> dir:Path.Build.t
  -> package_bin_dirs:Path.t list
  -> Env.t Memo.t

val artifacts_host : t -> dir:Path.Build.t -> Artifacts.t Memo.t

val add_rule
  :  t
  -> ?mode:Rule.Mode.t
  -> ?loc:Loc.t
  -> dir:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t
  -> unit Memo.t

val add_rule_get_targets
  :  t
  -> ?mode:Rule.Mode.t
  -> ?loc:Loc.t
  -> dir:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t
  -> Targets.Validated.t Memo.t

val add_rules
  :  t
  -> ?loc:Loc.t
  -> dir:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t list
  -> unit Memo.t

val add_alias_action
  :  t
  -> Alias.t list
  -> dir:Path.Build.t
  -> loc:Loc.t
  -> Action.Full.t Action_builder.t
  -> unit Memo.t

(** Execute an anonymous action after adding the directory's external
    environment, as [add_rule] and [add_alias_action] do for regular rules. *)
val execute_action_stdout
  :  t
  -> loc:Loc.t
  -> dir:Path.Build.t
  -> Action.Full.t Action_builder.t
  -> string Memo.t

(** [resolve_program t ?hint name] resolves a program. [name] is looked up in
    the workspace, if it is not found in the tree is is looked up in the PATH.
    If it is not found at all, the resulting [Action.Prog.t] will either return
    the resolved path or a record with details about the error and possibly a
    hint.

    [hint] should tell the user what to install when the program is not found. *)
val resolve_program
  :  t
  -> dir:Path.Build.t
  -> ?where:Artifacts.where
  -> ?hint:string
  -> loc:Loc.t option
  -> string
  -> Action.Prog.t Action_builder.t

(** try not to use this as it breaks rule loading laziness *)
val resolve_program_memo
  :  t
  -> dir:Path.Build.t
  -> ?where:Artifacts.where
  -> ?hint:string
  -> loc:Loc.t option
  -> string
  -> Action.Prog.t Memo.t

val expander : t -> dir:Path.Build.t -> Expander.t Memo.t

module As_memo_key : sig
  include Memo.Input with type t = t
  module And_package_name : Memo.Input with type t = t * Package.Name.t
end
