(** Interpret dependencies written in Dune files *)

open Import

module Action_env : sig
  type t =
    { env : Env.t
    ; updates : Action.Full.Env_update.t list
    }

  val empty : t
  val add_to_action : t -> Action.Full.t -> Action.Full.t
  val to_env : t -> Env.t
  val extend : t -> t -> t
end

(** Evaluates unnamed dependency specifications. The returned builder both
    registers the rule's dependencies (as a side effect of evaluation) and
    produces an {!Action_env.t} augmentation that callers should fold into the
    action via {!Action_env.add_to_action}. For build-tracking-only call sites
    (no action constructed), evaluate the builder and discard the env via
    [Action_builder.ignore]. *)
val unnamed
  :  Sandbox_config.t
  -> expander:Expander.t
  -> Dep_conf.t list
  -> Action_env.t Action_builder.t * Sandbox_config.t

(** Evaluates unnamed dependency specifications. Returns the paths to the newly
    evaluated dependencies. *)
val unnamed_get_paths
  :  expander:Expander.t
  -> Dep_conf.t list
  -> Path.Set.t Action_builder.t * Sandbox_config.t option

(** Evaluates named dependency specifications. The returned builder both
    registers the rule's dependencies and produces an {!Action_env.t}
    augmentation, same convention as [unnamed]. The expander has the named
    bindings added so [%{name}] references resolve. *)
val named
  :  Sandbox_config.t
  -> expander:Expander.t
  -> Dep_conf.t Bindings.t
  -> Action_env.t Action_builder.t * Expander.t * Sandbox_config.t Action_builder.t
