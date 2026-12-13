open Import

type copy = Path.t Action_builder.t * Path.Build.t Action_builder.t

(** Source paths keyed by declared destination. Expanding a path may itself
    require dependencies, so leave it to the configuration that needs it. *)
type sources = Path.Build.t option Action_builder.t Path.Build.Map.t

(** Resolve writes in reverse action order, preserving links to declared
    outputs and bypassing temporary or subsequently overwritten files. *)
val origins
  :  targets:Targets.Validated.t
  -> (Path.t * Path.Build.t) list
  -> Path.Build.t option Path.Build.Map.t

val sources : targets:Targets.Validated.t -> copy list -> sources

module DB : sig
  val load_destinations : unit -> Path.Build.t list Path.Build.Map.t
end

val action : Context.t -> src:Path.t -> dst:Path.Build.t -> Action.Full.t

val builder
  :  Context.t
  -> src:Path.t
  -> dst:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t
