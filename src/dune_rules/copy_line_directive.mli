open Import

(** Source paths keyed by declared destination. Expanding a path may itself
    require dependencies, so leave it to the configuration that needs it. *)
type sources = Path.Build.t option Action_builder.t Path.Build.Map.t

module DB : sig
  val load_destinations : unit -> Path.Build.t list Path.Build.Map.t
end

val action : Context.t -> src:Path.t -> dst:Path.Build.t -> Action.Full.t

(** Invalidate an earlier [copy#] after a plain copy writes the same path. *)
val forget : Path.Build.t -> Action.t

val builder
  :  Context.t
  -> src:Path.t
  -> dst:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t
