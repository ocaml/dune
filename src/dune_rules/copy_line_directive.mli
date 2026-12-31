open Import

module DB : sig
  val with_watch_build : (unit -> 'a Memo.t) -> 'a Memo.t
  val load_destinations : unit -> Path.Build.t list Path.Build.Map.t
end

(** Check the leading line directives in a recorded copy destination. *)
val has_directive : src:Path.Build.t -> dst:Path.Build.t -> bool

val action : Context.t -> src:Path.t -> dst:Path.Build.t -> Action.Full.t

(** Remove any [copy#] mapping for the destination of a successful plain copy. *)
val forget : Path.Build.t -> Action.t

val builder
  :  Context.t
  -> src:Path.t
  -> dst:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t
