open Import

type kind =
  | Copy
  | Fallback

type copy =
  { src : Path.Build.t option Action_builder.t
  ; dst : Path.Build.t Action_builder.t
  ; kind : kind
  ; known : bool
  }

type link = kind * Path.Build.t

val remove_extension : Path.Build.t -> Path.Build.t

(** Resolve writes in reverse action order, preserving links to declared
    outputs and bypassing temporary or subsequently overwritten files. *)
val origins
  :  targets:Targets.Validated.t
  -> (kind * Path.Build.t option * Path.Build.t) list
  -> link option Path.Build.Map.t

module DB : sig
  val load_destinations : unit -> Path.Build.t list Path.Build.Map.t
end

val action : Context.t -> src:Path.t -> dst:Path.Build.t -> Action.Full.t

val builder
  :  Context.t
  -> src:Path.t
  -> dst:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t
