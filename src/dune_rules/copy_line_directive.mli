open Import

type kind =
  | Copy
  | Fallback

type copy =
  { src : Path.t Action_builder.t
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
  -> (kind * Path.t * Path.Build.t) list
  -> link option Path.Build.Map.t

val action : src:Path.t -> dst:Path.Build.t -> Action.Full.t

val builder
  :  src:Path.t
  -> dst:Path.Build.t
  -> Action.Full.t Action_builder.With_targets.t
