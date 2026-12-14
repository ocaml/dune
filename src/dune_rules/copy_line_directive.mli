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

type source =
  | Known of link option Memo.t
  | Dynamic of link option Action_builder.t

type sources = source Path.Build.Map.t

val remove_extension : Path.Build.t -> Path.Build.t

(** Resolve writes in reverse action order, preserving links to declared
    outputs and bypassing temporary or subsequently overwritten files. *)
val origins
  :  targets:Targets.Validated.t
  -> (kind * Path.t * Path.Build.t) list
  -> link option Path.Build.Map.t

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
