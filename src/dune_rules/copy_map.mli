open Import

type origin =
  | Link of Copy_line_directive.link
  | Deferred of Path.Build.t

type t = (Path.Build.t * origin) list
type lookup = Path.Build.t -> origin option Memo.t

(** Follow only active copy rules reachable from [roots], stopping at
    metadata whose contents are determined at build time. *)
val collect : roots:Path.Build.t list -> find:lookup -> t Memo.t

type source =
  | Known of Copy_line_directive.link option Memo.t
  | Dynamic of Copy_line_directive.link option Action_builder.t

type sources = source Path.Build.Map.t

val sources : targets:Targets.Validated.t -> Copy_line_directive.copy list -> sources
