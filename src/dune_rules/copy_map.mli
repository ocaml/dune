open Import

type origin =
  | Link of Copy_line_directive.link
  | Deferred of Path.Build.t

type t = (Path.Build.t * origin) list
type lookup = Path.Build.t -> origin option Memo.t

(** Follow only active copy rules reachable from [roots], stopping at
    metadata whose contents are determined at build time. *)
val collect : roots:Path.Build.t list -> find:lookup -> t Memo.t

type sources = origin option Memo.t Path.Build.Map.t

(** Arrange for the producing rule to build the copy map if its paths
    depend on generated inputs. Static copies need no extra rule. *)
val prepare
  :  Super_context.t
  -> dir:Path.Build.t
  -> rule:Rule_conf.t
  -> find:lookup
  -> Action.Full.t Action_builder.With_targets.t
  -> Copy_line_directive.copy list
  -> Action.Full.t Action_builder.With_targets.t * (Targets.Validated.t -> sources Memo.t)

(** Index destinations in deterministic lookup order, loading each dynamic
    rule's metadata at most once per index. *)
val destinations : t -> Path.Build.t list Path.Build.Map.t
