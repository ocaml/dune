open Import

(** Tie the knot between [Dune_engine] and [Dune_rules]. *)
val init
  :  sandbox_actions:bool
  -> sandboxing_preference:Sandbox_mode.t list
  -> unit
  -> unit

type build_system =
  { contexts : Context.t list
  ; scontexts : Super_context.t Context_name.Map.t
  }

val get : unit -> build_system Memo.t
val find_context_exn : build_system -> name:Context_name.t -> Context.t
val find_scontext_exn : build_system -> name:Context_name.t -> Super_context.t

(** Publish Merlin copy mappings when this watch goal completes. *)
val watch_goal : unit Action_builder.t -> unit Action_builder.t
