open Import

module Driver : sig
  type t

  val flags : t -> Ordered_set_lang.Unexpanded.t
  val as_ppx_flags : t -> Ordered_set_lang.Unexpanded.t
  val lint_flags : t -> Ordered_set_lang.Unexpanded.t
end

val build_ppx_driver
  :  Super_context.t
  -> scope:Scope.t
  -> target:Path.Build.t
  -> pps:Lib.t list Resolve.t
  -> pp_names:Lib_name.t list
  -> unit Memo.t

val ppx_driver_and_flags
  :  Context.t
  -> for_:Compilation_mode.t
  -> lib_name:Lib_name.Local.t option
  -> expander:Expander.t
  -> scope:Scope.t
  -> loc:Loc.t
  -> flags:String_with_vars.t list
  -> (Loc.t * Lib_name.t) list
  -> (Path.Build.t * Driver.t * string list) Action_builder.t

(** Get a path to a cached ppx driver with some extra flags for cookies. *)
val get_ppx_driver
  :  Context.t
  -> for_:Compilation_mode.t
  -> loc:Loc.t
  -> expander:Expander.t
  -> scope:Scope.t
  -> lib_name:Lib_name.Local.t option
  -> flags:String_with_vars.t list
  -> (Loc.t * Lib_name.t) list
  -> (Path.Build.t * string list) Action_builder.t
