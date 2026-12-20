open Import

val setup_rules : sctx:Super_context.t -> dir:Path.Build.t -> Plugin.t -> unit Memo.t

val install_rules
  :  sctx:Super_context.t
  -> dir:Path.Build.t
  -> Plugin.t
  -> Install.Entry.Sourced.Unexpanded.t list Memo.t
