open Import

(** [`Unavailable] is for a value that is not known yet. Only
    [eval_blang_if_available] accepts it. *)
type expander =
  String_with_vars.t
  -> ( Value.Deferred_concat.t list
       , [ `Undefined_pkg_var of Dune_lang.Package_variable_name.t | `Unavailable ] )
       result
       Memo.t

val eval_multi_located
  :  Slang.t list
  -> dir:Path.t
  -> f:expander
  -> (Loc.t * Value.Deferred_concat.t) list Memo.t

val eval_blang : Slang.blang -> dir:Path.t -> f:expander -> bool Memo.t

(** [None] when the result depends on an unavailable value. *)
val eval_blang_if_available
  :  Slang.blang
  -> dir:Path.t
  -> f:expander
  -> bool option Memo.t
