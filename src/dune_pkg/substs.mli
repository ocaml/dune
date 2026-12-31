open Import

val subst
  :  (OpamFilter.Full_variable.t -> OpamFilter.variable_contents option Memo.t)
  -> src:Path.t
  -> dst:Path.Build.t
  -> unit Memo.t
