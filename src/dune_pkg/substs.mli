open Import

module Variable : sig
  type t =
    | Global of Package_variable_name.t
    | Package of Package_variable.t
end

val subst
  :  (Variable.t -> OpamVariable.variable_contents option Memo.t)
  -> Package_name.t
  -> src:Path.t
  -> dst:Path.Build.t
  -> unit Memo.t
