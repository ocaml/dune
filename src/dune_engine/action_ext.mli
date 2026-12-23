open Import
open Action.Ext

module Make (S : Spec_base) : sig
  val action : (Path.t, Path.Build.t) S.t -> Action.t

  (** Recover the payload of an action built by this instance of [Make]. *)
  val of_action : Action.t -> (Path.t, Path.Build.t) S.t option
end
