open Import

(** When [promote] is [false], a mismatch only fails: no promotion is
    registered. *)
val exec
  :  sandbox:Process.Sandbox.t option
  -> promote:bool
  -> Loc.t
  -> patch_back:Path.t option
  -> (Path.t, Path.Build.t) Stdune.Action_types.Diff.t
  -> unit Fiber.t
