type t =
  | Success
  | Failure of Build_system_error.t list
