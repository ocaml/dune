open Import

(** Access the contents of Opam_url.t without (necessarily) extracting it *)

type t

type backend =
  | Path of Path.t
  | Git of Rev_store.At_rev.t

val equal_backend : backend -> backend -> bool
val backend_to_dyn : backend -> Dyn.t
val backend : t -> backend
val of_opam_url : Loc.t -> Opam_url.t -> t Fiber.t
val stat : t -> Path.Local.t -> [ `Absent_or_unrecognized | `Dir | `File ] Fiber.t

(** [read t p] reads the contents of the file at path [p], if it exists *)
val read : t -> Path.Local.t -> string option Fiber.t

val readdir : t -> Path.Local.t -> [ `File | `Dir ] Filename.Map.t Fiber.t
