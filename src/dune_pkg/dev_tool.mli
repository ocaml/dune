open Import

type t =
  | Ocamlformat
  | Odoc
  | Ocamllsp
  | Utop
  | Ocamlearlybird
  | Odig
  | Opam_publish
  | Dune_release
  | Ocaml_index
  | Merlin

val to_dyn : t -> Dyn.t
val all : t list
val equal : t -> t -> bool
val hash : t -> int
val package_name : t -> Package_name.t

(** The name under which the tool is locked and built, which is also the name
    of the tool group that overrides it. *)
val tool_name : t -> Tool_name.t

val of_package_name : Package_name.t -> t
val exe_name : t -> string
val needs_to_build_with_same_compiler_as_project : t -> bool

(** Returns true if the given package name is a compiler package. *)
val is_compiler_package : Package_name.t -> bool
