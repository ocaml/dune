open Stdune

(** Set [OCAMLRUNPARAM] to include colors *)
val with_color : Env.t -> Env.t

val caml_ld_library_path : Env.Var.t
val ocamlpath_var : Env.Var.t
val ocamlfind_ignore_dups_in : Env.Var.t
val ocamlpath_sep : char
