(** Generate the contents of opam files from dune-project metadata *)

open Import

(** Generate the contents of an opam file. [template] is the filename and
    contents of the template file. *)
val generate
  :  Dune_lang.Dune_project.t
  -> Dune_lang.Package.t
  -> template:(Path.t * string) option
  -> string
