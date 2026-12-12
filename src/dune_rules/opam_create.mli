(** Generate opam files from dune-project metadata *)

open Import

(** Given an opam filename, returns the filename of the template file *)
val template_file : Path.t -> Path.t

(** Path to the generated opam file in the build directory. *)
val build_path : build_dir:Path.Build.t -> Package.t -> Path.Build.t

(** Whether the authored source view contains the opam file at [opam_path] (a
    build path), without consulting
    the rules that generate its build-directory counterpart. *)
val source_file_exists : Path.Build.t -> bool Memo.t

(** Generate the contents of an opam file. [template] is the filename and
    contents of the template file. *)
val generate : Dune_project.t -> Package.t -> template:(Path.t * string) option -> string

val gen_rules
  :  Super_context.t Memo.t
  -> dir:Path.Build.t
  -> nearest_src_dir:Source_tree.Dir.t option
  -> src_dir:Path.Local.t
  -> Build_config.Gen_rules.t
