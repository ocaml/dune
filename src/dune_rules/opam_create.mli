(** Rules to generate opam files from dune-project metadata *)

open Import

(** Given an opam filename, returns the filename of the template file *)
val template_file : Path.t -> Path.t

(** Path to the generated opam file in the build directory. *)
val build_path : build_dir:Path.Build.t -> Package.t -> Path.Build.t

val gen_rules
  :  Super_context.t Memo.t
  -> dir:Path.Build.t
  -> nearest_src_dir:Source_tree.Dir.t option
  -> src_dir:Path.Source.t
  -> Build_config.Gen_rules.t
