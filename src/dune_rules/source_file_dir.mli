open Import

type t =
  { dir : Path.Build.t
  ; path_to_root : Filename.t list
  ; files : Filename.Array.Set.t
  ; source_dir : Source_tree.Dir.t option
  ; stanzas : Stanza.t list
  }

(** Where the source of a build path of a context is: the workspace, or the
    path itself inside a mounted package. *)
val source_location : Path.Build.t -> Path.t

(** The source directory of a build directory. The mount of a package that
    isn't built by dune is no source: it is only data for its recipe. *)
val source_tree_dir : dir:Path.Build.t -> Source_tree.Dir.t option Memo.t

val source_files : dir:Path.Build.t -> Path.Build.Set.t Memo.t

(** Whether [file], a build path, is one of the [source_files] of its
    directory. This doesn't consult the rules that produce [file]. *)
val source_file_exists : Path.Build.t -> bool Memo.t
