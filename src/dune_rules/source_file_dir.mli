open Import

type t =
  { dir : Path.Build.t
  ; path_to_root : Filename.t list
  ; files : Filename.Array.Set.t
  ; source_dir : Source_tree.Dir.t option
  ; stanzas : Stanza.t list
  }

val source_location : Path.Build.t -> Path.t
val source_tree_dir : dir:Path.Build.t -> Source_tree.Dir.t option Memo.t

(** [source_files ~dir] lists only source files in [dir], not generated files. *)
val source_files : dir:Path.Build.t -> Path.Build.Set.t Memo.t

(** [source_file_exists file] checks only source files, not generated files. *)
val source_file_exists : Path.Build.t -> bool Memo.t
