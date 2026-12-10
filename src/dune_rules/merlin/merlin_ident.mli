open Import

(** Merlin identifiers allow the unique identification of a merlin file attached
    to a specific [library] or [executable] stanza. *)
type t

val for_lib : Lib_name.t -> t
val for_exe_target : Exe_target.t -> t
val lib_name : t -> Lib_name.t option
val to_string : t -> string

(** Merlin config folder name *)
val merlin_folder_name : Filename.t

(** Return the path of the merlin file for a given stanza *)
val merlin_file_path : Path.Build.t -> t -> Path.Build.t

(** Return the internal alias for writing a stanza's merlin DB entry *)
val merlin_alias : Path.Build.t -> t -> Alias.t

(** Return the internal alias for writing project/context merlin DB entries *)
val merlin_project_alias : Path.Build.t -> Compilation_mode.t -> Alias.t
