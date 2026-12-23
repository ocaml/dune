open Import

type checked =
  | In_build_dir of (Context.t * Path.Source.t)
  | In_private_context of Path.Build.t
  | In_install_dir of (Context.t * Path.Source.t)
  | In_source_dir of Path.Source.t
  | External of Path.External.t

val find_in_path_exn : string -> Path.t
val check_path : Context.t list -> Path.t -> checked
val restore_cwd_and_execve : Workspace_root.t -> string -> string list -> Env.t -> 'a

(** The build progress displayed in the status line. *)
val progress_status
  :  complete:int
  -> remaining:int
  -> failed:int
  -> running_jobs:int
  -> string

val setup : unit -> Dune_rules.Main.build_system Memo.t
val dune_lang_of_sexp : Sexp.t -> Dune_lang.t
