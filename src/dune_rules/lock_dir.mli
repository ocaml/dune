open Import
module Pkg = Dune_pkg.Lock_dir.Pkg

type t := Dune_pkg.Lock_dir.t

val get_with_path : Context_name.t -> (Path.t * t, User_message.t) result Memo.t
val get : Context_name.t -> (t, User_message.t) result Memo.t
val get_exn : Context_name.t -> t Memo.t
val of_tool : Dune_pkg.Tool_name.t -> t Memo.t
val lock_dir_active : Context_name.t -> bool Memo.t
val get_path : Context_name.t -> Path.t option Memo.t

(** The default filesystem location where the lock dir is going to get created *)
val default_path : Path.t

(** The default path where the lock dir will be written to manually *)
val default_source_path : Path.Source.t

(** The location outside the build system where the lock dir of the tool with
    the given name is written *)
val tool_external_lock_dir : Dune_pkg.Tool_name.t -> Path.External.t

val dev_tool_external_lock_dir : Dune_pkg.Dev_tool.t -> Path.External.t

(** The names of the tools that can be locked and built: the builtin dev tools
    and the tool groups declared in the workspace *)
val tool_names : unit -> Dune_pkg.Tool_name.Set.t Memo.t

(** Returns the path to the lock_dir that will be used to build the tool with
    the given name *)
val tool_lock_dir : Dune_pkg.Tool_name.t -> Path.t

val select_lock_dir : Workspace.Lock_dir_selection.t -> Path.Source.t Memo.t

(** Returns the lock directories present in the given workspace. *)
val lock_dirs_of_workspace : Workspace.t -> Path.Source.Set.t Memo.t

module Sys_vars : sig
  type t =
    { os : string option Memo.Lazy.t
    ; os_version : string option Memo.Lazy.t
    ; os_distribution : string option Memo.Lazy.t
    ; os_family : string option Memo.Lazy.t
    ; arch : string option Memo.Lazy.t
    ; sys_ocaml_version : string option Memo.Lazy.t
    }

  val os : t -> Dune_lang.Pform.Var.Os.t -> string option Memo.t
  val os_values : t -> Dune_lang.Pform.Var.Os.t -> Value.t list Memo.t
  val poll : t
  val solver_env : Dune_pkg.Solver_env.Variables.t Memo.t
end

val source_kind
  :  Dune_pkg.Source.t
  -> ( [ `Local of [ `Directory | `File ] * Path.Outside_build_dir.t | `Fetch ]
       , User_message.t )
       result
       Memo.t
