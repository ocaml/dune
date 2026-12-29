open Import
module Pkg = Dune_pkg.Lock_dir.Pkg

type t := Dune_pkg.Lock_dir.t

val get_with_path : Context_name.t -> (Path.t * t, User_message.t) result Memo.t
val get : Context_name.t -> (t, User_message.t) result Memo.t
val get_exn : Context_name.t -> t Memo.t

(** The lock dir of the tool with the given name, solving it if needed. *)
val of_tool : Dune_pkg.Tool_name.t -> t Memo.t

(** [tool_group_package group] is the local package for a tool group.

    It depends on the group's tools and on the packages it inherits from a
    context. *)
val tool_group_package : Workspace.Tool_group.t -> Dune_pkg.Local_package.t Memo.t

(** [tool_group_tools group] are the tools of [group] that the solver selected
    for the current platform. *)
val tool_group_tools : Workspace.Tool_group.t -> Package.Name.t list Memo.t

(** The tool groups of the workspace, including the builtins. *)
val tool_groups : unit -> Workspace.Tool_group.t list Memo.t

(** [find_executable groups exe] is the tool group among [groups] and the
    package in it that provide the executable [exe], if any. *)
val find_executable
  :  Workspace.Tool_group.t list
  -> string
  -> (Workspace.Tool_group.t * Package.Name.t) option

(** [tool_of_executable_opt exe] is the tool group and the package in it that
    provide the executable [exe], if any. *)
val tool_of_executable_opt
  :  string
  -> (Workspace.Tool_group.t * Package.Name.t) option Memo.t

(** [tool_of_executable exe] is [tool_of_executable_opt exe], but fails if no
    tool group provides [exe]. *)
val tool_of_executable : string -> (Workspace.Tool_group.t * Package.Name.t) Memo.t

val lock_dir_active : Context_name.t -> bool Memo.t
val get_path : Context_name.t -> Path.t option Memo.t
val context : Build_context.t

(** The default path where the lock dir will be written to manually *)
val default_source_path : Path.Source.t

(** The directory whose subdirectories are the lock directories of the tools. *)
val tool_lock_dirs_root : Path.Build.t

(** The lock directory of the tool with the given name. *)
val tool_lock_dir : Dune_pkg.Tool_name.t -> Path.Build.t

(** Whether commands and rules running the given dev tool must use the one Dune
    locks and builds, rather than the one in PATH. *)
val use_dev_tool : Dune_pkg.Dev_tool.t -> bool Memo.t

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
