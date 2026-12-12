open Import
module Pkg = Dune_pkg.Lock_dir.Pkg

type t := Dune_pkg.Lock_dir.t

val get_with_path : Context_name.t -> (Path.t * t, User_message.t) result Memo.t
val get : Context_name.t -> (t, User_message.t) result Memo.t
val get_exn : Context_name.t -> t Memo.t

(** The lock dir of the tool with the given name. User error if it is a tool
    group whose lock dir is not in sync with the group. *)
val of_tool : Dune_pkg.Tool_name.t -> t Memo.t

(** [tool_group_package group] is the local package package for a tool group.

    It depends on the group's tools and on the packages it inherits from a
    context. *)
val tool_group_package : Workspace.Tool_group.t -> Dune_pkg.Local_package.t Memo.t

(** [tool_group_up_to_date gorup lockdir] is whether [lockdir] state is in sync
    with [group]. *)
val tool_group_up_to_date : Workspace.Tool_group.t -> t -> bool Memo.t

(** [tool_group_tools group] are the tools of [group] that the solver selected
    for the current platform. *)
val tool_group_tools : Workspace.Tool_group.t -> Package.Name.t list Memo.t

(** The tool groups of the workspace, including the builtins. *)
val tool_groups : unit -> Workspace.Tool_group.t list Memo.t

(** [tool_of_executable_opt exe] is the tool group and the package in it that
    provide the executable [exe], if any. *)
val tool_of_executable_opt
  :  string
  -> (Workspace.Tool_group.t * Package.Name.t) option Memo.t

(** [tool_of_executable exe] is [tool_of_executable_opt exe], but fails if no
    tool group provides [exe]. *)
val tool_of_executable : string -> (Workspace.Tool_group.t * Package.Name.t) Memo.t

val lock_dir_active : Context_name.t -> bool Memo.t

(** [dev_tools_enabled ctx] is whether [ctx] uses dev tools: when dev tool
    locking is enabled or when [ctx] uses package management. *)
val dev_tools_enabled : Context_name.t -> bool Memo.t

val get_path : Context_name.t -> Path.t option Memo.t
val context : Build_context.t

(** The default path where the lock dir will be written to manually *)
val default_source_path : Path.Source.t

(** The directory containing the lock directories of all tools. *)
val tool_external_lock_dirs_root : unit -> Path.External.t

(** The location outside the build system where the lock dir of the tool with
    the given name is written *)
val tool_external_lock_dir : Dune_pkg.Tool_name.t -> Path.External.t

(** The lock dir of the tool group providing a builtin dev tool. *)
val dev_tool_external_lock_dir : Dune_pkg.Dev_tool.t -> Path.External.t Memo.t

(** The names of the tools that can be locked and built: the builtin dev tools
    and the tool groups declared in the workspace *)
val tool_names : unit -> Dune_pkg.Tool_name.Set.t Memo.t

(** Returns the lock directories present in the given workspace. *)
val lock_dirs_of_workspace : Workspace.t -> Path.Source.Set.t Memo.t

(** Returns all packages defined in workspace projects (excluding data-only
    directories). *)
val workspace_packages : unit -> Package.t Package.Name.Map.t Memo.t

(** Evaluates [enabled_if] for each package in a project. *)
val eval_project_packages
  :  Package.t Package.Name.Map.t
  -> (Package.t * [ `Enabled | `Disabled ]) Package.Name.Map.t Memo.t

(** Returns workspace packages that are enabled and not excluded by
    [--only-packages]. *)
val visible_workspace_packages : unit -> Package.t Package.Name.Map.t Memo.t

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
