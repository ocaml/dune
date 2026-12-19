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

val lock_dir_active : Context_name.t -> bool Memo.t

(** Load the lock directory of the context a tool group inherits from. Fails
    with an error for the user if that context has no package management. *)
val parent_lock_dir : Workspace.Tool_group.t -> context:Context_name.t -> t Memo.t

(** The packages a tool group takes from [context] as they are: the compiler,
    the [shared_packages], and what they depend on. *)
val forced_packages
  :  Workspace.Tool_group.t
  -> context:Context_name.t
  -> shared_packages:(Loc.t * Package.Name.t) list
  -> Pkg.t Package.Name.Map.t Memo.t

val get_path : Context_name.t -> Path.t option Memo.t
val context : Build_context.t

(** The default path where the lock dir will be written to manually *)
val default_source_path : Path.Source.t

(** The directory containing the lock directories of all tools. *)
val tool_external_lock_dirs_root : unit -> Path.External.t

(** The location outside the build system where the lock dir of the tool with
    the given name is written *)
val tool_external_lock_dir : Dune_pkg.Tool_name.t -> Path.External.t

val dev_tool_external_lock_dir : Dune_pkg.Dev_tool.t -> Path.External.t

(** The names of the tools that can be locked and built: the builtin dev tools
    and the tool groups declared in the workspace *)
val tool_names : unit -> Dune_pkg.Tool_name.Set.t Memo.t

(** Whether [dune tools lock] has written the group's lock dir. Untracked:
    the lock dir is written outside the build system, possibly mid-session. *)
val tool_group_locked : Workspace.Tool_group.t -> bool

(** The tool groups whose packages build in the given context. *)
val tool_groups_of_context : Context_name.t -> Workspace.Tool_group.t list Memo.t

(** [find_tool_group name] looks up the tool group called [name] in the
    workspace.

    Only call this with the name of a group that is known to exist: a missing
    group is treated as a bug in dune, not as a mistake in the user's
    workspace. *)
val find_tool_group : Dune_pkg.Tool_name.t -> Workspace.Tool_group.t Memo.t

(** [load_tool_group group] reads the lock directory of [group] as it is on
    disk, without asking whether it is still up to date.

    This is for code that only needs to know what the lock directory contains,
    such as the rules that download package sources. A group whose lock is out
    of date should not get in the way of those. To build the group's packages,
    use {!of_tool_group}, which does the check.

    The group must already be locked. *)
val load_tool_group : Workspace.Tool_group.t -> t Memo.t

(** [of_tool_group group] loads the lock directory of [group].

    Raises a user error if the group has not been locked yet. For a group
    that inherits a context, it also raises if that context has been relocked
    since: the group was solved against the old packages and must be locked
    again. *)
val of_tool_group : Workspace.Tool_group.t -> t Memo.t

(** [tool_group_status group] says whether the lock directory of [group]
    can be used, without raising when it cannot. It may be missing, or out of
    date because the context the group inherits from has been relocked since;
    in that case the name of that context is given. *)
val tool_group_status
  :  Workspace.Tool_group.t
  -> [ `Unlocked | `Stale of Context_name.t | `Valid of t ] Memo.t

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
