open Import

val poll_solver_env_from_current_system : unit -> Dune_pkg.Solver_env.Variables.t Fiber.t

(** The variables of the solver environment for [lock_dir_path] on the current
    system, used as the current platform. *)
val solver_env_from_system_and_context
  :  lock_dir_path:Path.t
  -> Dune_pkg.Solver_env.Variables.t Fiber.t

module Version_preference : sig
  type t := Dune_pkg.Version_preference.t

  val term : Dune_pkg.Version_preference.t option Term.t
  val choose : from_arg:t option -> from_context:t option -> t
end

val repositories_of_workspace
  :  Workspace.t
  -> Dune_pkg.Pkg_workspace.Repository.t Dune_pkg.Pkg_workspace.Repository.Name.Map.t

val repositories_of_lock_dir
  :  Workspace.t
  -> lock_dir_path:Path.t
  -> (Loc.t * Dune_pkg.Pkg_workspace.Repository.Name.t) list

val find_local_packages : Dune_pkg.Local_package.t Package_name.Map.t Memo.t

module Lock_dirs_arg : sig
  type t

  (** Parse positional lock directories or [--all] and initialize Dune with
      builds forbidden. *)
  val term : (Dune_config.t * t) Term.t

  (** Select the requested lock directories, defaulting to [dune.lock].
      Raise a user error for directories not declared in the workspace. *)
  val lock_dirs_of_workspace : t -> Workspace.t -> Path.Source.t list

  val read_lock_dirs
    :  t
    -> local_packages:Package_name.Set.t
    -> (Path.Source.t * (Dune_pkg.Lock_dir.t, User_message.t) result) list Memo.t
end

(** [pp_packages lock_dir] returns a list of pretty-printed packages occurring in
    [lock_dir]. *)
val pp_packages : Dune_pkg.Lock_dir.Pkg.t list -> User_message.Style.t Pp.t

(** [error_if_pkg_management_disabled workspace] raises a user error if package
    management is explicitly disabled. This is used to guard against invalid use
    of functionality when package management should not be permitted. E.g.,
    [dune pkg lock] should not be used when package management is explicitly disabled,
    otherwise, it may create a lock directory, enabling package management. *)
val error_if_pkg_management_disabled : Workspace.t -> unit

(** [error_if_pkg_management_not_enabled workspace] raises a user error when package
    management is not enabled (even if it *could* be enabled). Commands that
    assume package management is already enabled need this stronger check, so
    that they fail cleanly and early instead of working towards an obscure
    failure when they encounter some missing resources. E.g., [dune pkg
    outdated] can only be used if package management is already enabled. *)
val error_if_pkg_management_not_enabled : Workspace.t -> unit
