open Import

(** Collect all pins from all projects in the workspace. *)
val project_pins : Dune_pkg.Pin.DB.t Memo.t

(** Contains the details [solve] needs to know to generate a lock_directory.
  [solve] takes a list of [lock_dir_request] and generates a lock directory for
  all of them. *)
type lock_dir_request =
  { lock_dir : Workspace.Lock_dir.t
    (** The configuration to solve with. Its [path] is where the lock directory
        gets written. For an inheriting tool group this is the parent's
        configuration with the group's own path. *)
  ; provided : Dune_pkg.Resolved_package.t Package_name.Map.t
    (** Packages that are marked explicitly as shared packages. The solver is not allowed to choose a different one. *)
  ; parent : Dune_pkg.Lock_dir.Pkg.t Package_name.Map.t
    (** Packages from the parent context which are given as a preference to the solver. The solver can choose a different
      version if it is not able to satisfy the preferences. *)
  }

val solve
  :  Workspace.t
  -> dune_version:Dune_lang.Syntax.Version.t
  -> local_packages:Dune_pkg.Local_package.t Package_name.Map.t
  -> project_pins:Dune_pkg.Pin.DB.t
  -> solver_env_from_current_system:Dune_pkg.Solver_env.Variables.t
  -> version_preference:Dune_pkg.Version_preference.t option
  -> lock_dirs:lock_dir_request list (** The lock directories to solve. *)
  -> print_perf_stats:bool
  -> portable_lock_dir:bool
  -> unit Fiber.t

(** Command to create lock directory *)
val command : unit Cmd.t
