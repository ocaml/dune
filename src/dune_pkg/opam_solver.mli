open Import

module Solver_result : sig
  type t =
    { lock_dir : Lock_dir.t
    ; files : File_entry.t Package_version.Map.Multi.t Package_name.Map.t
    ; pinned_packages : Package_name.Set.t
    ; num_expanded_packages : int
    }
end

(** Derive the solver's base environment and platform overlays. Portable lock
    directories unset platform-specific variables from the base and solve the
    requested platforms; non-portable lock directories use one empty overlay. *)
val base_solver_env_and_platforms
  :  Solver_env.t
  -> solve_for_platforms:Solver_env.Variables.t list
  -> portable_lock_dir:bool
  -> Solver_env.t * Solver_env.Variables.t list

val solve_lock_dir
  :  Solver_env.t
  -> platform_overlays:Solver_env.Variables.t list
       (** [platform_overlays] must be non-empty and contain pairwise-distinct
           entries. *)
  -> Version_preference.t
  -> Opam_repo.t list
  -> local_packages:Local_package.For_solver.t Package_name.Map.t
  -> pins:Resolved_package.t Package_name.Map.t
  -> provided_packages:Resolved_package.t Package_name.Map.t
       (** Pinned packages that live outside this lock directory, such as
           packages already locked by a parent context. They fix versions
           during the solve but are never written to the lock directory, and
           locked packages may depend on them. Dune itself is always treated
           this way. *)
  -> parent_packages:Lock_dir.Pkg.t Package_name.Map.t
       (** Packages locked by a parent context on the current platform. Their
           versions are tried first during a solve; packages that end up
           identical to parent's packages are not written to the lock
           directory. Empty when there's no parent. *)
  -> constraints:Dune_lang.Package_dependency.t list
  -> selected_depopts:Package_name.t list
  -> portable_lock_dir:bool
       (** XXX(steve): Indicates that the solver should generate portable
           lockdirs. We try to avoid having the solver behave differently
           depending on whether we are generating portable lockdirs but
           allowing minor changes in what information is stored in the lockdir
           depending on this argument can greatly simplify the logic for
           handling both portable and non-portable lockdirs with the same code.
           Once portable lockdirs are enabled unconditionally, remove this
           argument. *)
  -> ( Solver_result.t
       , [ `Solve_error of User_message.Style.t Pp.t | `Manifest_error of User_message.t ]
       )
       result
       Fiber.t
