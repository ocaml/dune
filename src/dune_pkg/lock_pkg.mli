open Stdune

(** Add values for expanding [%{name}] for a package *)
val add_self_to_filter_env
  :  OpamPackage.t
  -> (OpamTypes.full_variable -> OpamVariable.variable_contents option)
  -> OpamTypes.full_variable
  -> OpamVariable.variable_contents option

(** Evaluate a local package's dependency formula. This is the single
    implementation shared by the solver and by validation
    ([Package_universe]), so the two cannot drift apart. The package's own
    [name] and [version] are bound as self variables and the running version
    of Dune is injected into [packages]. In addition to regular dependencies,
    keep post dependencies needed only for workspace tests or development
    setup. Dune is removed from the returned list because it is a pseudo-package
    that is not written to lockdirs. *)
val local_package_dependencies
  :  Local_package.For_solver.t
  -> solver_env:Solver_env.t
  -> packages:Package_version.t Package_name.Map.t
  -> dune_version:Package_version.t
  -> (Package_name.t list, Resolve_opam_formula.unsatisfied_formula) result

(** Like [local_package_dependencies], but also returns the package's optional
    dependencies that are present in [packages] and whose filters hold in
    [solver_env]. Version constraints of optional dependencies are not checked:
    a present optional dependency is kept even if its version does not satisfy
    them. *)
val local_package_dependencies_with_depopts
  :  Local_package.For_solver.t
  -> solver_env:Solver_env.t
  -> packages:Package_version.t Package_name.Map.t
  -> dune_version:Package_version.t
  -> (Package_name.t list, Resolve_opam_formula.unsatisfied_formula) result

(** The packages named by a local package's dependency formula and optional
    dependencies for installation. Both sets of filters are evaluated in
    [solver_env] with [with-test], [with-dev-setup] and [with-doc] disabled.
    Nothing is resolved: every branch of a disjunction is named and version
    constraints are ignored. *)
val local_package_install_dependency_names
  :  Local_package.For_solver.t
  -> solver_env:Solver_env.t
  -> Package_name.t list

(** Convert a selected opam package into one lock-directory package branch per
    solver environment. Each solver environment is paired with the packages
    selected on that platform. The caller can discard unreachable branches
    before merging the remaining platform-specific fields. *)
val opam_package_to_lock_file_pkg_branches
  :  (Solver_env.t * Package_version.t Package_name.Map.t) list
  -> Solver_stats.Updater.t
  -> OpamPackage.t
  -> pinned:bool
  -> Resolved_package.t
  -> portable_lock_dir:bool
  -> ((Solver_env.t * Lock_dir.Pkg.t) list, User_message.t) result
