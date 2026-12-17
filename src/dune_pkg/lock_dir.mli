(** Frontend the lock directory format *)

open Import

module Pkg_info : sig
  (** Representation of the parsed package in a lock dir.

     The [dev] field configures the "dev" filter from OPAM formulae. *)
  type t =
    { name : Package_name.t
    ; version : Package_version.t
    ; dev : bool
    ; avoid : bool
    ; source : Source.t option
    ; extra_sources : (Path.Local.t * Source.t) list
    }

  val to_dyn : t -> Dyn.t
  val default_version : Package_version.t
  val variables : t -> OpamVariable.variable_contents Package_variable_name.Map.t
end

module Build_command : sig
  type t =
    | Action of Action.t
    | Dune (** pinned dune packages do not need to define a command *)

  val to_dyn : t -> Dyn.t
end

module Dependency : sig
  type t =
    { loc : Loc.t
    ; name : Package_name.t
    }

  val to_dyn : t -> Dyn.t
end

module Conditional_choice : sig
  (** A sequence of values, each conditional on an environment. *)
  type 'a t

  val empty : 'a t
  val singleton : Solver_env.Variables.t -> 'a -> 'a t

  (** Create a conditional choice with a condition covering multiple platforms.
      Used when a single solve produces a result valid for all platforms. *)
  val singleton_multi : Solver_env.Variables.t list -> 'a -> 'a t

  (** Returns the first value whose associated environment is a subset of the
      specified environment. *)
  val choose_for_platform : 'a t -> platform:Solver_env.Variables.t -> 'a option
end

module Depexts : sig
  type t =
    { external_package_names : string list
    ; enabled_if : [ `Always | `Conditional of Slang.Blang.t ]
    }
end

module Pkg : sig
  type t =
    { build_command : Build_command.t Conditional_choice.t
    ; install_command : Action.t Conditional_choice.t
    ; depends : Dependency.t list Conditional_choice.t
    ; depexts : Depexts.t list
    ; info : Pkg_info.t
    ; exported_env : String_with_vars.t Action.Env_update.t list
    ; enabled_on_platforms : Solver_env.Variables.t list
    }

  val equal : t -> t -> bool
  val hash : t -> int
  val to_dyn : t -> Dyn.t
  val files_dir : Package_name.t -> Package_version.t option -> lock_dir:Path.t -> Path.t

  (** [source_files_dir p v l] returns the path of expected files dir. Might return
      a path that does not exist. *)
  val source_files_dir
    :  Package_name.t
    -> Package_version.t option
    -> lock_dir:Path.t
    -> Path.Source.t

  (** Merge platform-specific fields from two packages. Raises a code error if
      the packages differ in non-platform-specific fields. *)
  val merge_conditionals : t -> t -> t
end

module Repositories : sig
  type t
end

module Packages : sig
  type t

  val to_pkg_list : t -> Pkg.t list

  val pkgs_on_platform_by_name
    :  t
    -> platform:Solver_env.Variables.t
    -> Pkg.t Package_name.Map.t
end

type t = private
  { version : Syntax.Version.t
  ; dependency_hash : (Loc.t * Local_package.Dependency_hash.t) option
  ; packages : Packages.t
    (** Packages supplied by locking. Dependencies may refer to packages supplied
        by the workspace, which are not repeated in this map. *)
  ; ocaml : (Loc.t * Package_name.t) option
  ; repos : Repositories.t
  ; expanded_solver_variable_bindings : Solver_stats.Expanded_variable_bindings.t
    (** Stores the solver variables that were evaluated while solving
      dependencies. Can be used to determine if a lockdir is compatible
      with a particular system. *)
  ; solved_for_platforms : Loc.t * Solver_env.Variables.t list
  }

val remove_locs : t -> t
val equal : t -> t -> bool
val to_dyn : t -> Dyn.t

(** Returns whether this lock directory uses versioned paths for package
    files directories. Portable lock directories use versioned paths to
    handle multiple versions of the same package. *)
val uses_versioned_paths : t -> bool

(** Fingerprint the non-local requirements and the supplied workspace metadata
    referenced by locked packages, across all platform branches. *)
val dependency_hash
  :  Packages.t
  -> local_packages:Local_package.For_solver.t list
  -> Local_package.Dependency_hash.t option

(** Construct a solution completing [local_packages]. Every locked dependency
    must be supplied by either the workspace or the lock directory. *)
val create_latest_version
  :  Pkg.t Package_name.Map.t
  -> local_packages:Local_package.For_solver.t list
  -> ocaml:(Loc.t * Package_name.t) option
  -> repos:Opam_repo.t list option
  -> expanded_solver_variable_bindings:Solver_stats.Expanded_variable_bindings.t
  -> solved_for_platforms:Solver_env.Variables.t list
  -> portable_lock_dir:bool
  -> t

module Metadata : Dune_sexp.Versioned_file.S with type data := unit

val metadata_filename : Filename.t

module Write_disk : sig
  type lock_dir := t
  type t

  val prepare
    :  portable_lock_dir:bool
    -> lock_dir_path:Path.t
    -> files:File_entry.t Package_version.Map.Multi.t Package_name.Map.t
    -> lock_dir
    -> t

  val commit : t -> unit
end

(** Load and validate a lock directory without workspace packages. *)
val read_disk : Path.t -> (t, User_message.t) result

(** Load with the names supplied by the workspace. Dependencies absent from
    both the workspace and the lock directory are errors. *)
val read_disk_exn : Path.t -> local_packages:_ Package_name.Map.t -> t

(** Load a lock directory without checking its dependencies. *)
val read_disk_unchecked_exn : Path.t -> t

(** Whether every dependency of a locked package is in the lock directory. *)
val self_contained : t -> bool

module Make_load (Io : sig
    include Monad.S

    val parallel_map : 'a list -> f:('a -> 'b t) -> 'b list t
    val readdir_with_kinds : Path.t -> (Filename.t * Unix.file_kind) list t
    val with_lexbuf_from_file : Path.t -> f:(Lexing.lexbuf -> 'a) -> 'a t
  end) : sig
  val load : Path.t -> (t, User_message.t) result Io.t
  val load_exn : Path.t -> t Io.t
end

(** Every dependency of a locked package must be supplied by the lock
    directory or by one of [local_packages]. *)
val check_dependencies
  :  t
  -> lock_dir_path:Path.t
  -> local_packages:_ Package_name.Map.t
  -> (unit, User_message.t) result

(** [transitive_dependency_closure t ~platform names] returns the set of package names
    making up the transitive closure of dependencies of the set [names], or
    [Error (`Missing_packages missing_packages)] if if any element of [names]
    is not found in the lockdir. [missing_packages] is a subset of [names]
    not present in the lockdir. As a package's dependencies may vary between
    platforms, a description of the current platform must also be provided. *)
val transitive_dependency_closure
  :  t
  -> platform:Solver_env.Variables.t
  -> Package_name.Set.t
  -> (Package_name.Set.t, [ `Missing_packages of Package_name.Set.t ]) result

(** Attempt to download and compute checksums for packages that have source
    archive urls but no checksum. *)
val compute_missing_checksums : t -> pinned_packages:Package_name.Set.t -> t Fiber.t

(** Returns the packages contained in the solution on the given platform. If
    the lockdir does not contain a solution compatible with the given platform
    then a [User_error] is raised. *)
val packages_on_platform
  :  t
  -> platform:Solver_env.Variables.t
  -> Pkg.t Package_name.Map.t

(** Returns the path that the lock dir would be in the source. Might return
    paths that don't exist, if the lock dir wasn't copied from there. *)
val in_source_tree : Path.t -> Path.Source.t

(** Returns a [Loc.t] which refers to the source tree lock dir path instead of
    the build dir lock dir path. *)
val loc_in_source_tree : Loc.t -> Loc.t
