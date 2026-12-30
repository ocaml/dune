(** rules for packages built by dune *)

open Import

val package_of_artifact_path : Path.Build.t -> Package.Name.t option

(** The prefix a build path's artifacts are installed under: the locked
    package's install layout, or the workspace install directory, of the
    path's context. *)
val install_prefix : Path.Build.t -> Path.Build.t

(** The root of a project in a build context. *)
val project_output_root : Context_name.t -> Dune_project.t -> Path.Build.t

(** The root of the tree a directory, named by its place in a context, is
    loaded with: the context's build directory, or the mount of the package
    it is in. *)
val tree_root_of_dir : Context_name.t -> Path.Local.t -> Path.Build.t

(** A memo key for a package in a context. *)
module Context_and_package : Memo.Input with type t = Context_name.t * Package.Name.t

module Candidate : sig
  type t

  val artifact_root : t -> Path.Build.t

  (** Where the recipe of a package of the context's lock directory
      installs it. *)
  val install_dir : t -> Path.Build.t
end

(** A package of the context's lock directory when it is active. *)
val find_candidate : Context_name.t -> Package.Name.t -> Candidate.t option Memo.t

(** The names of the packages of the context's lock directory when it is
    active, in name order. Reading them touches no package source. *)
val locked_package_names : Context_name.t -> Package.Name.t list Memo.t

(** The dependencies of a package of the context. A workspace package has its
    selected dependencies: filters evaluated for the lock directory's platform,
    depopts only when locked, and [:with-test] dependencies as the lock
    directory was solved. It has none if the context has no lock directory. A
    locked package has its locked dependencies. Raises if the context has no
    such package. The rules of the package itself use these dependencies, for
    example to decide which binaries and libraries they see. *)
val package_dependencies : Context_name.t -> Package.Name.t -> Package.Name.t list Memo.t

(** The transitive dependencies of a package of a context with a lock
    directory, each after its own dependencies, excluding the package itself
    and [:with-test] dependencies. Raises on a cycle. *)
val package_closure : Context_name.t -> Package.Name.t -> Package.Name.t list Memo.t

(** Whether a package is locked and its closure contains [owner], the
    requester's package, or any workspace package when [owner] is [None].
    Library lookup does not scan such a package for libraries not named after
    it: scanning builds the package, and that build would need the workspace.
    Can raise the package universe's "dependencies of local package ...
    could not be satisfied" error, and errors for dependencies that are not
    enabled on the platform or are excluded by [--only-packages]. *)
val reaches_workspace
  :  Context_name.t
  -> Package.Name.t
  -> owner:Package.Name.t option
  -> bool Memo.t

(** How a package is built: by dune from the dune files of its mounted source,
    by its recipe, or not locked at all. *)
type locked =
  | Native of Candidate.t * Source_tree.Dir.t
  (** Built by dune; the tree is its mounted source. *)
  | Opaque of Candidate.t (** Built by its recipe; its source is mounted as data. *)
  | Not_locked (** Not in the context's lock directory. *)

(** Asking prepares the package's source. *)
val find_locked : Context_name.t -> Package.Name.t -> locked Memo.t

(** The root of the source tree a build directory is in: the mount of a
    package built by dune, or the build directory of the context. *)
val root_of_dir : Path.Build.t -> Path.Build.t Memo.t

(** The root of the source tree that defines a package: the build directory of
    the context for a workspace package, the mount of a locked package built
    by dune, and [None] otherwise. *)
val root_of_package : Context_name.t -> Package.Name.t -> Path.Build.t option Memo.t

(** The directory a script or rule plugin defined in [dir] runs in: [dir] in
    the workspace, or its place in the prepared source of the mounted package
    it belongs to, which is built first. *)
val exec_dir : Context_name.t -> Path.Local.t -> Path.t Memo.t

module Dependency : sig
  type t

  val lib_root : t -> Path.t
  val install_entries : t -> Path.t Install.Entry.Expanded.t list
end

val setup_rules
  :  components:string list
  -> dir:Path.Build.t
  -> Context_name.t
  -> Build_config.Gen_rules.t Memo.t

(** Rules for a locked package built by its recipe. *)
val gen_opam_package_rules
  :  Context_name.t
  -> dir:Path.Build.t
  -> Candidate.t
  -> string list
  -> Build_config.Gen_rules.t Memo.t

val lock_dir_path : Context_name.t -> Path.t option Memo.t
val lock_dir_active : Context_name.t -> bool Memo.t
val ocaml_toolchain : Context_name.t -> Ocaml_toolchain.t Action_builder.t option Memo.t

(** What a rule running a tool of the locked compiler depends on: the package
    the lock directory names as the compiler, and its dependencies. A tool may
    need other files of that installation, a launcher its runtime for instance.
    Nothing when the context has no locked compiler. *)
val compiler_dep : Context_name.t -> unit Action_builder.t

(** [compiler_dep] of the context [prog] is built in, when [prog] is installed
    by one of that context's compiler packages. *)
val compiler_tool_dep : Path.t -> unit Action_builder.t

(** [packages] with the package installing the compiler and its dependencies.
    Their binaries are visible from every directory, whatever it declares. *)
val declared_packages
  :  Context_name.t
  -> Package.Name.Selection.t
  -> Package.Name.Set.t Memo.t

(** [which ~packages context program] looks [program] up among the binaries
    installed by opaque [packages] in the lock directory, and then among those
    of the locked compiler. Native declarations are resolved by [Artifacts]
    before this fallback. The caller supplies the packages visible to the
    requester, including any explicit dependencies. Unscoped lookups skip opaque
    packages that depend on the workspace, since discovering their binaries
    would require installing workspace packages. *)
val which
  :  packages:Package.Name.Selection.t
  -> Context_name.t
  -> Filename.t
  -> Path.t option Memo.t

(** [env_for_packages ~packages context] is an env holding environment
    variables constructed from the [packages] in the lock directory. Only those
    packages are included, not their dependencies. [All] means the whole lock
    directory. Empty when the context has no lock directory. *)
val env_for_packages : packages:Package.Name.Selection.t -> Context_name.t -> Env.t Memo.t

(** [bin_paths_for_packages ~packages context] returns a list of bin
    directories of [packages] in the lock directory. [All] means the whole lock
    directory. Empty when the context has no lock directory. *)
val bin_paths_for_packages
  :  packages:Package.Name.Selection.t
  -> Context_name.t
  -> Path.t list Memo.t

(** [compiler_bin_paths context] are the bin directories of the compiler package
    of the lock directory of [context] and of the compiler packages that it
    depends on. *)
val compiler_bin_paths : Context_name.t -> Path.t list Memo.t

(** [tool_binaries name ~packages] are the binaries installed by [packages] in
    the lock directory of the tool [name], not by their dependencies. Computing
    them builds the packages. *)
val tool_binaries
  :  Dune_pkg.Tool_name.t
  -> packages:Package.Name.t list
  -> Path.t Filename.Map.t Memo.t

val exported_env : Context_name.t -> Env.t Memo.t
val project_ocamlpath : Context_name.t -> Path.t list Memo.t
val dev_tool_ocamlpath : Dune_pkg.Dev_tool.t -> Path.t list Memo.t

(** The action that builds the outputs of a locked package and its dependency
    closure. *)
val find_package : Context_name.t -> Package.Name.t -> unit Action_builder.t option Memo.t

val find_opaque
  :  Context_name.t
  -> Package.Name.t
  -> (Path.Build.t * Dependency.t Memo.t) option Memo.t

(** Resolve workspace and opaque providers, materialize their outputs through
    [Install_layout], and return the layout's standard paths with the package
    exports applied in order. *)
val materialized_env : Context_name.t -> Package.Name.Set.t -> Env.t Action_builder.t

(** When [program] belongs to a locked package that dune builds, the [bin]
    directory of an install layout holding the executables installed by that
    package and the packages it depends on. [program] runs from its build
    directory, and putting this directory on [PATH] lets it find those
    executables by name. Empty otherwise. Evaluating it builds the
    executables. *)
val native_program_bin_dirs : Path.t -> Path.t list Action_builder.t

(** Installation prefixes and owning packages from the context's lock directory. *)
val package_prefixes : Context_name.t -> (Path.Build.t * Package.Name.t) list Memo.t

(** Locked packages in the context's lock directory that transitively depend on
    at least one workspace package. *)
val workspace_dependent_packages : Context_name.t -> Package.Name.Set.t Memo.t

val resolve_installed_file
  :  loc:Loc.t
  -> context_name:Context_name.t
  -> pkg_name:Package.Name.t
  -> section:Section.t
  -> file:Path.Local.t
  -> Path.t Action_builder.t

val dev_tool_env : Dune_pkg.Dev_tool.t -> Env.t Memo.t
val all_filtered_depexts : Context_name.t -> string list Memo.t

val setup_pkg_install_alias
  :  dir:Path.Build.t
  -> Context_name.t
  -> Build_config.Gen_rules.t

(** The directory that populates the build directory, including data-only
    mounts for opaque packages and workspace sources. *)
val find_build_dir : Path.Build.t -> Source_tree.Dir.t option Memo.t
