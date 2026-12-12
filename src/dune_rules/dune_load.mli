(** Loads dune files from the workspace and query the workspace for various
    global data such as dune files, projects, packages. *)

open Import

(** The mounted package a directory, named by its place in a context, is in
    and the rest of the directory below the package's mount. *)
val split_dir_in_context : Path.Local.t -> (Package.Name.t * Filename.t list) option

(** The mounted package a directory, named by its place in a context, is
    in. *)
val package_of_dir_in_context : Path.Local.t -> Package.Name.t option

(** The mounted package a project belongs to: its root is in the package's
    mount. Projects vendored inside a mount belong to it too. *)
val project_owner : Dune_project.t -> Package.Name.t option

(** Evaluate package availability without constructing a build context. *)
val package_enabled : Package.t -> bool Memo.t

(** Projects and directories containing dune files, relative to the context
    build directory. Workspace discovery is shared by all contexts. *)
val workspace : unit -> (Dune_project.t list * Path.Local.t list) Memo.t

val mask : unit -> Only_packages.t Memo.t
val packages : unit -> Package.t Package.Name.Map.t Memo.t
val projects : unit -> Dune_project.t list Memo.t

(** As [workspace], confined to the supplied mount. Memoized by the caller. *)
val scan_mount : Source_tree.Dir.t -> (Dune_project.t list * Path.Local.t list) Memo.t

(** The packages whose stanzas a project keeps, [None] for all of them: those
    selected on the command line in the workspace, and only its owner, when
    enabled, in a mount. Build selection is separate from admitted package
    definitions: for example, disabled packages still need their opam metadata
    generated. *)
val stanza_mask : Dune_project.t -> Package.Name.Set.t option Memo.t

(** A mounted project with only the packages of its mask. *)
val visible_project : Dune_project.t -> Dune_project.t Memo.t

val project_packages : Dune_project.t -> Package.t Package.Name.Map.t Memo.t

(** Dependency warning defaults of a project: mounted projects and vendored
    workspace projects. *)
val project_vendored_warnings : Dune_project.t -> bool Memo.t
