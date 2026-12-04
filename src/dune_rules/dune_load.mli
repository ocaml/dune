(** Loads dune files from the workspace and query the workspace for various
    global data such as dune files, projects, pcakages.

    All the functions here are memoized. *)

open Import

(** Evaluate package availability without constructing a build context. *)
val package_enabled : Package.t -> bool Memo.t

(** The error for a package defined by two projects. *)
val duplicate_package : Package.Name.t -> Package.t -> Package.t -> 'a

val mask : unit -> Only_packages.t Memo.t
val packages : unit -> Package.t Package.Name.Map.t Memo.t
val projects : unit -> Dune_project.t list Memo.t
