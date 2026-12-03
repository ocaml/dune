(** The evaluation of a dune file *)

open Import

(** A fully evaluated dune file *)
type t

val dir : t -> Path.Local.t
val context : t -> Context_name.t
val output_dir : t -> Path.Build.t
val stanzas : t -> Stanza.t list Memo.t
val static_stanzas : t -> Stanza.t list
val project : t -> Dune_project.t
val to_dyn : t -> Dyn.t
val find_stanzas : t -> 'a Stanza.Key.t -> 'a list Memo.t
val fold_static_stanzas : t list -> init:'acc -> f:(t -> Stanza.t -> 'acc -> 'acc) -> 'acc

(** The dune file of a build directory, if its source directory has one. Only
    this dune file is evaluated. *)
val stanzas_in_dir : Path.Build.t -> t option Memo.t

(** The dune files of the source tree of a root: a context's build directory,
    or the mount of a package built by dune. *)
val dune_files : root:Path.Build.t -> t list Memo.t

(** The projects of the source tree of a root. *)
val projects : root:Path.Build.t -> Dune_project.t list Memo.t

(** The dune files that may define a package's stanzas: the workspace's, or
    those of the package's mount. *)
val dune_files_of_package : Context_name.t -> Package.Name.t -> t list Memo.t

(** Static stanzas owned by a package, including deprecated library names,
    in traversal order. A mounted package's stanzas come from its mount. *)
val stanzas_of_package : Context_name.t -> Package.Name.t -> (t * Stanza.t) list Memo.t

(** The project of a build directory: that of the nearest directory with a
    source directory. *)
val find_project : dir:Path.Build.t -> Dune_project.t Memo.t

(** A workspace package, or the package of a mounted source. *)
val find_package : Context_name.t -> Package.Name.t -> Package.t option Memo.t

val vendored_warnings : dir:Path.Build.t -> bool Memo.t

module Memo_fold : sig
  val fold_static_stanzas
    :  t list
    -> init:'acc
    -> f:(t -> Stanza.t -> 'acc -> 'acc Memo.t)
    -> 'acc Memo.t
end
