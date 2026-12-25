module Oid : sig
  (** Raw 20-byte SHA-1 Git object identifier. *)
  type t

  val equal : t -> t -> bool
  val compare : t -> t -> int
  val hash : t -> int
  val of_hex : string -> t option
  val to_hex : t -> string
end

type entry_kind =
  | Blob of Oid.t
  | Tree
  | Commit of Oid.t

module Repo : sig
  (** Bare Git repository handle. Not safe for concurrent access across
      domains or threads without external synchronization. *)
  type t

  val open_ : string -> (t, string) result
  val init_bare : string -> (t, string) result
  val odb_refresh : t -> unit
  val odb_exists : t -> Oid.t -> bool
  val revparse_commit : t -> string -> Oid.t option
  val reference_create_force : t -> name:string -> target:Oid.t -> (unit, string) result

  (** Peel a commit or annotated tag object to its root tree OID. *)
  val commit_tree_id : t -> Oid.t -> (Oid.t, string) result

  (** Read a batch of blob OIDs. Returns [Error i] with the 0-based index [i]
      of the first OID that is missing or not a blob. *)
  val read_blobs : t -> Oid.t array -> (string array, int) result

  val tree_read_blob_bypath : t -> tree:Oid.t -> path:string -> string option
  val tree_entry_kind : t -> tree:Oid.t -> path:string -> entry_kind option

  (** List immediate entries under [path] as [(basename, entry_kind)] pairs. *)
  val tree_list_immediate : t -> tree:Oid.t -> path:string -> (string * entry_kind) list

  (** Recursively list blobs and submodule commit paths under [path]. Returned
      paths are relative to [tree] (prefixed by [path]). *)
  val tree_list_blobs_recursive
    :  t
    -> tree:Oid.t
    -> path:string
    -> ((string * Oid.t) list * string list, string) result

  (** Fast path for opam repositories: looks up [packages/<pkg_name>/<ver>/opam]
      without traversing [files/] subdirectories. Returns [(ver_dir_name, blob_oid)]
      pairs. *)
  val opam_package_versions
    :  t
    -> tree:Oid.t
    -> pkg_name:string
    -> ((string * Oid.t) list, string) result
end

(** Parse a Git config blob (e.g., [.gitmodules]) in memory using libgit2's
    config parser. Returns [(section, key, value)] entries in file order. *)
val parse_config_blob : string -> ((string * string * string) list, string) result

(** Materialize one or more [(dest, tree)] pairs from the repository at
    [repo_path]. Releases the OCaml runtime lock and opens a single repository
    handle for the batch, so it is safe to call concurrently from background
    threads. *)
val checkout_trees : repo_path:string -> (string * Oid.t) array -> (unit, string) result
