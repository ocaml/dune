(** Functions on paths that are represented as strings *)

(** Whether a string contains either kind of path separator. *)
val contains_path_sep : string -> bool

(** No parent directory, use [mkdir_p] if you want to create it too. *)
type mkdir_result =
  [ `Already_exists (** The directory already exists. No action was taken. *)
  | `Created (** The directory was created. *)
  | `Missing_parent_directory
  ]

val mkdir : ?perms:Permissions.Mode.t -> string -> mkdir_result

type mkdir_p_result =
  [ `Already_exists (** The directory already exists. No action was taken. *)
  | `Created (** The directory was created. *)
  ]

val dyn_of_mkdir_p_result : mkdir_p_result -> Dyn.t
val mkdir_p : ?perms:Permissions.Mode.t -> string -> mkdir_p_result

val mkdir_p_strict
  :  ?perms:Permissions.Mode.t
  -> string
  -> [ mkdir_p_result | `Not_a_dir ]

type link_error =
  [ `Not_found
  | `Already_exists
  | `Too_many_links
  | `Cross_device
  | `Unsupported
  | `Other of Unix_error.Detailed.t
  ]

(** [link ~src ~dst] creates a hardlink from [src] to [dst]. *)
val link : src:string -> dst:string -> (unit, link_error) result

val link_error_to_unix_error : src:string -> link_error -> Unix_error.Detailed.t

(** [link_exn ~src ~dst] creates a hardlink from [src] to [dst], raising
    [Unix.Unix_error] on failure. *)
val link_exn : src:string -> dst:string -> unit

type follow_symlink_error =
  | Not_a_symlink
  | Max_depth_exceeded
  | Unix_error of Unix_error.Detailed.t

(* Resolve a symbolic link recursively until its target is not a link.
   Does not resolve intermediate path components, just the last one. *)
val follow_symlink : string -> (string, follow_symlink_error) result
val unlink_exn : ?chmod:bool -> string -> unit
val unlink_no_err : string -> unit

type unlink_status =
  | Success
  | Does_not_exist
  | Is_a_directory
  | Error of exn

(** Unlink and return error, if any. *)
val unlink : ?chmod:bool -> string -> unlink_status

type rename_error =
  [ `Not_found
  | `Not_a_dir
  | `Cross_device
  | `Other of Unix_error.Detailed.t
  ]

val rename : src:string -> dst:string -> (unit, rename_error) result
val rename_error_to_unix_error : src:string -> rename_error -> Unix_error.Detailed.t
val rename_exn : string -> string -> unit

type rename_noreplace_result =
  [ `Ok
  | `Already_exists
  | `Unsupported
  ]

(** Atomically rename [src] to [dst] only if [dst] does not already exist.
    Returns [`Already_exists] if [dst] already exists, or [`Unsupported] if the
    platform or filesystem does not support atomic non-overwriting renames.
    Raises [Unix.Unix_error] for other errors (such as [ENOENT]). *)
val rename_noreplace : src:string -> dst:string -> rename_noreplace_result

val initial_cwd : string

type clear_dir_result =
  | Cleared
  | Directory_does_not_exist

(** [clear_dir t] deletes all the contents of directory [t] without removing [t]
    itself. *)
val clear_dir : ?chmod:bool -> string -> clear_dir_result

(** If the path does not exist, this function is a no-op. *)
val rm_rf : ?chmod:bool -> string -> unit

val is_root : string -> bool

val traverse
  :  dir:string
  -> init:'acc
  -> ?on_file:(dir:string -> Filename.t -> 'acc -> 'acc)
  -> ?on_dir:(dir:string -> Filename.t -> 'acc -> 'acc)
  -> ?on_other:
       [ `Ignore
       | `Raise
       | `Call of dir:string -> Filename.t -> Unix.file_kind -> 'acc -> 'acc
       ]
  -> ?on_symlink:
       [ `Ignore
       | `Resolve
       | `Raise
       | `Call of dir:string -> Filename.t -> 'acc -> 'acc * Unix.file_kind option
       ]
  -> ?enter_dir:(dir:string -> Filename.t -> bool)
  -> ?on_error:
       [ `Ignore | `Raise | `Call of dir:string -> Unix_error.Detailed.t -> 'acc -> 'acc ]
  -> ?sort_entries:bool
  -> unit
  -> 'acc

val traverse_files
  :  dir:string
  -> init:'acc
  -> f:(dir:string -> Filename.t -> 'acc -> 'acc)
  -> 'acc

(** [is_broken_simlink path] returns [true] iff [path] refers to a symlink
    whose target does not exist.  Returns false if [path] is not a symlink, or
    is a symlink whose target exists. *)
val is_broken_symlink : string -> bool

val is_directory : string -> bool
val exists : string -> bool
