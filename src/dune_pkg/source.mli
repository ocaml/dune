open Import

type t =
  { url : Loc.t * OpamUrl.t
  ; checksum : (Loc.t * Checksum.t) option
  ; subpath : Path.Local.t option
  }

val equal : t -> t -> bool
val decode : (Path.External.t -> t) Dune_sexp.Decoder.t
val encode : t -> Dune_sexp.t
val repr : t Repr.t
val to_dyn : t -> Dyn.t
val hash : t -> int
val remove_locs : t -> t

(** Normalize checksum-verified HTTP file mirrors for comparison and hashing.
    The result is not suitable for fetching. Do not use for source archives. *)
val for_file_digest : t -> t

val compute_missing_checksum : t -> Package_name.t -> pinned:bool -> t Fiber.t
val external_copy : Loc.t * Path.External.t -> t
val subpath_of_string : loc:Loc.t -> string -> Path.Local.t option
val kind : t -> [ `Directory_or_archive of Path.External.t | `Fetch ]

(** [fetch_archive_cached (loc, url)] downloads and extract a source relying on
    caching to reduce network calls. *)
val fetch_archive_cached
  :  Loc.t * OpamUrl.t
  -> (Path.t, User_message.t option) result Fiber.t

val archive_fetch_error : OpamUrl.t -> User_message.t option -> User_message.t
