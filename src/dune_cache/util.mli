open Stdune

module Write_result : sig
  type t =
    | Ok
    | Already_present
    | Error of exn
end

(** Write a given [content] to a temporary file in [Layout.temp_dir], make it
    read-only, and then atomically move it to a specified destination.

    If the destination already exists, return [Already_present].

    When [mode] is [Copy] on a platform or filesystem without atomic
    non-overwriting rename support, there is a small chance that atomicity is
    violated, in which case the destination is silently overwritten and the
    function returns [Ok] instead of [Already_present]. *)
val write_atomically : mode:Mode.t -> content:string -> Path.t -> Write_result.t

(** Atomically create a hard link from [src] to [dst], creating [dst]'s parent
    directory if needed. Returns [Already_present] if [dst] already exists. *)
val link_atomically : src:Path.t -> dst:Path.t -> Write_result.t

(** Atomically add an existing temporary file [src] (typically in
    [Layout.temp_dir]) to the cache at [dst], creating [dst]'s parent directory
    if needed. Always consumes or unlinks [src] before returning.

    Uses [Fpath.rename_noreplace] when supported; otherwise falls back to
    hardlinking in [Hardlink] mode or checking [Fpath.exists] before renaming in
    [Copy] mode. *)
val add_atomically : mode:Mode.t -> src:Path.t -> dst:Path.t -> Write_result.t
