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

    When the [mode] is set to [Copy], there is a small chance that atomicity is
    violated, in which case the destination is silently overwritten and the
    function returns [Ok] instead of [Already_present]. *)
val write_atomically : mode:Mode.t -> content:string -> Path.t -> Write_result.t

(** Atomically add an existing file [src] (typically a temporary file in
    [Layout.temp_dir]) to the cache at [dst], creating [dst]'s parent directory
    if needed.

    - In [Hardlink] mode, if [dst] already exists, return [Already_present].
      Otherwise, create a hard link [dst] pointing to [src].

    - In [Copy] mode, if [dst] already exists, return [Already_present].
      Otherwise, rename [src] to [dst]. If [dst] is created between the
      existence check and renaming, [dst] is silently overwritten. *)
val add_atomically : mode:Mode.t -> src:Path.t -> dst:Path.t -> Write_result.t
