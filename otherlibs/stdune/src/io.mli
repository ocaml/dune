(** IO operations. *)

val close_in : in_channel -> unit

(** Close the channel even if flushing fails, preserving the flush exception. *)
val close_out : out_channel -> unit

val close_both : in_channel * out_channel -> unit
val input_lines : in_channel -> string list
val copy_channels : in_channel -> out_channel -> unit

(** Write the entire string without closing the descriptor. *)
val write_fd : Fd.t -> string -> (unit, exn) result

include Io_intf.S with type path = Path.t

(** Like [write_file_exn], but if a regular file is read-only, replace it
    atomically using its original mode instead of making it writable. *)
val overwrite_file_exn : Path.t -> string -> unit

module String_path : Io_intf.S with type path = string

(** Symlink with fallback to copy on systems that don't support it.

    [portable_symlink ~overwrite ~src ~dst] will create [dst] as a symbolic
    link pointing to [src]. On Windows, it will simply copy [src] to [dst]. *)
val portable_symlink : overwrite:bool -> src:Path.t -> dst:Path.t -> unit

(** Hardlink with fallback to copy on systems that don't support it.

    [portable_hardlink ~overwrite ~src ~dst] will create [dst] as a hard link
    pointing to [src]. In case of EMLINK or EINVAL it will simply copy [src] to
    [dst]. *)
val portable_hardlink : overwrite:bool -> src:Path.t -> dst:Path.t -> unit

val set_copy_impl : [ `Portable | `Best ] -> unit
