type t

val repr : t Repr.t
val equal : t -> t -> bool
val hash : t -> int
val to_dyn : t -> Dyn.t
val close : t -> unit
val is_closed : t -> bool
val dup : t -> t
val set_nonblock : t -> unit
val set_close_on_exec : t -> unit
val clear_close_on_exec : t -> unit
val to_in_channel : t -> in_channel
val to_out_channel : t -> out_channel

(** Unsafe casts to bridge callers that still use [Unix.file_descr]. *)
val unsafe_of_unix_file_descr : Unix.file_descr -> t

val unsafe_to_unix_file_descr : t -> Unix.file_descr

(** Unsafe casts to bridge file descriptors passed through command line
    arguments. *)
val unsafe_of_int : int -> t

val unsafe_to_int : t -> int
