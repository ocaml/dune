open Stdune

(** Whether the first four bytes identify a thin or universal Mach-O image,
    including both byte orders and 32-bit and 64-bit variants. This does not
    validate the image. Short files return [false]; I/O errors are propagated. *)
val has_magic : Path.t -> bool
