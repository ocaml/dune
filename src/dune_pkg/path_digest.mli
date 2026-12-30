open Import

(** Digest the contents of a file or, recursively, of a directory. Symlinks are
    followed, so the digest changes whenever something that can be read through
    the path changes.

    Raises [User_error] if the path does not exist, cannot be read, or contains
    an unexpected kind of file (e.g., socket, FIFO). *)
val digest : Path.t -> Dune_digest.t
