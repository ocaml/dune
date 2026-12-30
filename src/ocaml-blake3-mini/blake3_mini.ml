module Digest = struct
  (* Float-only record fields are stored unboxed. The fields contain int64 bits
     rather than floating-point values. *)
  type t =
    { first : float
    ; second : float
    }

  external equal : t -> t -> bool = "blake3_mini_digest_equal" [@@noalloc]
  external compare : t -> t -> int = "blake3_mini_digest_compare" [@@noalloc]

  let hash { first; _ } = Int64.to_int (Int64.bits_of_float first)

  let blit_to_bytes { first; second } ~dst ~dst_pos =
    Bytes.set_int64_ne dst dst_pos (Int64.bits_of_float first);
    Bytes.set_int64_ne dst (dst_pos + 8) (Int64.bits_of_float second)
  ;;

  let to_binary digest =
    let result = Bytes.create 16 in
    blit_to_bytes digest ~dst:result ~dst_pos:0;
    Bytes.unsafe_to_string result
  ;;

  let to_hex digest = Digest.to_hex (to_binary digest)

  let of_hex s =
    match Digest.from_hex s with
    | s ->
      Some
        { first = Int64.float_of_bits (String.get_int64_ne s 0)
        ; second = Int64.float_of_bits (String.get_int64_ne s 8)
        }
    | exception Invalid_argument _ -> None
  ;;
end

type t

external create : unit -> t = "blake3_mini_create"
external reset : t -> unit = "blake3_mini_reset" [@@noalloc]
external digest : t -> Digest.t = "blake3_mini_digest"

external feed_string
  :  t
  -> string
  -> pos:int
  -> len:int
  -> unit
  = "blake3_mini_feed_string"

external feed_bytes : t -> bytes -> pos:int -> len:int -> unit = "blake3_mini_feed_string"

external feed_bigstring_release_lock
  :  t
  -> (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
  -> pos:int
  -> len:int
  -> unit
  = "blake3_mini_feed_bigstring_unlock"

external string : string -> Digest.t = "blake3_mini_string"

external digest_hex_with_bool
  :  Digest.t
  -> bool
  -> Digest.t
  = "blake3_mini_digest_hex_with_bool"

external fd : Unix.file_descr -> Digest.t = "blake3_mini_fd"
external file : string -> Digest.t = "blake3_mini_file"
external file_with_size : string -> Digest.t * int = "blake3_mini_file_with_size"
