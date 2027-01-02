(** Pure gRPC over HTTP/2 wire framing and status handling. *)

module Status : sig
  type code =
    | Ok
    | Cancelled
    | Unknown
    | Invalid_argument
    | Deadline_exceeded
    | Not_found
    | Already_exists
    | Permission_denied
    | Resource_exhausted
    | Failed_precondition
    | Aborted
    | Out_of_range
    | Unimplemented
    | Internal
    | Unavailable
    | Data_loss
    | Unauthenticated
    | Other of int

  type t =
    { code : code
    ; message : string
    }

  val code_of_int : int -> code
  val int_of_code : code -> int
  val to_string : t -> string
  val is_ok : t -> bool
  val of_headers : (string * string) list -> t option
end

(** Percent-decode a [grpc-message] header value per the gRPC HTTP/2 spec. *)
val percent_decode : string -> string

(** Percent-encode a [grpc-message] header value per the gRPC HTTP/2 spec. *)
val percent_encode : string -> string

(** Encode a single uncompressed protobuf message into a 5-byte-prefixed gRPC frame. *)
val encode : string -> string

module Decoder : sig
  type t

  val create : unit -> t

  (** Feed raw HTTP/2 DATA bytes into the incremental decoder. *)
  val feed : t -> string -> unit

  (** Extract all complete messages buffered so far, in arrival order.
      Returns [Error msg] if a compressed or oversized frame is encountered. *)
  val take_messages : t -> (string list, string) result

  (** Feed [chunk] and invoke [f] on each complete message, avoiding internal
      buffering when no partial frame is buffered. Stops immediately on the
      first [Error _] from framing or [f]. *)
  val feed_iter
    :  t
    -> string
    -> f:(string -> (unit, string) result)
    -> (unit, string) result

  (** Returns [true] if there are unconsumed trailing bytes (truncated frame). *)
  val has_trailing_bytes : t -> bool
end
