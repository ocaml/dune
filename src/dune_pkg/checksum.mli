(**************************************************************************)
(*                                                                        *)
(*    Copyright 2016-2017 OCamlPro                                        *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

open Import

(** Stored as hexadecimal strings *)
type kind =
  [ `MD5
  | `SHA256
  | `SHA512
  ]

(** [t] represents a checksum for a file that is to be fetched or has been
    fetched already. *)
type t

include Stringlike with type t := t

val repr : t Repr.t
val pp : t -> 'a Pp.t
val equal : t -> t -> bool
val hash : t -> int
val unsafe_of_lowercase_hex : kind -> string -> t
val to_path : t -> string list
val sort : t list -> t list
val mismatch : string -> t -> t option
val compute : ?kind:kind -> string -> t
val compute_from_string : ?kind:kind -> string -> t

module Map : Map.S with type key = t
