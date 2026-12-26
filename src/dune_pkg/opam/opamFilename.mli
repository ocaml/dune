(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2020 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

(** Typed filename manipulation: [Base], [Dir], [SubPath], and [t] *)

module Base : sig
  type t

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val of_string : string -> t
  val to_string : t -> string
end

module Dir : sig
  type t
end

type t

val raw : string -> t
val to_string : t -> string

module SubPath : sig
  type t

  val of_string : string -> t
  val to_string : t -> string
  val normalised_string : t -> string
end
