(**************************************************************************)
(*                                                                        *)
(*    Copyright 2019 OCamlPro                                             *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

(** System package *)

type t

val compare : t -> t -> int
val equal : t -> t -> bool
val of_string : string -> t
val to_string : t -> string

module Set : sig
  include Set.S with type elt = t

  val to_list_map : (elt -> 'b) -> t -> 'b list
end
