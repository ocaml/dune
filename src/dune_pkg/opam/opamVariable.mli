(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2017 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

(** OPAM variables with scope (global or module), used in "opam" package
    definition files in "filters" *)

type t

val compare : t -> t -> int
val equal : t -> t -> bool
val of_string : string -> t
val to_string : t -> string

type variable = t

type variable_contents =
  | B of bool
  | S of string
  | L of string list

val string_of_variable_contents : variable_contents -> string

module Full : sig
  type t

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val of_string : string -> t
  val to_string : t -> string

  module Set : sig
    include Set.S with type elt = t

    val to_list_map : (elt -> 'b) -> t -> 'b list
  end

  module Map : sig
    include Map.S with type key = t

    val of_list : (key * 'a) list -> 'a t
  end

  type scope =
    | Global
    | Self
    | Package of OpamPackage.Name.t

  val scope : t -> scope
  val variable : t -> variable
  val package : ?self:OpamPackage.Name.t -> t -> OpamPackage.Name.t option
  val create : OpamPackage.Name.t -> variable -> t
  val global : variable -> t
  val self : variable -> t
end
