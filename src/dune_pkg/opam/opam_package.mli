(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2019 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

(** The package type (name+version, values often called "nv" in the code) *)

module Version : sig
  type t

  module Map : sig
    include Map.S with type key = t

    val keys : 'a t -> key list
    val values : 'a t -> 'a list
    val of_list : (key * 'a) list -> 'a t
  end

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val to_string : t -> string
  val of_string : string -> t
end

val name_of_opam_string : string -> Dune_lang.Package_name.t

type t = private
  { name : Dune_lang.Package_name.t
  ; version : Version.t
  }

val of_string : string -> t
val to_string : t -> string
val name : t -> Dune_lang.Package_name.t
val name_to_string : t -> string
val version : t -> Version.t
val version_to_string : t -> string
val create : Dune_lang.Package_name.t -> Version.t -> t
val compare : t -> t -> int
val equal : t -> t -> bool
val hash : t -> int

module Map : sig
  include Map.S with type key = t

  val values : 'a t -> 'a list
end
