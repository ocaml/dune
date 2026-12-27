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

(** Formulas on packages, opt. with sub-formulas on versions, and conversion
    functions *)

type relop = OpamParserTypes.relop
type version_constraint = relop * OpamPackage.Version.t
type atom = Dune_lang.Package_name.t * version_constraint option

type 'a formula =
  | Empty
  | Atom of 'a
  | Block of 'a formula
  | And of 'a formula * 'a formula
  | Or of 'a formula * 'a formula

val partial_eval
  :  ('a -> [ `Formula of 'b formula | `True | `False ])
  -> 'a formula
  -> [ `Formula of 'b formula | `True | `False ]

val string_of_formula : ('a -> string) -> 'a formula -> string
val ands : 'a formula list -> 'a formula
val ors : 'a formula list -> 'a formula
val ors_to_list : 'a formula -> 'a formula list
val map : ('a -> 'b formula) -> 'a formula -> 'b formula
val map_formula : ('a formula -> 'a formula) -> 'a formula -> 'a formula
val map_up_formula : ('a formula -> 'a formula) -> 'a formula -> 'a formula
val neg : ('a -> 'a) -> 'a formula -> 'a formula
val iter : ('a -> unit) -> 'a formula -> unit
val fold_left : ('a -> 'b -> 'a) -> 'a -> 'b formula -> 'a

type version_formula = version_constraint formula

val check_version_formula : version_formula -> OpamPackage.Version.t -> bool

type t = (Dune_lang.Package_name.t * version_formula) formula

val atoms : t -> atom list
val to_cnf : t -> atom list list
val to_dnf : t -> atom list list
