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

(** Formulas on variables, as used in opam files build scripts *)

type variable_contents =
  | B of bool
  | S of string
  | L of string list

module Full_variable : sig
  type scope =
    | Global
    | Self
    | Package of Dune_lang.Package_name.t

  type t =
    { scope : scope
    ; variable : Dune_lang.Package_variable_name.t
    }

  val to_string : t -> string

  include Stdune.Comparable_intf.S with type key := t
end

type env = Full_variable.t -> variable_contents option

type fident =
  Dune_lang.Package_name.t option list
  * Dune_lang.Package_variable_name.t
  * (string * string) option

type t =
  | FBool of bool
  | FString of string
  | FIdent of fident
  | FOp of t * OpamFormula.relop * t
  | FAnd of t * t
  | FOr of t * t
  | FNot of t
  | FDefined of t
  | FUndef of t

type 'a filter_or_constraint =
  | Filter of t
  | Constraint of (OpamFormula.relop * 'a)

type condition = t filter_or_constraint OpamFormula.formula
type filtered_formula = (Dune_lang.Package_name.t * condition) OpamFormula.formula

val filter_ident_of_string : string -> fident

val to_string
  :  ?custom:
       (context:[> `And | `Defined | `Not | `Or | `Relop ]
        -> paren:(?cond:bool -> string -> string)
        -> t
        -> string option)
  -> t
  -> string

val fold_down_left : ('a -> t -> 'a) -> 'a -> t -> 'a
val map_up : (t -> t) -> t -> t
val string_interp_regex : Re.re
val desugar_fident : fident -> fident

val expand_string
  :  ?partial:bool
  -> ?default:(string -> string)
  -> env
  -> string
  -> string

val eval_to_bool : ?default:bool -> env -> t -> bool
val partial_eval : env -> t -> t
val of_formula : ('a -> t) -> 'a OpamFormula.formula -> t

val gen_filter_formula
  :  ('a -> [< `True | `False | `Formula of 'b OpamFormula.formula ])
  -> ('c * 'a) OpamFormula.formula
  -> ('c * 'b OpamFormula.formula) OpamFormula.formula

val string_of_filtered_formula : filtered_formula -> string

val filter_deps
  :  build:bool
  -> post:bool
  -> ?test:bool
  -> ?doc:bool
  -> ?dev_setup:bool
  -> ?dev:bool
  -> ?default_version:OpamPackage.Version.t
  -> ?default:bool
  -> filtered_formula
  -> OpamFormula.t

val escape_value : string -> string

val expand_string_aux
  :  ?partial:bool
  -> ?escape_value:(string -> string)
  -> ?default:(string -> string)
  -> env
  -> string
  -> string
