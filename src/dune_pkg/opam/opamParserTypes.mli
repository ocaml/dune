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

(** Defines the types for the opam format lexer and parser *)

type relop =
  [ `Eq
  | `Neq
  | `Geq
  | `Gt
  | `Leq
  | `Lt
  ]

type logop =
  [ `And
  | `Or
  ]

type pfxop =
  [ `Not
  | `Defined
  ]

type env_update_op = Dune_lang.Action.Env_update.Op.t =
  | Eq
  | PlusEq
  | EqPlus
  | ColonEq
  | EqColon
  | EqPlusEq

module FullPos : sig
  type file_name = string

  type pos =
    { filename : file_name
    ; start : int * int
    ; stop : int * int
    }

  type 'a with_pos =
    { pelem : 'a
    ; pos : pos
    }

  type relop_kind = relop
  type relop = relop_kind with_pos
  type logop_kind = logop
  type logop = logop_kind with_pos
  type pfxop_kind = pfxop
  type pfxop = pfxop_kind with_pos
  type env_update_op_kind = env_update_op
  type env_update_op = env_update_op_kind with_pos

  type value_kind =
    | Bool of bool
    | Int of int
    | String of string
    | Relop of relop * value * value
    | Prefix_relop of relop * value
    | Logop of logop * value * value
    | Pfxop of pfxop * value
    | Ident of string
    | List of value list with_pos
    | Group of value list with_pos
    | Option of value * value list with_pos
    | Env_binding of value * env_update_op * value

  and value = value_kind with_pos

  type opamfile_section =
    { section_kind : string with_pos
    ; section_name : string with_pos option
    ; section_items : opamfile_item list with_pos
    }

  and opamfile_item_kind =
    | Section of opamfile_section
    | Variable of string with_pos * value

  and opamfile_item = opamfile_item_kind with_pos

  type opamfile =
    { file_contents : opamfile_item list
    ; file_name : file_name
    }

  val pos_null : pos
  val pos_file : file_name -> pos
  val string_of_pos : pos -> string
end
