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

type relop = Dune_lang.Relop.t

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

type value_kind =
  | Bool of bool
  | Int of int
  | String of string
  | Relop of relop * value * value
  | Prefix_relop of relop * value
  | Logop of logop * value * value
  | Pfxop of pfxop * value
  | Ident of string
  | List of value list
  | Group of value list
  | Option of value * value list
  | Env_binding of value * env_update_op * value

and value = value_kind with_pos

type opamfile_section =
  { section_kind : string
  ; section_name : string option
  ; section_items : opamfile_item list
  }

and opamfile_item_kind =
  | Section of opamfile_section
  | Variable of string * value

and opamfile_item = opamfile_item_kind with_pos

type opamfile =
  { file_contents : opamfile_item list
  ; file_name : file_name
  }

val pos_null : pos
val pos_file : file_name -> pos
val string_of_pos : pos -> string
