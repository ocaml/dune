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

(** Functions for converting parsed opam files back to strings *)

open OpamParserTypes

val nopatch_version : string -> string
val nopatch : string -> int * int
val relop : relop -> string
val env_update_op : env_update_op -> string
val value : value -> string
val opamfile : opamfile -> string
