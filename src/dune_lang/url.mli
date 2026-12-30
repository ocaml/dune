(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2019 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file src/dune_lang/opam/LICENSE.*)
(*                                                                        *)
(**************************************************************************)

open Import

type version_control =
  [ `git
  | `darcs
  | `hg
  ]

type backend =
  [ `http
  | `rsync
  | version_control
  ]

exception Parse_error of string

type t =
  { transport : string
  ; path : string
  ; hash : string option
  ; backend : backend
  }

val parse : ?backend:backend -> ?handle_suffix:bool -> string -> t
val of_string : string -> t
val to_string : t -> string
val base_url : t -> string
val basename : t -> string
val to_dyn : t -> Dyn.t
val equal : t -> t -> bool
val hash : t -> int
val decode_loc : (Loc.t * t) Decoder.t
