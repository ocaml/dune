(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2018 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

open OpamParserTypes.FullPos
open OpamTypesBase

type bad_format = pos option * string

exception Bad_version of bad_format
exception Bad_format of bad_format
exception Bad_format_list of bad_format list

let bad_format ?pos fmt = Printf.ksprintf (fun str -> raise (Bad_format (pos, str))) fmt
let bad_version ?pos fmt = Printf.ksprintf (fun str -> raise (Bad_version (pos, str))) fmt

let rec string_of_bad_format ?file e =
  match e, file with
  | Bad_version (None, msg), Some filename
  | Bad_format (None, msg), Some filename
  | Bad_version (Some { filename; start = -1, -1; stop = -1, -1 }, msg), _
  | Bad_format (Some { filename; start = -1, -1; stop = -1, -1 }, msg), _ ->
    Printf.sprintf "In %s:\n%s" filename msg
  | Bad_version (Some pos, msg), _ | Bad_format (Some pos, msg), _ ->
    Printf.sprintf "At %s:\n%s" (string_of_pos pos) msg
  | Bad_version (None, msg), None | Bad_format (None, msg), None ->
    Printf.sprintf "Input error:\n%s" msg
  | Bad_format_list bfl, _ ->
    String.concat
      "\n"
      (List.map (fun bf -> string_of_bad_format ?file (Bad_format bf)) bfl)
  | _ -> Printexc.to_string e
;;

let () =
  Printexc.register_printer (function
    | (Bad_version _ | Bad_format _ | Bad_format_list _) as e ->
      Some (string_of_bad_format ?file:None e)
    | _ -> None)
;;
