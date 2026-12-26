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

open OpamParserTypes.FullPos
open OpamTypes

let file_null = ""

let pos_file filename =
  { filename = OpamFilename.to_string filename; start = -1, -1; stop = -1, -1 }
;;

let pos_null = { filename = file_null; start = -1, -1; stop = -1, -1 }
let nullify_pos pelem = { pelem; pos = pos_null }

let pos_best pos1 pos2 =
  match pos1, pos2 with
  | { filename = ""; _ }, _ -> pos2
  | _, { filename = ""; _ } -> pos1
  | { start = -1, _; _ }, _ -> pos2
  | _, { start = -1, _; _ } -> pos1
  | _, _ -> pos1
;;

let string_of_pos pos =
  let check x = if x >= 0 then string_of_int x else "-" in
  Printf.sprintf
    "%s:%s:%s-%s:%s:"
    pos.filename
    (check (fst pos.start))
    (check (snd pos.start))
    (check (fst pos.stop))
    (check (snd pos.stop))
;;

let string_of_filter_ident (pkgs, var, converter) =
  (match pkgs with
   | [] -> ""
   | pkgs ->
     String.concat
       "+"
       (List.map
          (function
            | None -> "_"
            | Some n -> OpamPackage.Name.to_string n)
          pkgs)
     ^ ":")
  ^ OpamVariable.to_string var
  ^
  match converter with
  | Some (it, ifu) -> "?" ^ it ^ ":" ^ ifu
  | None -> ""
;;

let filter_ident_of_string s =
  match Stdune.String.rsplit2 s ~on:':' with
  | None -> [], OpamVariable.of_string s, None
  | Some (p, last) ->
    let get_names s =
      Stdune.String.split s ~on:'+'
      |> List.filter (fun x -> not (Stdune.String.is_empty x))
      |> List.map (function
        | "_" -> None
        | s -> Some (OpamPackage.Name.of_string s))
    in
    (match Stdune.String.rsplit2 p ~on:'?' with
     | None -> get_names p, OpamVariable.of_string last, None
     | Some (p, val_if_true) ->
       let converter = Some (val_if_true, last) in
       (match Stdune.String.rsplit2 p ~on:':' with
        | None -> [], OpamVariable.of_string p, converter
        | Some (packages, var) ->
          get_names packages, OpamVariable.of_string var, converter))
;;

let string_of_pkg_flag = function
  | Pkgflag_LightUninstall -> "light-uninstall"
  | Pkgflag_Verbose -> "verbose"
  | Pkgflag_Plugin -> "plugin"
  | Pkgflag_Compiler -> "compiler"
  | Pkgflag_Conf -> "conf"
  | Pkgflag_AvoidVersion -> "avoid-version"
  | Pkgflag_Deprecated -> "deprecated"
  | Pkgflag_Unknown s -> s
;;

let pkg_flag_of_string = function
  | "light-uninstall" -> Pkgflag_LightUninstall
  | "verbose" -> Pkgflag_Verbose
  | "plugin" -> Pkgflag_Plugin
  | "compiler" -> Pkgflag_Compiler
  | "conf" -> Pkgflag_Conf
  | "avoid-version" -> Pkgflag_AvoidVersion
  | "deprecated" -> Pkgflag_Deprecated
  | s -> Pkgflag_Unknown s
;;
