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

open OpamParserTypes

let nopatch v =
  let s =
    try
      let i = String.index v '.' in
      let i = String.index_from v (i + 1) '.' in
      String.sub v 0 i
    with
    | Not_found ->
      let rec f i =
        if i >= String.length v
        then v
        else (
          match String.get v i with
          | '0' .. '9' | '.' -> f (i + 1)
          | _ -> String.sub v 0 i)
      in
      f 0
  in
  try Scanf.sscanf s "%u.%u%!" (fun maj min -> maj, min) with
  | Scanf.Scan_failure _ | Failure _ | End_of_file ->
    (try Scanf.sscanf s "%u%!" (fun maj -> maj, 0) with
     | Scanf.Scan_failure _ | Failure _ | End_of_file -> 0, 0)
;;

let relop : Dune_lang.Relop.t -> string = function
  | Eq -> "="
  | Neq -> "!="
  | Gte -> ">="
  | Gt -> ">"
  | Lte -> "<="
  | Lt -> "<"
;;

let logop = function
  | `And -> "&"
  | `Or -> "|"
;;

let pfxop = function
  | `Not -> "!"
  | `Defined -> "?"
;;

let env_update_op = function
  | Eq -> "="
  | PlusEq -> "+="
  | EqPlus -> "=+"
  | EqPlusEq -> "=+="
  | ColonEq -> ":="
  | EqColon -> "=:"
;;

let escape_string ?(triple = false) s =
  let len = String.length s in
  let buf = Buffer.create (len * 2) in
  for i = 0 to len - 1 do
    let c = s.[i] in
    (match c with
     | '"'
       when (not triple)
            || (i < len - 2 && s.[i + 1] = '"' && s.[i + 2] = '"')
            || i = len - 1 -> Buffer.add_char buf '\\'
     | '\\' -> Buffer.add_char buf '\\'
     | _ -> ());
    Buffer.add_char buf c
  done;
  Buffer.contents buf
;;

module FullPos = struct
  open OpamParserTypes.FullPos

  let valid_opamfile_contents = function
    | { pelem = Variable ({ pelem = "opam-version"; _ }, { pelem = String ver; _ }); _ }
      :: items
      when nopatch ver >= (2, 1) ->
      let opam_version_field = function
        | { pelem = Variable ({ pelem = "opam-version"; _ }, _); _ } -> true
        | _ -> false
      in
      not (List.exists opam_version_field items)
    | _ :: items ->
      let greater_2_0_opam_version_field = function
        | { pelem = Variable ({ pelem = "opam-version"; _ }, { pelem = String ver; _ })
          ; _
          }
          when nopatch ver >= (2, 1) -> true
        | _ -> false
      in
      not (List.exists greater_2_0_opam_version_field items)
    | [] -> true
  ;;

  let relop_kind = relop
  let relop r = relop_kind r.pelem
  let logop r = logop r.pelem
  let pfxop r = pfxop r.pelem
  let env_update_op_kind = env_update_op
  let env_update_op r = env_update_op_kind r.pelem

  let rec format_value fmt v =
    match v.pelem with
    | Relop (op, l, r) ->
      Format.fprintf fmt "@[<h>%a %s@ %a@]" format_value l (relop op) format_value r
    | Logop (op, l, r) ->
      Format.fprintf fmt "@[<hv>%a %s@ %a@]" format_value l (logop op) format_value r
    | Pfxop (op, r) -> Format.fprintf fmt "@[<h>%s%a@]" (pfxop op) format_value r
    | Prefix_relop (op, r) -> Format.fprintf fmt "@[<h>%s@ %a@]" (relop op) format_value r
    | Ident s -> Format.fprintf fmt "%s" s
    | Int i -> Format.fprintf fmt "%d" i
    | Bool b -> Format.fprintf fmt "%b" b
    | String s ->
      if String.contains s '\n'
      then Format.fprintf fmt "\"\"\"\n%s\"\"\"" (escape_string ~triple:true s)
      else Format.fprintf fmt "\"%s\"" (escape_string s)
    | List l -> Format.fprintf fmt "@[<hv>[@;<0 2>@[<hv>%a@]@,]@]" format_values l.pelem
    | Group g -> Format.fprintf fmt "@[<hv>(%a)@]" format_values g.pelem
    | Option (v, l) ->
      Format.fprintf
        fmt
        "@[<hov 2>%a@ {@[<hv>%a@]}@]"
        format_value
        v
        format_values
        l.pelem
    | Env_binding (id, op, v) ->
      Format.fprintf
        fmt
        "@[<h>%a %s@ %a@]"
        format_value
        id
        (env_update_op op)
        format_value
        v

  and format_values fmt = function
    | [] -> ()
    | [ v ] -> format_value fmt v
    | v :: r ->
      format_value fmt v;
      Format.pp_print_space fmt ();
      format_values fmt r
  ;;

  let value v =
    format_value Format.str_formatter v;
    Format.flush_str_formatter ()
  ;;

  let format_sstring fmt s = Format.fprintf fmt "%s" s.pelem

  let rec format_item fmt i =
    match i.pelem with
    | Variable (_, { pelem = List { pelem = []; _ }; _ }) -> ()
    | Variable
        (_, { pelem = List { pelem = [ { pelem = List { pelem = []; _ }; _ } ]; _ }; _ })
      -> ()
    | Variable (i, { pelem = List { pelem = l; _ }; _ }) ->
      if
        List.exists
          (fun v ->
             match v.pelem with
             | List _ | Option (_, { pelem = _ :: _; _ }) -> true
             | _ -> false)
          l
      then
        Format.fprintf
          fmt
          "@[<v>%a: [@;<0 2>@[<v>%a@]@,]@]"
          format_sstring
          i
          format_values
          l
      else
        Format.fprintf
          fmt
          "@[<hv>%a: [@;<0 2>@[<hv>%a@]@,]@]"
          format_sstring
          i
          format_values
          l
    | Variable (i, ({ pelem = String s; _ } as v)) when String.contains s '\n' ->
      Format.fprintf fmt "@[<hov 0>%a: %a@]" format_sstring i format_value v
    | Variable (i, v) ->
      Format.fprintf fmt "@[<hov 2>%a:@ %a@]" format_sstring i format_value v
    | Section s ->
      Format.fprintf
        fmt
        "@[<v 0>%a %s{@;<0 2>@[<v>%a@]@,}@]"
        format_sstring
        s.section_kind
        (match s.section_name with
         | Some s -> Printf.sprintf "\"%s\" " (escape_string s.pelem)
         | None -> "")
        format_items
        s.section_items.pelem

  and format_items fmt is =
    Format.pp_open_vbox fmt 0;
    (match is with
     | [] -> ()
     | i :: r ->
       format_item fmt i;
       List.iter
         (fun i ->
            Format.pp_print_cut fmt ();
            format_item fmt i)
         r);
    Format.pp_close_box fmt ()
  ;;

  let items l =
    if not (valid_opamfile_contents l) then invalid_arg "OpamPrinter.FullPos.items";
    format_items Format.str_formatter l;
    Format.flush_str_formatter ()
  ;;

  let opamfile f = items f.file_contents
end
