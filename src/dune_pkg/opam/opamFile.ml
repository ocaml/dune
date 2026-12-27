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
open OpamFormula
open OpamFilter

type bad_format = Stdune.Loc.t option * string

exception Bad_version of bad_format
exception Bad_format of bad_format

let bad_format ?pos fmt = Printf.ksprintf (fun str -> raise (Bad_format (pos, str))) fmt
let bad_version ?pos fmt = Printf.ksprintf (fun str -> raise (Bad_version (pos, str))) fmt

let loc_of_filename filename =
  Stdune.Loc.of_lexbuf_loc (Stdune.Lexbuf.Loc.in_file ~fname:filename)
;;

let string_of_loc loc =
  let start = Stdune.Loc.start loc in
  let stop = Stdune.Loc.stop loc in
  Printf.sprintf
    "%s:%d:%d-%d:%d:"
    start.pos_fname
    start.pos_lnum
    (start.pos_cnum - start.pos_bol)
    stop.pos_lnum
    (stop.pos_cnum - stop.pos_bol)
;;

let string_of_bad_format ?file e =
  match e, file with
  | Bad_version (None, msg), Some filename | Bad_format (None, msg), Some filename ->
    Printf.sprintf "In %s:\n%s" filename msg
  | Bad_version (Some loc, msg), _ | Bad_format (Some loc, msg), _ ->
    if Stdune.Loc.is_none loc
    then Printf.sprintf "Input error:\n%s" msg
    else if Stdune.Lexbuf.Loc.is_file_only (Stdune.Loc.to_lexbuf_loc loc)
    then Printf.sprintf "In %s:\n%s" (Stdune.Loc.start loc).pos_fname msg
    else Printf.sprintf "At %s:\n%s" (string_of_loc loc) msg
  | Bad_version (None, msg), None | Bad_format (None, msg), None ->
    Printf.sprintf "Input error:\n%s" msg
  | _ -> Printexc.to_string e
;;

let () =
  Printexc.register_printer (function
    | (Bad_version _ | Bad_format _) as e -> Some (string_of_bad_format ?file:None e)
    | _ -> None)
;;

module Sys_pkg = struct
  type t = string

  let of_string s = s
  let to_string s = s

  let compare s1 s2 =
    let l1 = String.length s1
    and l2 = String.length s2 in
    let len = min l1 l2 in
    let rec aux i =
      if i < len
      then (
        let c1 = s1.[i]
        and c2 = s2.[i] in
        match Char.compare (Char.lowercase_ascii c1) (Char.lowercase_ascii c2) with
        | 0 ->
          (match Char.compare c1 c2 with
           | 0 -> aux (i + 1)
           | c -> c)
        | c -> c)
      else if l1 < l2
      then -1
      else if l1 > l2
      then 1
      else 0
    in
    aux 0
  ;;

  let equal s r = compare s r = 0

  module Set = struct
    include Set.Make (struct
        type nonrec t = t

        let compare = compare
      end)

    let to_list_map f set = fold (fun x acc -> f x :: acc) set []
  end
end

type package_flag =
  | Pkgflag_LightUninstall
  | Pkgflag_Verbose
  | Pkgflag_Plugin
  | Pkgflag_Compiler
  | Pkgflag_Conf
  | Pkgflag_AvoidVersion
  | Pkgflag_Deprecated
  | Pkgflag_Unknown of string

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

type simple_arg =
  | CString of string
  | CIdent of string

type arg = simple_arg * OpamFilter.t option
type command = arg list * OpamFilter.t option
type env_update = string * OpamParserTypes.env_update_op * string * string option

module Descr = struct
  type t = string * string

  let synopsis = fst
  let body = snd

  let full (x, y) =
    match y with
    | "" -> x ^ "\n"
    | y -> String.concat "" [ x; "\n\n"; y; "\n" ]
  ;;

  let create str =
    let head, tail =
      match Stdune.String.lsplit2 str ~on:'\n' with
      | None -> str, ""
      | Some (h, t) -> h, t
    in
    Stdune.String.trim head, Stdune.String.trim tail
  ;;

  let make ~synopsis ~body = synopsis, body
end

module URL = struct
  let back_to_forward =
    if Sys.win32
    then
      String.map (function
        | '\\' -> '/'
        | c -> c)
    else fun x -> x
  ;;

  let normalise_subpath s =
    let s = back_to_forward s in
    Option.value (Stdune.String.drop_prefix ~prefix:"./" s) ~default:s
  ;;

  type t =
    { url : Dune_lang.Url.t
    ; mirrors : Dune_lang.Url.t list
    ; checksum : Checksum.t list
    ; subpath : string option
    }

  let create ?(mirrors = []) ?(checksum = []) ?subpath url =
    { url; mirrors; checksum; subpath = Option.map normalise_subpath subpath }
  ;;

  let make ~mirrors ~checksum ~subpath url =
    { url; mirrors; checksum; subpath = Option.map normalise_subpath subpath }
  ;;

  let url t = t.url
  let mirrors t = t.mirrors
  let checksum t = t.checksum
  let subpath t = t.subpath
  let with_url url t = { t with url }
  let with_subpath subpath t = { t with subpath = Some (normalise_subpath subpath) }
end

module OPAM = struct
  module Version_compare = Dune_lang.OpamVersionCompare

  let format_version = "2.0"
  let current_version = "2.2.0"

  type t =
    { opam_version : string
    ; name : Dune_lang.Package_name.t option
    ; version : OpamPackage.Version.t option
    ; depends : OpamFilter.filtered_formula
    ; depopts : OpamFilter.filtered_formula
    ; conflicts : OpamFilter.filtered_formula
    ; conflict_class : Dune_lang.Package_name.t list
    ; available : OpamFilter.t
    ; flags : package_flag list
    ; env : env_update list
    ; build : command list
    ; run_test : command list
    ; install : command list
    ; remove : command list
    ; substs : string list
    ; patches : (string * OpamFilter.t option) list
    ; build_env : env_update list
    ; features :
        (Dune_lang.Package_variable_name.t * OpamFilter.filtered_formula * string) list
    ; extra_sources : (string * URL.t) list
    ; messages : (string * OpamFilter.t option) list
    ; post_messages : (string * OpamFilter.t option) list
    ; depexts : (Sys_pkg.Set.t * OpamFilter.t) list
    ; libraries : (string * OpamFilter.t option) list
    ; syntax : (string * OpamFilter.t option) list
    ; dev_repo : Dune_lang.Url.t option
    ; pin_depends : (OpamPackage.t * Dune_lang.Url.t) list
    ; maintainer : string list
    ; author : string list
    ; license : string list
    ; tags : string list
    ; homepage : string list
    ; doc : string list
    ; bug_reports : string list
    ; extensions : value Stdune.String.Map.t
    ; url : URL.t option
    ; descr : Descr.t option
    ; extra_files : (string * Checksum.t) list option
    ; locked : string option
    ; format_errors : (string * bad_format) list
    ; ocaml_version : (OpamFormula.relop * string) OpamFormula.formula option
    ; os : (bool * string) OpamFormula.formula
    ; deprecated_build_test : command list
    ; deprecated_build_doc : command list
    }

  let empty =
    { opam_version = format_version
    ; name = None
    ; version = None
    ; depends = OpamFormula.Empty
    ; depopts = OpamFormula.Empty
    ; conflicts = OpamFormula.Empty
    ; available = FBool true
    ; flags = []
    ; conflict_class = []
    ; env = []
    ; build = []
    ; run_test = []
    ; install = []
    ; remove = []
    ; substs = []
    ; patches = []
    ; build_env = []
    ; features = []
    ; extra_sources = []
    ; messages = []
    ; post_messages = []
    ; depexts = []
    ; libraries = []
    ; syntax = []
    ; dev_repo = None
    ; pin_depends = []
    ; maintainer = []
    ; author = []
    ; license = []
    ; tags = []
    ; homepage = []
    ; doc = []
    ; bug_reports = []
    ; extensions = Stdune.String.Map.empty
    ; url = None
    ; descr = None
    ; extra_files = None
    ; locked = None
    ; format_errors = []
    ; ocaml_version = None
    ; os = Empty
    ; deprecated_build_test = []
    ; deprecated_build_doc = []
    }
  ;;

  let create nv =
    let name = Some nv.OpamPackage.name in
    let version = Some nv.OpamPackage.version in
    { empty with name; version }
  ;;

  let check name = function
    | None -> bad_format "Field '%s:' is required" name
    | Some n -> n
  ;;

  let ext_field_prefix = "x-"
  let is_ext_field = Stdune.String.starts_with ~prefix:ext_field_prefix

  (* Getters *)

  let name (t : t) = check "name" t.name
  let version (t : t) = check "version" t.version
  let package t = OpamPackage.create (name t) (version t)
  let depends t = t.depends
  let depopts t = t.depopts
  let conflicts t = t.conflicts
  let conflict_class t = t.conflict_class
  let available t = t.available
  let flags t = t.flags
  let has_flag f t = List.mem f t.flags

  let env (t : t) =
    List.map
      (fun env ->
         match t.name, env with
         | Some name, (var, op, value, None) ->
           ( var
           , op
           , value
           , Some ("Updated by package " ^ Dune_lang.Package_name.to_string name) )
         | _, b -> b)
      t.env
  ;;

  let build t = t.build
  let install t = t.install
  let substs t = t.substs
  let patches t = t.patches
  let build_env t = t.build_env
  let extra_sources t = t.extra_sources
  let depexts t = t.depexts
  let dev_repo t = t.dev_repo
  let pin_depends t = t.pin_depends
  let author t = t.author
  let extensions t = t.extensions
  let url t = t.url
  let synopsis t = Option.map Descr.synopsis t.descr

  let get_url t =
    match url t with
    | Some u -> Some (URL.url u)
    | None -> None
  ;;

  let format_errors t = t.format_errors
  let locked t = t.locked

  (* Setters *)

  let with_name name (t : t) = { t with name = Some name }
  let with_version version (t : t) = { t with version = Some version }
  let with_depends depends t = { t with depends }
  let with_depopts depopts t = { t with depopts }
  let with_conflicts conflicts t = { t with conflicts }
  let with_conflict_class conflict_class t = { t with conflict_class }
  let with_build build t = { t with build }
  let with_install install t = { t with install }

  let with_extensions extensions t =
    if not (Stdune.String.Map.for_alli extensions ~f:(fun k _ -> is_ext_field k))
    then invalid_arg "OpamFile.OPAM.with_extensions";
    { t with extensions }
  ;;

  let with_url url t = { t with url = Some url }
  let with_format_errors format_errors t = { t with format_errors }

  let add_minimal_opam_version min_version t =
    let opam_version_var = Dune_lang.Package_variable_name.opam_version in
    if Version_compare.compare t.opam_version min_version >= 0
    then t
    else (
      let available =
        let opam_restricted =
          OpamFilter.fold_down_left
            (fun acc filter ->
               acc
               ||
               match filter with
               | FOp (FIdent ([], var, None), (Dune_lang.Relop.Eq | Gte), FString version)
               | FOp (FString version, (Dune_lang.Relop.Eq | Lte), FIdent ([], var, None))
                 ->
                 var = opam_version_var
                 && Version_compare.compare version min_version >= 0
               | _ -> false)
            false
            t.available
        in
        if opam_restricted
        then t.available
        else (
          let opam_restriction =
            FOp
              ( FIdent ([], opam_version_var, None)
              , Dune_lang.Relop.Gte
              , FString min_version )
          in
          match t.available with
          | FBool true -> opam_restriction
          | available -> FAnd (available, opam_restriction))
      in
      { t with available })
  ;;

  let flag_of_tag tag =
    match Stdune.String.drop_prefix ~prefix:"flags:" tag with
    | Some s -> Some (pkg_flag_of_string s)
    | None -> None
  ;;

  let v_1_2 = "1.2"
  let v_1_3 = "1.3"
  let v_2_1 = "2.1"

  let rec is_flat_disj = function
    | OpamFormula.Empty | OpamFormula.Atom _ -> true
    | OpamFormula.Or (a, b) -> is_flat_disj a && is_flat_disj b
    | _ -> false
  ;;

  let rec is_right_disj = function
    | OpamFormula.Empty | OpamFormula.Atom _ -> true
    | OpamFormula.Or (OpamFormula.Atom _, b) -> is_right_disj b
    | _ -> false
  ;;

  let cleanup_depopts opam_version depopts =
    if
      (opam_version != format_version && Version_compare.compare opam_version v_1_2 < 0)
      || is_right_disj depopts
    then depopts
    else (
      let rec aux acc disjunction =
        List.fold_left
          (fun acc -> function
             | OpamFormula.Atom _ as atom -> atom :: acc
             | f ->
               aux
                 acc
                 (OpamFormula.fold_left (fun acc a -> OpamFormula.Atom a :: acc) [] f))
          acc
          disjunction
      in
      OpamFormula.ors_to_list depopts |> aux [] |> List.rev |> OpamFormula.ors)
  ;;

  let cleanup_conflicts _opam_version conflicts =
    if is_flat_disj conflicts
    then conflicts
    else
      OpamFormula.map_formula
        (function
          | And (a, b) -> Or (a, b)
          | f -> f)
        conflicts
  ;;

  let cleanup_dev_repo opam_version dev_repo =
    if opam_version == format_version || Version_compare.compare opam_version v_1_3 >= 0
    then dev_repo
    else Dune_lang.Url.parse ~handle_suffix:true (Dune_lang.Url.to_string dev_repo)
  ;;

  let flags_of_tags ~init tags =
    List.fold_left
      (fun flags tag ->
         match flag_of_tag tag with
         | Some flag -> flag :: flags
         | None -> flags)
      init
      tags
  ;;

  let handle_deprecated_available t =
    let add_available available filter =
      match available with
      | FBool true -> filter
      | f -> FAnd (filter, f)
    in
    let available = t.available in
    let available =
      match t.ocaml_version with
      | None -> available
      | Some ocaml_version ->
        let var = Dune_lang.Package_variable_name.of_string "ocaml-version" in
        let mk_atom (op, v) = FOp (FIdent ([], var, None), op, FString v) in
        let filter = OpamFilter.of_formula mk_atom ocaml_version in
        add_available available filter
    in
    let available =
      match t.os with
      | Empty -> available
      | os ->
        let var = Dune_lang.Package_variable_name.os in
        let mk_atom (eq, name) =
          FOp
            ( FIdent ([], var, None)
            , (if eq then Dune_lang.Relop.Eq else Neq)
            , FString name )
        in
        let filter = OpamFilter.of_formula mk_atom os in
        add_available available filter
    in
    { t with available }
  ;;

  let handle_subpath_2_0 t =
    let subpath_xfield = "x-subpath" in
    if
      t.opam_version != format_version
      && Version_compare.compare t.opam_version format_version > 0
    then t
    else (
      match Stdune.String.Map.find t.extensions subpath_xfield with
      | Some { pelem = String subpath; _ } ->
        let url =
          match t.url with
          | Some u -> Some (URL.with_subpath subpath u)
          | None -> None
        in
        add_minimal_opam_version v_2_1 { t with url }
      | Some { pos; _ } -> bad_format ~pos "Field %s must be a string" subpath_xfield
      | None -> t)
  ;;

  let handle_locked t =
    let locked_xfield = "x-locked" in
    if
      t.opam_version != format_version
      && Version_compare.compare t.opam_version format_version > 0
    then t
    else (
      match Stdune.String.Map.find t.extensions locked_xfield with
      | Some { pelem = String locked; _ } ->
        add_minimal_opam_version v_2_1 { t with locked = Some locked }
      | Some { pos; _ } -> bad_format ~pos "Field %s must be a bool" locked_xfield
      | None -> if t.locked = None then t else { t with locked = None })
  ;;

  let check_url_subpath_ok t =
    (t.opam_version != format_version
     && Version_compare.compare t.opam_version format_version > 0)
    ||
    match t.url with
    | None -> true
    | Some u -> URL.subpath u = None
  ;;

  let url_subpath_errmsg =
    "The url.subpath field is not allowed in files with `opam-version` <= 2.0"
  ;;

  let post_parse ~filename t =
    let t =
      if t.ocaml_version = None && t.os = Empty then t else handle_deprecated_available t
    in
    if not (check_url_subpath_ok t)
    then bad_format ~pos:(loc_of_filename filename) "%s" url_subpath_errmsg;
    if Stdune.String.Map.is_empty t.extensions
    then t
    else if
      t.opam_version != format_version
      && Version_compare.compare t.opam_version format_version > 0
    then t
    else (
      let t =
        match Stdune.String.Map.find t.extensions "x-subpath" with
        | None -> t
        | Some _ -> handle_subpath_2_0 t
      in
      match Stdune.String.Map.find t.extensions "x-locked" with
      | None -> t
      | Some _ -> handle_locked t)
  ;;

  let equal o1 o2 = o1 = o2
end
