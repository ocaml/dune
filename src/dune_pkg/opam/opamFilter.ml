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

open OpamFormula
module OpamPrinter = OpamPrinter.FullPos
module OpamVersionCompare = Dune_lang.OpamVersionCompare
module Var = Dune_lang.Package_variable_name

type variable_contents =
  | B of bool
  | S of string
  | L of string list

module Full_variable = struct
  type scope =
    | Global
    | Self
    | Package of Dune_lang.Package_name.t

  module T = struct
    type t =
      { scope : scope
      ; variable : Var.t
      }

    let to_string { scope; variable } =
      let prefix =
        match scope with
        | Global -> ""
        | Self -> "_:"
        | Package p -> Dune_lang.Package_name.to_string p ^ ":"
      in
      prefix ^ Var.to_string variable
    ;;

    let compare { scope; variable } fv =
      match scope, fv.scope with
      | Global, Global | Self, Self -> Var.compare variable fv.variable
      | Package n, Package m ->
        (match Dune_lang.Package_name.compare n m with
         | Eq -> Var.compare variable fv.variable
         | c -> c)
      | Global, _ | _, Self -> Gt
      | Self, _ | _, Global -> Lt
    ;;

    let to_dyn t = Dyn.string (to_string t)
  end

  include T
  include Stdune.Comparable.Make (T)
end

type env = Full_variable.t -> variable_contents option
type fident = Dune_lang.Package_name.t option list * Var.t * (string * string) option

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

let var_of_string s =
  match Var.of_string_opt s with
  | Some v -> v
  | None -> failwith "Variable name can't be empty"
;;

let filter_ident_of_string s =
  (* Handle the opam 2.2 special interpolation syntax for packages whose names
     contain '+', e.g. "%{?conf-g++:your-variable:}%". *)
  let special =
    let len = String.length s in
    if len >= 2 && s.[0] = '?' && s.[len - 1] = ':'
    then (
      match Stdune.String.lsplit2 (String.sub s 1 (len - 2)) ~on:':' with
      | Some (pkg, var) when var <> "" ->
        Some ([ Some (OpamPackage.name_of_opam_string pkg) ], var_of_string var, None)
      | _ -> None)
    else None
  in
  match special with
  | Some fident -> fident
  | None ->
    (match Stdune.String.rsplit2 s ~on:':' with
     | None -> [], var_of_string s, None
     | Some (p, last) ->
       let get_names s =
         Stdune.String.split s ~on:'+'
         |> List.filter (fun x -> not (Stdune.String.is_empty x))
         |> List.map (function
           | "_" -> None
           | s -> Some (OpamPackage.name_of_opam_string s))
       in
       (match Stdune.String.rsplit2 p ~on:'?' with
        | None -> get_names p, var_of_string last, None
        | Some (p, val_if_true) ->
          let converter = Some (val_if_true, last) in
          (match Stdune.String.rsplit2 p ~on:':' with
           | None -> [], var_of_string p, converter
           | Some (packages, var) -> get_names packages, var_of_string var, converter)))
;;

let to_string ?custom t =
  let custom ~context ~paren t =
    match custom with
    | None -> None
    | Some f -> f ~context ~paren t
  in
  let rec aux ?(context = `Or) t =
    let paren ?(cond = false) f = if cond then Printf.sprintf "(%s)" f else f in
    match custom ~context ~paren t with
    | Some str -> str
    | None ->
      (match t with
       | FBool b -> string_of_bool b
       | FString s -> Printf.sprintf "%S" s
       | FIdent (pkgs, var, converter) ->
         String.concat
           "+"
           (List.map
              (function
                | None -> "_"
                | Some p -> Dune_lang.Package_name.to_string p)
              pkgs)
         ^ (if pkgs <> [] then ":" else "")
         ^ Var.to_string var
         ^
           (match converter with
           | Some (it, ifu) -> "?" ^ it ^ ":" ^ ifu
           | None -> "")
       | FOp (e, s, f) ->
         paren
           ~cond:(context <> `Or && context <> `And)
           (Printf.sprintf
              "%s %s %s"
              (aux ~context:`Relop e)
              (OpamPrinter.relop_kind s)
              (aux ~context:`Relop f))
       | FAnd (e, f) ->
         paren
           ~cond:(context <> `Or && context <> `And)
           (Printf.sprintf "%s & %s" (aux ~context:`And e) (aux ~context:`And f))
       | FOr (e, f) ->
         paren ~cond:(context <> `Or) (Printf.sprintf "%s | %s" (aux e) (aux f))
       | FNot e ->
         paren ~cond:(context = `Relop) (Printf.sprintf "!%s" (aux ~context:`Not e))
       | FDefined e ->
         paren ~cond:(context = `Relop) (Printf.sprintf "?%s" (aux ~context:`Defined e))
       | FUndef f -> Printf.sprintf "#undefined(%s)" (aux f))
  in
  aux t
;;

let rec fold_down_left f acc filter =
  match filter with
  | FOp (l, _, r) | FAnd (l, r) | FOr (l, r) ->
    fold_down_left f (fold_down_left f (f acc filter) l) r
  | FNot x -> fold_down_left f (f acc filter) x
  | x -> f acc x
;;

let rec map_up f = function
  | FOp (l, op, r) -> f (FOp (map_up f l, op, map_up f r))
  | FAnd (l, r) -> f (FAnd (map_up f l, map_up f r))
  | FOr (l, r) -> f (FOr (map_up f l, map_up f r))
  | FNot x -> f (FNot (map_up f x))
  | FUndef x -> f (FUndef (map_up f x))
  | (FBool _ | FString _ | FIdent _ | FDefined _) as flt -> f flt
;;

let string_interp_regex =
  let open Re in
  let notclose =
    rep
      (alt [ diff notnl (set "}"); seq [ char '}'; alt [ diff notnl (set "%"); stop ] ] ])
  in
  compile
    (alt [ str "%%"; seq [ str "%{"; group (greedy notclose); opt (group (str "}%")) ] ])
;;

let escape_value =
  let rex = Re.(compile @@ set "\\\"") in
  Re.Pcre.substitute ~rex ~subst:(fun s -> "\\" ^ s)
;;

let escape_expansions = Re.replace_string Re.(compile @@ char '%') ~by:"%%"

let escape_strings =
  map_up
  @@ function
  | FString s -> FString (escape_expansions s)
  | flt -> flt
;;

let value_string ?default = function
  | FBool b -> string_of_bool b
  | FString s -> s
  | FUndef f ->
    (match default with
     | Some d -> d
     | None -> failwith ("Undefined string filter value: " ^ to_string f))
  | e -> raise (Invalid_argument ("value_string: " ^ to_string e))
;;

let value_bool ?default = function
  | FBool b -> b
  | FString "true" -> true
  | FString "false" -> false
  | FUndef f ->
    (match default with
     | Some d -> d
     | None -> failwith ("Undefined boolean filter value: " ^ to_string f))
  | e ->
    (match default with
     | Some d -> d
     | None -> raise (Invalid_argument ("value_bool: " ^ to_string e)))
;;

let desugar_fident ((packages, var, converter) as fident) =
  if packages <> [] && Var.equal var Var.enable && converter = None
  then packages, Var.installed, Some ("enable", "disable")
  else fident
;;

let resolve_ident_raw ?(no_undef_expand = false) env fident =
  let open Stdune.Option.O in
  let packages, var, converter = desugar_fident fident in
  let bool_of_value = function
    | B b -> Some b
    | S s | L [ s ] ->
      (try Some (bool_of_string s) with
       | Invalid_argument _ -> None)
    | L _ -> None
  in
  let resolve name =
    let scope : Full_variable.scope =
      match name with
      | Some n -> Package n
      | None -> Self
    in
    env { Full_variable.scope; variable = var }
  in
  let value_opt : variable_contents option =
    match packages with
    | [] -> env { Full_variable.scope = Global; variable = var }
    | [ name ] -> resolve name
    | names ->
      List.fold_left
        (fun acc name ->
           if acc = Some false
           then acc
           else (
             match resolve name with
             | Some (B true) -> acc
             | v -> v >>= bool_of_value))
        (Some true)
        names
      >>| fun b -> B b
  in
  match converter with
  | Some (iftrue, iffalse) ->
    (match value_opt >>= bool_of_value with
     | Some true -> Some (S iftrue)
     | Some false -> Some (S iffalse)
     | None -> if no_undef_expand then value_opt else Some (S iffalse))
  | None -> value_opt
;;

let resolve_ident ?no_undef_expand env fident =
  match resolve_ident_raw ?no_undef_expand env fident with
  | Some (B b) -> FBool b
  | Some (S s) -> FString s
  | Some (L l) -> FString (String.concat " " l)
  | None -> FUndef (FIdent fident)
;;

let expand_string_aux ?(partial = false) ?(escape_value = fun x -> x) ?default env text =
  let default fident =
    match default, partial with
    | None, false -> None
    | Some df, false -> Some (df fident)
    | None, true -> Some (Printf.sprintf "%%{%s}%%" fident)
    | Some df, true -> Some (Printf.sprintf "%%{%s}%%" (df fident))
  in
  let env v =
    if partial
    then (
      match env v with
      | Some (S s) -> Some (S (escape_expansions s))
      | x -> x)
    else env v
  in
  let f g =
    let str = Re.Group.get g 0 in
    if str = "%%"
    then if partial then "%%" else "%"
    else if not (Stdune.String.ends_with ~suffix:"}%" str)
    then str
    else (
      let fident = String.sub str 2 (String.length str - 4) in
      resolve_ident ~no_undef_expand:partial env (filter_ident_of_string fident)
      |> value_string ?default:(default fident)
      |> escape_value)
  in
  Re.replace string_interp_regex ~f text
;;

let expand_string = expand_string_aux ?escape_value:None

let logop1 cstr op = function
  | FUndef f -> FUndef (cstr f)
  | e ->
    (try FBool (op (value_bool e)) with
     | Invalid_argument _ -> FUndef (cstr e))
;;

let logop2 cstr op absorb e f =
  match e, f with
  | _, FBool x when x = absorb -> FBool x
  | FBool x, _ when x = absorb -> FBool x
  | FUndef x, FUndef y | FUndef x, y | x, FUndef y -> FUndef (cstr x y)
  | f, g ->
    (try FBool (op (value_bool f) (value_bool g)) with
     | Invalid_argument _ -> FUndef (cstr f g))
;;

let rec reduce_aux ?no_undef_expand ~default_str env =
  let reduce = reduce ?no_undef_expand ~default_str env in
  function
  | FUndef x -> FUndef x
  | FBool b -> FBool b
  | FString s -> FString s
  | FIdent i -> resolve_ident ?no_undef_expand env i
  | FOp (e, relop, f) ->
    (match reduce e, reduce f with
     | FUndef x, FUndef y -> FUndef (FOp (x, relop, y))
     | FUndef x, y -> FUndef (FOp (x, relop, escape_strings y))
     | x, FUndef y -> FUndef (FOp (escape_strings x, relop, y))
     | e, f ->
       FBool
         (Dune_lang.Relop.eval
            relop
            (Stdune.Ordering.of_int
               (OpamVersionCompare.compare (value_string e) (value_string f)))))
  | FAnd (e, f) -> logop2 (fun e f -> FAnd (e, f)) ( && ) false (reduce e) (reduce f)
  | FOr (e, f) -> logop2 (fun e f -> FOr (e, f)) ( || ) true (reduce e) (reduce f)
  | FNot e -> logop1 (fun e -> FNot e) not (reduce e)
  | FDefined e ->
    (match reduce e with
     | FUndef _ -> FBool false
     | _ -> FBool true)

and reduce ?no_undef_expand ?(default_str = Some (fun _ -> "")) env e =
  match reduce_aux ?no_undef_expand ~default_str env e with
  | FString s ->
    (try FString (expand_string ?default:default_str env s) with
     | Failure _ -> FUndef (FString (expand_string ~partial:true env s)))
  | e -> e
;;

let eval_to_bool ?default env e = value_bool ?default (reduce env e)
let eval_to_string ?default env e = value_string ?default (reduce env e)

let partial_eval env flt =
  match reduce ~no_undef_expand:true ~default_str:None env flt with
  | FUndef f -> f
  | f -> escape_strings f
;;

let rec of_formula atom_f = function
  | Empty -> FBool true
  | Atom at -> atom_f at
  | Block f -> of_formula atom_f f
  | And (a, b) -> FAnd (of_formula atom_f a, of_formula atom_f b)
  | Or (a, b) -> FOr (of_formula atom_f a, of_formula atom_f b)
;;

let filter_constraints ?default_version ?default env filtered_constraint =
  OpamFormula.partial_eval
    (function
      | Filter flt -> if eval_to_bool ?default env flt then `True else `False
      | Constraint (relop, v) ->
        (try
           let v = eval_to_string env v in
           `Formula (Atom (relop, OpamPackage.Version.of_string v))
         with
         | Failure _ ->
           (match default_version with
            | None -> `Formula Empty
            | Some v -> `Formula (Atom (relop, v)))))
    filtered_constraint
;;

let gen_filter_formula constraints filtered_formula =
  OpamFormula.map
    (fun (name, fc) ->
       match constraints fc with
       | `True -> Atom (name, Empty)
       | `False -> Empty
       | `Formula c -> Atom (name, c))
    filtered_formula
;;

let filter_formula ?default_version ?default env ff =
  gen_filter_formula (filter_constraints ?default_version ?default env) ff
;;

let string_of_filtered_formula =
  let string_of_constraint =
    OpamFormula.string_of_formula (function
      | Constraint (op, FString s) ->
        Printf.sprintf "%s \"%s\"" (OpamPrinter.relop_kind op) s
      | Constraint (op, (FIdent _ as v)) ->
        Printf.sprintf "%s %s" (OpamPrinter.relop_kind op) (to_string v)
      | Constraint (op, v) ->
        Printf.sprintf "%s (%s)" (OpamPrinter.relop_kind op) (to_string v)
      | Filter f -> to_string f)
  in
  OpamFormula.string_of_formula (function
    | n, Empty -> Dune_lang.Package_name.to_string n
    | n, c ->
      let paren =
        match c with
        | Atom (Constraint _) -> false
        | _ -> true
      in
      Printf.sprintf
        "%s %s%s%s"
        (Dune_lang.Package_name.to_string n)
        (if paren then "{" else "")
        (string_of_constraint c)
        (if paren then "}" else ""))
;;

let deps_var_env ~build ~post ?test ?doc ?dev_setup ?dev var =
  let get_opt = function
    | Some b -> Some (B b)
    | None -> invalid_arg "filter_deps"
  in
  match Full_variable.to_string var with
  | "build" -> Some (B build)
  | "post" -> Some (B post)
  | "with-test" -> get_opt test
  | "with-doc" -> get_opt doc
  | "with-dev-setup" -> get_opt dev_setup
  | "dev" -> get_opt dev
  | _ -> None
;;

let filter_deps ~build ~post ?test ?doc ?dev_setup ?dev ?default_version ?default deps =
  filter_formula
    ?default_version
    ?default
    (deps_var_env ~build ~post ?test ?doc ?dev_setup ?dev)
    deps
;;
