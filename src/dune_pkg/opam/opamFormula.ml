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

type relop = Dune_lang.Relop.t
type version_constraint = relop * OpamPackage.Version.t
type atom = Dune_lang.Package_name.t * version_constraint option

type 'a formula =
  | Empty
  | Atom of 'a
  | Block of 'a formula
  | And of 'a formula * 'a formula
  | Or of 'a formula * 'a formula

let make_and a b =
  match a, b with
  | Empty, r | r, Empty -> r
  | a, b -> And (a, b)
;;

let make_or a b =
  match a, b with
  | Empty, r | r, Empty -> r
  | a, b -> Or (a, b)
;;

let string_of_formula string_of_a f =
  let rec aux ?(in_and = false) f =
    let paren_if ?(cond = false) s = if cond then Printf.sprintf "(%s)" s else s in
    match f with
    | Empty -> "[]"
    | Atom a -> paren_if (string_of_a a)
    | Block x -> Printf.sprintf "(%s)" (aux x)
    | And (x, y) ->
      paren_if (Printf.sprintf "%s & %s" (aux ~in_and:true x) (aux ~in_and:true y))
    | Or (x, y) -> paren_if ~cond:in_and (Printf.sprintf "%s | %s" (aux x) (aux y))
  in
  aux f
;;

let rec map f = function
  | Empty -> Empty
  | Atom x -> f x
  | And (x, y) -> make_and (map f x) (map f y)
  | Or (x, y) -> make_or (map f x) (map f y)
  | Block x ->
    (match map f x with
     | Empty -> Empty
     | x -> Block x)
;;

let rec map_formula f t =
  let t = f t in
  match t with
  | Block x -> Block (map_formula f x)
  | And (x, y) -> make_and (map_formula f x) (map_formula f y)
  | Or (x, y) -> make_or (map_formula f x) (map_formula f y)
  | x -> x
;;

let rec map_up_formula f t =
  let t =
    match t with
    | Block x -> f (Block (map_up_formula f x))
    | And (x, y) -> f (make_and (map_up_formula f x) (map_up_formula f y))
    | Or (x, y) -> f (make_or (map_up_formula f x) (map_up_formula f y))
    | Atom x -> f (Atom x)
    | Empty -> Empty
  in
  f t
;;

let neg neg_atom =
  map_formula (function
    | And (x, y) -> Or (x, y)
    | Or (x, y) -> And (x, y)
    | Atom x -> Atom (neg_atom x)
    | x -> x)
;;

let rec iter f = function
  | Empty -> ()
  | Atom x -> f x
  | Block x -> iter f x
  | And (x, y) ->
    iter f x;
    iter f y
  | Or (x, y) ->
    iter f x;
    iter f y
;;

let rec fold_left f i = function
  | Empty -> i
  | Atom x -> f i x
  | Block x -> fold_left f i x
  | And (x, y) -> fold_left f (fold_left f i x) y
  | Or (x, y) -> fold_left f (fold_left f i x) y
;;

let rec fold_right f i = function
  | Empty -> i
  | Atom x -> f i x
  | Block x -> fold_right f i x
  | And (x, y) -> fold_right f (fold_right f i y) x
  | Or (x, y) -> fold_right f (fold_right f i y) x
;;

type version_formula = version_constraint formula
type t = (Dune_lang.Package_name.t * version_formula) formula

let rec eval atom = function
  | Empty -> true
  | Atom x -> atom x
  | Block x -> eval atom x
  | And (x, y) -> eval atom x && eval atom y
  | Or (x, y) -> eval atom x || eval atom y
;;

let rec partial_eval atom = function
  | Empty -> `Formula Empty
  | Atom x -> atom x
  | And (x, y) ->
    (match partial_eval atom x, partial_eval atom y with
     | `False, _ | _, `False -> `False
     | `True, f | f, `True -> f
     | `Formula x, `Formula y -> `Formula (And (x, y)))
  | Or (x, y) ->
    (match partial_eval atom x, partial_eval atom y with
     | `True, _ | _, `True -> `True
     | `False, f | f, `False -> f
     | `Formula x, `Formula y -> `Formula (Or (x, y)))
  | Block x -> partial_eval atom x
;;

let eval_relop relop v1 v2 =
  Dune_lang.Relop.eval relop (Stdune.Ordering.of_int (OpamPackage.Version.compare v1 v2))
;;

let check_version_formula f v = eval (fun (relop, vref) -> eval_relop relop v vref) f

let to_atom_formula (t : t) : atom formula =
  map
    (fun (x, c) ->
       match c with
       | Empty -> Atom (x, None)
       | cs -> map (fun c -> Atom (x, Some c)) cs)
    t
;;

let ands l = List.fold_left make_and Empty l
let ors l = List.fold_left make_or Empty l

let rec ors_to_list = function
  | Empty -> []
  | Or (e, f) -> List.rev_append (rev_ors_to_list e) (ors_to_list f)
  | Block f -> ors_to_list f
  | x -> [ x ]

and rev_ors_to_list = function
  | Empty -> []
  | Or (e, f) -> List.rev_append (ors_to_list f) (rev_ors_to_list e)
  | Block f -> rev_ors_to_list f
  | x -> [ x ]
;;

let atoms t = fold_right (fun accu x -> x :: accu) [] (to_atom_formula t)
