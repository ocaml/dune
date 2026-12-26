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

type t = string

let compare = String.compare
let equal = String.equal
let of_string x = x
let to_string x = x

type variable = t

type variable_contents =
  | B of bool
  | S of string
  | L of string list

let string_of_variable_contents = function
  | B b -> string_of_bool b
  | S s -> s
  | L l -> String.concat " " l
;;

module Full = struct
  type scope =
    | Global
    | Self
    | Package of OpamPackage.Name.t

  type t =
    { scope : scope
    ; variable : variable
    }

  let variable t = t.variable
  let scope t = t.scope

  let package ?self t =
    match t.scope with
    | Package p -> Some p
    | Self -> self
    | Global -> None
  ;;

  let create package variable =
    let scope =
      if OpamPackage.Name.to_string package = "_" then Self else Package package
    in
    { scope; variable }
  ;;

  let global variable = { scope = Global; variable }
  let self variable = { scope = Self; variable }

  let of_string s =
    match Stdune.String.rsplit2 s ~on:':' with
    | None -> global (of_string s)
    | Some ("_", v) -> { scope = Self; variable = of_string v }
    | Some (p, v) -> create (OpamPackage.Name.of_string p) (of_string v)
  ;;

  let to_string t =
    let prefix =
      match t.scope with
      | Global -> ""
      | Self -> "_:"
      | Package p -> OpamPackage.Name.to_string p ^ ":"
    in
    prefix ^ to_string t.variable
  ;;

  let compare { scope; variable } fv =
    match scope, fv.scope with
    | Global, Global | Self, Self -> String.compare variable fv.variable
    | Package n, Package m ->
      let package = OpamPackage.Name.compare n m in
      if package <> 0 then package else String.compare variable fv.variable
    | Global, _ | _, Self -> 1
    | Self, _ | _, Global -> -1
  ;;

  let equal f g = compare f g = 0

  module O = struct
    type nonrec t = t

    let compare = compare
  end

  module Set = struct
    include Set.Make (O)

    let to_list_map f set = fold (fun x acc -> f x :: acc) set []
  end

  module Map = struct
    include Map.Make (O)

    let of_list l = List.fold_left (fun map (k, v) -> add k v map) empty l
  end
end
