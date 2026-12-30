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

module OpamVersionCompare = Dune_lang.OpamVersionCompare
module Package_name = Dune_lang.Package_name

module Version = struct
  type t = string

  let to_string x = x

  let of_string x =
    let len = String.length x in
    if len = 0 then failwith "Package version can't be empty";
    for i = 0 to len - 1 do
      match String.unsafe_get x i with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '+' | '.' | '~' -> ()
      | c -> failwith (Printf.sprintf "Invalid character '%c' in package version %S" c x)
    done;
    x
  ;;

  let compare a b = OpamVersionCompare.compare a b
  let repr = Stdune.Repr.string
  let to_dyn = Stdune.Repr.to_dyn repr

  module Map = Stdune.Map.Make (struct
      type nonrec t = t

      let compare a b = Stdune.Ordering.of_int (compare a b)
      let to_dyn = to_dyn
    end)
end

let name_of_opam_string x =
  match Package_name.Opam_compatible.of_string_opt x with
  | Some name -> Package_name.Opam_compatible.to_package_name name
  | None -> failwith (Printf.sprintf "Invalid package name %S" x)
;;

type t =
  { name : Package_name.t
  ; version : Version.t
  }

let create name version = { name; version }
let name t = t.name
let name_to_string t = Package_name.to_string t.name
let version t = t.version
let version_to_string t = Version.to_string t.version
let sep = '.'

let of_string_opt s =
  if Stdune.String.contains s ' ' || Stdune.String.contains s '\n'
  then None
  else (
    match Stdune.String.lsplit2 s ~on:sep with
    | None -> None
    | Some (n, v) ->
      (try Some { name = name_of_opam_string n; version = Version.of_string v } with
       | Failure _ -> None))
;;

let of_string s =
  match of_string_opt s with
  | Some x -> x
  | None -> failwith "OpamPackage.of_string"
;;

let to_string t =
  match Version.to_string t.version with
  | "" -> Package_name.to_string t.name
  | _ ->
    Printf.sprintf
      "%s%c%s"
      (Package_name.to_string t.name)
      sep
      (Version.to_string t.version)
;;

let compare nv1 nv2 =
  match Package_name.compare nv1.name nv2.name with
  | Eq -> Version.compare nv1.version nv2.version
  | Lt -> -1
  | Gt -> 1
;;

let equal nv1 nv2 = compare nv1 nv2 = 0
let hash nv = Hashtbl.hash nv

let repr =
  Stdune.Repr.record
    "opam-package"
    [ Stdune.Repr.field "name" Package_name.repr ~get:name
    ; Stdune.Repr.field "version" Version.repr ~get:version
    ]
;;

let to_dyn = Stdune.Repr.to_dyn repr

module Map = Stdune.Map.Make (struct
    type nonrec t = t

    let compare a b = Stdune.Ordering.of_int (compare a b)
    let to_dyn = to_dyn
  end)
