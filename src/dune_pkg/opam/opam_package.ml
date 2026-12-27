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

module Opam_version_compare = Dune_lang.Opam_version_compare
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

  let compare a b = Opam_version_compare.compare a b
  let equal v1 v2 = compare v1 v2 = 0

  module Map = struct
    include Map.Make (struct
        type nonrec t = t

        let compare = compare
      end)

    let keys map = List.rev (fold (fun k _ acc -> k :: acc) map [])
    let values map = List.rev (fold (fun _ v acc -> v :: acc) map [])
    let of_list l = List.fold_left (fun map (k, v) -> add k v map) empty l
  end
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
  | None -> failwith "Opam_package.of_string"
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

module Map = struct
  include Map.Make (struct
      type nonrec t = t

      let compare = compare
    end)

  let values map = List.rev (fold (fun _ v acc -> v :: acc) map [])
end
