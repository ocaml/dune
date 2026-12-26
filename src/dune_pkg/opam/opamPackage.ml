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

module Version = struct
  type version_style =
    | Triple (* E.g "1.2.3" *)
    | V_triple (* E.g "v1.2.3" *)

  let version_style_equal a b =
    match a, b with
    | Triple, Triple | V_triple, V_triple -> true
    | _ -> false
  ;;

  type version_small =
    { int : Int64.t
    ; style : version_style
    ; has_suffix : [ `None | `Tilde | `Some ]
    }

  type version =
    { raw : string
    ; small : version_small option
    }

  type t = version

  let to_string x = x.raw

  let rev_concat_map t ~f =
    let rec aux f acc = function
      | [] -> acc
      | x :: l ->
        let xs = f x in
        aux f (List.rev_append xs acc) l
    in
    aux f [] t
  ;;

  let concat_map t ~f = List.rev (rev_concat_map t ~f)

  let small_of_string s =
    let parts =
      String.split_on_char '+' s
      |> concat_map ~f:(String.split_on_char '~')
      |> concat_map ~f:(String.split_on_char '-')
    in
    let has_suffix =
      match parts with
      | [] -> `None
      | [ "~" ] -> `Tilde
      | _ :: _ -> `Some
    in
    match String.split_on_char '.' (List.nth parts 0) with
    | [] -> None
    | major :: rest ->
      let style, major =
        if String.length major > 0 && major.[0] = 'v'
        then V_triple, String.sub major 1 (String.length major - 1)
        else Triple, major
      in
      let major_opt = int_of_string_opt major in
      let minor_opt, patch_opt =
        match rest with
        | [] -> Some 0, Some 0
        | minor :: rest ->
          let minor_opt = int_of_string_opt minor in
          let patch_opt =
            match rest with
            | [] -> Some 0
            | [ patch ] -> int_of_string_opt patch
            | _ -> None
          in
          minor_opt, patch_opt
      in
      (match major_opt, minor_opt, patch_opt with
       | Some major, Some minor, Some patch ->
         let max = (2 lsl 15) - 1 in
         if major <= max && minor <= max && patch <= max
         then (
           let int =
             Int64.shift_left (Int64.of_int major) 32
             |> Int64.logor (Int64.shift_left (Int64.of_int minor) 16)
             |> Int64.logor (Int64.of_int patch)
           in
           Some { style; int; has_suffix })
         else None
       | _ -> None)
  ;;

  let of_string x =
    let len = String.length x in
    if len = 0 then failwith "Package version can't be empty";
    for i = 0 to len - 1 do
      match String.unsafe_get x i with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '+' | '.' | '~' -> ()
      | c -> failwith (Printf.sprintf "Invalid character '%c' in package version %S" c x)
    done;
    { raw = x; small = small_of_string x }
  ;;

  let small_compare a b =
    if version_style_equal a.style b.style
    then (
      let c = Int64.compare a.int b.int in
      if c = 0
      then (
        match a.has_suffix, b.has_suffix with
        | `Tilde, `Tilde | `None, `None -> Some 0
        | `Tilde, `None -> Some (-1)
        | `None, `Tilde -> Some 1
        | _, _ -> None)
      else Some c)
    else None
  ;;

  let compare a b =
    match a.small, b.small with
    | Some small_a, Some small_b ->
      (match small_compare small_a small_b with
       | Some c -> c
       | None -> OpamVersionCompare.compare a.raw b.raw)
    | _ -> OpamVersionCompare.compare a.raw b.raw
  ;;

  let equal v1 v2 = compare v1 v2 = 0

  module O = struct
    type t = version

    let compare = compare
  end

  module Set = Set.Make (O)

  module Map = struct
    include Map.Make (O)

    let keys map = List.rev (fold (fun k _ acc -> k :: acc) map [])
    let values map = List.rev (fold (fun _ v acc -> v :: acc) map [])
    let of_list l = List.fold_left (fun map (k, v) -> add k v map) empty l
  end
end

module Name = struct
  type t = string

  let to_string x = x

  let of_string x =
    let len = String.length x in
    let has_letter = ref false in
    let i = ref 0 in
    while !i < len do
      match String.unsafe_get x !i with
      | 'a' .. 'z' | 'A' .. 'Z' ->
        has_letter := true;
        incr i
      | '0' .. '9' | '-' | '_' | '+' -> incr i
      | _ -> failwith (Printf.sprintf "Invalid character in package name %S" x)
    done;
    if not !has_letter
    then failwith (Printf.sprintf "Package name %S should contain at least one letter" x);
    x
  ;;

  let unsafe_of_string x = x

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

  let equal n1 n2 = compare n1 n2 = 0

  module O = struct
    type t = string

    let compare = compare
  end

  module Set = Set.Make (O)

  module Map = struct
    include Map.Make (O)

    let values map = List.rev (fold (fun _ v acc -> v :: acc) map [])
  end
end

type t =
  { name : Name.t
  ; version : Version.t
  }

let create name version = { name; version }
let name t = t.name
let name_to_string t = Name.to_string t.name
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
      (try Some { name = Name.of_string n; version = Version.of_string v } with
       | Failure _ -> None))
;;

let of_string s =
  match of_string_opt s with
  | Some x -> x
  | None -> failwith "OpamPackage.of_string"
;;

let to_string t =
  match Version.to_string t.version with
  | "" -> Name.to_string t.name
  | _ -> Printf.sprintf "%s%c%s" (Name.to_string t.name) sep (Version.to_string t.version)
;;

let compare nv1 nv2 =
  match Name.compare nv1.name nv2.name with
  | 0 -> Version.compare nv1.version nv2.version
  | i -> i
;;

let equal nv1 nv2 = compare nv1 nv2 = 0
let hash nv = Hashtbl.hash nv

module O = struct
  type tmp = t
  type t = tmp

  let compare p1 p2 =
    let r = Name.compare p1.name p2.name in
    if r = 0 then Version.compare p1.version p2.version else r
  ;;
end

module Set = Set.Make (O)

module Map = struct
  include Map.Make (O)

  let values map = List.rev (fold (fun _ v acc -> v :: acc) map [])
end
