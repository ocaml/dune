(**************************************************************************)
(*                                                                        *)
(*    Copyright 2019 OCamlPro                                             *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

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
