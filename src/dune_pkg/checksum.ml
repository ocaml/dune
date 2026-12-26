(**************************************************************************)
(*                                                                        *)
(*    Copyright 2016-2019 OCamlPro                                        *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

open Import

type kind =
  [ `MD5
  | `SHA256
  | `SHA512
  ]

let default_kind = `MD5

type t = kind * string

(* Order by hash strength: MD5 < SHA256 < SHA512 *)
let compare_kind k l =
  match k, l with
  | `SHA512, `SHA512 | `SHA256, `SHA256 | `MD5, `MD5 -> Ordering.Eq
  | `MD5, _ | _, `SHA512 -> Lt
  | `SHA512, _ | _, `MD5 -> Gt
;;

let compare (k, h) (l, i) =
  match compare_kind k l with
  | Eq -> String.compare h i
  | cmp -> cmp
;;

let equal h h' = Ordering.is_eq (compare h h')
let pfx_sep_char = '='
let pfx_sep_str = String.make 1 pfx_sep_char

let string_of_kind = function
  | `MD5 -> "md5"
  | `SHA256 -> "sha256"
  | `SHA512 -> "sha512"
;;

let kind_of_string_opt s =
  match String.lowercase_ascii s with
  | "md5" -> Some `MD5
  | "sha256" -> Some `SHA256
  | "sha512" -> Some `SHA512
  | _ -> None
;;

let len = function
  | `MD5 -> 32
  | `SHA256 -> 64
  | `SHA512 -> 128
;;

let hex_class_tbl =
  Stdlib.String.init 256 (fun i ->
    match Char.unsafe_chr i with
    | '0' .. '9' | 'a' .. 'f' -> '\000'
    | 'A' .. 'F' -> '\001'
    | _ -> '\002')
;;

let normalize_hex expected_len s =
  let n = String.length s in
  if n <> expected_len
  then ""
  else (
    let i = ref 0 in
    let mask = ref 0 in
    while !i + 4 <= n do
      let c0 =
        Char.code
          (Stdlib.String.unsafe_get
             hex_class_tbl
             (Char.code (Stdlib.String.unsafe_get s !i)))
      in
      let c1 =
        Char.code
          (Stdlib.String.unsafe_get
             hex_class_tbl
             (Char.code (Stdlib.String.unsafe_get s (!i + 1))))
      in
      let c2 =
        Char.code
          (Stdlib.String.unsafe_get
             hex_class_tbl
             (Char.code (Stdlib.String.unsafe_get s (!i + 2))))
      in
      let c3 =
        Char.code
          (Stdlib.String.unsafe_get
             hex_class_tbl
             (Char.code (Stdlib.String.unsafe_get s (!i + 3))))
      in
      mask := !mask lor c0 lor c1 lor c2 lor c3;
      i := !i + 4
    done;
    if !mask >= 2 then "" else if !mask = 1 then String.lowercase_ascii s else s)
;;

let make kind s =
  let h = normalize_hex (len kind) s in
  if String.length h = 0
  then invalid_arg ("Checksum.make_" ^ string_of_kind kind)
  else kind, h
;;

let md5 = make `MD5
let unsafe_of_lowercase_hex kind s = kind, s

let of_string_opt s =
  let kind_and_hex =
    match String.lsplit2 s ~on:pfx_sep_char with
    | None -> Some (`MD5, s)
    | Some (skind, s) -> Option.map (kind_of_string_opt skind) ~f:(fun kind -> kind, s)
  in
  Option.bind kind_and_hex ~f:(fun (kind, s) ->
    let h = normalize_hex (len kind) s in
    if String.length h = 0 then None else Some (kind, h))
;;

let to_string (kind, s) = String.concat ~sep:pfx_sep_str [ string_of_kind kind; s ]

include (
  Stringlike.Make (struct
    type nonrec t = t

    let to_string = to_string
    let module_ = "Dune_pkg.Checksum"
    let description = "Cryptographic hash of a package"
    let description_of_valid_string = None
    let hint_valid = None
    let of_string_opt = of_string_opt
  end) :
    Stringlike with type t := t)

let repr = Repr.view Repr.string ~to_:to_string
let pp v = Pp.text (to_string v)
let hash v = String.hash (to_string v)
let to_path (kind, s) = [ string_of_kind kind; Stdlib.String.sub s 0 2; s ]
let sort checksums = List.sort checksums ~compare:(fun h h' -> compare h' h)

let compute ?(kind = default_kind) file =
  match kind with
  | `MD5 -> md5 (Stdlib.Digest.to_hex (Stdlib.Digest.file file))
  | `SHA256 -> make `SHA256 (Sha256.to_hex (Sha256.file file))
  | `SHA512 -> make `SHA512 (Sha512.to_hex (Sha512.file file))
;;

let compute_from_string ?(kind = default_kind) str =
  match kind with
  | `MD5 -> md5 (Stdlib.Digest.to_hex (Stdlib.Digest.string str))
  | `SHA256 -> make `SHA256 (Sha256.to_hex (Sha256.string str))
  | `SHA512 -> make `SHA512 (Sha512.to_hex (Sha512.string str))
;;

let mismatch f ((kind, _) as h) =
  let hf = compute ~kind f in
  if equal hf h then None else Some hf
;;

include Comparable.Make (struct
    type nonrec t = t

    let compare = compare
    let to_dyn = to_dyn
  end)
