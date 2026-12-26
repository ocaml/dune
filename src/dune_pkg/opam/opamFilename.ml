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

let forward_to_back =
  if Sys.win32
  then
    String.map (function
      | '/' -> '\\'
      | c -> c)
  else fun x -> x
;;

let back_to_forward =
  if Sys.win32
  then
    String.map (function
      | '\\' -> '/'
      | c -> c)
  else fun x -> x
;;

module Base = struct
  type t = string

  let of_string x = x
  let to_string x = x
  let compare = String.compare
  let equal = String.equal
end

module Dir = struct
  type t = string

  let to_string dirname = dirname
end

let raw_dir s = s
let ( / ) d1 s2 = raw_dir (Filename.concat (Dir.to_string d1) s2)

type t =
  { dirname : Dir.t
  ; basename : Base.t
  }

let create dirname basename =
  let b1 = forward_to_back (Filename.dirname (Base.to_string basename)) in
  let b2 = Base.of_string (Filename.basename (Base.to_string basename)) in
  let dirname = forward_to_back dirname in
  if basename = b2
  then { dirname; basename }
  else { dirname = dirname / b1; basename = b2 }
;;

let raw str =
  let dirname = raw_dir (Filename.dirname str) in
  let basename = Base.of_string (Filename.basename str) in
  create dirname basename
;;

let to_string t = Filename.concat (Dir.to_string t.dirname) (Base.to_string t.basename)

module SubPath = struct
  type t = string

  let of_string s =
    let s = back_to_forward s in
    Option.value (Stdune.String.drop_prefix ~prefix:"./" s) ~default:s
  ;;

  let to_string = forward_to_back
  let normalised_string s = s
end
