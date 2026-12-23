open Import
include Dune_rpc.Private.Glob

let equal x y = String.equal (to_string x) (to_string y)

let encode t =
  let open Encoder in
  string (to_string t)
;;

let decode =
  let open Decoder in
  plain_string (fun ~loc str -> of_string_exn loc str)
;;

let filter t = List.filter ~f:(test t)
