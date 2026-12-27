open Stdune
module Artifact_substitution = Dune_rules.Artifact_substitution

let () = Dune_tests_common.init ()

let show_decode s =
  match Artifact_substitution.decode s with
  | None -> print_endline "None"
  | Some t -> Printf.printf "Some %s\n" (Dyn.to_string (Artifact_substitution.to_dyn t))
  | exception Invalid_argument msg -> Printf.printf "Invalid_argument %S\n" msg
  | exception Code_error.E _ -> print_endline "Code_error"
  | exception User_error.E _ -> print_endline "User_error"
;;

let make_placeholder body =
  let prefix = "%%DUNE_PLACEHOLDER:" in
  let suffix = ":" ^ body ^ "%%" in
  let len0 = String.length prefix + String.length suffix in
  let len =
    if len0 + 2 < 100 then len0 + 2 else if len0 + 3 < 1000 then len0 + 3 else len0 + 4
  in
  Printf.sprintf "%s%d%s" prefix len suffix
;;

let%expect_test "Artifact_substitution.decode handles malformed placeholders" =
  show_decode (make_placeholder "repeat:1:999:abc");
  show_decode (make_placeholder "repeat:1:-1:abc");
  show_decode (make_placeholder "repeat:-1:3:abc");
  show_decode (make_placeholder "location:bogus:3:foo");
  show_decode (make_placeholder "location:lib:0:");
  show_decode (make_placeholder "vcs-describe:6:../foo");
  show_decode (make_placeholder "vcs-describe:4:/abs");
  [%expect
    {|
    Invalid_argument "String.sub / Bytes.sub"
    Invalid_argument "index out of bounds"
    Some Repeat (-1, "abc")
    Code_error
    Code_error
    User_error
    Code_error
    |}]
;;
