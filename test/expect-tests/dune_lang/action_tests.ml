open Stdune
open Dune_lang

let () = Dune_tests_common.init ()

let prefix_sw sw =
  match String_with_vars.text_only sw with
  | Some s -> String_with_vars.make_text Loc.none ("mapped:" ^ s)
  | None -> sw
;;

let%expect_test "Action.map recurses into Redirect_in" =
  let inner = Action.Echo [ String_with_vars.make_text Loc.none "body" ] in
  let file = String_with_vars.make_text Loc.none "file" in
  let map action =
    Action.map action ~string_with_vars:prefix_sw ~slang:Fun.id ~blang:Fun.id
    |> Action.encode
    |> Dune_lang.to_string
    |> print_endline
  in
  map (Action.Redirect_out (Stdout, file, Normal, inner));
  map (Action.Redirect_in (Stdin, file, inner));
  [%expect
    {|
    (with-stdout-to mapped:file (echo mapped:body))
    (with-stdin-from mapped:file (echo mapped:body))
    |}]
;;
