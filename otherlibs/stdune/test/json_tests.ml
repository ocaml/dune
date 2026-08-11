open Stdune

let print_json_string_bytes string =
  Json.to_string (`String string)
  |> String.iter ~f:(fun char -> Printf.printf "%02x " (Char.code char));
  print_newline ()
;;

let%expect_test "non-finite floats are rejected" =
  List.iter [ Stdlib.infinity; Stdlib.neg_infinity; Stdlib.nan ] ~f:(fun float ->
    match Json.to_string (`Float float) with
    | _ -> print_endline "accepted non-finite float"
    | exception Code_error.E _ -> print_endline "rejected non-finite float");
  [%expect
    {|
    rejected non-finite float
    rejected non-finite float
    rejected non-finite float
    |}]
;;

let%expect_test "valid UTF-8 boundary values are preserved" =
  List.iter
    [ "\xc2\x80"
    ; "\xdf\xbf"
    ; "\xe0\xa0\x80"
    ; "\xed\x9f\xbf"
    ; "\xf0\x90\x80\x80"
    ; "\xf4\x8f\xbf\xbf"
    ]
    ~f:print_json_string_bytes;
  [%expect
    {|
    22 c2 80 22
    22 df bf 22
    22 e0 a0 80 22
    22 ed 9f bf 22
    22 f0 90 80 80 22
    22 f4 8f bf bf 22
    |}]
;;

let%expect_test "invalid UTF-8 is replaced in JSON strings" =
  List.iter
    [ "\xc0\x80" (* overlong two-byte encoding *)
    ; "\xe0\x80\x80" (* overlong three-byte encoding *)
    ; "\xed\xa0\x80" (* UTF-16 surrogate *)
    ; "\xf4\x90\x80\x80" (* code point above U+10FFFF *)
    ; "\xf5\x80\x80\x80" (* invalid four-byte leader *)
    ]
    ~f:print_json_string_bytes;
  [%expect
    {|
    22 ef bf bd ef bf bd 22
    22 ef bf bd ef bf bd ef bf bd 22
    22 ef bf bd ef bf bd ef bf bd 22
    22 ef bf bd ef bf bd ef bf bd ef bf bd 22
    22 ef bf bd ef bf bd ef bf bd ef bf bd 22
    |}]
;;
