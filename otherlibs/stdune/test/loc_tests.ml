open Stdune

let%expect_test "#7905 - inverted char offsets" =
  let dir = Temp.create Dir ~prefix:"" ~suffix:"loc" in
  let file = Path.relative dir "file.ml" in
  Io.write_file_exn
    file
    {|
type t = A | B

let f () () = function
  | A -> ()
|};
  let pos_fname = Path.to_string file in
  let start = { Lexing.pos_fname; pos_lnum = 4; pos_bol = 0; pos_cnum = 14 } in
  let stop = { start with pos_lnum = 5; pos_cnum = 11 } in
  let loc = Loc.create ~start ~stop in
  Format.printf "%a@." Pp.to_fmt (Loc.pp loc);
  let output =
    [%expect.output] |> String.split_lines |> List.tl |> String.concat ~sep:"\n"
  in
  Temp.destroy Dir file;
  print_endline output;
  [%expect
    {|
    4 | let f () () = function
    5 |   | A -> () |}]
;;

let%expect_test "Loc.set_start_to_stop canonicalization" =
  let start = { Lexing.pos_fname = "a.ml"; pos_lnum = 1; pos_bol = 0; pos_cnum = 2 } in
  let stop = { Lexing.pos_fname = "a.ml"; pos_lnum = 2; pos_bol = 10; pos_cnum = 15 } in
  let multiline = Loc.create ~start ~stop in
  let collapsed = Loc.set_start_to_stop multiline in
  let direct = Loc.create ~start:stop ~stop in
  Printf.printf
    "same_file set_start_to_stop equal=%b compare=%s\n"
    (Loc.equal collapsed direct)
    (Ordering.to_string (Loc.compare collapsed direct));
  let file_start =
    { Lexing.pos_fname = "a.ml"; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
  in
  let same_line = Loc.create ~start:{ file_start with pos_cnum = 5 } ~stop:file_start in
  let collapsed_file = Loc.set_start_to_stop same_line in
  let direct_file = Loc.in_file (Path.of_string "a.ml") in
  Printf.printf "same_line to file-only equal=%b\n" (Loc.equal collapsed_file direct_file);
  [%expect
    {|
    same_file set_start_to_stop equal=false compare=<
    same_line to file-only equal=false
    |}]
;;
