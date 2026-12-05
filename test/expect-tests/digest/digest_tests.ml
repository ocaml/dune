open Stdune
module Digest = Dune_digest

let%expect_test "directory digest version" =
  (* If this test fails with a new digest value, make sure to update
     [directory_digest_version] in digest.ml.

     The expected value is kept outside of the expect block on purpose so that it
     must be modified manually. *)
  let expected = "0707f6c61422e7e7281faa106824da8c" in
  let dir = Temp.create Dir ~prefix:"digest-tests" ~suffix:"" in
  let stats = { Digest.Stats_for_digest.st_kind = S_DIR; executable = true } in
  (match Digest.path_with_stats ~allow_dirs:true dir stats with
   | Ok digest ->
     let digest = Digest.to_string digest in
     if String.equal digest expected
     then print_endline "[PASS]"
     else
       printfn
         "[FAIL] new digest value. please update the version and this test.\n%s"
         digest
   | Error (Unexpected_kind | Unix_error _) ->
     print_endline "[FAIL] unable to calculate digest");
  [%expect {| [PASS] |}]
;;

let%expect_test "directories with symlinks" =
  let dir = Temp.create Dir ~prefix:"digest-tests" ~suffix:"" in
  let stats = { Digest.Stats_for_digest.st_kind = S_DIR; executable = true } in
  let sub = Path.relative dir "sub" in
  Path.mkdir_p sub;
  Unix.symlink "bar" (Path.to_string (Path.relative dir "foo"));
  Unix.symlink "bar" (Path.to_string (Path.relative sub "foo"));
  (match Digest.path_with_stats ~allow_dirs:true dir stats with
   | Ok _ -> print_endline "[PASS]"
   | Error Unexpected_kind -> print_endline "[FAIL] unexpected kind"
   | Error (Unix_error _) -> print_endline "[FAIL] unable to calculate digest");
  [%expect {| [PASS] |}]
;;

let encode_int i =
  let i = Int64.of_int i in
  String.init 8 ~f:(fun byte ->
    Int64.(to_int (logand (shift_right_logical i (8 * byte)) 0xffL)) |> Char.chr)
;;

let%expect_test "manual digest matches concatenated input" =
  let strings =
    [ String.make 4080 'w'
    ; String.make 32740 'x'
    ; String.make 32761 'y'
    ; String.make 40000 'z'
    ]
  in
  let nested_digest = Digest.string "nested" in
  let expected_input =
    [ encode_int 42; "\001" ]
    @ List.concat_map strings ~f:(fun string ->
      [ encode_int (String.length string); string ])
    @ [ Digest.to_string_raw nested_digest ]
    |> String.concat ~sep:""
  in
  let manual = Digest.Manual.create () in
  Digest.Manual.int manual 42;
  Digest.Manual.bool manual true;
  List.iter strings ~f:(Digest.Manual.string manual);
  Digest.Manual.digest manual nested_digest;
  let actual = Digest.Manual.get manual in
  print_endline (Bool.to_string (Digest.equal actual (Digest.string expected_input)));
  [%expect {| true |}]
;;

let%expect_test "manual digest mixed with repr" =
  let manual = Digest.Manual.create () in
  Digest.Manual.int manual 42;
  Digest.Manual.repr manual (Repr.list Repr.string) [ "foo"; "bar" ];
  Digest.Manual.bool manual false;
  Digest.Manual.string manual "suffix";
  print_endline (Digest.to_string (Digest.Manual.get manual));
  [%expect {| 392a19ccb6e22a69a71d5afe7973cc59 |}]
;;

let%expect_test "manual builders have independent input streams" =
  let left_input = String.make 40000 'l' in
  let right_input = "right" in
  let expected_left =
    Digest.string (encode_int (String.length left_input) ^ left_input ^ "\001")
  in
  let expected_right =
    Digest.string (encode_int (String.length right_input) ^ right_input ^ encode_int 7)
  in
  let left = Digest.Manual.create () in
  Digest.Manual.string left left_input;
  let right = Digest.Manual.create () in
  Digest.Manual.string right right_input;
  Digest.Manual.bool left true;
  Digest.Manual.int right 7;
  let actual_left = Digest.Manual.get left in
  let actual_right = Digest.Manual.get right in
  printfn "left preserved: %b" (Digest.equal actual_left expected_left);
  printfn "right preserved: %b" (Digest.equal actual_right expected_right);
  [%expect
    {|
    left preserved: true
    right preserved: true
    |}]
;;

let%expect_test "ordinary hashing inside a manual digest" =
  let expected_inner = Digest.string "inner" in
  let expected_outer =
    Digest.string (encode_int 6 ^ "prefix" ^ Digest.to_string_raw expected_inner ^ "\000")
  in
  let outer = Digest.Manual.create () in
  Digest.Manual.string outer "prefix";
  let inner = Digest.string "inner" in
  Digest.Manual.digest outer inner;
  Digest.Manual.bool outer false;
  let actual_outer = Digest.Manual.get outer in
  printfn "inner preserved: %b" (Digest.equal inner expected_inner);
  printfn "outer preserved: %b" (Digest.equal actual_outer expected_outer);
  [%expect
    {|
    inner preserved: true
    outer preserved: true
    |}]
;;

let%expect_test "manual hashing inside a representation" =
  let value = "nested" in
  let expected_inner = Digest.string (encode_int (String.length value) ^ value) in
  let expected =
    Digest.repr Repr.(pair int string) (99, Digest.to_string expected_inner)
  in
  let nested =
    Repr.view Repr.string ~to_:(fun value ->
      let builder = Digest.Manual.create () in
      Digest.Manual.string builder value;
      Digest.to_string (Digest.Manual.get builder))
  in
  let actual = Digest.repr Repr.(pair int nested) (99, value) in
  printfn "representation preserved: %b" (Digest.equal actual expected);
  [%expect {| representation preserved: true |}]
;;

let%expect_test "buffered sexp digest matches repr" =
  let cases =
    [ Sexp.Atom ""
    ; Atom "atom\000\255"
    ; List []
    ; List [ Atom "nested"; List [ Atom ""; List [] ] ]
    ; List (List.init 4096 ~f:(fun i -> Sexp.Atom (Int.to_string i)))
    ; Atom (String.make 32740 'x')
    ; Atom (String.make 32761 'y')
    ; List [ Atom (String.make 40000 'z'); List [ Atom "tail" ] ]
    ]
  in
  let digest feed value =
    let manual = Digest.Manual.create () in
    Digest.Manual.int manual (-42);
    Digest.Manual.string manual (String.make 32740 'p');
    feed manual value;
    Digest.Manual.repr manual Repr.bool true;
    Digest.Manual.string manual "suffix";
    Digest.Manual.get manual
  in
  List.iter cases ~f:(fun value ->
    let expected = digest (fun d -> Digest.Manual.repr d Sexp.repr) value in
    let actual = digest Digest.Manual.sexp value in
    print_endline (Bool.to_string (Digest.equal expected actual)));
  [%expect
    {|
    true
    true
    true
    true
    true
    true
    true
    true |}]
;;

let%expect_test "manual digest handle rejects reuse after get or reset" =
  let check f =
    match f () with
    | () -> print_endline "unexpected success"
    | exception Code_error.E _ -> print_endline "code error"
  in
  let handle = Digest.Manual.create () in
  Digest.Manual.string handle "first";
  ignore (Digest.Manual.get handle : Digest.t);
  check (fun () -> Digest.Manual.string handle "second");
  check (fun () -> Digest.Manual.bool handle true);
  check (fun () -> ignore (Digest.Manual.get handle : Digest.t));
  Digest.Manual.reset handle;
  let handle2 = Digest.Manual.create () in
  Digest.Manual.string handle2 "aborted";
  Digest.Manual.reset handle2;
  check (fun () -> Digest.Manual.int handle2 1);
  [%expect
    {|
    code error
    code error
    code error
    code error
    |}]
;;

let%expect_test "manual digest buffers are reused" =
  let digest value =
    let manual = Digest.Manual.create () in
    Digest.Manual.int manual value;
    Digest.Manual.get manual
  in
  ignore (digest 0 : Digest.t);
  let count = 10000 in
  let before = Gc.allocated_bytes () in
  for i = 1 to count do
    ignore (digest i : Digest.t)
  done;
  let allocated = Gc.allocated_bytes () -. before in
  print_endline (Bool.to_string (allocated < Stdlib.float_of_int count *. 1024.));
  [%expect {| true |}]
;;

let%expect_test "repr digest distinguishes option cases" =
  let repr = Option.repr Repr.string in
  let digest_none = Digest.repr repr None in
  let digest_some_empty = Digest.repr repr (Some "") in
  let digest_none' = Digest.repr repr None in
  print_endline (Bool.to_string (Digest.equal digest_none digest_some_empty));
  print_endline (Bool.to_string (Digest.equal digest_none digest_none'));
  [%expect
    {|
    false
    true |}]
;;
