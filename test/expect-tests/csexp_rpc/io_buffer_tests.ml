open Stdune
module Io_buffer = Rpc.Private.Io_buffer

let () = Printexc.record_backtrace false
let print_dyn x = Io_buffer.to_dyn x |> Dyn.to_string |> print_endline

let%expect_test "empty buffer is empty" =
  print_dyn (Io_buffer.create ~size:4);
  [%expect {| { contents = ""; pos_w = 0; pos_r = 0 } |}]
;;

let%expect_test "resize" =
  let buf = Io_buffer.create ~size:2 in
  Io_buffer.write_csexps buf [ Csexp.Atom "xxx" ];
  print_dyn buf;
  [%expect
    {|
    { contents = "3:xxx"; pos_w = 5; pos_r = 0 } |}];
  Io_buffer.write_csexps buf [ Csexp.Atom "xxxyyy" ];
  print_dyn buf;
  [%expect
    {|
    { contents = "3:xxx6:xxxyyy"; pos_w = 13; pos_r = 0 } |}]
;;

let%expect_test "empty atom exact-fit write" =
  let buf = Io_buffer.create ~size:2 in
  Io_buffer.write_csexps buf [ Csexp.Atom "" ];
  print_dyn buf;
  [%expect {| { contents = "0:"; pos_w = 2; pos_r = 0 } |}]
;;

let%expect_test "compaction does not grow the buffer" =
  let buf = Io_buffer.create ~size:8 in
  Io_buffer.write_csexps buf [ Csexp.Atom "abcde" ];
  Io_buffer.read buf 4;
  printfn "capacity before: %d" (Bytes.length (Io_buffer.bytes buf));
  Io_buffer.write_csexps buf [ Csexp.Atom "x" ];
  printfn "capacity after: %d" (Bytes.length (Io_buffer.bytes buf));
  print_dyn buf;
  [%expect
    {|
    capacity before: 8
    capacity after: 8
    { contents = "cde1:x"; pos_w = 6; pos_r = 0 }
    |}]
;;

let%expect_test "reading" =
  let buf = Io_buffer.create ~size:10 in
  Io_buffer.write_csexps buf [ Csexp.Atom "abcde" ];
  print_dyn buf;
  [%expect
    {|
    { contents = "5:abcde"; pos_w = 7; pos_r = 0 } |}];
  Io_buffer.read buf 4;
  print_dyn buf;
  [%expect
    {|
    { contents = "cde"; pos_w = 7; pos_r = 4 } |}];
  Io_buffer.read buf 2;
  print_dyn buf;
  [%expect
    {|
    { contents = "e"; pos_w = 7; pos_r = 6 } |}];
  (* buffer is now empty, this should now error *)
  Io_buffer.read buf 2;
  print_dyn buf;
  [%expect.unreachable]
[@@expect.uncaught_exn
  {|
  ("(\"not enough bytes in buffer\", { len = 2; length = 1 })") |}]
;;

let%expect_test "draining buffer resets cursors to zero" =
  let buf = Io_buffer.create ~size:8 in
  Io_buffer.write_csexps buf [ Csexp.Atom "abcde" ];
  Io_buffer.read buf (Io_buffer.length buf);
  print_dyn buf;
  printfn "max_write_len: %d" (Io_buffer.max_write_len buf);
  [%expect
    {|
    { contents = ""; pos_w = 0; pos_r = 0 }
    max_write_len: 8
    |}]
;;

let%expect_test "write_csexps matches Csexp.to_string across lengths and nested lists" =
  let lengths = [ 0; 1; 9; 10; 11; 99; 100; 101; 999; 1000; 12345 ] in
  let make_atom len =
    Csexp.Atom (String.init len ~f:(fun i -> Char.chr (Char.code 'a' + (i mod 26))))
  in
  let check ~size sexps =
    let buf = Io_buffer.create ~size in
    Io_buffer.write_csexps buf sexps;
    let actual =
      Bytes.sub_string
        (Io_buffer.bytes buf)
        ~pos:(Io_buffer.pos buf)
        ~len:(Io_buffer.length buf)
    in
    let expected = List.map sexps ~f:Csexp.to_string |> String.concat ~sep:"" in
    if not (String.equal actual expected)
    then
      printfn
        "mismatch (size=%d): actual_len=%d expected_len=%d"
        size
        (String.length actual)
        (String.length expected)
  in
  List.iter lengths ~f:(fun len ->
    let sexp = make_atom len in
    check ~size:0 [ sexp ];
    check ~size:(Csexp.serialised_length sexp) [ sexp ]);
  let nested =
    [ Csexp.List []
    ; Csexp.List [ Csexp.Atom ""; Csexp.List [ make_atom 10; make_atom 100 ] ]
    ; make_atom 1000
    ]
  in
  check ~size:4 nested;
  check ~size:64 nested;
  (* Write after partial read (compaction + growth) *)
  let buf = Io_buffer.create ~size:16 in
  Io_buffer.write_csexps buf [ make_atom 12 ];
  Io_buffer.read buf 10;
  let rem =
    Bytes.sub_string
      (Io_buffer.bytes buf)
      ~pos:(Io_buffer.pos buf)
      ~len:(Io_buffer.length buf)
  in
  Io_buffer.write_csexps buf nested;
  let actual =
    Bytes.sub_string
      (Io_buffer.bytes buf)
      ~pos:(Io_buffer.pos buf)
      ~len:(Io_buffer.length buf)
  in
  let expected = rem ^ (List.map nested ~f:Csexp.to_string |> String.concat ~sep:"") in
  printfn "compacted match: %b" (String.equal actual expected);
  [%expect {| compacted match: true |}]
;;
