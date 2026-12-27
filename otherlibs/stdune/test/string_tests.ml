open Stdune
open Dyn
open Dune_tests_common

let () = init ()
let take s n = String.take s n |> string |> print_dyn
let drop s n = String.drop s n |> string |> print_dyn
let split_n s n = String.split_n s n |> pair string string |> print_dyn
let split s ~on = String.split s ~on |> list string |> print_dyn

let%expect_test _ =
  take "foobar" 3;
  [%expect
    {|
"foo"
|}]
;;

let%expect_test _ =
  take "foobar" 0;
  [%expect
    {|
""
|}]
;;

let%expect_test _ =
  take "foo" 10;
  [%expect
    {|
"foo"
|}]
;;

let%expect_test _ =
  take "" 10;
  [%expect
    {|
""
|}]
;;

let%expect_test _ =
  take "" 0;
  [%expect
    {|
""
|}]
;;

let%expect_test _ =
  drop "" 0;
  [%expect
    {|
""
|}]
;;

let%expect_test _ =
  drop "foo" 0;
  [%expect
    {|
"foo"
|}]
;;

let%expect_test _ =
  drop "foo" 5;
  [%expect
    {|
""
|}]
;;

let%expect_test _ =
  drop "foobar" 3;
  [%expect
    {|
"bar"
|}]
;;

let%expect_test _ =
  split_n "foobar" 3;
  [%expect
    {|
("foo", "bar")
|}]
;;

let%expect_test _ =
  split_n "foobar" 10;
  [%expect
    {|
("foobar", "")
|}]
;;

let%expect_test _ =
  split_n "foobar" 0;
  [%expect
    {|
("", "foobar")
|}]
;;

let%expect_test _ =
  split_n "foobar" 6;
  [%expect
    {|
("foobar", "")
|}]
;;

let%expect_test _ =
  split_n "" 0;
  [%expect
    {|
("", "")
|}]
;;

let%expect_test _ =
  split_n "" 10;
  [%expect
    {|
("", "")
|}]
;;

let%expect_test _ =
  String.longest_prefix [ "food"; "foo"; "foo-bar" ] |> string |> print_dyn;
  [%expect
    {|
"foo"
|}]
;;

let%expect_test _ =
  String.drop_suffix "foobar" ~suffix:"bar" |> option string |> print_dyn;
  [%expect
    {|
Some "foo"
|}]
;;

let%expect_test _ =
  String.drop_suffix "foobar" ~suffix:"foobar" |> option string |> print_dyn;
  [%expect
    {|
Some ""
|}]
;;

let%expect_test _ =
  String.drop_suffix "foobar" ~suffix:"" |> option string |> print_dyn;
  [%expect
    {|
Some "foobar"
|}]
;;

let%expect_test _ =
  String.drop_suffix "foobar" ~suffix:"foo" |> option string |> print_dyn;
  [%expect
    {|
None
|}]
;;

let%expect_test _ =
  split "a" ~on:':';
  [%expect {| [ "a" ] |}]
;;

let%expect_test _ =
  split "" ~on:':';
  [%expect {| [ "" ] |}]
;;

let%expect_test _ =
  split "a:" ~on:':';
  [%expect {| [ "a"; "" ] |}]
;;

let%expect_test _ =
  split ":a" ~on:':';
  [%expect {| [ ""; "a" ] |}]
;;

let%expect_test _ =
  split "a:b" ~on:':';
  [%expect {| [ "a"; "b" ] |}]
;;

let%expect_test _ =
  split ":" ~on:':';
  [%expect {| [ ""; "" ] |}]
;;

let%expect_test _ =
  split "::" ~on:':';
  [%expect {| [ ""; ""; "" ] |}]
;;

let%expect_test _ =
  split ":::" ~on:':';
  [%expect {| [ ""; ""; ""; "" ] |}]
;;

let%expect_test "split functions agree with the standard library" =
  List.iter [ ""; "a"; ":"; "a:b"; "::a::b::" ] ~f:(fun s ->
    let expected = Stdlib.String.split_on_char ':' s in
    assert (List.equal String.equal (String.split s ~on:':') expected);
    assert (List.equal String.equal (String.split_on_char ~sep:':' s) expected));
  print_endline "all splits agree";
  [%expect {| all splits agree |}]
;;

let%expect_test "extract blank separated words" =
  List.iter [ ""; " \t "; "one"; " one\ttwo  three " ] ~f:(fun s ->
    String.extract_blank_separated_words s |> list string |> print_dyn);
  [%expect
    {|
    []
    []
    [ "one" ]
    [ "one"; "two"; "three" ]
    |}]
;;

let search_test_strings =
  [ ""
  ; "a"
  ; "abcdefgh"
  ; "abcdefghi"
  ; String.init 257 ~f:(fun i -> Char.chr (i land 0xff))
  ]
;;

let%expect_test "contains agrees with the standard library" =
  List.iter search_test_strings ~f:(fun s ->
    for code = 0 to 255 do
      let char = Char.chr code in
      assert (Bool.equal (String.contains s char) (Stdlib.String.contains s char))
    done);
  let unchanged = "unchanged" in
  assert (String.escape_only 'x' unchanged == unchanged);
  print_endline "all searches agree";
  [%expect {| all searches agree |}]
;;

let%expect_test "forward searches agree with the standard library" =
  List.iter search_test_strings ~f:(fun s ->
    for pos = 0 to String.length s do
      for code = 0 to 255 do
        let char = Char.chr code in
        let expected = Stdlib.String.index_from_opt s pos char in
        assert (Option.equal Int.equal (String.index_from s pos char) expected);
        assert (Option.equal Int.equal (String.index_from_opt s pos char) expected);
        if pos = 0 then assert (Option.equal Int.equal (String.index_opt s char) expected);
        assert (
          Int.equal
            (String.index_from_unchecked s pos char)
            (Option.value expected ~default:(-1)));
        assert (
          Bool.equal
            (String.contains_from s pos char)
            (Stdlib.String.contains_from s pos char))
      done
    done);
  print_endline "all searches agree";
  [%expect {| all searches agree |}]
;;

let%expect_test "checked forward searches reject invalid positions" =
  let raises_invalid_argument f =
    match f () with
    | exception Invalid_argument _ -> true
    | _ -> false
  in
  List.iter search_test_strings ~f:(fun s ->
    List.iter
      [ -1; String.length s + 1 ]
      ~f:(fun pos ->
        assert (raises_invalid_argument (fun () -> String.index_from s pos '\000'));
        assert (raises_invalid_argument (fun () -> String.index_from_opt s pos '\000'));
        assert (raises_invalid_argument (fun () -> String.contains_from s pos '\000'))));
  print_endline "all invalid positions rejected";
  [%expect {| all invalid positions rejected |}]
;;

let%expect_test "bounded bytes search agrees with a scalar search" =
  let scalar_index_in_range bytes ~pos ~len char =
    let stop = pos + len in
    let rec loop i =
      if i = stop
      then -1
      else if Char.equal (Bytes.unsafe_get bytes i) char
      then i
      else loop (i + 1)
    in
    loop pos
  in
  let bytes = Bytes.of_string (String.init 17 ~f:(fun i -> Char.chr (i * 47 land 255))) in
  for pos = 0 to Bytes.length bytes do
    for len = 0 to Bytes.length bytes - pos do
      for code = 0 to 255 do
        let char = Char.chr code in
        assert (
          Int.equal
            (Bytes.index_in_range_unchecked bytes ~pos ~len char)
            (scalar_index_in_range bytes ~pos ~len char))
      done
    done
  done;
  let all_bytes = Bytes.of_string (String.init 256 ~f:Char.chr) in
  for code = 0 to 255 do
    assert (
      Int.equal
        (Bytes.index_in_range_unchecked all_bytes ~pos:code ~len:1 (Char.chr code))
        code)
  done;
  print_endline "all bounded searches agree";
  [%expect {| all bounded searches agree |}]
;;

let%expect_test "reverse searches agree with the standard library" =
  List.iter search_test_strings ~f:(fun s ->
    for pos = -1 to String.length s - 1 do
      for code = 0 to 255 do
        let char = Char.chr code in
        let expected = Stdlib.String.rindex_from_opt s pos char in
        assert (Option.equal Int.equal (String.rindex_from s pos char) expected);
        assert (
          Int.equal
            (String.rindex_from_unchecked s pos char)
            (Option.value expected ~default:(-1)))
      done
    done);
  print_endline "all searches agree";
  [%expect {| all searches agree |}]
;;

let%expect_test "split_lines preserves carriage returns outside CRLF" =
  List.iter [ "\r"; "first\n\r"; "first\rsecond"; "first\r\nsecond" ] ~f:(fun s ->
    String.split_lines s |> list string |> print_dyn);
  [%expect
    {|
    []
    [ "first" ]
    [ "first\rsecond" ]
    [ "first"; "second" ]
    |}]
;;

let%expect_test "table dedupe_by preserves first occurrences across calls" =
  let dedupe = String.Table.dedupe_by ~key:fst |> Staged.unstage in
  let print values = dedupe values |> list (pair string int) |> print_dyn in
  print [];
  print [ "a", 1; "b", 2; "a", 3; "c", 4; "b", 5 ];
  print [ "c", 6; "a", 7; "c", 8 ];
  [%expect
    {|
    []
    [ ("a", 1); ("b", 2); ("c", 4) ]
    [ ("c", 6); ("a", 7) ]
    |}]
;;

let%expect_test "fast bytes scanning, slicing, ASCII set, and keyword table primitives" =
  let bytes = Bytes.of_string "  abc\n\"def\\\r123\n\200xyz  \t\r\n" in
  let total = Bytes.length bytes in
  let alpha_set =
    Bytes.Ascii_set.of_predicate (function
      | 'a' .. 'z' | '0' .. '9' -> true
      | _ -> false)
  in
  let is_ws = function
    | ' ' | '\t' | '\r' | '\n' -> true
    | _ -> false
  in
  for pos = 0 to total do
    for len = 0 to total - pos do
      let slice = Bytes.sub_string bytes ~pos ~len in
      assert (String.equal (Bytes.sub_string_unchecked bytes ~pos ~len) slice);
      assert (Bytes.equal_string_unchecked bytes ~pos ~len slice);
      if len > 0
      then assert (not (Bytes.equal_string_unchecked bytes ~pos ~len (slice ^ "x")));
      (* rindex & count *)
      List.iter [ '\n'; ' '; '"'; '\200'; 'Z' ] ~f:(fun ch ->
        let expected_rindex =
          match Stdlib.String.rindex_opt slice ch with
          | None -> -1
          | Some i -> pos + i
        in
        assert (
          Int.equal (Bytes.rindex_in_range_unchecked bytes ~pos ~len ch) expected_rindex);
        let expected_count =
          String.fold_left slice ~init:0 ~f:(fun acc c ->
            if Char.equal c ch then acc + 1 else acc)
        in
        assert (
          Int.equal (Bytes.count_in_range_unchecked bytes ~pos ~len ch) expected_count));
      (* index_any3 *)
      let expected_any3 =
        let rec loop i =
          if i = len
          then -1
          else (
            match slice.[i] with
            | '"' | '\\' | '\r' -> pos + i
            | _ -> loop (i + 1))
        in
        loop 0
      in
      assert (
        Int.equal (Bytes.index_any3_unchecked bytes ~pos ~len '"' '\\' '\r') expected_any3);
      (* Ascii_set skip & sub_string_if *)
      let in_set c =
        match c with
        | 'a' .. 'z' | '0' .. '9' -> true
        | _ -> false
      in
      let expected_skip =
        let rec loop i = if i < len && in_set slice.[i] then loop (i + 1) else pos + i in
        loop 0
      in
      assert (
        Int.equal
          (Bytes.skip_while_ascii_set_unchecked bytes ~pos ~len alpha_set)
          expected_skip);
      let expected_if = if len > 0 && expected_skip = pos + len then slice else "" in
      assert (
        String.equal
          (Bytes.sub_string_if_ascii_set_unchecked bytes ~pos ~len alpha_set)
          expected_if);
      (* trim_sub_string_unchecked *)
      let expected_trim =
        let l = ref 0 in
        let r = ref (len - 1) in
        while !l <= !r && is_ws slice.[!l] do
          incr l
        done;
        while !r >= !l && is_ws slice.[!r] do
          decr r
        done;
        if !l > !r then "" else String.sub slice ~pos:!l ~len:(!r - !l + 1)
      in
      assert (String.equal (Bytes.trim_sub_string_unchecked bytes ~pos ~len) expected_trim)
    done
  done;
  (* Keyword_table *)
  let keywords = [| ""; "a"; "src"; "depends"; "opam-version"; "extra-source" |] in
  let tbl = Bytes.Keyword_table.create keywords in
  Array.iteri keywords ~f:(fun i kw ->
    let padded = Bytes.of_string ("__" ^ kw ^ "__") in
    assert (
      Int.equal
        (Bytes.Keyword_table.find_unchecked tbl padded ~pos:2 ~len:(String.length kw))
        i));
  List.iter [ "b"; "sr"; "depends2"; "unknown" ] ~f:(fun miss ->
    let b = Bytes.of_string miss in
    assert (
      Int.equal
        (Bytes.Keyword_table.find_unchecked tbl b ~pos:0 ~len:(String.length miss))
        (-1)));
  print_endline "all fast bytes primitives agree";
  [%expect {| all fast bytes primitives agree |}]
;;

let%expect_test "count_in_range_unchecked with a match next to its xor 1 byte" =
  (* ['#'] is ['"'] xor 1 and ['.'] is ['/'] xor 1. *)
  let count s c =
    Bytes.count_in_range_unchecked (Bytes.of_string s) ~pos:0 ~len:(String.length s) c
  in
  count {|ab"#"cdefg|} '"' |> int |> print_dyn;
  count "a/./b/c/" '/' |> int |> print_dyn;
  String.escape_only '"' {|ab"#"cdefg|} |> String.length |> int |> print_dyn;
  [%expect
    {|
    2
    4
    12
    |}]
;;
