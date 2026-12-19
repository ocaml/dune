module Glob = Dune_rpc.Private.Glob

let printf = Printf.printf

let test glob s ~expect =
  let res = Glob.test glob s in
  let status = if res = expect then "pass" else "fail" in
  printf "[%s] %S matches %S == %b" status (Glob.to_string glob) s res
;;

let%expect_test _ =
  let glob = Glob.of_string "test" in
  printf "%S" (Glob.to_string glob);
  [%expect {| "test" |}]
;;

let%expect_test _ =
  let glob = Glob.of_string "te*" in
  test glob "test" ~expect:true;
  [%expect {| [pass] "te*" matches "test" == true |}];
  test glob "t" ~expect:false;
  [%expect {| [pass] "te*" matches "t" == false |}];
  test glob "te" ~expect:true;
  [%expect {| [pass] "te*" matches "te" == true |}]
;;

let%expect_test _ =
  let glob = Glob.of_string "*st" in
  test glob "test" ~expect:true;
  [%expect {| [pass] "*st" matches "test" == true |}];
  test glob "t" ~expect:false;
  [%expect {| [pass] "*st" matches "t" == false |}];
  (* This is surprising, but documented *)
  test glob "st" ~expect:false;
  [%expect {| [pass] "*st" matches "st" == false |}];
  test glob ".st" ~expect:false;
  [%expect {| [pass] "*st" matches ".st" == false |}]
;;

let%expect_test _ =
  let glob = Glob.of_string "foo.{ml,mli}" in
  test glob "foo.ml" ~expect:true;
  [%expect {| [pass] "foo.{ml,mli}" matches "foo.ml" == true |}];
  test glob "foo.mli" ~expect:true;
  [%expect {| [pass] "foo.{ml,mli}" matches "foo.mli" == true |}];
  test glob "foo." ~expect:false;
  [%expect {| [pass] "foo.{ml,mli}" matches "foo." == false |}]
;;

let%expect_test _ =
  let glob = Glob.of_string "foo**" in
  test glob "foo.ml" ~expect:false;
  [%expect {| [pass] "foo**" matches "foo.ml" == false |}];
  test glob "fooml" ~expect:true;
  [%expect {| [pass] "foo**" matches "fooml" == true |}]
;;

let%expect_test _ =
  let glob = Glob.of_string "**" in
  test glob "foo/bar" ~expect:true;
  [%expect {| [pass] "**" matches "foo/bar" == true |}];
  test glob "" ~expect:true;
  [%expect {| [pass] "**" matches "" == true |}];
  test glob "foo.bar" ~expect:true;
  [%expect {| [pass] "**" matches "foo.bar" == true |}]
;;

let%expect_test _ =
  let glob = Glob.of_string "*" in
  test glob ".foo" ~expect:false;
  [%expect {| [pass] "*" matches ".foo" == false |}];
  test glob "foo.ml" ~expect:true;
  [%expect {| [pass] "*" matches "foo.ml" == true |}];
  test glob "foo/" ~expect:false;
  [%expect {| [pass] "*" matches "foo/" == false |}]
;;

let%expect_test _ =
  let glob = Glob.of_string "[!._]*" in
  test glob ".foo" ~expect:false;
  [%expect {| [pass] "[!._]*" matches ".foo" == false |}];
  test glob "foo.ml" ~expect:true;
  [%expect {| [pass] "[!._]*" matches "foo.ml" == true |}];
  test glob "a" ~expect:true;
  [%expect {| [pass] "[!._]*" matches "a" == true |}]
;;

let%expect_test "matching_extensions" =
  let module Ext = Stdune.Filename.Extension in
  let glob = Glob.matching_extensions [ Ext.ml ] in
  test glob "foo.ml" ~expect:true;
  [%expect {| [pass] "*.ml" matches "foo.ml" == true |}];
  test glob "foo.mli" ~expect:false;
  [%expect {| [pass] "*.ml" matches "foo.mli" == false |}];
  test glob "foo.ml.bak" ~expect:false;
  [%expect {| [pass] "*.ml" matches "foo.ml.bak" == false |}];
  test glob "foo.ml\nbar" ~expect:false;
  [%expect {| [pass] "*.ml" matches "foo.ml\nbar" == false |}];
  test glob "foo\nbar.ml" ~expect:true;
  [%expect {| [pass] "*.ml" matches "foo\nbar.ml" == true |}];
  test glob ".ml" ~expect:false;
  [%expect {| [pass] "*.ml" matches ".ml" == false |}];
  test glob ".foo.ml" ~expect:false;
  [%expect {| [pass] "*.ml" matches ".foo.ml" == false |}];
  test glob "dir/foo.ml" ~expect:false;
  [%expect {| [pass] "*.ml" matches "dir/foo.ml" == false |}];
  let glob = Glob.matching_extensions [ Ext.ml; Ext.mli ] in
  test glob "foo.ml" ~expect:true;
  [%expect {| [pass] "*{.ml,.mli}" matches "foo.ml" == true |}];
  test glob "foo.mli" ~expect:true;
  [%expect {| [pass] "*{.ml,.mli}" matches "foo.mli" == true |}];
  test glob "foo.ml.bak" ~expect:false;
  [%expect {| [pass] "*{.ml,.mli}" matches "foo.ml.bak" == false |}];
  test glob "foo.mlis" ~expect:false;
  [%expect {| [pass] "*{.ml,.mli}" matches "foo.mlis" == false |}]
;;
