open Stdune

let () = Dune_tests_common.init ()

(* Testing patch prefix parsing *)

let test p =
  Dune_patch.For_tests.prefix_of_patch ~patch_loc:Loc.none p |> Printf.printf "prefix: %d"
;;

let%expect_test "prefix_of_patch - basic" =
  (* "--- a/foo.ml", "+++ b/foo.ml" *)
  test Patch_examples.basic;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - subdirectory" =
  (* "--- a/dir/foo.ml", "+++ b/dir/foo.ml" *)
  test Patch_examples.subdirectory;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - combined" =
  (* Combined basic + subdirectory *)
  test Patch_examples.combined;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - new_file" =
  (* "--- /dev/null", "+++ b/foo.ml" *)
  test Patch_examples.new_file;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - delete_file" =
  (* "--- a/foo.ml", "+++ /dev/null" *)
  test Patch_examples.delete_file;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - unified" =
  (* "--- a/foo.ml", "+++ b/foo.ml" (unified format) *)
  test Patch_examples.unified;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - no_prefix" =
  (* "--- foo.ml", "+++ foo.ml" (no prefix) *)
  test Patch_examples.no_prefix;
  [%expect {| prefix: 0 |}]
;;

let%expect_test "prefix_of_patch - random_prefix" =
  (* "--- bar/foo.ml", "+++ baz/foo.ml" (custom prefix) *)
  test Patch_examples.random_prefix;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - spaces" =
  (* "--- a/foo bar", "+++ b/foo bar" (spaces in filename) *)
  test Patch_examples.spaces;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - unified_spaces" =
  (* "--- \"a/foo bar\"", "+++ \"b/foo bar\"" (quoted spaces) *)
  test Patch_examples.unified_spaces;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - hello_world" =
  (* "--- /dev/null", "+++ b/foo.ml" *)
  test Patch_examples.hello_world;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - rename_patch" =
  (* No --- or +++ lines, but diff --git header implies p=1 *)
  test Patch_examples.rename_patch;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - git_ext_delete_only" =
  (* "--- a/foo.ml", "+++ /dev/null" *)
  test Patch_examples.git_ext_delete_only;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - git_ext_create_only" =
  (* "--- /dev/null", "+++ b/foo.ml" *)
  test Patch_examples.git_ext_create_only;
  [%expect {| prefix: 1 |}]
;;

let%expect_test "prefix_of_patch - edit_with_rename" =
  (* "--- a/source.ml", "+++ b/target.ml" *)
  test Patch_examples.edit_with_rename;
  [%expect {| prefix: 1 |}]
;;

let test_parse patch =
  test patch;
  print_endline "";
  match
    Dune_patch.For_tests.parse_patches
      ~loc:Loc.none
      ~patch_file:(Path.of_string "test.patch")
      patch
  with
  | patches -> printfn "parsed: %d" (List.length patches)
  | exception User_error.E msg ->
    Format.printf "error: %a@." Pp.to_fmt (User_message.pp msg)
;;

let%expect_test "prefix_of_patch - create without prefix" =
  test_parse
    {|--- /dev/null
+++ foo.ml
@@ -0,0 +1,1 @@
+let x = 1
|};
  [%expect
    {|
    prefix: 0
    parsed: 1
    |}]
;;

let%expect_test "prefix_of_patch - delete without prefix" =
  test_parse
    {|--- foo.ml
+++ /dev/null
@@ -1,1 +0,0 @@
-let x = 1
|};
  [%expect
    {|
    prefix: 0
    parsed: 1
    |}]
;;

let%expect_test "prefix_of_patch - hunk body lines starting with -- and ++" =
  let show_ops patch =
    match
      Dune_patch.For_tests.parse_patches
        ~loc:Loc.none
        ~patch_file:(Path.of_string "test.patch")
        patch
    with
    | patches ->
      let p = Dune_patch.For_tests.prefix_of_patch ~patch_loc:Loc.none patch in
      printfn "prefix: %d" p;
      List.iter patches ~f:(fun (patch : Patch.t) ->
        Format.printf "op: %a@." Patch.pp_operation patch.operation)
    | exception User_error.E msg ->
      Format.printf "error: %a@." Pp.to_fmt (User_message.pp msg)
  in
  show_ops
    {|diff --git a/foo.ml b/foo.ml
--- a/foo.ml
+++ b/foo.ml
@@ -1,1 +1,1 @@
--- t
+++ r
|};
  show_ops
    {|diff --git a/foo.ml b/foo.ml
--- a/foo.ml
+++ b/foo.ml
@@ -1,1 +1,1 @@
--- /etc/passwd
+++ /etc/passwd
|};
  [%expect
    {|
    prefix: 0
    op: --- a/foo.ml
    +++ b/foo.ml

    error: File "test.patch", line 1, characters 0-0:
           Error: Absolute path "/etc/passwd" in patch file is not allowed.
    |}]
;;
