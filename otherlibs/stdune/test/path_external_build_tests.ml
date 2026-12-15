open Stdune

(* Tests for path operations when the build directory is an external (absolute)
   path. The existing stdune_unit_tests set build dir to "_build" (In_source_dir),
   so the [External b] branch of [Build.to_string] and cross-tree [reach] are
   never exercised there. This library has its own init because [set_root] and
   [Build.set_build_dir] can only be called once per process. *)

let () =
  Printexc.record_backtrace false;
  Path.set_root (Path.External.of_string "/workspace");
  Path.Build.set_build_dir (Path.Outside_build_dir.of_string "/external-build")
;;

let%expect_test "Build.to_string root" =
  Path.Build.to_string Path.Build.root |> print_endline;
  [%expect {| /external-build |}]
;;

let%expect_test "Build.to_string relative" =
  Path.Build.to_string (Path.Build.relative Path.Build.root "foo/bar") |> print_endline;
  [%expect {| /external-build/foo/bar |}]
;;

let%expect_test "to_absolute_filename source path" =
  Path.to_absolute_filename (Path.relative Path.root "src/main.ml") |> print_endline;
  [%expect {| /workspace/src/main.ml |}]
;;

let%expect_test "to_absolute_filename build path" =
  Path.to_absolute_filename (Path.relative Path.build_dir "foo/bar") |> print_endline;
  [%expect {| /external-build/foo/bar |}]
;;

let%expect_test "reach build from source" =
  Path.reach (Path.relative Path.build_dir "foo") ~from:Path.root |> print_endline;
  [%expect {| /external-build/foo |}]
;;

let%expect_test "reach source from build" =
  Path.reach (Path.relative Path.root "src") ~from:(Path.relative Path.build_dir "foo")
  |> print_endline;
  [%expect {| /workspace/src |}]
;;

let%expect_test "reach_for_running build from source" =
  Path.reach_for_running (Path.relative Path.build_dir "foo/bar") ~from:Path.root
  |> print_endline;
  [%expect {| /external-build/foo/bar |}]
;;

let try_localize_external s =
  match Path.Expert.try_localize_external (Path.of_string s) with
  | p -> Path.to_dyn p |> Dyn.to_string |> print_endline
  | exception Code_error.E e ->
    Code_error.to_dyn_without_loc e |> Dyn.to_string |> print_endline
;;

let%expect_test "try_localize_external" =
  try_localize_external "/workspace";
  try_localize_external "/workspace/";
  try_localize_external "/workspace/src";
  try_localize_external "/workspace//src";
  try_localize_external "/workspace///";
  try_localize_external "/workspace2";
  try_localize_external "/workspace2/src";
  try_localize_external "/external-build";
  try_localize_external "/external-build/default";
  try_localize_external "/external-build//default";
  try_localize_external "/external-build///";
  try_localize_external "/external-build2";
  try_localize_external "/external-build2/default";
  [%expect
    {|
    In_source_tree "."
    In_source_tree "."
    In_source_tree "src"
    In_source_tree "src"
    In_source_tree "."
    External "/workspace2"
    External "/workspace2/src"
    In_build_dir "."
    In_build_dir "default"
    In_build_dir "default"
    In_build_dir "."
    External "/external-build2"
    External "/external-build2/default"
    |}]
;;

let%expect_test "try_localize_external with .." =
  try_localize_external "/workspace/src/../lib";
  try_localize_external "/workspace/src/..";
  try_localize_external "/workspace/..";
  try_localize_external "/workspace/../lib";
  try_localize_external "/workspace/src/../../lib";
  try_localize_external "/external-build/default/../lib";
  try_localize_external "/external-build/../lib";
  [%expect
    {|
    In_source_tree "lib"
    In_source_tree "."
    External "/workspace/.."
    External "/workspace/../lib"
    External "/workspace/src/../../lib"
    In_build_dir "lib"
    External "/external-build/../lib"
    |}]
;;

let%expect_test "try_localize_external with colons" =
  try_localize_external "/workspace:foo";
  try_localize_external "/workspace/:foo";
  [%expect
    {|
    External "/workspace:foo"
    In_source_tree ":foo"
    |}]
;;
