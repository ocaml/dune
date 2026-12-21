open Stdune
open Path
open Dune_tests_common

let () = Dune_tests_common.init ()
let r = Path.(relative root)
let e = Path.of_filename_relative_to_initial_cwd
let pp_path_local fmt l = Format.pp_print_string fmt (Path.Local.to_string l)

let of_filename_relative_to_initial_cwd s =
  Path.of_filename_relative_to_initial_cwd s |> Path.to_dyn |> print_dyn
;;

let external_relative a b =
  Path.External.relative (Path.External.of_string a) b
  |> Path.External.to_string
  |> print_endline
;;

let external_relative_fname a b =
  Path.External.relative_fname (Path.External.of_string a) (Filename.of_string_exn b)
  |> Path.External.to_string
  |> print_endline
;;

let external_append_local a b =
  Path.External.append_local (Path.External.of_string a) b
  |> Path.External.to_string
  |> print_endline
;;

let external_basename s =
  match Path.External.basename (Path.External.of_string s) with
  | basename -> print_endline (Filename.to_string basename)
  | exception Code_error.E _ -> print_endline "invalid"
;;

let local_of_string s =
  match Path.Local.of_string s with
  | path ->
    printfn
      "%S -> %S%s"
      s
      (Path.Local.to_string path)
      (if Path.Local.is_root path then " (root)" else "")
  | exception User_error.E _ -> printfn "%S -> outside workspace" s
;;

let descendant p ~of_ = Dyn.option Path.to_dyn (Path.descendant p ~of_) |> print_dyn
let is_descendant p ~of_ = Dyn.bool (Path.is_descendant p ~of_) |> print_dyn

let reach p ~from =
  let p = Path.of_string p in
  let from = Path.of_string from in
  let open Dyn in
  let reach = Path.reach p ~from in
  string reach |> print_dyn
;;

let reach_for_running p ~from = Path.reach_for_running p ~from |> Dyn.string |> print_dyn
let relative p s = Path.to_dyn (Path.relative p s) |> print_dyn
let append_source x y = Path.append_source x y |> Path.to_dyn |> print_dyn

let drop_build_context p =
  let open Dyn in
  Path.drop_build_context p |> option Path.Source.to_dyn |> print_dyn
;;

let local_part p = Path.local_part p |> Path.Local.to_dyn |> print_dyn

let%expect_test "local path parsing produces canonical representations" =
  List.iter
    [ ""
    ; "."
    ; "foo"
    ; "foo/bar"
    ; "./foo"
    ; "foo/./bar"
    ; "foo//bar/"
    ; "foo/../bar"
    ; "foo/.."
    ; ".."
    ; "../foo"
    ]
    ~f:local_of_string;
  [%expect
    {|
    "" -> "." (root)
    "." -> "." (root)
    "foo" -> "foo"
    "foo/bar" -> "foo/bar"
    "./foo" -> "foo"
    "foo/./bar" -> "foo/bar"
    "foo//bar/" -> "foo/bar"
    "foo/../bar" -> "bar"
    "foo/.." -> "." (root)
    ".." -> outside workspace
    "../foo" -> outside workspace
    |}]
;;

let%expect_test "Path.Local.is_canonicalized" =
  List.iter
    [ ""
    ; "."
    ; ".."
    ; "..."
    ; "foo"
    ; ".foo"
    ; "foo."
    ; "foo/bar"
    ; "/foo"
    ; "foo/"
    ; "./foo"
    ; "foo/."
    ; "foo/./bar"
    ; "foo//bar"
    ; "foo/../bar"
    ; "foo/.."
    ; "../foo"
    ]
    ~f:(fun s -> printfn "%S -> %b" s (Path.Local.is_canonicalized s));
  [%expect
    {|
    "" -> false
    "." -> false
    ".." -> false
    "..." -> true
    "foo" -> true
    ".foo" -> true
    "foo." -> true
    "foo/bar" -> true
    "/foo" -> false
    "foo/" -> false
    "./foo" -> false
    "foo/." -> false
    "foo/./bar" -> false
    "foo//bar" -> false
    "foo/../bar" -> false
    "foo/.." -> false
    "../foo" -> false
    |}]
;;

let%expect_test "canonical local component boundaries" =
  let option f = function
    | None -> "none"
    | Some value -> f value
  in
  List.iter [ "."; "one"; "one/two" ] ~f:(fun input ->
    let path = Path.Local.of_string input in
    let parent = Path.Local.parent path |> option Path.Local.to_string in
    let basename = Path.Local.basename_opt path |> option Filename.to_string in
    let first =
      Path.Local.split_first_component path
      |> option (fun (first, rest) ->
        sprintf "%s,%s" (Filename.to_string first) (Path.Local.to_string rest))
    in
    printfn "%s: parent=%s basename=%s first=%s" input parent basename first);
  [%expect
    {|
    .: parent=none basename=none first=none
    one: parent=. basename=one first=one,.
    one/two: parent=one basename=two first=one,two
    |}]
;;

let%expect_test "normalize relative path separators" =
  List.iter
    [ "foo//bar/"; "./foo"; "foo///bar//baz"; "foo/./bar"; "foo/../bar" ]
    ~f:(fun path -> Path.relative Path.root path |> Path.to_dyn |> print_dyn);
  [%expect
    {|
    In_source_tree "foo/bar"
    In_source_tree "foo"
    In_source_tree "foo/bar/baz"
    In_source_tree "foo/bar"
    In_source_tree "bar"
    |}]
;;

let%expect_test _ =
  let p = Path.(relative root) "foo" in
  descendant p ~of_:p;
  [%expect
    {|
  Some (In_source_tree ".")
  |}]
;;

let%expect_test _ =
  (* different strings but same length *)
  descendant (r "foo") ~of_:(r "bar");
  [%expect
    {|
  None
  |}]
;;

let%expect_test _ =
  is_descendant (r "foo") ~of_:(r "foo");
  [%expect
    {|
  true
  |}]
;;

let%expect_test _ =
  is_descendant (r "foo") ~of_:(r "foo/");
  [%expect
    {|
  true
  |}]
;;

let%expect_test _ =
  is_descendant (r "foo/") ~of_:(r "foo");
  [%expect
    {|
  true
  |}]
;;

let%expect_test _ =
  is_descendant (r "foo") ~of_:(r "bar");
  [%expect
    {|
  false
  |}]
;;

let%expect_test _ =
  is_descendant (r "foo") ~of_:(r "bar/");
  [%expect
    {|
false
|}]
;;

let%expect_test _ =
  is_descendant (r "foo/") ~of_:(r "bar");
  [%expect
    {|
false
|}]
;;

let%expect_test _ =
  is_descendant (r "glob/foo") ~of_:(r "glob");
  [%expect
    {|
true
|}]
;;

let%expect_test _ =
  is_descendant (r "glob/foo") ~of_:(r "glob/");
  [%expect
    {|
true
|}]
;;

let%expect_test _ =
  is_descendant (e "/foo/bar") ~of_:(e "/foo");
  [%expect
    {|
false
|}]
;;

let%expect_test _ =
  is_descendant (e "/foo/bar") ~of_:(e "/foo/bar");
  [%expect
    {|
false
|}]
;;

let%expect_test _ =
  is_descendant (e "/foo/bar") ~of_:(e "/foo/bar/");
  [%expect
    {|
false
|}]
;;

let%expect_test _ =
  is_descendant (e "/foo/bar/") ~of_:(e "/foo/bar");
  [%expect
    {|
false
|}]
;;

let%expect_test _ =
  is_descendant (e "/foo/bar") ~of_:(e "/");
  [%expect
    {|
false
|}]
;;

let%expect_test _ =
  descendant (r "foo") ~of_:(r "foo/");
  [%expect
    {|
Some (In_source_tree ".")
|}]
;;

let%expect_test _ =
  descendant (r "foo/") ~of_:(r "foo");
  [%expect
    {|
Some (In_source_tree ".")
|}]
;;

let%expect_test _ =
  descendant (r "foo/bar") ~of_:(r "foo");
  [%expect
    {|
Some (In_source_tree "bar")
|}]
;;

let%expect_test _ =
  descendant Path.root ~of_:(r "foo");
  [%expect
    {|
None
|}]
;;

let%expect_test _ =
  descendant Path.root ~of_:Path.root;
  [%expect
    {|
Some (In_source_tree ".")
|}]
;;

let%expect_test _ =
  descendant (r "foo") ~of_:Path.root;
  [%expect
    {|
Some (In_source_tree "foo")
|}]
;;

let%expect_test _ =
  descendant (Path.relative build_dir "foo") ~of_:root;
  [%expect
    {|
None
|}]
;;

let%expect_test _ =
  descendant (Path.relative build_dir "foo") ~of_:(Path.of_string "/foo/bar");
  [%expect
    {|
None
|}]
;;

let%expect_test _ =
  descendant (Path.relative build_dir "foo/bar") ~of_:build_dir;
  [%expect
    {|
Some (In_source_tree "foo/bar")
|}]
;;

let%expect_test _ =
  descendant (Path.relative build_dir "foo/bar") ~of_:(Path.relative build_dir "foo");
  [%expect
    {|
Some (In_source_tree "bar")
|}]
;;

let%expect_test _ =
  descendant (Path.relative build_dir "foo/bar") ~of_:(Path.relative build_dir "foo");
  [%expect
    {|
Some (In_source_tree "bar")
|}]
;;

let%expect_test _ =
  descendant (Path.of_string "/foo/bar") ~of_:(Path.of_string "/foo");
  [%expect
    {|
None
|}]
;;

let check_on_win_or_unix output ~wind ~unix =
  let expected = String.trim (if Sys.win32 then wind else unix) in
  let output = String.trim output in
  if not (String.equal output expected)
  then
    Code_error.raise
      "output mismatch"
      [ "expected", String expected; "got", String output ]
;;

let%expect_test _ =
  reach "/foo/baz" ~from:"/foo/bar";
  check_on_win_or_unix [%expect.output] ~wind:{| "/foo/baz" |} ~unix:{| "../baz" |}
;;

let check_external_reach_on_windows ~to_ ~from ~expected =
  if Sys.win32
  then (
    let actual = Path.reach (e to_) ~from:(e from) in
    if not (String.equal actual expected)
    then printfn "reach %S from %S: expected %S, got %S" to_ from expected actual)
;;

let%expect_test "external path reach on Windows" =
  check_external_reach_on_windows ~to_:"/foo/baz" ~from:"/foo/bar" ~expected:"/foo/baz";
  check_external_reach_on_windows
    ~to_:{|\foo\baz|}
    ~from:"/foo/bar"
    ~expected:{|\foo\baz|};
  check_external_reach_on_windows
    ~to_:{|C:\foo\baz|}
    ~from:"c:/foo/bar"
    ~expected:{|C:\foo\baz|};
  check_external_reach_on_windows ~to_:"C:/foo" ~from:"D:/bar" ~expected:"C:/foo";
  check_external_reach_on_windows
    ~to_:{|C:foo\baz|}
    ~from:{|C:foo\bar|}
    ~expected:{|C:foo\baz|};
  check_external_reach_on_windows
    ~to_:{|\\server\share\foo\baz|}
    ~from:{|\\SERVER\SHARE\foo\bar|}
    ~expected:{|\\server\share\foo\baz|};
  check_external_reach_on_windows
    ~to_:{|\\server\other\foo|}
    ~from:{|\\server\share\bar|}
    ~expected:{|\\server\other\foo|};
  check_external_reach_on_windows
    ~to_:{|\\?\C:\foo\baz|}
    ~from:{|\\?\c:\foo\bar|}
    ~expected:{|\\?\C:\foo\baz|};
  check_external_reach_on_windows
    ~to_:{|\\?\UNC\server\share\foo\baz|}
    ~from:{|\\?\unc\SERVER\SHARE\foo\bar|}
    ~expected:{|\\?\UNC\server\share\foo\baz|};
  check_external_reach_on_windows ~to_:"/foo" ~from:"C:/bar" ~expected:"/foo";
  [%expect {| |}]
;;

let%expect_test _ =
  reach "/foo/bar" ~from:"baz";
  [%expect
    {|
"/foo/bar"
|}]
;;

let%expect_test _ =
  reach "bar/foo" ~from:"bar/baz/y";
  [%expect
    {|
"../../foo"
|}]
;;

let%expect_test _ =
  reach "foo" ~from:"foo";
  [%expect
    {|
"."
|}]
;;

let%expect_test _ =
  reach "bar/foo" ~from:"bar/foo";
  [%expect
    {|
"."
|}]
;;

let%expect_test _ =
  reach "a/b/x" ~from:"a/b/y";
  [%expect
    {|
"../x"
|}]
;;

let%expect_test _ =
  reach "a/b" ~from:"a/b/x";
  [%expect
    {|
".."
|}]
;;

let%expect_test _ =
  reach "a/b/x" ~from:"a/b";
  [%expect
    {|
"x"
|}]
;;

let%expect_test _ =
  reach "a/b/x/z" ~from:"a/b/y";
  [%expect
    {|
"../x/z"
|}]
;;

let%expect_test _ =
  reach "a/b/y" ~from:"a/b/x/z";
  [%expect
    {|
"../../y"
|}]
;;

let%expect_test _ =
  reach "a/bbb" ~from:"a/b";
  [%expect
    {|
"../bbb"
|}]
;;

let%expect_test _ =
  reach "" ~from:"";
  [%expect
    {|
"."
|}]
;;

let%expect_test _ =
  reach "" ~from:"foo";
  [%expect
    {|
".."
|}]
;;

let%expect_test _ =
  reach "foo" ~from:"";
  [%expect
    {|
"foo"
|}]
;;

let%expect_test _ =
  reach "x/foo" ~from:"bar/x";
  [%expect
    {|
"../../x/foo"
|}]
;;

let%expect_test _ =
  reach "a/x" ~from:"x/b";
  [%expect
    {|
"../../a/x"
|}]
;;

let%expect_test _ =
  reach "default/META.foo" ~from:"default";
  [%expect
    {|
"META.foo"
|}]
;;

let%expect_test _ =
  reach "default/av" ~from:"default/avdevice";
  [%expect
    {|
"../av"
|}]
;;

let%expect_test _ =
  relative (Path.of_string "relative") "/absolute/path";
  [%expect
    {|
External "/absolute/path"
|}]
;;

let%expect_test _ =
  relative (Path.of_string "/abs1") "/abs2";
  [%expect
    {|
External "/abs2"
|}]
;;

let%expect_test _ =
  relative (of_string "/abs1") "";
  [%expect
    {|
External "/abs1"
|}]
;;

let%expect_test _ =
  relative root "/absolute/path";
  [%expect
    {|
External "/absolute/path"
|}]
;;

let%expect_test _ =
  of_filename_relative_to_initial_cwd "/absolute/path";
  [%expect
    {|
External "/absolute/path"
|}]
;;

let%expect_test "external basename validates filename invariants" =
  external_basename "/";
  external_basename "/absolute/path";
  [%expect
    {|
invalid
path
|}]
;;

let%expect_test _ =
  Path.is_managed (e "relative/path") |> Dyn.bool |> print_dyn;
  [%expect
    {|
false
|}]
;;

let%expect_test _ =
  append_source Path.build_dir (Path.Source.relative Path.Source.root "foo");
  [%expect
    {|
In_build_dir "foo"
|}]
;;

let%expect_test _ =
  append_source Path.root (Path.Source.relative Path.Source.root "foo");
  [%expect
    {|
In_source_tree "foo"
|}]
;;

let%expect_test _ =
  append_source (Path.of_string "/root") (Path.Source.relative Path.Source.root "foo");
  [%expect
    {|
External "/root/foo"
|}]
;;

let%expect_test _ =
  Path.rm_rf (Path.of_string "/does/not/exist/foo/bar/baz") |> Dyn.unit |> print_dyn;
  [%expect.unreachable]
[@@expect.uncaught_exn
  {|
  ( "(\"Path.rm_rf called on external dir\",\
   \n { t = External \"/does/not/exist/foo/bar/baz\" })") |}]
;;

let%expect_test _ =
  drop_build_context (Path.relative Path.build_dir "foo/bar");
  [%expect
    {|
Some (In_source_tree "bar")
|}]
;;

let%expect_test _ =
  drop_build_context (Path.of_string "foo/bar");
  [%expect
    {|
None
|}]
;;

let%expect_test _ =
  drop_build_context (e "/foo/bar");
  [%expect
    {|
None
|}]
;;

let%expect_test _ =
  drop_build_context Path.build_dir;
  [%expect
    {|
None
|}]
;;

let%expect_test _ =
  Path.is_in_build_dir Path.build_dir |> Dyn.bool |> print_dyn;
  [%expect
    {|
true
|}]
;;

let%expect_test _ =
  Path.reach_for_running Path.build_dir ~from:Path.root |> Dyn.string |> print_dyn;
  [%expect
    {|
"./_build"
|}]
;;

let%expect_test _ =
  reach_for_running
    (Path.relative build_dir "foo/baz")
    ~from:(Path.relative build_dir "foo/bar/baz");
  [%expect
    {|
"../../baz"
|}]
;;

let%expect_test _ =
  reach_for_running (e "/fake/path") ~from:(Path.relative build_dir "foo/bar/baz");
  [%expect
    {|
"/fake/path"
|}]
;;

let%expect_test _ =
  reach_for_running (e "/fake/path") ~from:(e "/external/build/foo/bar/baz");
  [%expect
    {|
"/fake/path"
|}]
;;

let%expect_test _ =
  reach_for_running (Path.relative root "foo") ~from:(Path.relative root "foo");
  [%expect
    {|
"."
|}]
;;

let%expect_test _ =
  relative Path.root "_build";
  [%expect
    {|
In_build_dir "."
|}]
;;

let%expect_test _ =
  (* This is not right, but kind of annoying to fix :/ *)
  relative (r "foo") "../_build";
  [%expect
    {|
In_build_dir "."
|}]
;;

let%expect_test _ =
  local_part (Path.of_string "/c/d");
  [%expect
    {|
"c/d"
|}]
;;

let%expect_test _ =
  local_part (r "c/d");
  [%expect
    {|
"c/d"
|}]
;;

let%expect_test _ =
  Path.Build.extract_first_component Path.Build.root
  |> Dyn.(option (pair Filename.to_dyn Local.to_dyn))
  |> print_dyn;
  [%expect
    {|
None
|}]
;;

let%expect_test "drop prefix" =
  Path.drop_prefix ~prefix:(r "foo/bar") (r "foo/bar/baz")
  |> Dyn.option Path.Local.to_dyn
  |> print_dyn;
  [%expect {| Some "baz" |}]
;;

let%expect_test "drop external prefix" =
  Path.drop_prefix
    ~prefix:(Path.of_filename_relative_to_initial_cwd "foo/bar")
    (Path.of_filename_relative_to_initial_cwd "foo/bar/baz")
  |> Dyn.option Path.Local.to_dyn
  |> print_dyn;
  [%expect {| Some "baz" |}]
;;

let%expect_test "drop prefix as substring" =
  Path.drop_prefix ~prefix:(r "foo/bar") (r "foo/barbaz")
  |> Dyn.option Path.Local.to_dyn
  |> print_dyn;
  [%expect {| None |}]
;;

let%expect_test "drop external prefix as substring" =
  Path.drop_prefix
    ~prefix:(Path.of_filename_relative_to_initial_cwd "foo/bar")
    (Path.of_filename_relative_to_initial_cwd "foo/barbaz")
  |> Dyn.option Path.Local.to_dyn
  |> print_dyn;
  [%expect {| None |}]
;;

let%expect_test "drop entire path" =
  let path = r "foo/bar" in
  Path.drop_prefix ~prefix:path path |> Dyn.option Path.Local.to_dyn |> print_dyn;
  [%expect {| Some "." |}]
;;

let%expect_test "drop entire external path" =
  let path = Path.of_filename_relative_to_initial_cwd "foo/bar" in
  Path.drop_prefix ~prefix:path path |> Dyn.option Path.Local.to_dyn |> print_dyn;
  [%expect {| Some "." |}]
;;

let%expect_test "drop prefix with a trailing /" =
  Path.drop_prefix ~prefix:(Path.of_string "/a/b/c/") (Path.of_string "/a/b/c/d/e")
  |> Dyn.option Path.Local.to_dyn
  |> print_dyn;
  [%expect {| Some "d/e" |}]
;;

let%expect_test "drop prefix followed by several separators" =
  let drop_prefix path ~prefix =
    Path.drop_prefix ~prefix:(Path.of_string prefix) (Path.of_string path)
    |> Dyn.option Path.Local.to_dyn
    |> print_dyn
  in
  drop_prefix "/a/b//c" ~prefix:"/a/b";
  drop_prefix "/a/b//c" ~prefix:"/a/b/";
  drop_prefix "/a/b//" ~prefix:"/a/b";
  [%expect
    {|
    Some "c"
    Some "c"
    Some "."
    |}]
;;

let%expect_test "external relative plain" =
  external_relative "/root" "foo/bar";
  [%expect {| /root/foo/bar |}]
;;

let%expect_test "external relative dot-slash multi" =
  external_relative "/root" "./foo/bar";
  [%expect {| /root/foo/bar |}]
;;

let%expect_test "external relative dot" =
  external_relative "/root" ".";
  [%expect {| /root |}]
;;

let%expect_test "external relative single" =
  external_relative "/root" "foo";
  [%expect {| /root/foo |}]
;;

let%expect_test "external relative deep" =
  external_relative "/root/sub" "foo/bar/baz";
  [%expect {| /root/sub/foo/bar/baz |}]
;;

let%expect_test "external relative dot-slash single" =
  external_relative "/root" "./foo";
  [%expect {| /root/foo |}]
;;

let%expect_test "external append_local multi" =
  external_append_local "/root" (Path.Local.of_string "foo/bar");
  [%expect {| /root/foo/bar |}]
;;

let%expect_test "external append_local root" =
  external_append_local "/root" Path.Local.root;
  [%expect {| /root |}]
;;

let%expect_test "path relative external dot-slash" =
  relative (Path.of_string "/ext") "./foo/bar";
  [%expect {| External "/ext/foo/bar" |}]
;;

let%expect_test "path relative external plain" =
  relative (Path.of_string "/ext") "foo";
  [%expect {| External "/ext/foo" |}]
;;

let%expect_test "external relative filename" =
  external_relative_fname "/root/" "foo";
  external_relative_fname "/" "foo";
  [%expect
    {|
    /root/foo
    /foo
    |}]
;;

let%expect_test "external relative trailing slash" =
  external_relative "/root/" "foo/bar";
  [%expect {| /root/foo/bar |}]
;;

let%expect_test "external relative trailing slash dot-slash" =
  external_relative "/root/" "./foo";
  [%expect {| /root/foo |}]
;;

let%expect_test "external relative dot-slash only" =
  external_relative "/root" "./";
  [%expect {| /root |}]
;;

let%expect_test "Path.map_extension dropping extension" =
  let test p =
    match
      Path.map_extension p ~f:(fun _ -> Filename.Extension.Or_empty.of_string_exn "")
    with
    | p -> print_dyn (Path.to_dyn p)
    | exception Code_error.E _ -> print_endline "raised Code_error"
  in
  test (Path.of_string "foo.ml");
  test (Path.of_string "_build/default/foo.ml");
  test (Path.of_string "/abs/foo.ml");
  [%expect
    {|
    In_source_tree "foo"
    In_build_dir "default/foo"
    External "/abs/foo"
    |}]
;;

let%expect_test "Path.drop_prefix from Path.root" =
  Path.drop_prefix (Path.of_string "foo/bar") ~prefix:Path.root
  |> Dyn.option Path.Local.to_dyn
  |> print_dyn;
  Path.drop_prefix Path.root ~prefix:Path.root
  |> Dyn.option Path.Local.to_dyn
  |> print_dyn;
  Path.drop_prefix (Path.of_string "_build/default/foo") ~prefix:Path.root
  |> Dyn.option Path.Local.to_dyn
  |> print_dyn;
  Path.drop_prefix (Path.of_string "/abs/foo") ~prefix:Path.root
  |> Dyn.option Path.Local.to_dyn
  |> print_dyn;
  [%expect
    {|
    Some "foo/bar"
    Some "."
    Some "_build/default/foo"
    None
    |}]
;;

let%expect_test "Path.External.is_descendant on self and trailing slash" =
  let check b ~of_ =
    Printf.printf
      "%b\n"
      (Path.External.is_descendant
         (Path.External.of_string b)
         ~of_:(Path.External.of_string of_))
  in
  check "/foo" ~of_:"/foo";
  check "/foo/bar" ~of_:"/foo/";
  check "/foo/" ~of_:"/foo/";
  check "/foo" ~of_:"/foo/";
  check "/foo/" ~of_:"/foo";
  check "/foobar" ~of_:"/foo";
  [%expect
    {|
    true
    true
    true
    true
    true
    false
    |}]
;;
