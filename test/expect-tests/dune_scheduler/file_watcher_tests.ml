open Stdune
module File_watcher = Dune_scheduler.File_watcher
module Event = Dune_scheduler.Event
module Fsevents = Dune_scheduler.For_tests.Fsevents
module Watch_trie = File_watcher.For_tests.Watch_trie

let of_string = Path.External.of_string

let print_entries ?label entries =
  Option.iter label ~f:(fun label -> Printf.printf "%s:\n" label);
  List.map entries ~f:(fun (path, value) -> Path.External.to_string path, value)
  |> List.sort ~compare:(fun (x, _) (y, _) -> String.compare x y)
  |> List.iter ~f:(fun (path, value) -> Printf.printf "%s -> %s\n" path value)
;;

let insert_lazy_exn t path value =
  match Watch_trie.add t (of_string path) value with
  | Under_existing_node -> Code_error.raise "unexpected existing node" []
  | Inserted { new_t; _ } -> new_t
;;

let insert_exn t path value = insert_lazy_exn t path (lazy value)

let sample () =
  let t = insert_exn Watch_trie.empty "/a/b" "ab" in
  let t = insert_exn t "/a/c" "ac" in
  insert_exn t "/d" "d"
;;

let expect_under_existing t path value message =
  match Watch_trie.add t (of_string path) value with
  | Under_existing_node -> Printf.printf "%s\n" message
  | Inserted _ -> Code_error.raise "unexpected insertion" []
;;

let%expect_test "inserting independent watches" =
  print_entries (Watch_trie.to_list (sample ()));
  [%expect
    {|
    /a/b -> ab
    /a/c -> ac
    /d -> d
    |}]
;;

let%expect_test "inserting an ancestor removes descendants" =
  match Watch_trie.add (sample ()) (of_string "/a") (lazy "a") with
  | Under_existing_node -> Code_error.raise "unexpected existing node" []
  | Inserted { new_t; removed } ->
    print_entries ~label:"removed" removed;
    print_entries ~label:"remaining" (Watch_trie.to_list new_t);
    [%expect
      {|
      removed:
      /a/b -> ab
      /a/c -> ac
      remaining:
      /a -> a
      /d -> d
      |}]
;;

let%expect_test "existing watches cover descendants and themselves" =
  let forced = ref [] in
  let value s =
    lazy
      (forced := s :: !forced;
       s)
  in
  let t = insert_lazy_exn Watch_trie.empty "/a" (value "a") in
  let print_forced () =
    !forced |> List.rev |> String.concat ~sep:", " |> Printf.printf "forced: %s\n"
  in
  print_forced ();
  expect_under_existing t "/a/b" (value "ab") "descendant ignored";
  expect_under_existing t "/a" (value "a2") "same path ignored";
  print_forced ();
  [%expect
    {|
    forced: a
    descendant ignored
    same path ignored
    forced: a
    |}]
;;

let%expect_test "root watch covers descendants" =
  let p = Path.External.of_string in
  let t =
    match Watch_trie.add Watch_trie.empty (p "/") (lazy "root") with
    | Under_existing_node -> Code_error.raise "unexpected existing node" []
    | Inserted { new_t; removed = [] } -> new_t
    | Inserted { removed = _ :: _; _ } -> Code_error.raise "unexpected removed watches" []
  in
  (match Watch_trie.add t (p "/tmp") (lazy "tmp") with
   | Under_existing_node -> Printf.printf "covered by root\n"
   | Inserted _ -> Printf.printf "inserted separate watch\n");
  [%expect {| covered by root |}]
;;

let%expect_test "watch exclusion patterns" =
  let should_exclude =
    File_watcher.For_tests.create_should_exclude_predicate
      ~watch_exclusions:File_watcher.standard_watch_exclusions
  in
  let test string =
    Printf.printf "should_exclude(%s) = %b\n" string (should_exclude string)
  in
  test "file.ml";
  test "dir/file.ml";
  test "4913";
  test "dir/4913";
  test "4913.ml";
  test "84913";
  test "_opam";
  test "dir/_opam";
  test "this_is_not_opam";
  test "#file#";
  test "dir/#file#";
  test "dir/#subdir#/file";
  test "#12345";
  test "dir/#12345";
  test "#12345.ml";
  test "foo#12345";
  test "#foo";
  test ".#file";
  test ".#foobar.ml";
  test "dir/.#file";
  test "dir/.#subdir/file";
  test ".git";
  test ".git/HEAD";
  test "dir/.git";
  test "dir/.git/HEAD";
  test ".gitignore";
  test "dir/.gitignore";
  test "dir/.gitattributes";
  test "dir/.github/ci.yml";
  test "dir/xgit";
  test ".hg";
  test "dir/.hg";
  test "dir/.hg/dirstate";
  test "dir/.hgignore";
  test "dir/xhg";
  test "_opam/foo";
  test "_opam_foo";
  test "dir/_opam.ml";
  test "_esy/foo";
  test "_esy_foo";
  test "dir/_esy.ml";
  [%expect
    {|
    should_exclude(file.ml) = false
    should_exclude(dir/file.ml) = false
    should_exclude(4913) = true
    should_exclude(dir/4913) = true
    should_exclude(4913.ml) = false
    should_exclude(84913) = false
    should_exclude(_opam) = true
    should_exclude(dir/_opam) = true
    should_exclude(this_is_not_opam) = false
    should_exclude(#file#) = true
    should_exclude(dir/#file#) = true
    should_exclude(dir/#subdir#/file) = false
    should_exclude(#12345) = true
    should_exclude(dir/#12345) = true
    should_exclude(#12345.ml) = false
    should_exclude(foo#12345) = false
    should_exclude(#foo) = false
    should_exclude(.#file) = true
    should_exclude(.#foobar.ml) = true
    should_exclude(dir/.#file) = true
    should_exclude(dir/.#subdir/file) = true
    should_exclude(.git) = true
    should_exclude(.git/HEAD) = true
    should_exclude(dir/.git) = true
    should_exclude(dir/.git/HEAD) = true
    should_exclude(.gitignore) = false
    should_exclude(dir/.gitignore) = false
    should_exclude(dir/.gitattributes) = false
    should_exclude(dir/.github/ci.yml) = false
    should_exclude(dir/xgit) = false
    should_exclude(.hg) = true
    should_exclude(dir/.hg) = true
    should_exclude(dir/.hg/dirstate) = true
    should_exclude(dir/.hgignore) = false
    should_exclude(dir/xhg) = false
    should_exclude(_opam/foo) = true
    should_exclude(_opam_foo) = false
    should_exclude(dir/_opam.ml) = false
    should_exclude(_esy/foo) = true
    should_exclude(_esy_foo) = false
    should_exclude(dir/_esy.ml) = false
    |}]
;;

let%expect_test "fsevents standard event handling" =
  let print
        ?(should_exclude = Fun.const false)
        ?(path = Path.source (Path.Source.relative Path.Source.root "x"))
        (action : Fsevents.Event.Action.t)
        (kind : Fsevents.Event.Kind.t)
    =
    match
      File_watcher.For_tests.fsevents_standard_event ~should_exclude ~action ~kind path
    with
    | None -> print_endline "None"
    | Some Event.File_watcher_event.Queue_overflow -> print_endline "Queue_overflow"
    | Some (Event.File_watcher_event.Fs_memo_event event) ->
      Event.Fs_memo_event.to_dyn event |> Dyn.to_string |> print_endline
  in
  print Modify File;
  print Rename Dir;
  print Remove Dir;
  print Unknown Dir;
  print Modify Dir_and_descendants;
  print Create File ~path:(Path.build (Path.Build.relative Path.Build.root "x"));
  print Create File ~should_exclude:(Fun.const true);
  [%expect
    {|
    { path = In_source_tree "x"; kind = File_changed }
    Queue_overflow
    Queue_overflow
    Queue_overflow
    Queue_overflow
    None
    None
    |}]
;;

let%expect_test "parent_directory" =
  let print_parent_directory path =
    let path = Path.External.of_string path in
    let result =
      match File_watcher.For_tests.parent_directory path with
      | None -> "none"
      | Some dir -> Filename.basename (Path.External.to_string dir)
    in
    Printf.printf "%s -> %s\n" (Filename.basename (Path.External.to_string path)) result
  in
  let cwd = Unix.getcwd () in
  let dir = Filename.concat cwd "parent-directory" in
  (try Unix.mkdir dir 0o755 with
   | Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let file = Filename.concat dir "file.ml" in
  close_out (open_out file);
  print_parent_directory dir;
  print_parent_directory file;
  [%expect
    {|
    parent-directory -> parent-directory
    file.ml -> parent-directory
    |}]
;;
