open Stdune

let () = Dune_tests_common.init ()

let with_build_dir name f =
  let dir = Path.Build.relative Path.Build.root name in
  Path.rm_rf (Path.build dir);
  Path.mkdir_p (Path.build dir);
  Exn.protect ~f:(fun () -> f dir) ~finally:(fun () -> Path.rm_rf (Path.build dir))
;;

let%expect_test
    "scan_contents records empty dirs and preserves files across empty subdirs"
  =
  (* 1. Missing directory *)
  let missing = Path.Build.relative Path.Build.root "scan_contents_missing" in
  Path.rm_rf (Path.build missing);
  let files, empty_dirs = Dune_rules.Pkg_rules.For_tests.scan_contents missing in
  Printf.printf
    "missing dir: files=%d empty_dirs=%d\n"
    (Path.Build.Set.cardinal files)
    (Path.Build.Set.cardinal empty_dirs);
  (* 2. Single empty subdirectory *)
  with_build_dir "scan_contents_empty" (fun dir ->
    let empty = Path.Build.relative dir "empty" in
    Path.mkdir_p (Path.build empty);
    let files, empty_dirs = Dune_rules.Pkg_rules.For_tests.scan_contents dir in
    Printf.printf
      "single empty dir: files=%d empty_dirs=%b\n"
      (Path.Build.Set.cardinal files)
      (Path.Build.Set.equal empty_dirs (Path.Build.Set.singleton empty)));
  (* 3. Sibling files alongside empty subdirectories *)
  with_build_dir "scan_contents_siblings" (fun dir ->
    let expected_files = ref Path.Build.Set.empty in
    let expected_empty = ref Path.Build.Set.empty in
    for i = 0 to 9 do
      let a = Path.Build.relative dir (Printf.sprintf "a%02d.txt" i) in
      Io.write_file_exn (Path.build a) "x";
      expected_files := Path.Build.Set.add !expected_files a;
      let e = Path.Build.relative dir (Printf.sprintf "e%02d" i) in
      Path.mkdir_p (Path.build e);
      expected_empty := Path.Build.Set.add !expected_empty e;
      let z = Path.Build.relative dir (Printf.sprintf "z%02d.txt" i) in
      Io.write_file_exn (Path.build z) "x";
      expected_files := Path.Build.Set.add !expected_files z
    done;
    let files, empty_dirs = Dune_rules.Pkg_rules.For_tests.scan_contents dir in
    Printf.printf
      "siblings: all_files=%b all_empty_dirs=%b\n"
      (Path.Build.Set.equal files !expected_files)
      (Path.Build.Set.equal empty_dirs !expected_empty));
  (* 4. Subdirectory containing both a file and a nested empty subdirectory *)
  with_build_dir "scan_contents_nested" (fun dir ->
    let sub = Path.Build.relative dir "sub" in
    let sub_file = Path.Build.relative sub "b.txt" in
    let nested_empty = Path.Build.relative sub "nested_empty" in
    Path.mkdir_p (Path.build nested_empty);
    Io.write_file_exn (Path.build sub_file) "x";
    let files, empty_dirs = Dune_rules.Pkg_rules.For_tests.scan_contents dir in
    Printf.printf
      "nested: all_files=%b nested_empty=%b\n"
      (Path.Build.Set.equal files (Path.Build.Set.singleton sub_file))
      (Path.Build.Set.equal empty_dirs (Path.Build.Set.singleton nested_empty)));
  (* 5. Unsupported directory content (symlink) *)
  with_build_dir "scan_contents_symlink" (fun dir ->
    let target = Path.Build.relative dir "a.txt" in
    let link = Path.Build.relative dir "link" in
    Io.write_file_exn (Path.build target) "x";
    Unix.symlink "a.txt" (Path.Build.to_string link);
    match Dune_rules.Pkg_rules.For_tests.scan_contents dir with
    | _ -> Printf.printf "symlink: unexpectedly succeeded\n"
    | exception Code_error.E err ->
      Printf.printf "symlink: %s\n" (Dyn.to_string (Code_error.to_dyn err)));
  [%expect
    {|
    missing dir: files=0 empty_dirs=0
    single empty dir: files=0 empty_dirs=true
    siblings: all_files=true all_empty_dirs=true
    nested: all_files=true nested_empty=true
    symlink: ("Unsupported directory content",
     { path = In_build_dir "scan_contents_symlink/link"; file_kind = S_LNK })
    |}]
;;
