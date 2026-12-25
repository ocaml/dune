open Import
open Fiber.O
open Git_test_utils
module Rev_store = Dune_pkg.Rev_store
module Opam_repo = Dune_pkg.Opam_repo
module OpamUrl = Dune_pkg.OpamUrl

let () =
  Dune_util.override_xdg
    (let env =
       let env =
         Env.update Env.initial ~var:Env.Var._XDG_CACHE_HOME ~f:(fun _ ->
           Some (Path.of_filename_relative_to_initial_cwd ".cache" |> Path.to_string))
       in
       fun var -> Env.get env (Env.Var.of_string var)
     in
     Xdg.create ~env ());
  if not (Config.is_initialized ()) then Config.init String.Map.empty;
  Dune_tests_common.init ()
;;

let%expect_test "fetching non-existent object twice returns consistent results" =
  (* This test checks that fetching a non-existent object twice returns
     consistent errors. *)
  let dir = Temp.create Dir ~prefix:"git-repo-" ~suffix:"" in
  let rev_store = run (fun () -> Rev_store.get) in
  run (fun () -> create_repo_at dir >>| ignore);
  let remote =
    Rev_store.remote
      rev_store
      ~loc:Loc.none
      ~url:(Path.to_string dir |> OpamUrl.parse |> OpamUrl.to_string)
  in
  (* A SHA that definitely doesn't exist *)
  let fake_sha = "0000000000000000000000000000000000000000" in
  let fetch_fake () =
    Rev_store.Object.of_sha1 fake_sha
    |> Option.value_exn
    |> Rev_store.fetch_object rev_store remote
    >>| function
    | Ok _ -> Console.print [ Pp.text "fetch returned Ok (unexpected)" ]
    | Error _ -> Console.print [ Pp.text "fetch returned Error (expected)" ]
  in
  (* First attempt should fail *)
  run (fun () -> fetch_fake ());
  [%expect {| fetch returned Error (expected) |}];
  (* Second attempt should also fail *)
  run (fun () -> fetch_fake ());
  [%expect {| fetch returned Error (expected) |}]
;;

let%expect_test "adding remotes" =
  let dir = Temp.create Dir ~prefix:"git-repo-" ~suffix:"" in
  run (fun () ->
    let* rev_store = Rev_store.get in
    let* _head = create_repo_at dir in
    let opam_url = Path.to_string dir |> OpamUrl.parse in
    Dune_pkg.OpamUrl.resolve opam_url ~loc:Loc.none rev_store
    >>= function
    | Error _ -> Fiber.return @@ print_endline "Unable to find revision"
    | Ok r ->
      print_endline "Successfully found remote";
      Dune_pkg.OpamUrl.fetch_revision opam_url ~loc:Loc.none r rev_store
      >>| (function
       | Error _ -> print_endline "Unable to fetch revision"
       | Ok _ -> print_endline "successfully fetched revision"));
  [%expect
    {|
    Successfully found remote
    successfully fetched revision
     |}]
;;

let%expect_test "fetching an object twice from the store" =
  let dir = Temp.create Dir ~prefix:"git-repo-" ~suffix:"" in
  let write dir file content = Io.write_lines (Path.relative dir file) content in
  (* Initialise revision store *)
  let rev_store = run (fun () -> Rev_store.get) in
  let remote =
    Rev_store.remote
      rev_store
      ~loc:Loc.none
      ~url:(Path.to_string dir |> OpamUrl.parse |> OpamUrl.to_string)
  in
  (* Initialise remote repository *)
  let () = run (fun () -> create_repo_at dir >>| ignore) in
  let get_remote_head dir = git_out ~dir [ "rev-parse"; "HEAD" ] in
  let add_file_to_remote commit_msg dir file contents =
    write dir file contents;
    git ~dir [ "add"; file ] >>> git ~dir [ "commit"; sprintf "-m '%s'" commit_msg ]
  in
  let get_file remote_revision file expected_file_content =
    let* at_rev =
      Rev_store.Object.of_sha1 remote_revision
      |> Option.value_exn
      |> Rev_store.fetch_object rev_store remote
      >>| Result.to_option
    in
    let at_rev = Option.value_exn at_rev in
    Rev_store.At_rev.directory_entries at_rev ~recursive:true Path.Local.root
    |> Rev_store.File.Set.find ~f:(fun f ->
      Path.Local.equal (Rev_store.File.path f) (Path.Local.of_string file))
    |> Option.to_list
    |> Rev_store.content_of_files rev_store
    >>| function
    | [ content ] ->
      (* If files don't end in a newline, Git may insert a trailing new line
         anyway. Therefore in order to compare file contents, we make sure we
         strip trailing new lines if they exist. *)
      assert (
        String.equal
          (String.drop_suffix_if_exists ~suffix:"\n" expected_file_content)
          (String.drop_suffix_if_exists ~suffix:"\n" content));
      printfn "read %s: ok" file
    | _ -> assert false
  in
  let file_A = "file_A" in
  let file_A_content = "this is file A" in
  run (fun () ->
    let* () = add_file_to_remote "added file A" dir file_A [ file_A_content ] in
    let* remote_revision = get_remote_head dir in
    get_file remote_revision file_A file_A_content
    >>> get_file remote_revision file_A file_A_content);
  [%expect
    {|
    read file_A: ok
    read file_A: ok
    |}];
  let file_B = "file_B" in
  let file_B_content = "this is file B" in
  run (fun () ->
    let* () = add_file_to_remote "added file B" dir file_B [ file_B_content ] in
    let* remote_revision = get_remote_head dir in
    Fiber.sequential_iter
      ~f:Fun.id
      [ get_file remote_revision file_A file_A_content
      ; get_file remote_revision file_A file_A_content
      ; get_file remote_revision file_B file_B_content
      ; get_file remote_revision file_B file_B_content
      ]);
  [%expect
    {|
    read file_A: ok
    read file_A: ok
    read file_B: ok
    read file_B: ok
    |}]
;;

let run_in_build ~cancelled f =
  let* cancellation =
    let c = Fiber.Cancel.create () in
    let+ () = if cancelled then Fiber.Cancel.fire c else Fiber.return () in
    c
  in
  let build =
    Process.Build.create
      ~action_runner:None
      ~run_id:Dune_engine.Run_id.Batch
      ~cancellation
  in
  let+ res =
    Fiber.collect_errors (fun () ->
      Process.Build.with_ build (fun () ->
        Memo.run_with_error_handler
          ~handle_error_no_raise:(fun _ -> Fiber.return ())
          (fun () -> Memo.of_reproducible_fiber (f ()))))
  in
  match res with
  | Ok v -> Ok v
  | Error exns ->
    let is_cancelled (e : Exn_with_backtrace.t) =
      match e.exn with
      | Scheduler.Run.Build_cancelled
      | Memo.Non_reproducible Scheduler.Run.Build_cancelled -> true
      | Memo.Error.E err ->
        (match Memo.Error.get err with
         | Scheduler.Run.Build_cancelled -> true
         | _ -> false)
      | _ -> false
    in
    if List.for_all exns ~f:is_cancelled
    then Error `Cancelled
    else
      Error
        (`User_error
            (List.map exns ~f:(fun { Exn_with_backtrace.exn; _ } ->
               let exn =
                 match exn with
                 | Memo.Error.E err -> Memo.Error.get err
                 | exn -> exn
               in
               match exn with
               | User_error.E msg ->
                 Format.asprintf "%a" Pp.to_fmt (Pp.concat ~sep:Pp.newline msg.paragraphs)
               | exn -> Printexc.to_string exn)))
;;

let print_outcome = function
  | Ok s -> print_endline ("ok: " ^ s)
  | Error `Cancelled -> print_endline "cancelled"
  | Error (`User_error msgs) -> List.iter msgs ~f:print_endline
;;

let%expect_test "remote recovers after build cancellation" =
  let dir = Temp.create Dir ~prefix:"git-repo-cancel-" ~suffix:"" in
  let rev_store = run (fun () -> Rev_store.get) in
  let head = run (fun () -> create_repo_at dir) in
  let remote =
    Rev_store.remote
      rev_store
      ~loc:Loc.none
      ~url:(Path.to_string dir |> OpamUrl.parse |> OpamUrl.to_string)
  in
  let check () =
    let+ branch = Rev_store.Remote.default_branch remote in
    match branch with
    | Some obj
      when String.equal (Rev_store.Object.to_hex (obj :> Rev_store.Object.t)) head ->
      "matched head"
    | _ -> "unexpected"
  in
  run (fun () ->
    let* r1 = run_in_build ~cancelled:true check in
    print_outcome r1;
    Memo.reset Memo.Invalidation.empty;
    let+ r2 = run_in_build ~cancelled:false check in
    print_outcome r2);
  [%expect
    {|
    cancelled
    ok: matched head
    |}]
;;

let%expect_test "load_or_create cleans up directory on cancellation" =
  let parent = Temp.create Dir ~prefix:"rev-store-cancel-" ~suffix:"" in
  let dir = Path.relative parent "git-repo" in
  let load () =
    let+ (_ : Rev_store.t) = Rev_store.For_tests.load_or_create ~dir in
    "loaded"
  in
  run (fun () ->
    let* r1 = run_in_build ~cancelled:true load in
    print_outcome r1;
    printfn "exists after cancel: %b" (Sys.file_exists (Path.to_string dir));
    Memo.reset Memo.Invalidation.empty;
    let+ r2 = run_in_build ~cancelled:false load in
    print_outcome r2);
  [%expect
    {|
    cancelled
    exists after cancel: false
    ok: loaded
    |}]
;;

let%expect_test "annotated tags, stat, readdir, opam_package_versions, and check_out" =
  let repo_dir = Temp.create Dir ~prefix:"git-repo-features-" ~suffix:"" in
  let rev_store = run (fun () -> Rev_store.get) in
  let remote =
    Rev_store.remote
      rev_store
      ~loc:Loc.none
      ~url:(Path.to_string repo_dir |> OpamUrl.parse |> OpamUrl.to_string)
  in
  run (fun () ->
    let* _ = create_repo_at repo_dir in
    Path.mkdir_p (Path.L.relative repo_dir [ "packages"; "foo"; "foo.1.0"; "files" ]);
    Path.mkdir_p (Path.L.relative repo_dir [ "packages"; "foo"; "foo.2.0" ]);
    Io.write_file_exn
      (Path.L.relative repo_dir [ "packages"; "foo"; "foo.1.0"; "opam" ])
      "opam-version: \"2.0\"\n";
    Io.write_file_exn
      (Path.L.relative repo_dir [ "packages"; "foo"; "foo.1.0"; "files"; "extra" ])
      "extra-data\n";
    Io.write_file_exn
      (Path.L.relative repo_dir [ "packages"; "foo"; "foo.2.0"; "opam" ])
      "opam-version: \"2.0\"\n";
    let script = Path.relative repo_dir "run.sh" in
    Io.write_file_exn script "#!/bin/sh\necho hi\n";
    if not Sys.win32
    then (
      Unix.chmod (Path.to_string script) 0o755;
      Unix.symlink "run.sh" (Path.relative repo_dir "run-link.sh" |> Path.to_string));
    let* () = git ~dir:repo_dir [ "add"; "-A" ] in
    let* () = git ~dir:repo_dir [ "commit"; "-m"; "add files" ] in
    let* () = git ~dir:repo_dir [ "tag"; "-a"; "v1.0"; "-m"; "release v1.0" ] in
    let* resolved = Rev_store.resolve_revision rev_store remote ~revision:"v1.0" in
    let obj = Option.value_exn resolved in
    let* at_rev = Rev_store.fetch_resolved rev_store remote obj in
    (* stat *)
    let print_stat p =
      let s =
        match Rev_store.At_rev.stat at_rev (Path.Local.of_string p) with
        | Some `File -> "file"
        | Some `Dir -> "dir"
        | None -> "none"
      in
      printfn "stat %s = %s" p s
    in
    print_stat ".";
    print_stat "packages";
    print_stat "packages/foo/foo.1.0/opam";
    print_stat "does-not-exist";
    (* content *)
    let print_content p =
      let s =
        match Rev_store.At_rev.content at_rev (Path.Local.of_string p) with
        | Some c -> sprintf "some(%S)" (String.trim c)
        | None -> "none"
      in
      printfn "content %s = %s" p s
    in
    print_content "packages/foo/foo.1.0/files/extra";
    print_content "packages";
    print_content "does-not-exist";
    (* readdir *)
    let entries =
      Rev_store.At_rev.readdir at_rev (Path.Local.of_string "packages/foo")
      |> List.map ~f:(fun (name, kind) ->
        ( Filename.to_string name
        , match kind with
          | `File -> "file"
          | `Dir -> "dir" ))
      |> List.sort ~compare:(Tuple.T2.compare String.compare String.compare)
    in
    List.iter entries ~f:(fun (n, k) -> printfn "readdir packages/foo: %s (%s)" n k);
    (* opam_package_versions *)
    let versions =
      Rev_store.At_rev.opam_package_versions at_rev ~pkg_name:"foo"
      |> List.map ~f:(fun (v, f) -> v, Path.Local.to_string (Rev_store.File.path f))
      |> List.sort ~compare:(Tuple.T2.compare String.compare String.compare)
    in
    List.iter versions ~f:(fun (v, p) -> printfn "opam_ver: %s -> %s" v p);
    (* check_out *)
    let checkout_parent = Temp.create Dir ~prefix:"git-checkout-" ~suffix:"" in
    let target = Path.relative checkout_parent "out" in
    let* () = Rev_store.At_rev.check_out at_rev ~target in
    let exec_perm =
      if Sys.win32
      then true
      else
        (Unix.stat (Path.relative target "run.sh" |> Path.to_string)).st_perm land 0o111
        <> 0
    in
    let link_target =
      if Sys.win32
      then "run.sh"
      else Unix.readlink (Path.relative target "run-link.sh" |> Path.to_string)
    in
    let extra =
      Io.read_file_exn
        (Path.L.relative target [ "packages"; "foo"; "foo.1.0"; "files"; "extra" ])
    in
    printfn "checkout exec=%b link=%s extra=%s" exec_perm link_target (String.trim extra);
    Fiber.return ());
  [%expect
    {|
    stat . = dir
    stat packages = dir
    stat packages/foo/foo.1.0/opam = file
    stat does-not-exist = none
    content packages/foo/foo.1.0/files/extra = some("extra-data")
    content packages = none
    content does-not-exist = none
    readdir packages/foo: foo.1.0 (dir)
    readdir packages/foo: foo.2.0 (dir)
    opam_ver: foo.1.0 -> packages/foo/foo.1.0/opam
    opam_ver: foo.2.0 -> packages/foo/foo.2.0/opam
    checkout exec=true link=run.sh extra=extra-data
    |}]
;;

let%expect_test "load_or_create opens format version 1 repo and rejects non-git dir" =
  let bad_dir = Temp.create Dir ~prefix:"rev-store-bad-" ~suffix:"" in
  let v1_dir = Temp.create Dir ~prefix:"rev-store-v1-" ~suffix:"" in
  run (fun () ->
    let* () =
      let+ res =
        Fiber.collect_errors (fun () -> Rev_store.For_tests.load_or_create ~dir:bad_dir)
      in
      match res with
      | Ok _ -> printfn "bad_dir: unexpected ok"
      | Error [ { exn = User_error.E _; _ } ] -> printfn "bad_dir: user_error"
      | Error _ -> printfn "bad_dir: other error"
    in
    let* () = git ~dir:v1_dir [ "init"; "--bare" ] in
    let* () = git ~dir:v1_dir [ "config"; "core.repositoryformatversion"; "1" ] in
    let* () = git ~dir:v1_dir [ "config"; "extensions.objectformat"; "sha1" ] in
    let+ (_ : Rev_store.t) = Rev_store.For_tests.load_or_create ~dir:v1_dir in
    printfn "v1_dir: ok");
  [%expect
    {|
    bad_dir: user_error
    v1_dir: ok
    |}]
;;

let%expect_test "submodules: content, stat, readdir, opam_package_versions, check_out" =
  let sub_dir = Temp.create Dir ~prefix:"git-sub-" ~suffix:"" in
  let main_dir = Temp.create Dir ~prefix:"git-main-" ~suffix:"" in
  let rev_store = run (fun () -> Rev_store.get) in
  run (fun () ->
    let* _ = create_repo_at sub_dir in
    Io.write_file_exn (Path.relative sub_dir "sub.txt") "from-submodule\n";
    let* () = git ~dir:sub_dir [ "add"; "-A" ] in
    let* () = git ~dir:sub_dir [ "commit"; "-m"; "sub commit" ] in
    let* _ = create_repo_at main_dir in
    Path.mkdir_p (Path.L.relative main_dir [ "packages"; "foo"; "foo.1.0"; "files" ]);
    Io.write_file_exn
      (Path.L.relative main_dir [ "packages"; "foo"; "foo.1.0"; "opam" ])
      "opam-version: \"2.0\"\n";
    (* Regression check: a file named 'opam' inside files/ must not be treated
       as a package version directory when submodules are present. *)
    Io.write_file_exn
      (Path.L.relative main_dir [ "packages"; "foo"; "foo.1.0"; "files"; "opam" ])
      "nested-file\n";
    let* () =
      git
        ~dir:main_dir
        [ "-c"
        ; "protocol.file.allow=always"
        ; "submodule"
        ; "add"
        ; Path.to_string sub_dir
        ; "vendor/sub"
        ]
    in
    let* () = git ~dir:main_dir [ "add"; "-A" ] in
    let* () = git ~dir:main_dir [ "commit"; "-m"; "add submodule" ] in
    let* () = git ~dir:main_dir [ "tag"; "v1.0" ] in
    let remote =
      Rev_store.remote
        rev_store
        ~loc:Loc.none
        ~url:(Path.to_string main_dir |> OpamUrl.parse |> OpamUrl.to_string)
    in
    let* obj =
      Rev_store.resolve_revision rev_store remote ~revision:"v1.0" >>| Option.value_exn
    in
    let* at_rev = Rev_store.fetch_resolved rev_store remote obj in
    printfn
      "sub content = %s"
      (Rev_store.At_rev.content at_rev (Path.Local.of_string "vendor/sub/sub.txt")
       |> Option.value_exn
       |> String.trim);
    printfn
      "sub stat = %s"
      (match Rev_store.At_rev.stat at_rev (Path.Local.of_string "vendor/sub/sub.txt") with
       | Some `File -> "file"
       | Some `Dir -> "dir"
       | None -> "none");
    let sub_entries =
      Rev_store.At_rev.readdir at_rev (Path.Local.of_string "vendor")
      |> List.map ~f:(fun (name, kind) ->
        ( Filename.to_string name
        , match kind with
          | `File -> "file"
          | `Dir -> "dir" ))
    in
    List.iter sub_entries ~f:(fun (n, k) -> printfn "readdir vendor: %s (%s)" n k);
    let versions =
      Rev_store.At_rev.opam_package_versions at_rev ~pkg_name:"foo"
      |> List.map ~f:(fun (v, f) -> v, Path.Local.to_string (Rev_store.File.path f))
    in
    List.iter versions ~f:(fun (v, p) -> printfn "opam_ver: %s -> %s" v p);
    let checkout_parent = Temp.create Dir ~prefix:"git-sub-checkout-" ~suffix:"" in
    let target = Path.relative checkout_parent "out" in
    let* () = Rev_store.At_rev.check_out at_rev ~target in
    printfn
      "checkout sub = %s"
      (Io.read_file_exn (Path.L.relative target [ "vendor"; "sub"; "sub.txt" ])
       |> String.trim);
    Fiber.return ());
  [%expect
    {|
    sub content = from-submodule
    sub stat = file
    readdir vendor: sub (dir)
    opam_ver: foo.1.0 -> packages/foo/foo.1.0/opam
    checkout sub = from-submodule
    |}]
;;

let%expect_test "Dune_git2.parse_config_blob edge cases" =
  let test input =
    match Dune_git2.parse_config_blob input with
    | Ok entries -> List.iter entries ~f:(fun (s, k, v) -> printfn "(%S, %S, %S)" s k v)
    | Error _ -> printfn "error"
  in
  test
    {|
[foo]
  bar = baz
[branch "compat-5.0-dune-2.9"]
  remote = origin
[SUBMODULE "a\"b\\c"]
  PATH = vendor/first
  path = vendor/second
  URL = https://example.com/repo.git
|};
  test "[unterminated\n";
  [%expect
    {|
    ("foo", "bar", "baz")
    ("branch.compat-5.0-dune-2.9", "remote", "origin")
    ("submodule.a\"b\\c", "PATH", "vendor/first")
    ("submodule.a\"b\\c", "path", "vendor/second")
    ("submodule.a\"b\\c", "URL", "https://example.com/repo.git")
    error
    |}]
;;

let%expect_test
    "submodules: nested, recursive listing, mountpoint stat, and .gitmodules errors"
  =
  let inner_dir = Temp.create Dir ~prefix:"git-inner-" ~suffix:"" in
  let outer_dir = Temp.create Dir ~prefix:"git-outer-" ~suffix:"" in
  let main_dir = Temp.create Dir ~prefix:"git-nested-main-" ~suffix:"" in
  let rev_store = run (fun () -> Rev_store.get) in
  run (fun () ->
    let* _ = create_repo_at inner_dir in
    Io.write_file_exn (Path.relative inner_dir "leaf.txt") "leaf\n";
    let* () = git ~dir:inner_dir [ "add"; "-A" ] in
    let* () = git ~dir:inner_dir [ "commit"; "-m"; "inner" ] in
    let* _ = create_repo_at outer_dir in
    Io.write_file_exn (Path.relative outer_dir "mid.txt") "mid\n";
    let* () =
      git
        ~dir:outer_dir
        [ "-c"
        ; "protocol.file.allow=always"
        ; "submodule"
        ; "add"
        ; Path.to_string inner_dir
        ; "deep/inner"
        ]
    in
    let* () = git ~dir:outer_dir [ "add"; "-A" ] in
    let* () = git ~dir:outer_dir [ "commit"; "-m"; "outer" ] in
    let* _ = create_repo_at main_dir in
    Io.write_file_exn (Path.relative main_dir "root.txt") "root\n";
    let* () =
      git
        ~dir:main_dir
        [ "-c"
        ; "protocol.file.allow=always"
        ; "submodule"
        ; "add"
        ; Path.to_string outer_dir
        ; "vendor/outer"
        ]
    in
    (* Also add a second submodule, then delete its .gitmodules entry so its
       gitlink is inactive, and add an orphaned .gitmodules section with no
       gitlink plus duplicate last-wins keys and uppercase section/key names. *)
    let* () =
      git
        ~dir:main_dir
        [ "-c"
        ; "protocol.file.allow=always"
        ; "submodule"
        ; "add"
        ; Path.to_string inner_dir
        ; "vendor/unlisted"
        ]
    in
    let gitmodules =
      sprintf
        "[SUBMODULE \"vendor/outer\"]\n\
        \  PATH = wrong/path\n\
        \  path = vendor/outer\n\
        \  URL = %s\n\
         [submodule \"orphan\"]\n\
        \  path = vendor/does-not-exist\n\
        \  url = %s\n"
        (Path.to_string outer_dir)
        (Path.to_string inner_dir)
    in
    Io.write_file_exn (Path.relative main_dir ".gitmodules") gitmodules;
    let* () = git ~dir:main_dir [ "add"; "-A" ] in
    let* () = git ~dir:main_dir [ "commit"; "-m"; "nested and edge cases" ] in
    let* () = git ~dir:main_dir [ "tag"; "v1" ] in
    (* Commit with malformed .gitmodules missing url -> User_error *)
    Io.write_file_exn
      (Path.relative main_dir ".gitmodules")
      "[submodule \"bad\"]\n  path = vendor/outer\n";
    let* () = git ~dir:main_dir [ "add"; ".gitmodules" ] in
    let* () = git ~dir:main_dir [ "commit"; "-m"; "missing url" ] in
    let* () = git ~dir:main_dir [ "tag"; "v-bad" ] in
    let remote =
      Rev_store.remote
        rev_store
        ~loc:Loc.none
        ~url:(Path.to_string main_dir |> OpamUrl.parse |> OpamUrl.to_string)
    in
    let* obj =
      Rev_store.resolve_revision rev_store remote ~revision:"v1" >>| Option.value_exn
    in
    let* at_rev = Rev_store.fetch_resolved rev_store remote obj in
    let print_stat p =
      let s =
        match Rev_store.At_rev.stat at_rev (Path.Local.of_string p) with
        | Some `File -> "file"
        | Some `Dir -> "dir"
        | None -> "none"
      in
      printfn "stat %s = %s" p s
    in
    print_stat "vendor/outer";
    print_stat "vendor/outer/deep/inner";
    print_stat "vendor/unlisted";
    let files =
      Rev_store.At_rev.directory_entries at_rev ~recursive:true Path.Local.root
      |> Rev_store.File.Set.to_list_map ~f:(fun f ->
        Rev_store.File.path f |> Path.Local.to_string)
    in
    List.iter files ~f:(printfn "file: %s");
    let checkout_parent = Temp.create Dir ~prefix:"git-nested-out-" ~suffix:"" in
    let target = Path.relative checkout_parent "out" in
    let* () = Rev_store.At_rev.check_out at_rev ~target in
    printfn
      "nested leaf = %s"
      (Io.read_file_exn
         (Path.L.relative target [ "vendor"; "outer"; "deep"; "inner"; "leaf.txt" ])
       |> String.trim);
    let* bad_obj =
      Rev_store.resolve_revision rev_store remote ~revision:"v-bad" >>| Option.value_exn
    in
    let+ res =
      Fiber.collect_errors (fun () -> Rev_store.fetch_resolved rev_store remote bad_obj)
    in
    match res with
    | Ok _ -> printfn "missing url: unexpected ok"
    | Error [ { exn = User_error.E _; _ } ] -> printfn "missing url: user_error"
    | Error _ -> printfn "missing url: other error");
  [%expect
    {|
    stat vendor/outer = dir
    stat vendor/outer/deep/inner = dir
    stat vendor/unlisted = none
    file: .gitmodules
    file: entry
    file: root.txt
    file: vendor/outer/.gitmodules
    file: vendor/outer/deep/inner/entry
    file: vendor/outer/deep/inner/leaf.txt
    file: vendor/outer/entry
    file: vendor/outer/mid.txt
    nested leaf = leaf
    missing url: user_error
    |}]
;;

let%expect_test
    "Dune_git2 Oid, read_blobs errors, pkgs_cache eviction, and tree/checkout errors"
  =
  (* Oid.of_hex / to_hex *)
  let hex_lower = "0123456789abcdef0123456789abcdef01234567" in
  let hex_upper = String.uppercase_ascii hex_lower in
  printfn
    "oid lower: %s"
    (Dune_git2.Oid.of_hex hex_lower |> Option.value_exn |> Dune_git2.Oid.to_hex);
  printfn
    "oid upper: %s"
    (Dune_git2.Oid.of_hex hex_upper |> Option.value_exn |> Dune_git2.Oid.to_hex);
  printfn "oid short: %b" (Option.is_some (Dune_git2.Oid.of_hex "deadbeef"));
  printfn
    "oid invalid: %b"
    (Option.is_some (Dune_git2.Oid.of_hex "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz"));
  let ok_exn = function
    | Ok x -> x
    | Error msg -> failwith msg
  in
  let repo_dir = Temp.create Dir ~prefix:"git-dune-git2-" ~suffix:"" in
  let bare_dir = Temp.create Dir ~prefix:"git-dune-git2-bare-" ~suffix:"" in
  run (fun () ->
    let* _ = create_repo_at repo_dir in
    (* Create 5 commits touching packages/ to exercise 4-slot pkgs_cache eviction *)
    let* () =
      Fiber.sequential_iter [ 1; 2; 3; 4; 5 ] ~f:(fun i ->
        let dir = Path.L.relative repo_dir [ "packages"; "p"; sprintf "p.%d" i ] in
        Path.mkdir_p dir;
        Io.write_file_exn (Path.relative dir "opam") (sprintf "synopsis: \"v%d\"\n" i);
        let* () = git ~dir:repo_dir [ "add"; "-A" ] in
        let* () = git ~dir:repo_dir [ "commit"; "-m"; sprintf "v%d" i ] in
        git ~dir:repo_dir [ "tag"; sprintf "t%d" i ])
    in
    let* () = git ~dir:bare_dir [ "init"; "--bare" ] in
    let* () =
      git ~dir:bare_dir [ "fetch"; Path.to_string repo_dir; "refs/tags/*:refs/tags/*" ]
    in
    let repo = Dune_git2.Repo.open_ (Path.to_string bare_dir) |> ok_exn in
    let tree_of tag =
      let oid = Dune_git2.Repo.revparse_commit repo tag |> Option.value_exn in
      Dune_git2.Repo.commit_tree_id repo oid |> ok_exn
    in
    let trees = List.map [ "t1"; "t2"; "t3"; "t4"; "t5" ] ~f:tree_of in
    let count_vers tree =
      Dune_git2.Repo.opam_package_versions repo ~tree ~pkg_name:"p"
      |> ok_exn
      |> List.length
    in
    List.iteri trees ~f:(fun i tree -> printfn "t%d count = %d" (i + 1) (count_vers tree));
    (* Re-query t1 after eviction *)
    printfn "t1 after eviction = %d" (count_vers (List.hd trees));
    (* read_blobs error reports exact 0-based index of missing OID *)
    let first_oid =
      Dune_git2.Repo.opam_package_versions repo ~tree:(List.hd trees) ~pkg_name:"p"
      |> ok_exn
      |> List.hd
      |> snd
    in
    let missing_oid = Dune_git2.Oid.of_hex hex_lower |> Option.value_exn in
    (match Dune_git2.Repo.read_blobs repo [| first_oid; missing_oid |] with
     | Ok _ -> printfn "read_blobs: unexpected ok"
     | Error idx -> printfn "read_blobs missing idx = %d" idx);
    (* checkout_trees fails cleanly on missing tree OID *)
    let out_dir = Temp.create Dir ~prefix:"git-bad-checkout-" ~suffix:"" in
    (match
       Dune_git2.checkout_trees
         ~repo_path:(Path.to_string bare_dir)
         [| Path.relative out_dir "bad" |> Path.to_string, missing_oid |]
     with
     | Ok () -> printfn "bad checkout: unexpected ok"
     | Error _ -> printfn "bad checkout: error");
    (* POSIX filename with backslash checks out cleanly *)
    let* () =
      if not Sys.win32
      then (
        let bs_dir = Temp.create Dir ~prefix:"git-backslash-" ~suffix:"" in
        let* _ = create_repo_at bs_dir in
        Io.write_file_exn (Path.relative bs_dir "a\\b.txt") "bs\n";
        let* () = git ~dir:bs_dir [ "add"; "-A" ] in
        let* () = git ~dir:bs_dir [ "commit"; "-m"; "backslash" ] in
        let* () =
          git ~dir:bare_dir [ "fetch"; Path.to_string bs_dir; "HEAD:refs/tags/bs" ]
        in
        let bs_tree = tree_of "bs" in
        let bs_target = Path.relative out_dir "bs-out" in
        Dune_git2.checkout_trees
          ~repo_path:(Path.to_string bare_dir)
          [| Path.to_string bs_target, bs_tree |]
        |> ok_exn;
        printfn
          "posix backslash = %s"
          (Io.read_file_exn (Path.relative bs_target "a\\b.txt") |> String.trim);
        Fiber.return ())
      else (
        printfn "posix backslash = bs";
        Fiber.return ())
    in
    (* Corrupt/incomplete ODB: root tree without its child packages tree causes
       both opam_package_versions and tree_list_blobs_recursive to error *)
    let incomplete = Temp.create Dir ~prefix:"git-incomplete-" ~suffix:"" in
    let* () = git ~dir:incomplete [ "init"; "--bare" ] in
    let git_bin = Bin.which ~path:(Env_path.path Env.initial) "git" |> Option.value_exn in
    let copy_tree_obj oid =
      let hex = Dune_git2.Oid.to_hex oid in
      let* raw =
        Dune_engine.Process.run_capture
          ~dir:bare_dir
          ~display:Quiet
          Strict
          git_bin
          [ "cat-file"; "tree"; hex ]
      in
      let tmp = Temp.create File ~prefix:"tree-" ~suffix:"" in
      Io.write_file_exn tmp raw;
      git ~dir:incomplete [ "hash-object"; "-t"; "tree"; "-w"; Path.to_string tmp ]
    in
    let t1_tree = List.hd trees in
    let* () = copy_tree_obj t1_tree in
    let inc_repo = Dune_git2.Repo.open_ (Path.to_string incomplete) |> ok_exn in
    printfn
      "incomplete opam_package_versions = %s"
      (match
         Dune_git2.Repo.opam_package_versions inc_repo ~tree:t1_tree ~pkg_name:"p"
       with
       | Ok _ -> "ok"
       | Error _ -> "error");
    printfn
      "incomplete tree_list_blobs_recursive = %s"
      (match Dune_git2.Repo.tree_list_blobs_recursive inc_repo ~tree:t1_tree ~path:"" with
       | Ok _ -> "ok"
       | Error _ -> "error");
    Fiber.return ());
  [%expect
    {|
    oid lower: 0123456789abcdef0123456789abcdef01234567
    oid upper: 0123456789abcdef0123456789abcdef01234567
    oid short: false
    oid invalid: false
    t1 count = 1
    t2 count = 2
    t3 count = 3
    t4 count = 4
    t5 count = 5
    t1 after eviction = 1
    read_blobs missing idx = 1
    bad checkout: error
    posix backslash = bs
    incomplete opam_package_versions = error
    incomplete tree_list_blobs_recursive = error
    |}]
;;
