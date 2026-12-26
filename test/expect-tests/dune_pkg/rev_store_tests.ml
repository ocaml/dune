open Import
open Fiber.O
open Git_test_utils
module Rev_store = Dune_pkg.Rev_store
module Opam_repo = Dune_pkg.Opam_repo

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
    Memo.reset Memo.Invalidation.empty;
    let+ r2 = run_in_build ~cancelled:false load in
    print_outcome r2);
  [%expect
    {|
    cancelled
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
    Unix.chmod (Path.to_string script) 0o755;
    Unix.symlink "run.sh" (Path.relative repo_dir "run-link.sh" |> Path.to_string);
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
    print_stat "run-link.sh";
    print_stat "does-not-exist";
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
    let target = Temp.create Dir ~prefix:"git-checkout-" ~suffix:"" in
    let* () = Rev_store.At_rev.check_out at_rev ~target in
    let exec_perm =
      (Unix.stat (Path.relative target "run.sh" |> Path.to_string)).st_perm land 0o111
      <> 0
    in
    let link_target =
      Unix.readlink (Path.relative target "run-link.sh" |> Path.to_string)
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
    stat run-link.sh = file
    stat does-not-exist = none
    readdir packages/foo: foo.1.0 (dir)
    readdir packages/foo: foo.2.0 (dir)
    opam_ver: foo.1.0 -> packages/foo/foo.1.0/opam
    opam_ver: foo.2.0 -> packages/foo/foo.2.0/opam
    checkout exec=true link=run.sh extra=extra-data
    |}]
;;
