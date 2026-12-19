open Import
module Checksum = Dune_pkg.Checksum
module Rev_store = Dune_pkg.Rev_store
module Fetch = Dune_pkg.Fetch

let plaintext_md = "tar-inputs/plaintext.md"
let () = Dune_tests_common.init ()

let url ~port ~filename =
  let localhost = Unix.inet_addr_loopback |> Unix.string_of_inet_addr in
  Format.sprintf "http://%s:%d/%s" localhost port filename |> OpamUrl.of_string
;;

let calculate_checksum ~filename = OpamHash.compute filename |> Checksum.of_opam_hash

let wrong_checksum =
  OpamHash.compute_from_string "random content" |> Checksum.of_opam_hash
;;

let archive = "tarball.tar.gz"

let subdir destination =
  let ext = Path.External.of_filename_relative_to_initial_cwd destination in
  Path.external_ ext
;;

let serve_once ~filename =
  let host = Unix.inet_addr_loopback in
  let addr = Unix.ADDR_INET (host, 0) in
  let server = Http.Server.make addr in
  Http.Server.start server;
  let port = Http.Server.port server in
  let thread =
    Scheduler.spawn_thread ~name:"http-server" (fun () ->
      Http.Server.accept server ~f:(fun session ->
        let () = Http.Server.accept_request session in
        Http.Server.respond_file session ~file:filename);
      Http.Server.stop server)
  in
  port, thread
;;

let download ?(reproducible = true) ~unpack ~port ~filename ~target ?checksum () =
  let open Fiber.O in
  let url = url ~port ~filename in
  let* res = Fetch.fetch ~unpack ~checksum ~target ~url:(Loc.none, url) in
  match res with
  | Error (Unavailable None) ->
    let errs = [ Pp.text "Failure while downloading" ] in
    User_error.raise ~loc:Loc.none errs
  | Error (Unavailable (Some msg)) ->
    User_error.raise ~loc:Loc.none [ User_message.pp msg ]
  | Error (Checksum_mismatch actual_checksum) ->
    let expected_checksum = Option.value_exn checksum in
    User_error.raise
      ~loc:Loc.none
      [ Pp.text "Expected checksum was"
      ; Pp.verbatim @@ Checksum.to_string expected_checksum
      ; Pp.text "but got"
      ; (if reproducible
         then Pp.verbatim @@ Checksum.to_string actual_checksum
         else Pp.text "<REDACTED>")
      ]
  | Ok () ->
    print_endline "Done downloading";
    Fiber.return ()
;;

let run thunk =
  let config : Scheduler.Config.t =
    { concurrency = 1; print_ctrl_c_warning = false; watch_exclusions = [] }
  in
  Scheduler.Run.go config (fun () ->
    let open Fiber.O in
    Git_test_utils.git_init_and_config_user (Path.of_string ".") >>> thunk ())
;;

let%expect_test "downloading simple file" =
  let filename = plaintext_md in
  let port, server = serve_once ~filename in
  let destination = "destination.md" in
  run
    (download
       ~unpack:false
       ~port
       ~filename:""
       ~target:(subdir destination)
       ~checksum:(calculate_checksum ~filename));
  Thread.join server;
  let served_content = Io.String_path.read_file_exn filename in
  let downloaded_content = Io.String_path.read_file_exn destination in
  Printf.printf
    "Served file:\n%s\nDownloaded file:\n%s\nEqual: %B"
    served_content
    downloaded_content
    (String.equal served_content downloaded_content);
  [%expect
    {|
    Done downloading
    Served file:
    Plaintext
    =========

    This is a plaintext file to make sure that downloading files from the internal
    webserver works as desired.

    Downloaded file:
    Plaintext
    =========

    This is a plaintext file to make sure that downloading files from the internal
    webserver works as desired.

    Equal: true |}]
;;

let%expect_test "downloading but the checksums don't match" =
  let port, server = serve_once ~filename:plaintext_md in
  let destination = "destination.md" in
  run
    (download
       ~unpack:false
       ~port
       ~filename:""
       ~target:(subdir destination)
       ~checksum:wrong_checksum);
  Thread.join server;
  print_endline "Finished successfully?";
  [%expect.unreachable]
[@@expect.uncaught_exn
  {|
  (Dune_util__Report_error.Already_reported)
  Trailing output
  ---------------
  Error: Expected checksum was
  md5=c533195dc4253503071a19d42f08e877
  but got
  md5=cbe78b067d4739684e86edfd2cb518bd |}]
;;

let%expect_test "downloading, without any checksum" =
  let port, server = serve_once ~filename:plaintext_md in
  let destination = "destination.md" in
  run (download ~unpack:false ~port ~filename:"" ~target:(subdir destination));
  Thread.join server;
  print_endline "Finished successfully, no checksum verification";
  [%expect
    {|
    Done downloading
    Finished successfully, no checksum verification |}]
;;

let%expect_test "downloading, tarball" =
  let port, server = serve_once ~filename:archive in
  let destination = "tarball" in
  run
    (download
     (* the tar utility that produces [filename] isn't portable and/or
        deterministic enough to print the actual checksum *)
       ~reproducible:false
       ~unpack:true
       ~checksum:wrong_checksum
       ~port
       ~filename:""
       ~target:(subdir destination));
  Thread.join server;
  print_endline "Finished successfully, no checksum verification";
  [%expect.unreachable]
[@@expect.uncaught_exn
  {|
  (Dune_util__Report_error.Already_reported)
  Trailing output
  ---------------
  Error: Expected checksum was
  md5=c533195dc4253503071a19d42f08e877
  but got
  <REDACTED> |}]
;;

let%expect_test "downloading, tarball with no checksum match" =
  (* This test ensures that the contents of the extracted tarball are in the
     correct location. *)
  let port, server = serve_once ~filename:archive in
  let target = subdir "tarball" in
  run (download ~reproducible:false ~unpack:true ~port ~filename:"" ~target);
  Thread.join server;
  print_endline "Finished successfully, no checksum verification";
  (* print all the files in the target directory *)
  let () =
    print_endline "------\nfiles in target dir:";
    Dune_engine.No_io.Path.Untracked.readdir_unsorted target
    |> Result.value ~default:[]
    |> Filename.L.to_string
    |> List.sort ~compare:String.compare
    |> List.iter ~f:print_endline
  in
  [%expect
    {|
    Done downloading
    Finished successfully, no checksum verification
    ------
    files in target dir:
    file2.md
    plaintext.md |}]
;;

let%test_unit "archive cleanup with restrictive directory permissions" =
  let tar =
    if Sys.win32 || Unix.geteuid () = 0
    then None
    else (
      let tar = Bin.which ~path:(Env_path.path Env.initial) "tar" |> Option.value_exn in
      run (fun () ->
        let open Fiber.O in
        let+ help, exit_code =
          Dune_engine.Process.run_capture_lines
            ~display:Quiet
            ~stderr_to:(Dune_engine.Process.Io.null Out)
            Return
            tar
            [ "--help" ]
        in
        if
          exit_code = 0
          && List.exists help ~f:(fun line ->
            String.starts_with (String.trim line) ~prefix:"--mode=")
        then Some tar
        else None))
  in
  match tar with
  | None -> ()
  | Some tar ->
    let root = Temp.create Dir ~prefix:"archive-cleanup" ~suffix:"test" in
    let source = Path.relative root "source" in
    Path.mkdir_p (Path.relative source "nested");
    let target = Path.relative root "target" in
    let archive = Path.relative root "archive.tar" in
    let stderr_dir = Path.relative root "stderr" in
    Path.mkdir_p stderr_dir;
    (* Count stderr files before the at-exit temporary-file cleanup runs. *)
    let previous_temp_dir = Filename.get_temp_dir_name () in
    Exn.protect
      ~finally:(fun () ->
        Stdlib.Filename.set_temp_dir_name previous_temp_dir;
        Sys.readdir (Path.to_string root)
        |> Array.to_list
        |> List.iter ~f:(fun name ->
          let extracted = Path.relative root (name ^ "/source") in
          if Sys.file_exists (Path.to_string extracted)
          then Unix.chmod (Path.to_string extracted) 0o700);
        Temp.destroy Dir root)
      ~f:(fun () ->
        Stdlib.Filename.set_temp_dir_name (Path.to_string stderr_dir);
        run (fun () ->
          let open Fiber.O in
          let* () =
            Dune_engine.Process.run
              ~display:Quiet
              Strict
              tar
              (* GNU tar can store permissions that prevent directory traversal.
                 Cleanup cannot chmod the nested directory through its parent. *)
              [ "--mode=0400"
              ; "-cf"
              ; Path.to_string archive
              ; "-C"
              ; Path.to_string root
              ; "source"
              ]
          in
          let+ result =
            Fiber.collect_errors (fun () ->
              Fetch.fetch
                ~unpack:true
                ~checksum:None
                ~url:(Loc.none, OpamUrl.of_string ("file://" ^ Path.to_string archive))
                ~target)
          in
          (match result with
           | Ok _ -> failwith "expected archive extraction to fail"
           | Error errors ->
             let errors =
               List.map errors ~f:(fun { Exn_with_backtrace.exn; _ } ->
                 match exn with
                 | Unix.Unix_error (error, syscall, _) -> error, syscall
                 | exn -> raise exn)
             in
             assert (errors = [ Unix.EACCES, "rename"; Unix.EACCES, "chmod" ]));
          assert (Array.length (Sys.readdir (Path.to_string stderr_dir)) = 0)))
;;

let download_git rev_store url ~target =
  let open Fiber.O in
  Git_test_utils.git_init_and_config_user (Path.of_string ".")
  >>> Fetch.fetch_git rev_store ~target ~url:(Loc.none, url)
  >>| function
  | Error _ ->
    let errs = [ Pp.text "Failure while downloading" ] in
    User_error.raise ~loc:Loc.none errs
  | Ok () -> ()
;;

let%expect_test "downloading via git" =
  let source = subdir "source-repository" in
  let url = OpamUrl.parse (sprintf "git+file://%s" (Path.to_string source)) in
  let target = subdir "checkout-into-here" in
  (* The file at [entry] is created by [create_repo_at] *)
  let entry = Path.relative target "entry" in
  Path.mkdir_p target;
  run (fun () ->
    let open Fiber.O in
    let* rev_store = Rev_store.get in
    let* (_commit : string) = Git_test_utils.create_repo_at source in
    let+ () = download_git rev_store url ~target in
    print_endline (Io.read_file_exn entry));
  [%expect {| just some content |}]
;;

let%expect_test "attempting to download an invalid git url" =
  let source = subdir "source" in
  let url = OpamUrl.parse "git+file://foo/bar" in
  let target = subdir "target" in
  let entry = Path.relative target "e" in
  run (fun () ->
    let open Fiber.O in
    let* rev_store = Rev_store.get in
    let* (_commit : string) = Git_test_utils.create_repo_at source in
    let+ () = download_git rev_store url ~target in
    print_endline (Io.read_file_exn entry));
  [%expect.unreachable]
[@@expect.uncaught_exn
  {|
  (Dune_util__Report_error.Already_reported)
  Trailing output
  ---------------
  fatal: '/bar' does not appear to be a git repository
  fatal: Could not read from remote repository.

  Please make sure you have the correct access rights
  and the repository exists.
  Error: Failed to run external command:
  'git ls-remote "file://foo/bar"'
  Hint: Check that this Git URL in the project configuration is correct:
  "file://foo/bar" |}]
;;

(** Prints the directory tree rooted at [root] in sorted order.
    - files: "path [file]"
    - hardlinks: "path [hardlink]" for the first occurrence,
      "path [hardlink of p1, p2, ...]" for subsequent ones sharing the same inode
    - directories: "path/ [dir]"
    - symlinks: "path [symlink -> target]" (not entered)
    - other (pipes, sockets, etc.): "path [kind]" *)
let dump_tree root =
  let str ~dir fname =
    let dir = if String.is_empty dir then root else Path.relative root dir in
    Path.to_string (Path.relative_fname dir fname)
  in
  let inodes = Table.create (module Int) 16 in
  Fpath.traverse
    ~dir:(Path.to_string root)
    ~init:()
    ~sort_entries:true
    ~on_file:(fun ~dir fname () ->
      let s = str ~dir fname in
      match Path.lstat (Path.of_string s) with
      | Error _ -> printfn "%s [file]" s
      | Ok { st_nlink; st_ino; _ } ->
        if st_nlink <= 1
        then printfn "%s [file]" s
        else (
          let peers = Table.find inodes st_ino |> Option.value ~default:[] in
          Table.set inodes st_ino (s :: peers);
          match List.rev peers with
          | [] -> printfn "%s [hardlink]" s
          | others -> printfn "%s [hardlink of %s]" s (String.concat ~sep:", " others)))
    ~on_dir:(fun ~dir fname () -> printfn "%s/ [dir]" (str ~dir fname))
    ~on_symlink:
      (`Call
          (fun ~dir fname () ->
            let s = str ~dir fname in
            printfn "%s [symlink -> %s]" s (Unix.readlink s);
            (), None))
    ~on_other:
      (`Call
          (fun ~dir fname kind () ->
            printfn "%s [%s]" (str ~dir fname) (File_kind.to_string_hum kind)))
    ()
;;

(* [with_temp_dir name f] creates a temp directory, runs [f dir] which
   should return a string (use [%expect.output] to capture printed output).
   The temp dir path is replaced with [name] in the output before printing.
   User_error exceptions are caught and their message is printed (also
   censored). This allows [%expect] blocks to match against stable output. *)
let with_temp_dir name f =
  Temp.with_temp_dir
    ~parent_dir:(Path.of_string ".")
    ~prefix:"symlink"
    ~suffix:"test"
    ~f:(function
    | Error e -> raise e
    | Ok dir ->
      let s =
        match f dir with
        | s -> s
        | exception User_error.E msg ->
          User_message.pp msg |> Format.asprintf "%a" Pp.to_fmt
      in
      Re.replace_string (Re.compile (Re.str (Path.to_string dir))) ~by:name s
      |> print_string)
;;

let make_dir dir name = Path.mkdir_p (Path.relative dir name)
let make_file dir name = Io.write_file_exn (Path.relative dir name) name
let make_symlink dir ~src ~dst = Unix.symlink src (Path.to_string (Path.relative dir dst))

let%expect_test "no symlink no change" =
  with_temp_dir "somedir" (fun dir ->
    make_dir dir "real_dir";
    make_dir dir "other_dir";
    make_file dir "real_dir/file2.txt";
    make_file dir "other_dir/file1.txt";
    printfn "before";
    dump_tree dir;
    Fetch.For_tests.resolve_symlinks_in dir;
    printfn "\nafter";
    dump_tree dir;
    [%expect.output]);
  [%expect
    {|
    before
    somedir/real_dir/ [dir]
    somedir/other_dir/ [dir]
    somedir/other_dir/file1.txt [file]
    somedir/real_dir/file2.txt [file]

    after
    somedir/real_dir/ [dir]
    somedir/other_dir/ [dir]
    somedir/other_dir/file1.txt [file]
    somedir/real_dir/file2.txt [file]
    |}]
;;

let%expect_test "nested directory symlinks resolved recursively" =
  with_temp_dir "$DIR" (fun dir ->
    make_dir dir "real_dir";
    make_dir dir "real_dir/sub";
    make_file dir "real_dir/sub/deep.txt";
    make_symlink dir ~src:"real_dir" ~dst:"link";
    Fetch.For_tests.resolve_symlinks_in dir;
    dump_tree dir;
    [%expect.output]);
  [%expect
    {|
    $DIR/real_dir/ [dir]
    $DIR/link/ [dir]
    $DIR/link/sub/ [dir]
    $DIR/link/sub/deep.txt [hardlink]
    $DIR/real_dir/sub/ [dir]
    $DIR/real_dir/sub/deep.txt [hardlink of $DIR/link/sub/deep.txt]
    |}]
;;

let%expect_test "outside test" =
  with_temp_dir "$OUTSIDE" (fun outside ->
    with_temp_dir "$DIR" (fun dir ->
      make_symlink dir ~src:(Path.reach ~from:dir outside) ~dst:"escape";
      Fetch.For_tests.resolve_symlinks_in dir;
      [%expect.output]);
    [%expect.output]);
  [%expect
    {|
    Error: Unable to resolve symlink $DIR/escape: its target
    $OUTSIDE is outside the source directory
    |}]
;;

let%expect_test "file symlinks" =
  with_temp_dir "$DIR" (fun dir ->
    make_file dir "file.txt";
    make_symlink dir ~src:"file.txt" ~dst:"link";
    Fetch.For_tests.resolve_symlinks_in dir;
    dump_tree dir;
    [%expect.output]);
  [%expect
    {|
    $DIR/link [hardlink]
    $DIR/file.txt [hardlink of $DIR/link]
    |}]
;;

let%expect_test "broken symlinks deleted" =
  with_temp_dir "$DIR" (fun dir ->
    make_file dir "keep.txt";
    make_symlink dir ~src:"nonexistent" ~dst:"broken_link";
    (* We could check the log here to check the message. *)
    Fetch.For_tests.resolve_symlinks_in dir;
    dump_tree dir;
    [%expect.output]);
  [%expect {| $DIR/keep.txt [file] |}]
;;

let%expect_test "cycle" =
  with_temp_dir "$DIR" (fun dir ->
    make_dir dir "dir_a";
    make_dir dir "dir_b";
    make_file dir "dir_a/file.txt";
    make_file dir "dir_b/file.txt";
    make_symlink dir ~src:"../dir_b" ~dst:"dir_a/link_to_b";
    make_symlink dir ~src:"../dir_a" ~dst:"dir_b/link_to_a";
    Fetch.For_tests.resolve_symlinks_in dir;
    [%expect.output]);
  [%expect
    {|
    Error: Unable to resolve symlink
    $DIR/dir_a/link_to_b/link_to_a, it is part of a cycle.
    |}]
;;

let%expect_test "nested file link" =
  with_temp_dir "$DIR" (fun dir ->
    make_dir dir "target_dir";
    make_file dir "target_dir/file.txt";
    make_dir dir "real_dir";
    make_file dir "real_dir/regular.txt";
    make_symlink dir ~src:"../target_dir/file.txt" ~dst:"real_dir/inner_link";
    make_symlink dir ~src:"real_dir" ~dst:"link";
    Fetch.For_tests.resolve_symlinks_in dir;
    dump_tree dir;
    [%expect.output]);
  [%expect
    {|
    $DIR/target_dir/ [dir]
    $DIR/real_dir/ [dir]
    $DIR/link/ [dir]
    $DIR/link/regular.txt [hardlink]
    $DIR/link/inner_link [hardlink]
    $DIR/real_dir/regular.txt [hardlink of $DIR/link/regular.txt]
    $DIR/real_dir/inner_link [hardlink of $DIR/link/inner_link]
    $DIR/target_dir/file.txt [hardlink of $DIR/link/inner_link, $DIR/real_dir/inner_link]
    |}]
;;

let%expect_test "pipes?" =
  with_temp_dir "$DIR" (fun dir ->
    make_dir dir "real_dir";
    make_file dir "real_dir/file.txt";
    (* Pipes aren't copied! *)
    Unix.mkfifo (Path.to_string (Path.relative dir "real_dir/my_pipe")) 0o644;
    make_symlink dir ~src:"my_pipe" ~dst:"real_dir/pipelink";
    make_symlink dir ~src:"real_dir" ~dst:"link";
    Fetch.For_tests.resolve_symlinks_in dir;
    dump_tree dir;
    [%expect.output]);
  [%expect
    {|
    $DIR/real_dir/ [dir]
    $DIR/link/ [dir]
    $DIR/link/pipelink [symlink -> ../real_dir/my_pipe]
    $DIR/link/file.txt [hardlink]
    $DIR/real_dir/pipelink [symlink -> my_pipe]
    $DIR/real_dir/my_pipe [named pipe]
    $DIR/real_dir/file.txt [hardlink of $DIR/link/file.txt]
    |}]
;;
