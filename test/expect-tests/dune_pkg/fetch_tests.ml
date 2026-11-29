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

let%test_module _ =
  (module struct
    let () =
      let tar =
        if Sys.win32 || Unix.geteuid () = 0
        then None
        else (
          let tar =
            Bin.which ~path:(Env_path.path Env.initial) "tar" |> Option.value_exn
          in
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
        let module _ = struct
          let%expect_test "archive cleanup with restrictive directory permissions" =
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
                        ~url:
                          ( Loc.none
                          , OpamUrl.of_string ("file://" ^ Path.to_string archive) )
                        ~target)
                  in
                  (match result with
                   | Ok _ -> print_endline "unexpected success"
                   | Error errors ->
                     List.iter errors ~f:(fun { Exn_with_backtrace.exn; _ } ->
                       match exn with
                       | Unix.Unix_error (error, syscall, _) ->
                         printfn "%s: %s" syscall (Unix.error_message error)
                       | exn -> raise exn));
                  Sys.readdir (Path.to_string stderr_dir)
                  |> Array.to_list
                  |> List.length
                  |> printfn "stderr files remaining: %d"));
            [%expect
              {|
              rename: Permission denied
              chmod: Permission denied
              stderr files remaining: 0
              |}]
          ;;
        end
        in
        ()
    ;;
  end)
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
