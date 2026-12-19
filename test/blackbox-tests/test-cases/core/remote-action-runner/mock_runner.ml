open Stdune
open Fiber.O
module Client = Rpc.Client
module Remote = Dune_rpc.Private.Remote_action

let write_file ~root ~rel_path ~executable content =
  let full = Path.relative root rel_path in
  Option.iter (Path.parent full) ~f:Path.mkdir_p;
  Path.rm_rf ~allow_external:true full;
  let perm =
    if executable then Permissions.Mode.executable_file else Permissions.Mode.default_file
  in
  Io.write_file_exn ~perm full content
;;

let copy_entry ~src ~dst =
  let chmod m =
    if Permissions.test_any Permissions.execute m
    then Permissions.Mode.executable_file
    else Permissions.Mode.default_file
  in
  let on_file ~src ~dst =
    Option.iter (Path.parent dst) ~f:Path.mkdir_p;
    Path.rm_rf ~allow_external:true dst;
    Io.copy_file_exn ~overwrite:true ~chmod ~src ~dst ()
  in
  let on_symlink ~src =
    match Unix.stat (Path.to_string src) with
    | { Unix.st_kind; _ } -> Some st_kind
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> None
  in
  try
    Tree_traversal.traverse
      ~src
      ~dst
      ~on_file
      ~mkdir:(fun ~src:_ ~dst -> Path.mkdir_p dst)
      ~on_unsupported:(fun ~src:_ _ -> ())
      ~on_symlink:(`Call on_symlink)
      ()
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> ()
;;

let materialize_inputs
      ~exec_root
      ~output_root
      ~input_dirs
      ~input_files
      ~input_copies
      ~input_inlines
  =
  List.iter input_dirs ~f:(fun rel -> Path.mkdir_p (Path.relative exec_root rel));
  List.iter input_files ~f:(fun rel ->
    let full = Path.relative exec_root rel in
    Option.iter (Path.parent full) ~f:Path.mkdir_p;
    Path.rm_rf ~allow_external:true full;
    copy_entry ~src:(Path.relative output_root rel) ~dst:full);
  List.iter input_copies ~f:(fun (rel, source) ->
    let full = Path.relative exec_root rel in
    Option.iter (Path.parent full) ~f:Path.mkdir_p;
    Path.rm_rf ~allow_external:true full;
    copy_entry ~src:(Path.of_filename_relative_to_initial_cwd source) ~dst:full);
  List.iter input_inlines ~f:(fun { Remote.Inline_file.path; content; executable } ->
    write_file ~root:exec_root ~rel_path:path ~executable content)
;;

let run_exec ~mode (req : Remote.Request.Exec_rule.t) =
  let { Remote.Request.Exec_rule.output_root
      ; working_dir
      ; prog
      ; args
      ; env
      ; input_files
      ; input_dirs
      ; input_copies
      ; input_inlines
      ; stdout_to
      ; stderr_to
      ; output_files
      ; output_directories
      ; do_not_cache
      ; skip_cache_lookup
      ; _
      }
    =
    req
  in
  match mode with
  | `Fail -> Fiber.return (Remote.Request.Exec_rule.Failed "simulated runner failure")
  | `Timeout ->
    Fiber.return
      (Remote.Request.Exec_rule.Timed_out
         { stdout = "partial-out\n"; stderr = "partial-err\n" })
  | `Embedded_error ->
    Fiber.return
      (Remote.Request.Exec_rule.Completed
         { exit_code = 2
         ; stdout = ""
         ; stderr =
             "File \"bad.ml\", line 1, characters 0-3:\n\
              1 | bad\n\
              Error: Unbound value bad\n"
         ; cached = false
         ; trace_args = []
         })
  | `Exec ->
    let output_root = Path.of_filename_relative_to_initial_cwd output_root in
    let exec_root = Temp.create Dir ~prefix:"mock_runner_root_" ~suffix:"" in
    let tmp_dir = Filename.get_temp_dir_name () in
    let out_file, out_fd =
      Temp.String_path.temp_file_fd
        ~perm:Permissions.Mode.private_file
        ~dir:tmp_dir
        ~prefix:"mock_runner_out_"
        ~suffix:".tmp"
        ()
    in
    let err_file, err_fd =
      Temp.String_path.temp_file_fd
        ~perm:Permissions.Mode.private_file
        ~dir:tmp_dir
        ~prefix:"mock_runner_err_"
        ~suffix:".tmp"
        ()
    in
    let spawn_env =
      List.fold_left env ~init:Env.empty ~f:(fun acc (k, v) ->
        Env.add acc ~var:(Env.Var.of_string k) ~value:v)
    in
    let exit_code, stdout, stderr =
      Exn.protect
        ~finally:(fun () ->
          Fd.close out_fd;
          Fd.close err_fd;
          Temp.destroy Dir exec_root;
          Fpath.unlink_no_err out_file;
          Fpath.unlink_no_err err_file)
        ~f:(fun () ->
          materialize_inputs
            ~exec_root
            ~output_root
            ~input_dirs
            ~input_files
            ~input_copies
            ~input_inlines;
          let work_dir = Path.relative exec_root working_dir in
          Path.mkdir_p work_dir;
          let prog_path = Path.to_string (Path.relative exec_root prog) in
          let pid =
            Spawn.spawn
              ~nice:None
              ~env:spawn_env
              ~cwd:(Spawn.Working_dir.path (Path.to_string work_dir))
              ~prog:prog_path
              ~argv0:prog_path
              ~args:(Array.Immutable.of_list args)
              ~stdout:out_fd
              ~stderr:err_fd
              ()
          in
          Fd.close out_fd;
          Fd.close err_fd;
          let exit_code =
            match Proc.wait (Pid pid) [] with
            | Some { Proc.Process_info.status = Unix.WEXITED n; _ } -> n
            | Some { status = Unix.WSIGNALED s; _ } | Some { status = Unix.WSTOPPED s; _ }
              -> 128 + s
            | None -> 1
          in
          List.iter output_files ~f:(fun rel ->
            copy_entry
              ~src:(Path.relative exec_root rel)
              ~dst:(Path.relative output_root rel));
          List.iter output_directories ~f:(fun rel ->
            copy_entry
              ~src:(Path.relative exec_root rel)
              ~dst:(Path.relative output_root rel));
          ( exit_code
          , Io.String_path.read_file_exn out_file
          , Io.String_path.read_file_exn err_file ))
    in
    let stdout_returned =
      match stdout_to with
      | Capture ->
        (match stderr_to with
         | Same_as_stdout -> stdout ^ stderr
         | Output _ -> stdout)
      | Ignore -> ""
      | File { path; executable } ->
        let content =
          match stderr_to with
          | Same_as_stdout -> stdout ^ stderr
          | Output _ -> stdout
        in
        write_file ~root:output_root ~rel_path:path ~executable content;
        ""
    in
    let stderr_returned =
      match stderr_to with
      | Output Capture -> stderr
      | Output Ignore | Same_as_stdout -> ""
      | Output (File { path; executable }) ->
        write_file ~root:output_root ~rel_path:path ~executable stderr;
        ""
    in
    let trace_args =
      [ "do_not_cache", Bool.to_string do_not_cache
      ; "skip_cache_lookup", Bool.to_string skip_cache_lookup
      ; "prog", "should-be-filtered"
      ]
    in
    Fiber.return
      (Remote.Request.Exec_rule.Completed
         { exit_code
         ; stdout = stdout_returned
         ; stderr = stderr_returned
         ; cached = false
         ; trace_args
         })
;;

let () =
  let name = ref "remote-action-runner" in
  let rpc_fd = ref (-1) in
  let mode = ref `Exec in
  let args = Array.to_list Sys.argv |> List.tl in
  let rec parse = function
    | [] -> ()
    | "--name" :: v :: rest ->
      name := v;
      parse rest
    | "--rpc-fd" :: v :: rest ->
      rpc_fd := Int.of_string_exn v;
      parse rest
    | "--mode" :: "fail" :: rest ->
      mode := `Fail;
      parse rest
    | "--mode" :: "timeout" :: rest ->
      mode := `Timeout;
      parse rest
    | "--mode" :: "embedded-error" :: rest ->
      mode := `Embedded_error;
      parse rest
    | _ :: rest -> parse rest
  in
  parse args;
  let fd = Fd.unsafe_of_int !rpc_fd in
  let config =
    { Dune_scheduler.Scheduler.Config.concurrency = 1
    ; print_ctrl_c_warning = false
    ; watch_exclusions = []
    }
  in
  Dune_scheduler.Scheduler.Run.go config ~file_watcher:No_watcher (fun () ->
    let connection = Client.Connection.of_fd fd in
    let private_menu : Client.proc list =
      [ Client.Request Remote.Decl.ready
      ; Handle_request (Remote.Decl.exec_rule, run_exec ~mode:!mode)
      ; Handle_request (Remote.Decl.cancel_build, fun _ -> Fiber.return ())
      ; Handle_request (Remote.Decl.finish_build, fun _ -> Fiber.return ())
      ]
    in
    let initialize =
      let id = Dune_rpc.Private.Id.make (Sexp.Atom !name) in
      Dune_rpc.Private.Initialize.Request.create ~id
    in
    Client.client ~private_menu connection initialize ~f:(fun client ->
      Client.Versioned.prepare_request
        client
        (Dune_rpc.Private.Decl.Request.witness Remote.Decl.ready)
      >>= function
      | Error err ->
        Code_error.raise
          "version mismatch"
          [ "msg", Dyn.string (Dune_rpc.Private.Version_error.message err) ]
      | Ok ready ->
        Client.request client ready { Remote.Request.Ready.name = !name }
        >>= (function
         | Ok () -> Client.disconnected client
         | Error err ->
           Code_error.raise
             "ready failed"
             [ "msg", Dyn.string (Dune_rpc.Private.Response.Error.message err) ])))
;;
