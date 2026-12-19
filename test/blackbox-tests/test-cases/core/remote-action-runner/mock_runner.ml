open Stdune
open Fiber.O
module Client = Rpc.Client
module Remote = Dune_rpc.Private.Remote_action

let rec mkdir_p dir =
  if String.is_empty dir || String.equal dir "/" || String.equal dir "."
  then ()
  else (
    match Unix.lstat dir with
    | { Unix.st_kind = S_DIR; _ } -> ()
    | _ ->
      Unix.unlink dir;
      Unix.mkdir dir 0o755
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
      mkdir_p (Filename.dirname dir);
      (try Unix.mkdir dir 0o755 with
       | Unix.Unix_error (Unix.EEXIST, _, _) -> ()))
;;

let rec rm_rf path =
  match Unix.lstat path with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()
  | { Unix.st_kind = S_DIR; _ } ->
    Array.iter (Sys.readdir path) ~f:(fun name -> rm_rf (Filename.concat path name));
    Unix.rmdir path
  | _ -> Unix.unlink path
;;

let write_file ~root ~rel_path ~executable content =
  let full = Filename.concat root rel_path in
  mkdir_p (Filename.dirname full);
  rm_rf full;
  let perm = if executable then 0o755 else 0o644 in
  let fd = Unix.openfile full [ O_WRONLY; O_CREAT; O_TRUNC ] perm in
  Exn.protect
    ~finally:(fun () -> Unix.close fd)
    ~f:(fun () ->
      let len = String.length content in
      let rec loop off =
        if off < len
        then (
          let n = Unix.write_substring fd content off (len - off) in
          loop (off + n))
      in
      loop 0)
;;

let read_file path =
  let fd = Unix.openfile path [ O_RDONLY ] 0 in
  Exn.protect
    ~finally:(fun () -> Unix.close fd)
    ~f:(fun () ->
      let buf = Buffer.create 64 in
      let tmp = Bytes.create 4096 in
      let rec loop () =
        match Unix.read fd tmp 0 4096 with
        | 0 -> Buffer.contents buf
        | n ->
          Buffer.add_subbytes buf tmp 0 n;
          loop ()
      in
      loop ())
;;

let rec copy_entry ~src ~dst =
  match Unix.stat src with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()
  | { Unix.st_kind = S_DIR; _ } ->
    mkdir_p dst;
    Array.iter (Sys.readdir src) ~f:(fun name ->
      copy_entry ~src:(Filename.concat src name) ~dst:(Filename.concat dst name))
  | { Unix.st_kind = S_REG; st_perm; _ } ->
    let content = read_file src in
    let executable = st_perm land 0o111 <> 0 in
    mkdir_p (Filename.dirname dst);
    rm_rf dst;
    let perm = if executable then 0o755 else 0o644 in
    let fd = Unix.openfile dst [ O_WRONLY; O_CREAT; O_TRUNC ] perm in
    Exn.protect
      ~finally:(fun () -> Unix.close fd)
      ~f:(fun () ->
        let len = String.length content in
        let rec loop off =
          if off < len
          then (
            let n = Unix.write_substring fd content off (len - off) in
            loop (off + n))
        in
        loop 0)
  | _ -> ()
;;

let materialize_inputs
      ~exec_root
      ~output_root
      ~input_dirs
      ~input_files
      ~input_copies
      ~input_inlines
  =
  List.iter input_dirs ~f:(fun rel ->
    let full = if String.is_empty rel then exec_root else Filename.concat exec_root rel in
    mkdir_p full);
  List.iter input_files ~f:(fun rel ->
    let full = Filename.concat exec_root rel in
    mkdir_p (Filename.dirname full);
    rm_rf full;
    copy_entry ~src:(Filename.concat output_root rel) ~dst:full);
  List.iter input_copies ~f:(fun (rel, source) ->
    let full = Filename.concat exec_root rel in
    mkdir_p (Filename.dirname full);
    rm_rf full;
    copy_entry ~src:source ~dst:full);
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
    let exec_root = Stdlib.Filename.temp_file "mock_runner_root_" "" in
    Unix.unlink exec_root;
    Unix.mkdir exec_root 0o755;
    let out_file = Stdlib.Filename.temp_file "mock_runner_out_" ".tmp" in
    let err_file = Stdlib.Filename.temp_file "mock_runner_err_" ".tmp" in
    let env_arr = Array.of_list (List.map env ~f:(fun (k, v) -> k ^ "=" ^ v)) in
    let exit_code, stdout, stderr =
      Exn.protect
        ~finally:(fun () ->
          rm_rf exec_root;
          (try Unix.unlink out_file with
           | Unix.Unix_error _ -> ());
          try Unix.unlink err_file with
          | Unix.Unix_error _ -> ())
        ~f:(fun () ->
          materialize_inputs
            ~exec_root
            ~output_root
            ~input_dirs
            ~input_files
            ~input_copies
            ~input_inlines;
          let work_dir =
            if String.is_empty working_dir
            then exec_root
            else Filename.concat exec_root working_dir
          in
          mkdir_p work_dir;
          let prog_path =
            if Filename.is_relative prog then Filename.concat exec_root prog else prog
          in
          let prev_cwd = Unix.getcwd () in
          let out_fd = Unix.openfile out_file [ O_WRONLY; O_CREAT; O_TRUNC ] 0o600 in
          let exit_code =
            Exn.protect
              ~finally:(fun () -> Unix.close out_fd)
              ~f:(fun () ->
                let err_fd =
                  Unix.openfile err_file [ O_WRONLY; O_CREAT; O_TRUNC ] 0o600
                in
                Exn.protect
                  ~finally:(fun () ->
                    Unix.chdir prev_cwd;
                    Unix.close err_fd)
                  ~f:(fun () ->
                    Unix.chdir work_dir;
                    let pid =
                      Unix.create_process_env
                        prog_path
                        (Array.of_list (prog_path :: args))
                        env_arr
                        Unix.stdin
                        out_fd
                        err_fd
                    in
                    match snd (Unix.waitpid [] pid) with
                    | Unix.WEXITED n -> n
                    | Unix.WSIGNALED s -> 128 + s
                    | Unix.WSTOPPED s -> 128 + s))
          in
          List.iter output_files ~f:(fun rel ->
            copy_entry
              ~src:(Filename.concat exec_root rel)
              ~dst:(Filename.concat output_root rel));
          List.iter output_directories ~f:(fun rel ->
            copy_entry
              ~src:(Filename.concat exec_root rel)
              ~dst:(Filename.concat output_root rel));
          exit_code, read_file out_file, read_file err_file)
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
