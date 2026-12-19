open Import

let name = Action_runner_name.of_string "action-runner"
let remote_name = Action_runner_name.of_string "remote-action-runner"

let dune_prog () =
  let prog = Sys.executable_name in
  if Filename.is_relative prog && not (Fpath.contains_path_sep prog)
  then Util.find_in_path_exn prog
  else Path.of_filename_relative_to_initial_cwd prog
;;

let socketpair () =
  if Sys.win32
  then User_error.raise [ Pp.text "action runners are not supported on Windows" ];
  let parent_fd, worker_fd = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let parent_fd = Fd.unsafe_of_unix_file_descr parent_fd in
  let worker_fd = Fd.unsafe_of_unix_file_descr worker_fd in
  Fd.set_close_on_exec parent_fd;
  Fd.clear_close_on_exec worker_fd;
  parent_fd, worker_fd
;;

let split_command s =
  let len = String.length s in
  let buf = Buffer.create 32 in
  let rec skip_ws i acc =
    if i >= len
    then List.rev acc
    else (
      match s.[i] with
      | ' ' | '\t' | '\n' | '\r' -> skip_ws (i + 1) acc
      | _ -> read_word i acc)
  and read_word i acc =
    Buffer.clear buf;
    let rec loop i quote =
      if i >= len
      then (
        match quote with
        | None -> skip_ws i (Buffer.contents buf :: acc)
        | Some _ ->
          User_error.raise
            [ Pp.textf "Unterminated quote in remote action runner command %S" s ])
      else (
        let c = s.[i] in
        match quote, c with
        | None, (' ' | '\t' | '\n' | '\r') -> skip_ws (i + 1) (Buffer.contents buf :: acc)
        | None, '\'' -> loop (i + 1) (Some '\'')
        | None, '"' -> loop (i + 1) (Some '"')
        | None, '\\' ->
          if i + 1 < len
          then (
            Buffer.add_char buf s.[i + 1];
            loop (i + 2) None)
          else
            User_error.raise
              [ Pp.textf "Trailing backslash in remote action runner command %S" s ]
        | Some '\'', '\'' -> loop (i + 1) None
        | Some '"', '"' -> loop (i + 1) None
        | Some '"', '\\' when i + 1 < len ->
          (match s.[i + 1] with
           | ('"' | '\\' | '$' | '`') as esc ->
             Buffer.add_char buf esc;
             loop (i + 2) (Some '"')
           | _ ->
             Buffer.add_char buf '\\';
             loop (i + 1) (Some '"'))
        | _, _ ->
          Buffer.add_char buf c;
          loop (i + 1) quote)
    in
    loop i None
  in
  skip_ws 0 []
;;

let base_env ~config =
  let jobs =
    let scheduler_config =
      Dune_config.for_scheduler config ~watch_exclusions:[] ~print_ctrl_c_warning:true
    in
    Int.to_string scheduler_config.concurrency
  in
  Env.add Env.initial ~var:(Env.Var.of_string "DUNE_JOBS") ~value:jobs
  |> Env.add
       ~var:(Env.Var.of_string "DUNE_BUILD_DIR")
       ~value:(Path.Build.to_string Path.Build.root)
;;

let spawn_runner ~kind ~name ~config ~prog ~args =
  let parent_fd, worker_fd = socketpair () in
  let parent_fd_transferred = ref false in
  Exn.protect
    ~finally:(fun () ->
      Exn.try_all
        [ (fun () -> Fd.close worker_fd)
        ; (fun () -> if not !parent_fd_transferred then Fd.close parent_fd)
        ])
    ~f:(fun () ->
      let env = base_env ~config in
      let trace_fd = Dune_trace.duplicate_global_fd () in
      let pid =
        Exn.protect
          ~finally:(fun () -> Option.iter trace_fd ~f:Fd.close)
          ~f:(fun () ->
            let args =
              args
              @ [ "--rpc-fd"; Int.to_string (Fd.unsafe_to_int worker_fd) ]
              @
              match trace_fd with
              | Some fd -> [ "--trace-fd"; Int.to_string (Fd.unsafe_to_int fd) ]
              | None -> []
            in
            (* Use SIGTERM because the action runner knows how to clean up
               its children. *)
            let args = Array.Immutable.of_list args in
            try
              Spawn.spawn ~nice:None ~env ~prog ~argv0:prog ~args ~pdeathsig:Term ()
            with
            | Unix.Unix_error (err, _, _) ->
              User_error.raise
                [ Pp.textf
                    "Failed to spawn action runner %S: %s"
                    prog
                    (Unix.error_message err)
                ])
      in
      let action_runner =
        Dune_engine.Action_runner.create ~kind name pid ~connection_fd:parent_fd
      in
      parent_fd_transferred := true;
      action_runner)
;;

let create ~config ~sandbox_actions =
  let prog, args =
    let dune_prog = Path.to_string (dune_prog ()) in
    let worker_args =
      [ "internal"; "action-runner"; "start"; Action_runner_name.to_string name ]
    in
    if sandbox_actions
    then (
      let { Bwrap.prog; args } =
        Bwrap.wrap ~cwd:(Path.to_absolute_filename Path.root) (dune_prog :: worker_args)
      in
      prog, args)
    else dune_prog, worker_args
  in
  spawn_runner ~kind:Local ~name ~config ~prog ~args
;;

let create_remote ~config ~command =
  match split_command command with
  | [] -> User_error.raise [ Pp.text "Remote action runner command must not be empty." ]
  | prog_arg :: _ when String.is_empty prog_arg ->
    User_error.raise [ Pp.text "Remote action runner executable must not be empty." ]
  | prog_arg :: rest ->
    let prog_path =
      match Filename.analyze_program_name prog_arg with
      | In_path ->
        (match Bin.which ~path:(Env_path.path Env.initial) prog_arg with
         | Some path -> path
         | None ->
           User_error.raise
             [ Pp.textf "Remote action runner executable %S not found in PATH." prog_arg ])
      | Relative_to_current_dir | Absolute ->
        Path.of_filename_relative_to_initial_cwd prog_arg
    in
    let prog = Path.to_string prog_path in
    let args = rest @ [ "--name"; Action_runner_name.to_string remote_name ] in
    spawn_runner ~kind:Remote ~name:remote_name ~config ~prog ~args
;;

let inherit_trace_fd ~name trace_fd =
  Option.iter trace_fd ~f:(fun fd ->
    if Sys.win32 then Code_error.raise "trace fd handoff is not supported on Windows" [];
    Dune_trace.set_global_inherited_fd
      ~common_args:[ "action_runner", Sexp.Atom (Action_runner_name.to_string name) ]
      fd)
;;

let start_worker ~name ~rpc_fd ~trace_fd =
  inherit_trace_fd ~name trace_fd;
  Dune_engine.Action_runner_worker.start ~name ~rpc_fd
;;
