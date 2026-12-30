open Import
open Fiber.O
module Rpc_transport = Rpc
module Rpc = Dune_rpc.Private
module Rpc_server = Rpc_transport.Server
module Rpc_plugin = Dune_rpc_impl.Server.Rule_plugin
module Protocol = Rpc.Rule_plugin
module Name = Rule_plugin.Name
module Build = Process.Build

module Process = struct
  module Instance_id = Id.Make ()

  module Output = struct
    type pipe =
      { fd : Fd.t
      ; mutex : Mutex.t
      ; buffer : Buffer.t
      ; mutable closed : bool
      }

    type t =
      | Uncaptured
      | Pipe of pipe

    let create () =
      if !Clflags.capture_outputs
      then (
        let read_fd, write_fd = Spawn.safe_pipe () in
        if not Sys.win32 then Unix.set_nonblock (Fd.unsafe_to_unix_file_descr read_fd);
        ( Pipe
            { fd = read_fd
            ; mutex = Mutex.create ()
            ; buffer = Buffer.create 256
            ; closed = false
            }
        , Some write_fd ))
      else Uncaptured, None
    ;;

    let read_available_unix_locked p buf =
      if p.closed
      then `Eof
      else (
        let raw_fd = Fd.unsafe_to_unix_file_descr p.fd in
        let rec loop () =
          match Unix.read raw_fd buf 0 (Bytes.length buf) with
          | 0 -> `Eof
          | len ->
            Buffer.add_subbytes p.buffer buf 0 len;
            loop ()
          | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> `More
          | exception Unix.Unix_error (EINTR, _, _) -> loop ()
          | exception Unix.Unix_error _ -> `Eof
        in
        loop ())
    ;;

    let close_unix p =
      let should_close =
        Mutex.protect p.mutex (fun () ->
          if p.closed
          then false
          else (
            p.closed <- true;
            true))
      in
      if should_close then Async_io.close p.fd else Fiber.return ()
    ;;

    let close = function
      | Uncaptured -> Fiber.return ()
      | Pipe p -> if Sys.win32 then Fiber.return () else close_unix p
    ;;

    let close_now = function
      | Uncaptured -> ()
      | Pipe p ->
        Mutex.protect p.mutex (fun () ->
          if not p.closed
          then (
            p.closed <- true;
            Fd.close p.fd))
    ;;

    let read_loop_unix p =
      let buf = Bytes.create 4096 in
      let rec loop () =
        let task = Async_io.ready p.fd `Read in
        Async_io.Task.await task
        >>= function
        | Error `Cancelled -> Fiber.return ()
        | Ok () ->
          (match Mutex.protect p.mutex (fun () -> read_available_unix_locked p buf) with
           | `More -> loop ()
           | `Eof -> Fiber.return ())
      in
      Fiber.finalize loop ~finally:(fun () -> close_unix p)
    ;;

    let read_loop_win32 p =
      let+ (_ : (unit, Exn_with_backtrace.t) result) =
        Scheduler.async (fun () ->
          let raw_fd = Fd.unsafe_to_unix_file_descr p.fd in
          let buf = Bytes.create 4096 in
          let rec loop () =
            match Unix.read raw_fd buf 0 (Bytes.length buf) with
            | 0 -> ()
            | len ->
              Mutex.protect p.mutex (fun () -> Buffer.add_subbytes p.buffer buf 0 len);
              loop ()
            | exception Unix.Unix_error (EINTR, _, _) -> loop ()
            | exception Unix.Unix_error _ -> ()
          in
          loop ())
      in
      close_now (Pipe p)
    ;;

    let read_loop = function
      | Uncaptured -> Fiber.return ()
      | Pipe p -> if Sys.win32 then read_loop_win32 p else read_loop_unix p
    ;;

    let drain = function
      | Uncaptured -> ""
      | Pipe p ->
        let buf = if Sys.win32 then Bytes.empty else Bytes.create 4096 in
        Mutex.protect p.mutex (fun () ->
          if not Sys.win32
          then ignore (read_available_unix_locked p buf : [ `Eof | `More ]);
          let s = Buffer.contents p.buffer in
          Buffer.reset p.buffer;
          s)
    ;;

    let contents = function
      | Uncaptured -> ""
      | Pipe p -> Mutex.protect p.mutex (fun () -> Buffer.contents p.buffer)
    ;;

    let discard = function
      | Uncaptured -> ()
      | Pipe p -> Mutex.protect p.mutex (fun () -> Buffer.reset p.buffer)
    ;;
  end

  type t =
    { name : Name.t
    ; pid : Pid.t
    ; rpc : Rpc_plugin.t
    ; build_cancellation : Fiber.Cancel.t
    ; cancellation : Fiber.Cancel.t
    ; exited : unit Fiber.Ivar.t
    ; output : Output.t
    ; mutable exit_status : Unix.process_status option
    }

  let trace t event =
    Dune_trace.emit Action (fun () ->
      Dune_trace.Event.Action.Rule_plugin.event
        ~name:(Name.to_string t.name)
        ~pid:t.pid
        event)
  ;;

  let pp_verbatim_lines s =
    Pp.vbox (Pp.concat_map (String.split_lines s) ~sep:Pp.cut ~f:Pp.verbatim)
  ;;

  let pp_output = function
    | "" -> []
    | output ->
      [ Pp.map_tags (Ansi_color.parse output) ~f:(fun styles ->
          User_message.Style.Ansi_styles styles)
      ]
  ;;

  let print_output = function
    | "" -> ()
    | output -> Console.print_user_message (User_message.make (pp_output output))
  ;;

  let finish_output t ~cancelled ~status =
    if cancelled
    then Output.discard t.output
    else (
      match status with
      | Unix.WEXITED 0 -> print_output (Output.drain t.output)
      | _ -> ())
  ;;

  let pp_rpc_error name (error : Rpc.Response.Error.t) =
    let { Rpc.Response.Error.kind; message; payload } = error in
    let header = Pp.textf "Rule plugin %S failed:" (Name.to_string name) in
    let details =
      match kind, message, payload with
      | Code_error, "unexpected error", Some (Sexp.List (_ :: _ as exns)) ->
        (match
           List.fold_left exns ~init:(Some []) ~f:(fun acc sexp ->
             match acc, sexp with
             | Some msgs, Sexp.Atom msg -> Some (msg :: msgs)
             | _, _ -> None)
         with
         | Some msgs -> List.rev_map msgs ~f:pp_verbatim_lines
         | None -> [ pp_verbatim_lines message; Sexp.pp (Sexp.List exns) ])
      | _, message, None -> [ pp_verbatim_lines message ]
      | _, message, Some payload -> [ pp_verbatim_lines message; Sexp.pp payload ]
    in
    header :: details
  ;;

  let disconnected t ~loc =
    let* () = Fiber.Ivar.read t.exited in
    if Fiber.Cancel.fired t.cancellation || Fiber.Cancel.fired t.build_cancellation
    then raise (Memo.Non_reproducible Scheduler.Run.Build_cancelled);
    let output = Output.contents t.output in
    let message =
      match t.exit_status with
      | Some (Unix.WEXITED 0) ->
        Pp.textf "Rule plugin %S exited unexpectedly with code 0." (Name.to_string t.name)
      | Some (Unix.WEXITED n) ->
        Pp.textf "Rule plugin %S exited with code %d." (Name.to_string t.name) n
      | Some (Unix.WSIGNALED s) ->
        Pp.textf
          "Rule plugin %S got signal %s."
          (Name.to_string t.name)
          (Signal.name (Signal.of_int s))
      | Some (Unix.WSTOPPED s) ->
        Pp.textf
          "Rule plugin %S was stopped by signal %s."
          (Name.to_string t.name)
          (Signal.name (Signal.of_int s))
      | None -> Pp.textf "Rule plugin %S disconnected." (Name.to_string t.name)
    in
    User_error.raise ~loc (message :: pp_output output)
  ;;

  let stop t =
    match Fiber.Ivar.peek t.exited with
    | Some () -> Fiber.return ()
    | None ->
      if not (Fiber.Cancel.fired t.cancellation) then trace t Stop;
      let* () = Fiber.Cancel.fire t.cancellation in
      let* () = Rpc_plugin.close t.rpc in
      Fiber.Ivar.read t.exited
  ;;

  let run t =
    let connection () =
      Rpc_plugin.initialized t.rpc
      >>= function
      | None -> Fiber.return ()
      | Some session ->
        trace t Connected;
        let+ () = Rpc_server.Session.closed session in
        trace t Disconnected
    in
    let wait_for_exit () =
      (* CR-soon rgrinberg: add a timeout *)
      let* { Proc.Process_info.status; _ }, termination_reason =
        Scheduler.wait_for_build_process
          ~cancellation:t.cancellation
          t.pid
          ~is_process_group_leader:true
      in
      trace t Exited;
      t.exit_status <- Some status;
      let cancelled =
        match termination_reason with
        | Cancel | Timeout -> true
        | Normal ->
          Fiber.Cancel.fired t.cancellation || Fiber.Cancel.fired t.build_cancellation
      in
      let+ () = if cancelled then Output.close t.output else Fiber.return () in
      cancelled, status
    in
    let run_process () =
      let* (), (cancelled, status) =
        Fiber.fork_and_join (fun () -> Output.read_loop t.output) wait_for_exit
      in
      finish_output t ~cancelled ~status;
      let* () = Rpc_plugin.close t.rpc in
      Fiber.Ivar.fill t.exited ()
    in
    let run () =
      if Dune_trace.enabled Action
      then Fiber.fork_and_join_unit connection run_process
      else run_process ()
    in
    let+ (), (_ : unit Fiber.Cancel.outcome) =
      Fiber.Cancel.with_handler t.build_cancellation run ~on_cancel:(fun () -> stop t)
    in
    ()
  ;;

  let create ~build ~definition_loc ~name ~prog ~cwd ~env =
    let id =
      let instance = Instance_id.to_int (Instance_id.gen ()) in
      Rpc.Id.make (Sexp.Atom (Printf.sprintf "dune-rules-plugin-%d" instance))
    in
    let env =
      let where =
        match Rpc_transport.Where.default () with
        | `Unix path -> `Unix (Path.to_absolute_filename (Path.of_string path))
        | where -> where
      in
      Rpc.Where.add_to_env where env
      |> Env.add
           ~var:(Env.Var.of_string Protocol.instance_id_env_var)
           ~value:(Csexp.to_string (Rpc.Id.to_sexp id))
    in
    let output, write_fd = Output.create () in
    let pid =
      let spawn =
        Spawn.spawn
          ~nice:None
          ~setpgid:Spawn.Pgid.new_process_group
          ~env
          ~cwd:(Spawn.Working_dir.path (Path.to_absolute_filename cwd))
          ~prog
          ~argv0:prog
          ~args:(Array.Immutable.of_list [])
          ~stdin:(Lazy.force Dev_null.in_)
      in
      try
        match write_fd with
        | None -> spawn ()
        | Some fd ->
          (try
             Exn.protect
               ~finally:(fun () -> Fd.close fd)
               ~f:(fun () -> spawn ~stdout:fd ~stderr:fd ())
           with
           | exn ->
             Output.close_now output;
             raise exn)
      with
      | Unix.Unix_error (err, _, _) ->
        User_error.raise
          ~loc:definition_loc
          [ Pp.textf
              "Failed to start rule plugin %S: %s"
              (Name.to_string name)
              (Unix.error_message err)
          ]
    in
    Scheduler.preserve_child_process pid;
    let exited = Fiber.Ivar.create () in
    let rpc = Rpc_plugin.register ~id ~build ~exited in
    let t =
      { name
      ; pid
      ; rpc
      ; build_cancellation = Build.cancellation build
      ; cancellation = Fiber.Cancel.create ()
      ; exited
      ; output
      ; exit_status = None
      }
    in
    trace t Spawn;
    t
  ;;

  module Request_id = Id.Make ()

  let send_load_rules t (request : Protocol.Request.t) =
    Fiber.collect_errors (fun () ->
      Rpc_plugin.initialized t.rpc
      >>= function
      | None -> Fiber.return (Error `Disconnected)
      | Some session ->
        (match
           Rpc_server.Session.prepare_request
             session
             (Rpc.Decl.Request.witness Protocol.load_rules)
         with
         | Error _ -> Fiber.return (Error `Unsupported)
         | Ok staged ->
           let id =
             Sexp.Atom (Request_id.gen () |> Request_id.to_int |> Int.to_string)
             |> Rpc.Id.make
           in
           trace t Request_start;
           Fiber.finalize_now
             ~finally:(fun () -> trace t Request_finish)
             (fun () ->
                let+ response =
                  Rpc_server.Session.send_request session staged id request
                in
                Ok response)))
  ;;

  let finish_load_rules t ~loc result =
    if Fiber.Cancel.fired t.cancellation || Fiber.Cancel.fired t.build_cancellation
    then
      let* () = stop t in
      raise (Memo.Non_reproducible Scheduler.Run.Build_cancelled)
    else (
      match result with
      | Ok (Ok (Ok response)) ->
        print_output (Output.drain t.output);
        Fiber.return response
      | Ok (Ok (Error (msg : User_message.t))) ->
        let output = Output.drain t.output in
        let msg_loc =
          match msg.loc with
          | Some msg_loc when not (Loc.is_none msg_loc) -> Some msg_loc
          | Some _ | None -> Some loc
        in
        let msg =
          { msg with loc = msg_loc; paragraphs = msg.paragraphs @ pp_output output }
        in
        raise (User_error.E msg)
      | Ok (Error `Disconnected) -> disconnected t ~loc
      | Ok (Error `Unsupported) ->
        let output = Output.drain t.output in
        User_error.raise
          ~loc
          ~hints:[ Pp.text "Rebuild the plugin against this version of Dune." ]
          (Pp.textf
             "Rule plugin %S does not support a compatible version of the rule plugin \
              protocol."
             (Name.to_string t.name)
           :: pp_output output)
      | Error [ { Exn_with_backtrace.exn = Rpc.Response.Error.E error; _ } ] ->
        (match error.kind with
         | Connection_dead -> disconnected t ~loc
         | Code_error | Invalid_request ->
           let output = Output.drain t.output in
           User_error.raise ~loc (pp_rpc_error t.name error @ pp_output output))
      | Error exns -> Fiber.reraise_all exns)
  ;;
end

module Process_key = struct
  type t = Path.Local.t * Context_name.t * Name.t

  let repr = Repr.triple Path.Local.repr (Repr.abstract Context_name.to_dyn) Name.repr
  let equal = Tuple.T3.equal Path.Local.equal Context_name.equal Name.equal
  let hash = Tuple.T3.hash Path.Local.hash Context_name.hash Name.hash
  let to_dyn = Repr.to_dyn repr
end

let pool = Fiber.Pool.create ()
let processes = Table.create (module Process_key) 16
let process_mutex = Fiber.Mutex.create ()
let stopped = ref false

let get_process ~key ~definition_loc ~name ~prog ~cwd ~env =
  Fiber.Mutex.with_lock process_mutex ~f:(fun () ->
    if !stopped
    then
      Code_error.raise
        "Rule_plugin_runner.get_process called after stop"
        [ "name", Name.to_dyn name ];
    let build =
      match Build.get () with
      | Some build -> build
      | None ->
        Code_error.raise
          "rule plugin started outside a build"
          [ "name", Name.to_dyn name ]
    in
    let build_cancellation = Build.cancellation build in
    if Fiber.Cancel.fired build_cancellation
    then raise (Memo.Non_reproducible Scheduler.Run.Build_cancelled);
    match Table.find processes key with
    | Some ({ Process.build_cancellation = previous; _ } as process)
      when phys_equal previous build_cancellation -> Fiber.return process
    | previous ->
      let* () =
        match previous with
        | None -> Fiber.return ()
        | Some process -> Process.stop process
      in
      let process = Process.create ~build ~definition_loc ~name ~prog ~cwd ~env in
      Table.set processes key process;
      let+ () =
        Fiber.Pool.task pool ~f:(fun () ->
          Fiber.finalize_now
            (fun () -> Process.run process)
            ~finally:(fun () ->
              match Table.find processes key with
              | Some current when phys_equal current process -> Table.remove processes key
              | None | Some _ -> ()))
      in
      process)
;;

let run () = Fiber.Pool.run pool

let stop () =
  let* running =
    Fiber.Mutex.with_lock process_mutex ~f:(fun () ->
      if !stopped
      then Fiber.return []
      else (
        stopped := true;
        let running = Table.values processes in
        Table.clear processes;
        Fiber.return running))
  in
  let* () = Fiber.parallel_iter running ~f:Process.stop in
  Fiber.Pool.close pool
;;

module Registry = struct
  open Memo.O

  type entry =
    { dir : Path.Local.t
    ; project : Dune_project.t
    ; definition : Rule_plugin.Definition.t
    }

  type t = entry Name.Map.t Path.Local.Map.t

  let create entries =
    List.fold_left
      entries
      ~init:Path.Local.Map.empty
      ~f:(fun projects ({ project; definition; _ } as entry) ->
        let root = Dune_project.root project in
        let plugins =
          Option.value (Path.Local.Map.find projects root) ~default:Name.Map.empty
        in
        let plugins =
          match Name.Map.add plugins definition.name entry with
          | Ok plugins -> plugins
          | Error previous ->
            User_error.raise
              ~loc:definition.loc
              [ Pp.textf
                  "Rule plugin %S is defined more than once."
                  (Name.to_string definition.name)
              ; Pp.textf
                  "The previous definition is at %s."
                  (Loc.to_file_colon_line previous.definition.loc)
              ]
        in
        Path.Local.Map.set projects root plugins)
  ;;

  let find t ~project { Rule_plugin.Invocation.loc; name; arguments = _ } =
    let found =
      let root = Dune_project.root project in
      match Path.Local.Map.find t root with
      | None -> None
      | Some plugins -> Name.Map.find plugins name
    in
    match found with
    | Some definition -> definition
    | None ->
      User_error.raise
        ~loc
        [ Pp.textf "Rule plugin %S is not defined in this project." (Name.to_string name)
        ]
  ;;

  let check_source_path path =
    if Path.Source.is_in_build_dir path
    then
      Error
        (Printf.sprintf
           "source path %S is in the build directory"
           (Path.Source.to_string path))
    else Ok path
  ;;

  (* A path in the mount of a package names the package's own source. *)
  let source_file context path =
    match Dune_load.split_dir_in_context (Path.Source.to_local path) with
    | None -> Memo.return (Some (Source_tree_file.Dir.workspace path))
    | Some _ ->
      let file = Path.Build.append_source (Context_name.build_dir context) path in
      let+ dir = Pkg_rules.find_build_dir (Path.Build.parent_exn file) in
      let fname = Path.Build.basename file in
      Option.bind dir ~f:(fun dir ->
        if Filename.Array.Set.mem (Source_tree.Dir.filenames dir) fname
        then Some (Source_tree.Dir.file dir fname)
        else None)
  ;;

  let find_source_dir context path =
    Path.Build.append_source (Context_name.build_dir context) path
    |> Pkg_rules.find_build_dir
  ;;

  let eval_query ~context = function
    | Protocol.Query.Profile ->
      let+ profile = Per_context.profile context in
      Ok (Protocol.Query.Response.Profile (Profile.to_string profile))
    | Ocaml_config name ->
      let* ctx = Context.DB.get context in
      let+ ocaml = Context.ocaml ctx in
      let value =
        Ocaml_config.by_name ocaml.ocaml_config name
        |> Option.map ~f:Ocaml_config.Value.to_string
      in
      Ok (Protocol.Query.Response.Ocaml_config value)
    | File_exists path ->
      (match check_source_path path with
       | Error _ as err -> Memo.return err
       | Ok path ->
         let+ exists =
           source_file context path
           >>= function
           | None -> Memo.return false
           | Some file -> Source_tree_file.File.exists file
         in
         Ok (Protocol.Query.Response.File_exists exists))
    | Dir_exists path ->
      (match check_source_path path with
       | Error _ as err -> Memo.return err
       | Ok path ->
         let+ found = find_source_dir context path in
         Ok (Protocol.Query.Response.Dir_exists (Option.is_some found)))
    | File_contents path ->
      (match check_source_path path with
       | Error _ as err -> Memo.return err
       | Ok path ->
         let+ contents =
           source_file context path
           >>= function
           | None -> Memo.return None
           | Some file -> Source_tree_file.File.read file
         in
         Ok (Protocol.Query.Response.File_contents contents))
    | Read_dir path ->
      (match check_source_path path with
       | Error _ as err -> Memo.return err
       | Ok path ->
         let+ found = find_source_dir context path in
         let contents =
           Option.map found ~f:(fun dir ->
             { Protocol.Query.Dir_contents.files =
                 Filename.Array.Set.to_list (Source_tree.Dir.filenames dir)
             ; sub_dirs = Filename.Array.Set.to_list (Source_tree.Dir.sub_dir_names dir)
             })
         in
         Ok (Protocol.Query.Response.Read_dir contents))
  ;;

  let expand t ~context ~dir ~project invocation =
    let { Rule_plugin.Invocation.loc; arguments; name = _ } = invocation in
    let { dir = definition_dir
        ; definition =
            { Rule_plugin.Definition.loc = definition_loc
            ; name = definition_name
            ; executable = definition_executable
            }
        ; project = _
        }
      =
      find t ~project invocation
    in
    let* host = Context.DB.get context >>= Context.host in
    let executable =
      Path.Local.relative ~error_loc:definition_loc definition_dir definition_executable
      |> Path.Build.append_local (Context_name.build_dir (Context.name host))
    in
    let* () = Build_system.build_file (Path.build executable) in
    let* process =
      let key = Dune_project.root project, context, definition_name in
      let prog = Path.to_absolute_filename (Path.build executable) in
      (* A plugin of a mounted package runs in the package's private copy of
         its source, as its dune files in OCaml syntax do. *)
      let* cwd = Pkg_rules.exec_dir (Context.name host) definition_dir in
      let* env = Context.installed_env host in
      get_process ~key ~definition_loc ~name:definition_name ~prog ~cwd ~env
      |> Memo.of_reproducible_fiber
    in
    let inv = Rpc_plugin.Invocation.create () in
    let response_ivar = Fiber.Ivar.create () in
    let request =
      { Protocol.Request.id = Rpc_plugin.Invocation.id inv
      ; dir = Path.Source.of_local dir
      ; project_root = Path.Source.of_local (Dune_project.root project)
      ; loc
      ; arguments
      }
    in
    let* () =
      Fiber.Pool.task pool ~f:(fun () ->
        Fiber.finalize
          (fun () ->
             let open Fiber.O in
             let* result = Process.send_load_rules process request in
             Fiber.Ivar.fill response_ivar result)
          ~finally:(fun () -> Rpc_plugin.Invocation.close inv))
      |> Memo.of_reproducible_fiber
    in
    let rec loop () =
      let* event = Memo.of_reproducible_fiber (Rpc_plugin.Invocation.next inv) in
      match event with
      | Done ->
        Memo.of_reproducible_fiber
          (let open Fiber.O in
           let* result = Fiber.Ivar.read response_ivar in
           Process.finish_load_rules process ~loc result)
      | Query { queries; reply } ->
        let* results = Memo.parallel_map queries ~f:(eval_query ~context) in
        let response =
          match Result.List.all results with
          | Ok answers -> Ok answers
          | Error message ->
            Error (Rpc.Response.Error.create ~kind:Invalid_request ~message ())
        in
        let* () = Memo.of_reproducible_fiber (Fiber.Ivar.fill reply response) in
        loop ()
    in
    let+ response = loop () in
    List.map response ~f:(Dune_lang.Ast.add_loc ~loc)
  ;;
end
