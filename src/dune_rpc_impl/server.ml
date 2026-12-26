open Import
open Fiber.O

include struct
  open Dune_rpc
  module Initialize = Initialize
  module Progress = Progress
  module Procedures = Procedures
  module Diagnostic = Diagnostic
  module Job = Job
end

include struct
  open Dune_engine
  module Action_builder = Action_builder
  module Build_loop = Build_loop
  module Diff_promotion = Diff_promotion
  module Action_plugin = Action_plugin
  module Action_runner = Action_runner
end

include struct
  open Decl
  module Status = Status
end

module Session = Rpc.Server.Session
module Handler = Rpc.Server.Handler
module Workspace = Source.Workspace
module Source_tree = Source.Source_tree
module Source = Rpc.Long_poll.Source
module Csexp_rpc = Rpc.Csexp_rpc

type build_request =
  | Build of Dune_lang.Dep_conf.t list
  | Runtest of string list
  | Resolve_program of
      { context : Dune_engine.Context_name.t
      ; dir : Path.Source.t
      ; prog : string
      ; result : Decl.Resolve_program.response option ref
      }

type build =
  | Disabled
  | Enabled of
      { build_loop : Build_loop.t
      ; build_action : build_request -> unit Action_builder.t
      }

module Rule_plugin = struct
  module Invocation_id = Dune_rpc.Rule_plugin.Invocation_id
  module Query = Dune_rpc.Rule_plugin.Query

  module Invocation = struct
    type pending_query =
      { queries : Query.t list
      ; reply : (Query.Response.t list, Dune_rpc.Response.Error.t) result Fiber.Ivar.t
      }

    type event =
      | Query of pending_query
      | Done

    type t =
      { id : Invocation_id.t
      ; queue : pending_query Queue.t
      ; mutable waiter : event Fiber.Ivar.t option
      ; mutable closed : bool
      }

    let next_id = ref 0
    let active = Table.create (module Invocation_id) 16

    let create () =
      incr next_id;
      let id = Invocation_id.of_int !next_id in
      let t = { id; queue = Queue.create (); waiter = None; closed = false } in
      Table.add_exn active id t;
      t
    ;;

    let id { id; _ } = id

    let next t =
      match Queue.pop t.queue with
      | Some pending -> Fiber.return (Query pending)
      | None ->
        if t.closed
        then Fiber.return Done
        else (
          let ivar = Fiber.Ivar.create () in
          t.waiter <- Some ivar;
          Fiber.Ivar.read ivar)
    ;;

    let close t =
      if t.closed
      then Fiber.return ()
      else (
        t.closed <- true;
        Table.remove active t.id;
        let waiter = t.waiter in
        t.waiter <- None;
        let pending = Queue.to_list t.queue in
        Queue.clear t.queue;
        let* () =
          match waiter with
          | None -> Fiber.return ()
          | Some ivar -> Fiber.Ivar.fill ivar Done
        in
        let error =
          Dune_rpc.Response.Error.create
            ~kind:Invalid_request
            ~message:"rule plugin invocation ended"
            ()
        in
        Fiber.parallel_iter pending ~f:(fun { reply; _ } ->
          Fiber.Ivar.fill reply (Error error)))
    ;;

    let handle_query _session { Query.Request.id; queries } =
      match Table.find active id with
      | None ->
        raise
          (Dune_rpc.Response.Error.E
             (Dune_rpc.Response.Error.create
                ~kind:Invalid_request
                ~message:"unknown rule plugin invocation"
                ()))
      | Some t ->
        let reply = Fiber.Ivar.create () in
        let pending = { queries; reply } in
        let* () =
          match t.waiter with
          | Some ivar ->
            t.waiter <- None;
            Fiber.Ivar.fill ivar (Query pending)
          | None ->
            Queue.push t.queue pending;
            Fiber.return ()
        in
        let+ response = Fiber.Ivar.read reply in
        (match response with
         | Ok responses -> responses
         | Error error -> raise (Dune_rpc.Response.Error.E error))
    ;;
  end

  type status =
    | Starting
    | Initialized
    | Closed

  type t =
    { id : Dune_rpc.Id.t
    ; mutable status : status
    ; initialized : unit Session.t option Fiber.Ivar.t
    }

  let instances = Table.create (module Dune_rpc.Id) 16

  let register ~id ~build ~exited =
    let t = { id; status = Starting; initialized = Fiber.Ivar.create () } in
    Dune_engine.Process.Build.register_rule_plugin
      build
      ~initialized:t.initialized
      ~exited;
    Table.add_exn instances id t;
    t
  ;;

  let initialized t = Fiber.Ivar.read t.initialized

  let close t =
    t.status <- Closed;
    Table.remove instances t.id;
    let* () = Fiber.Ivar.maybe_fill t.initialized None in
    initialized t
    >>= function
    | None -> Fiber.return ()
    | Some session -> Session.close session
  ;;

  let on_upgrade session _menu =
    match Session.initialize session |> Initialize.Request.id |> Table.find instances with
    | None -> Fiber.return ()
    | Some t ->
      (match t.status with
       | Initialized -> Session.close session
       | Closed ->
         Code_error.raise
           "closed rule plugin still registered"
           [ "id", Dune_rpc.Id.to_dyn t.id ]
       | Starting ->
         t.status <- Initialized;
         Fiber.Ivar.fill t.initialized (Some session))
  ;;
end

module Clients = struct
  type t = unit Session.Stage1.t Session.Id.Map.t

  let empty = Session.Id.Map.empty

  let add_session t (session : _ Session.Stage1.t) =
    Session.Id.Map.add_exn t (Session.Stage1.id session) session
  ;;

  let remove_session t (session : _ Session.Stage1.t) =
    Session.Stage1.id session |> Session.Id.Map.remove t
  ;;

  let mem_session t (session : _ Session.t) = Session.id session |> Session.Id.Map.mem t
  let to_list = Session.Id.Map.to_list
  let to_list_map = Session.Id.Map.to_list_map

  let repr =
    Session.Stage1.to_dyn Dyn.unit
    |> Repr.abstract
    |> Repr.list
    |> Repr.view ~to_:Session.Id.Map.values
  ;;
end

type t =
  { lifecycle : Rpc.Server.Lifecycle.t option
  ; action_runner : Action_runner.t option
  ; watch_mode : Watch_mode_config.t
  ; build : build
  ; mutable clients : Clients.t
  ; mutable shutting_down : bool
  }

let repr =
  Repr.record
    "rpc"
    [ Repr.mutable_field "connections" Clients.repr ~get:(fun t -> t.clients) ]
;;

let to_dyn = Repr.to_dyn repr
let current : t option ref = ref None

let () =
  Debug.register ~name:"rpc" (fun () ->
    match !current with
    | None -> Dyn.Option None
    | Some server -> to_dyn server)
;;

let current_errors () =
  Fiber.Svar.read Build_system.errors
  |> Build_system_error.Set.current
  |> Build_system_error.Id.Map.values
;;

let diff_map_entry ~on_add ~on_remove last now =
  match last, now with
  | Some last, None -> Some (on_remove last)
  | None, Some now -> Some (on_add now)
  | Some _, Some _ | None, None -> None
;;

let raise_invalid_request message =
  raise
    (Dune_rpc.Response.Error.E
       (Dune_rpc.Response.Error.create ~kind:Invalid_request ~message ()))
;;

let session_active t session =
  (not t.shutting_down) && Clients.mem_session t.clients session
;;

let submit_build_request t session request_id kind =
  let* () = Fiber.return () in
  match t.build with
  | Disabled -> raise_invalid_request "Build requests require a watch-mode server."
  | Enabled { build_loop; build_action } ->
    if session_active t session
    then
      Build_loop.submit_rpc_request
        build_loop
        ~session_id:(Session.id session)
        ~request_id
        ~build:(build_action kind)
    else Fiber.return (Build_outcome.Failure [])
;;

let cancel_build_request t session request_id =
  match t.build with
  | Disabled -> Fiber.return ()
  | Enabled { build_loop; _ } ->
    Build_loop.cancel_rpc_request build_loop ~session_id:(Session.id session) ~request_id
;;

let cancel_build_requests_for_session t session =
  match t.build with
  | Disabled -> Fiber.return ()
  | Enabled { build_loop; _ } ->
    Build_loop.cancel_rpc_requests_by_session
      build_loop
      ~session_id:(Session.Stage1.id session)
;;

let cancel_all_build_requests t =
  match t.build with
  | Disabled -> Fiber.return ()
  | Enabled { build_loop; _ } -> Build_loop.cancel_all_rpc_requests build_loop
;;

let stop (t : t) =
  t.shutting_down <- true;
  let+ () =
    match t.action_runner with
    | None -> Fiber.return ()
    | Some runner -> Action_runner.stop runner
  and+ () = cancel_all_build_requests t
  and+ () =
    match t.lifecycle with
    | None -> Fiber.return ()
    | Some lifecycle ->
      let+ () = Rpc.Server.Lifecycle.stop lifecycle in
      Fpath.unlink_no_err (Path.Build.to_string (Where.rpc_socket_file ()))
  in
  match !current with
  | Some t' when Stdlib.( == ) t t' -> current := None
  | Some _ | None -> ()
;;

let max_job_output_bytes = 65536

let rec open_ro_exn path =
  match Unix.openfile path [ Unix.O_RDONLY; Unix.O_SHARE_DELETE; Unix.O_CLOEXEC ] 0 with
  | fd -> fd
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> open_ro_exn path
;;

let read_tail_file path ~max_bytes =
  match open_ro_exn (Path.to_string path) with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> "", false
  | fd ->
    let ic = Unix.in_channel_of_descr fd in
    Exn.protectx ic ~finally:Io.close_in ~f:(fun ic ->
      Stdlib.In_channel.set_binary_mode ic true;
      let size = Stdlib.In_channel.length ic in
      let max_bytes64 = Int64.of_int max_bytes in
      let start, truncated =
        if Int64.compare size max_bytes64 > 0
        then Int64.sub size max_bytes64, true
        else 0L, false
      in
      Stdlib.In_channel.seek ic start;
      let to_read = Int64.to_int (Int64.sub size start) in
      let contents =
        Stdlib.In_channel.really_input_string ic to_read |> Option.value ~default:""
      in
      contents, truncated)
;;

let read_capture_file file ~max_bytes =
  match file with
  | None -> "", false
  | Some path -> read_tail_file path ~max_bytes
;;

let read_job_output { Dune_rpc.Job_output.Request.id; max_bytes } =
  let max_bytes = Int.max 1 (Int.min max_bytes max_job_output_bytes) in
  let target = Job.Id.to_int id in
  Fiber.Svar.read Running_jobs.jobs
  |> Running_jobs.current
  |> Running_jobs.Id.Map.values
  |> List.find ~f:(fun ({ Running_jobs.id; _ } : Running_jobs.job) ->
    Int.equal (Running_jobs.Id.to_int id) target)
  |> Option.map ~f:(fun { Running_jobs.stdout_file; stderr_file; _ } ->
    let stdout, stdout_truncated = read_capture_file stdout_file ~max_bytes in
    let stderr, stderr_truncated = read_capture_file stderr_file ~max_bytes in
    { Dune_rpc.Job_output.stdout; stderr; stdout_truncated; stderr_truncated })
;;

let handler (t : t) : unit Handler.t =
  let on_init session (_ : Initialize.Request.t) =
    t.clients <- Clients.add_session t.clients session;
    Fiber.return ()
  in
  let on_terminate session =
    t.clients <- Clients.remove_session t.clients session;
    cancel_build_requests_for_session t session
  in
  let rpc = Handler.create ~on_terminate ~on_init ~on_upgrade:Rule_plugin.on_upgrade () in
  let () =
    let module Error = Build_system_error in
    let diff ~last ~(now : Error.Set.t) =
      match last with
      | None ->
        Error.Set.current now
        |> Error.Id.Map.values
        |> List.map ~f:(fun error ->
          Diagnostic.Event.Add (Diagnostics.diagnostic_of_error error))
      | Some prev ->
        Error.Id.Map.merge
          (Error.Set.current prev)
          (Error.Set.current now)
          ~f:(fun _ prev now ->
            diff_map_entry
              prev
              now
              ~on_add:(fun error ->
                Diagnostic.Event.Add (Diagnostics.diagnostic_of_error error))
              ~on_remove:(fun error ->
                Diagnostic.Event.Remove (Diagnostics.diagnostic_of_error error)))
        |> Error.Id.Map.values
    in
    Handler.implement_long_poll
      rpc
      Procedures.Poll.diagnostic
      (Source.Svar Build_system.errors)
      ~equal:Error.Set.equal
      ~diff
  in
  let () =
    let start_job { Running_jobs.pid; description; started_at; id; _ } =
      let id = Running_jobs.Id.to_int id |> Job.Id.create in
      let pid = Pid.to_int pid in
      let started_at = Time.to_secs started_at in
      Job.Event.Start { Job.started_at; id; pid; description }
    in
    let stop_job id = Job.Event.Stop (Job.Id.create (Running_jobs.Id.to_int id)) in
    let stop_running_job ({ Running_jobs.id; _ } : Running_jobs.job) = stop_job id in
    let diff ~(last : Running_jobs.t option) ~(now : Running_jobs.t) =
      match last with
      | None ->
        Running_jobs.current now |> Running_jobs.Id.Map.values |> List.map ~f:start_job
      | Some last ->
        (match Running_jobs.one_event_diff ~last ~now with
         | Some event ->
           [ (match event with
              | Start job -> start_job job
              | Stop id -> stop_job id)
           ]
         | None ->
           Running_jobs.Id.Map.merge
             (Running_jobs.current last)
             (Running_jobs.current now)
             ~f:(fun _ last now ->
               diff_map_entry last now ~on_add:start_job ~on_remove:stop_running_job)
           |> Running_jobs.Id.Map.values)
    in
    Handler.implement_long_poll
      rpc
      Procedures.Poll.running_jobs
      (Source.Svar Running_jobs.jobs)
      ~equal:Running_jobs.equal
      ~diff
  in
  let () =
    let diff
          ~last:_
          ~now:
            ( (now : Build_system.State.t)
            , running_jobs
            , goals
            , run
            , started_at
            , action_duration )
      =
      match now with
      | Initializing -> Progress.Waiting
      | Restarting_current_build -> Interrupted
      | Build_succeeded__now_waiting_for_changes -> Success
      | Build_failed__now_waiting_for_changes -> Failed
      | Building now ->
        In_progress
          { complete = now.number_of_rules_validated
          ; remaining = Build_system.Progress.number_of_rules_in_progress now
          ; failed = now.number_of_rules_failed
          ; running_jobs
          ; goals
          ; run
          ; started_at
          ; action_duration
          }
    in
    let get () =
      let jobs =
        Fiber.Svar.read Running_jobs.jobs
        |> Running_jobs.current
        |> Running_jobs.Id.Map.cardinal
      in
      let goals, run, started_at =
        match t.build with
        | Disabled -> 0, None, None
        | Enabled { build_loop; _ } ->
          ( Build_loop.goals_count build_loop
          , (match Build_loop.current_run_id build_loop with
             | Some (Dune_engine.Run_id.Watch run) -> Some run
             | Some Batch | None -> None)
          , Option.map (Build_loop.current_build_started_at build_loop) ~f:Time.to_secs )
      in
      let action_duration = Time.Span.to_secs (Metrics.Build.action_duration ()) in
      !Build_system.state, jobs, goals, run, started_at, action_duration
    in
    let equal
          (state, jobs, goals, run, started_at, action_duration)
          (state', jobs', goals', run', started_at', action_duration')
      =
      Build_system.State.equal state state'
      && Int.equal jobs jobs'
      && Int.equal goals goals'
      && Option.equal Int.equal run run'
      && Option.equal Float.equal started_at started_at'
      && Float.equal action_duration action_duration'
    in
    Handler.implement_long_poll
      rpc
      Procedures.Poll.progress
      (Source.Computed { get; poll_every = Time.Span.of_secs 0.2 })
      ~equal
      ~diff
  in
  let () =
    Handler.declare_notification rpc Procedures.Server_side.abort;
    Handler.declare_notification rpc Procedures.Server_side.log
  in
  let () = Handler.implement_request rpc Procedures.Public.ping (fun _ -> Fiber.return) in
  let diagnostics_of_errors errors =
    List.map errors ~f:(fun error ->
      match Build_system_error.description error with
      | `Exn exn ->
        Dune_rpc.Compound_user_error.make
          ~main:(Dune_util.Report_error.user_message exn)
          ~related:[]
      | `Diagnostic compound_user_error -> compound_user_error)
  in
  let implement_build_request decl ~f =
    let handler session request_id input =
      let+ outcome = submit_build_request t session request_id (f input) in
      match outcome with
      | Success -> Dune_rpc.Build_outcome_with_diagnostics.Success
      | Failure errors ->
        Dune_rpc.Build_outcome_with_diagnostics.Failure (diagnostics_of_errors errors)
    in
    Handler.implement_request_with_id rpc decl handler
  in
  let () =
    (* Hardcoding the version is sufficient because this command is unstable and
       is currently only used by tests. *)
    let dep_parser = Dune_lang.Dep_conf.command_line_parser ~stanza_version:(3, 0) in
    let parse_build_arg s =
      Dune_lang.Decoder.parse
        dep_parser
        Univ_map.empty
        (Dune_lang.Parser.parse_string
           ~fname:"dune rpc"
           ~mode:Dune_lang.Parser.Mode.Single
           s)
    in
    implement_build_request Procedures.Public.build ~f:(fun targets ->
      let targets = List.map targets ~f:parse_build_arg in
      Build targets)
  in
  let () =
    implement_build_request Procedures.Public.runtest ~f:(fun paths -> Runtest paths)
  in
  let () =
    Handler.implement_notification
      rpc
      Procedures.Public.cancel_request
      (fun session request_id -> cancel_build_request t session request_id)
  in
  let () =
    let f session request_id dir =
      let dir = For_handlers.source_path_of_string dir in
      let alias =
        Path.Source.relative dir "fmt"
        |> Path.Source.to_string
        |> Dune_lang.String_with_vars.make_text Loc.none
      in
      submit_build_request
        t
        session
        request_id
        (Build [ Dune_lang.Dep_conf.Alias_rec alias ])
      >>| function
      (* A 'successful' formatting means there is nothing to promote. *)
      | Success -> Dune_rpc.Build_outcome_with_diagnostics.Success
      | Failure errors ->
        if not (session_active t session)
        then Dune_rpc.Build_outcome_with_diagnostics.Failure []
        else (
          let promotions, other_errors =
            List.partition_map errors ~f:(fun error ->
              match Build_system_error.promotion error with
              | Some { User_message.Diff_annot.in_source; in_build = _ } -> Left in_source
              | None -> Right error)
          in
          (match promotions with
           | [] -> ()
           | _ :: _ ->
             ignore
               (Diff_promotion.promote_files_registered_in_last_run
                  ~matching:Exact
                  (Dune_rpc.Files_to_promote.These promotions)
                : Path.Source.t list));
          match promotions, other_errors with
          | _ :: _, [] -> Dune_rpc.Build_outcome_with_diagnostics.Success
          | _, _ ->
            Dune_rpc.Build_outcome_with_diagnostics.Failure
              (diagnostics_of_errors other_errors))
    in
    Handler.implement_request_with_id rpc Procedures.Public.format f
  in
  let () =
    let f _ () =
      match t.watch_mode with
      | No -> Fiber.return `Not_in_watch_mode
      | Yes _ ->
        let+ () =
          match t.build with
          | Disabled -> Scheduler.flush_file_watcher ()
          | Enabled { build_loop; _ } -> Build_loop.flush_file_watcher build_loop
        in
        `Ok
    in
    Handler.implement_request rpc Procedures.Public.flush_file_watcher f
  in
  let () =
    let f session request_id () =
      let open Decl.Queue_overflow in
      match t.watch_mode, t.build with
      | No, _ | Yes _, Disabled -> Fiber.return Not_in_watch_mode
      | Yes _, Enabled { build_loop; _ } ->
        let* () = Build_loop.simulate_file_watcher_queue_overflow build_loop in
        let+ outcome = submit_build_request t session request_id (Build []) in
        (match outcome with
         | Success -> Ok
         | Failure _ -> Build_failed)
    in
    Handler.implement_request_with_id rpc Decl.simulate_file_watcher_queue_overflow f
  in
  let () =
    let f session request_id { Decl.Resolve_program.context; dir; prog } =
      match t.build with
      | Disabled -> Fiber.return Decl.Resolve_program.Not_in_watch_mode
      | Enabled _ ->
        let context =
          match Dune_engine.Context_name.of_string_opt context with
          | Some context -> context
          | None ->
            let error =
              Dune_rpc.Response.Error.create
                ~kind:Invalid_request
                ~message:(sprintf "Invalid context name %S." context)
                ()
            in
            raise (Dune_rpc.Response.Error.E error)
        in
        let dir = For_handlers.source_path_of_string dir in
        let result = ref None in
        let+ outcome =
          submit_build_request
            t
            session
            request_id
            (Resolve_program { context; dir; prog; result })
        in
        (match outcome with
         | Failure errors ->
           Decl.Resolve_program.Build_failed (diagnostics_of_errors errors)
         | Success ->
           (match !result with
            | Some resp -> resp
            | None ->
              Code_error.raise
                "resolve-program build succeeded without producing a result"
                [ "prog", Dyn.string prog ]))
    in
    Handler.implement_request_with_id rpc Decl.resolve_program f
  in
  let () =
    let shutdown _ () =
      t.shutting_down <- true;
      let+ () =
        let+ () = cancel_all_build_requests t
        and+ () =
          Clients.to_list t.clients
          |> Fiber.parallel_iter ~f:(fun (_, session) -> Session.Stage1.close session)
        and+ () = stop t in
        ()
      in
      Scheduler.shutdown `Ok
    in
    Handler.implement_notification rpc Procedures.Public.shutdown shutdown
  in
  let () =
    let f _ () =
      let clients =
        Clients.to_list_map t.clients ~f:(fun _id session ->
          ( Initialize.Request.id (Session.Stage1.initialize session)
          , match Session.Stage1.menu session with
            | None -> Status.Menu.Uninitialized
            | Some menu -> Menu (Dune_rpc.Menu.to_list menu) ))
      in
      Fiber.return { Status.clients }
    in
    Handler.implement_request rpc Decl.status f
  in
  let () =
    let f _ () =
      let { Handler.requests; notifications } = Handler.registered_procedures rpc in
      Fiber.return { Decl.List_methods.requests; notifications }
    in
    Handler.implement_request rpc Decl.list_methods f
  in
  let () =
    let f _ () =
      let+ workspace = Memo.run (Workspace.workspace ()) in
      Workspace.pkg_enabled workspace
    in
    Handler.implement_request rpc Decl.pkg_enabled f
  in
  let () =
    let f _ () =
      current_errors () |> List.map ~f:Diagnostics.diagnostic_of_error |> Fiber.return
    in
    Handler.implement_request rpc Procedures.Public.diagnostics f
  in
  let () =
    let f _ { Dune_rpc.Promote_targets.files; matching } =
      match Diff_promotion.promote_files_registered_in_last_run ~matching files with
      | [] -> Fiber.return Dune_rpc.Build_outcome_with_diagnostics.Success
      | missing ->
        let warnings =
          List.map missing ~f:(fun fn ->
            Dune_rpc.Compound_user_error.make_with_severity
              ~main:
                (User_message.make
                   [ Pp.paragraphf
                       "Nothing to promote for %s."
                       (Path.Source.to_string_maybe_quoted fn)
                   ])
              ~related:[]
              ~severity:Dune_rpc.Diagnostic.Warning)
        in
        Fiber.return (Dune_rpc.Build_outcome_with_diagnostics.Failure warnings)
    in
    Handler.implement_request rpc Procedures.Public.promote_many f
  in
  let () =
    let f _ path =
      let files = For_handlers.source_path_of_string path in
      let _ignored : Path.Source.t list =
        Diff_promotion.promote_files_registered_in_last_run
          ~matching:Exact
          (These [ files ])
      in
      Fiber.return ()
    in
    Handler.implement_request rpc Procedures.Public.promote f
  in
  let () =
    let f _ () =
      Diff_promotion.pending ()
      |> List.map ~f:(fun (op : Diff_promotion.op) ->
        match op with
        | File file ->
          { Dune_rpc.Pending_promotion.source =
              Path.to_absolute_filename (Path.source (Diff_promotion.File.source file))
          ; correction =
              Some (Path.to_absolute_filename (Diff_promotion.File.correction_file file))
          ; kind = `File
          }
        | Create_directory dir ->
          { Dune_rpc.Pending_promotion.source =
              Path.to_absolute_filename (Path.source dir)
          ; correction = None
          ; kind = `Create_directory
          }
        | Delete (_, path) ->
          { Dune_rpc.Pending_promotion.source =
              Path.to_absolute_filename (Path.source path)
          ; correction = None
          ; kind = `Delete
          })
      |> Fiber.return
    in
    Handler.implement_request rpc Procedures.Public.pending_promotions f
  in
  let () =
    let f _ () = Fiber.return Path.Build.(to_string root) in
    Handler.implement_request rpc Procedures.Public.build_dir f
  in
  let () =
    let f _ () =
      let watch_mode =
        match t.watch_mode with
        | No -> `None
        | Yes Eager -> `Eager
        | Yes Passive -> `Passive
      in
      let concurrency = Scheduler.concurrency () in
      let auto_promote =
        match !Clflags.promote with
        | Some Automatically -> true
        | Some Never | None -> false
      in
      let stop_on_first_error = !Clflags.stop_on_first_error in
      let clients =
        Clients.to_list_map t.clients ~f:(fun _id session ->
          Initialize.Request.id (Session.Stage1.initialize session)
          |> Dune_rpc.Id.to_sexp
          |> Sexp.to_string)
      in
      let+ contexts =
        Fiber.collect_errors (fun () -> Memo.run (Workspace.workspace ()))
        >>| function
        | Error _ -> []
        | Ok workspace ->
          List.map workspace.contexts ~f:(fun ctx ->
            let base = Workspace.Context.base ctx in
            { Dune_rpc.Server_info.Context.name =
                Dune_engine.Context_name.to_string base.name
            ; profile = Dune_lang.Profile.to_string base.profile
            })
      in
      { Dune_rpc.Server_info.watch_mode
      ; concurrency
      ; auto_promote
      ; stop_on_first_error
      ; contexts
      ; clients
      }
    in
    Handler.implement_request rpc Procedures.Public.server_info f
  in
  let () =
    let f _ () = Fiber.return (Scheduler.concurrency ()) in
    Handler.implement_request rpc Procedures.Public.get_concurrency f
  in
  let () =
    let f _ n =
      if n < 1
      then
        raise_invalid_request
          (Printf.sprintf "Invalid concurrency %d: must be at least 1." n);
      let+ () = Scheduler.set_concurrency n in
      Scheduler.concurrency ()
    in
    Handler.implement_request rpc Procedures.Public.set_concurrency f
  in
  let () =
    let f _ (path, `Contents contents) =
      let+ version =
        Memo.run
          (let open Memo.O in
           let source_path = For_handlers.source_path_of_string path in
           let+ dir = Source_tree.nearest_dir source_path in
           let project = Source_tree.Dir.project dir in
           Dune_lang.Dune_project.dune_version project)
      in
      Dune_lang.Format.format_string ~version contents
    in
    Handler.implement_request rpc Procedures.Public.format_dune_file f
  in
  let () =
    let f _ req = Fiber.return (read_job_output req) in
    Handler.implement_request rpc Procedures.Public.job_output f
  in
  Action_plugin.Server.implement_handler rpc;
  Handler.declare_request rpc Dune_rpc.Rule_plugin.load_rules;
  Handler.implement_request
    rpc
    Dune_rpc.Rule_plugin.query
    Rule_plugin.Invocation.handle_query;
  rpc
;;

let create ~registry ~root ~build ~where ~action_runner ~required watch_mode =
  Global_lock.lock_exn ();
  let socket_file = Where.rpc_socket_file () in
  Fpath.unlink_no_err (Path.Build.to_string socket_file);
  let lifecycle =
    try
      Path.mkdir_p (Path.build (Path.Build.parent_exn socket_file));
      let server =
        match Csexp_rpc.Server.create [ Where.to_socket where ] ~backlog:100 with
        | Ok s -> s
        | Error `Already_in_use ->
          User_error.raise
            [ Pp.textf
                "Dune rpc is already running in this workspace. If this is not the case, \
                 please delete %s"
                (Path.Build.to_string_maybe_quoted (Where.rpc_socket_file ()))
            ]
      in
      let ok = ref false in
      Exn.protect
        ~finally:(fun () ->
          if not !ok
          then (
            Csexp_rpc.Server.close_unserved server;
            Fpath.unlink_no_err (Path.Build.to_string socket_file)))
        ~f:(fun () ->
          (match where with
           | `Ip _ ->
             Io.write_file_exn
               ~atomic:true
               (Path.build socket_file)
               (Where.to_string where)
           | `Unix _ -> ());
          let lifecycle = Rpc.Server.Lifecycle.create ~root ~where ~registry ~server in
          ok := true;
          at_exit (fun () -> Fpath.unlink_no_err (Path.Build.to_string socket_file));
          Some lifecycle)
    with
    | Unix.Unix_error (error, syscall, _) when not required ->
      Log.info
        "RPC server unavailable"
        [ "syscall", Dyn.string syscall; "error", Dyn.string (Unix.error_message error) ];
      None
  in
  let t =
    { lifecycle
    ; action_runner
    ; watch_mode
    ; build
    ; clients = Clients.empty
    ; shutting_down = false
    }
  in
  current := Some t;
  t
;;

let run t =
  let+ () =
    match t.lifecycle with
    | None -> Fiber.return ()
    | Some lifecycle -> Rpc.Server.Lifecycle.run lifecycle (Rpc.Server.make (handler t))
  and+ () =
    match t.action_runner with
    | None -> Fiber.return ()
    | Some runner -> Action_runner.run runner
  in
  ()
;;

module For_tests = struct
  let read_job_output = read_job_output
end
