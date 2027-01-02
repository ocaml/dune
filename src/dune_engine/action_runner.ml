open Import
open Fiber.O
module Server = Root.Rpc.Server
module Request = Action_runner_protocol.Request
module Decl = Action_runner_protocol.Decl

type initialized = Session : _ Server.Session.t -> initialized

type status =
  | Starting of { ready : unit Fiber.Ivar.t }
  | Initialized of initialized
  | Closed

module Request_id = Stdune.Id.Make ()

type t =
  { name : Action_runner_name.t
  ; mutable status : status
  ; mutable started : bool
  ; pid : Pid.t
  ; connection : Root.Rpc.Csexp_rpc.Session.t
  }

let disconnected t =
  User_error.raise
    [ Pp.textf "Action runner %S disconnected." (Action_runner_name.to_string t.name) ]
;;

let disconnect t =
  match
    match t.status with
    | Closed -> None
    | Starting { ready } -> Some (Some ready)
    | Initialized _ -> Some None
  with
  | None -> Fiber.return ()
  | Some ready ->
    t.status <- Closed;
    Dune_trace.emit Action (fun () ->
      Dune_trace.Event.Action.Runner.runner_event ~name:t.name Disconnected);
    (match ready with
     | None -> Fiber.return ()
     | Some ready -> Fiber.Ivar.fill ready ())
;;

let await_initialized t =
  match t.status with
  | Closed -> disconnected t
  | Initialized s -> Fiber.return s
  | Starting { ready } ->
    let+ () = Fiber.Ivar.read ready in
    (match t.status with
     | Initialized s -> s
     | Closed ->
       User_error.raise
         [ Pp.textf
             "Action runner %S failed to initialize."
             (Action_runner_name.to_string t.name)
         ; Pp.text "It exited before connecting to Dune."
         ]
     | Starting _ ->
       Code_error.raise
         "action runner initialization finished without a session"
         [ "name", Dyn.string (Action_runner_name.to_string t.name) ])
;;

let ensure_ready t =
  let+ (_initialized : initialized) = await_initialized t in
  ()
;;

let prepare_request t session request =
  match
    Server.Session.prepare_request session (Dune_rpc.Decl.Request.witness request)
  with
  | Ok staged -> staged
  | Error error ->
    Code_error.raise
      "action runner does not support request"
      [ "name", Dyn.string (Action_runner_name.to_string t.name)
      ; "error", Dune_rpc.Version_error.to_dyn error
      ]
;;

let send_prepared_request ~request ~payload t session =
  Fiber.collect_errors (fun () ->
    let id =
      Dune_rpc.Id.make (Sexp.Atom (Int.to_string (Request_id.to_int (Request_id.gen ()))))
    in
    Server.Session.send_request session request id payload)
  >>= function
  | Ok response -> Fiber.return response
  | Error exns
    when List.exists exns ~f:(fun { Exn_with_backtrace.exn; _ } ->
           match exn with
           | Dune_rpc.Response.Error.E { kind = Connection_dead; _ } -> true
           | _ -> false) ->
    let* () = disconnect t in
    disconnected t
  | Error exns -> Fiber.reraise_all exns
;;

let send_request ~request ~payload t =
  let* (Session session) = await_initialized t in
  let request = prepare_request t session request in
  send_prepared_request ~request ~payload t session
;;

let cancel_build t ~run_id =
  let payload = { Request.Cancel_build.run_id } in
  Dune_trace.emit Action (fun () ->
    Dune_trace.Event.Action.Runner.runner_event ~name:t.name Cancel_request_sent);
  send_request ~request:Decl.cancel_build ~payload t
;;

let finish_build t ~run_id =
  let payload = { Request.Finish_build.run_id } in
  send_request ~request:Decl.finish_build ~payload t
;;

let complete_build t ~run_id ~cancellation =
  if Fiber.Cancel.fired cancellation
  then cancel_build t ~run_id
  else finish_build t ~run_id
;;

let exec_process_uncancelled t ~run_id ~fds process =
  let* (Session session) = await_initialized t in
  let request = prepare_request t session Decl.exec in
  let has_fds = not (List.is_empty fds) in
  let* fds =
    Root.Rpc.Csexp_rpc.Session.send_fds t.connection fds
    >>= function
    | Ok fds -> Fiber.return fds
    | Error `Closed ->
      let* () = disconnect t in
      disconnected t
  in
  Dune_trace.emit Action (fun () ->
    Dune_trace.Event.Action.Runner.runner_event ~name:t.name Request_sent);
  let payload = { Request.Exec.run_id; process; fds } in
  Fiber.collect_errors (fun () -> send_prepared_request ~request ~payload t session)
  >>= (function
   | Ok response -> Fiber.return response
   | Error exns ->
     let* () = if has_fds then Server.Session.close session else Fiber.return () in
     Fiber.reraise_all exns)
  >>| function
  | Cancelled -> raise (Memo.Non_reproducible Scheduler.Run.Build_cancelled)
  | Completed response ->
    let trace_args =
      [ "action_runner", Sexp.Atom (Action_runner_name.to_string t.name)
      ; "action_runner_pid", Sexp.Atom (Int.to_string (Pid.to_int t.pid))
      ]
      @ response.trace_args
    in
    { response with trace_args }
;;

let exec_process t ~run_id ~cancellation ~fds process =
  let on_cancel () = cancel_build t ~run_id in
  let* result, outcome =
    Fiber.Cancel.with_handler ~on_cancel cancellation (fun () ->
      Fiber.collect_errors (fun () -> exec_process_uncancelled t ~run_id ~fds process))
  in
  match outcome, result with
  | Cancelled (), _ ->
    raise (Memo.Non_reproducible Dune_scheduler.Scheduler.Run.Build_cancelled)
  | Not_cancelled, Ok result -> Fiber.return result
  | Not_cancelled, Error exns -> Fiber.reraise_all exns
;;

let invalid_request message =
  let error = Dune_rpc.Response.Error.create ~kind:Invalid_request ~message () in
  raise (Dune_rpc.Response.Error.E error)
;;

let ready worker session ({ Request.Ready.name } : Request.Ready.t) =
  if not (Action_runner_name.equal name worker.name)
  then invalid_request "unexpected action runner"
  else (
    match worker.status with
    | Closed -> invalid_request "disconnected earlier"
    | Initialized _ -> invalid_request "already signalled readiness to the server"
    | Starting { ready } ->
      worker.status <- Initialized (Session session);
      Dune_trace.emit Action (fun () ->
        Dune_trace.Event.Action.Runner.runner_event ~name:worker.name Connected);
      Fiber.Ivar.fill ready ())
;;

let implement_handler t (handler : _ Root.Rpc.Server.Handler.t) =
  Server.Handler.declare_request handler Decl.exec;
  Server.Handler.declare_request handler Decl.cancel_build;
  Server.Handler.declare_request handler Decl.finish_build;
  Server.Handler.implement_request handler Decl.ready (ready t)
;;

let run t =
  if t.started
  then
    Code_error.raise
      "Action_runner.run called more than once"
      [ "name", Dyn.string (Action_runner_name.to_string t.name) ];
  (match t.status with
   | Closed ->
     Code_error.raise
       "Action_runner.run called after close"
       [ "name", Dyn.string (Action_runner_name.to_string t.name) ]
   | Starting _ | Initialized _ -> ());
  t.started <- true;
  let serve_session () =
    let handler =
      let on_init _ (_ : Dune_rpc.Initialize.Request.t) = Fiber.return () in
      let rpc = Server.Handler.create ~on_init () in
      implement_handler t rpc;
      Server.make rpc
    in
    Server.serve (Fiber.Stream.In.of_list [ t.connection ]) handler
  in
  let+ () =
    let* () = serve_session () in
    disconnect t
  and+ () =
    let* (_status : Proc.Process_info.t) =
      Scheduler.wait_for_process t.pid ~is_process_group_leader:false
    in
    disconnect t
  in
  ()
;;

let stop t =
  let* () =
    match t.status with
    | Starting _ | Closed -> Root.Rpc.Csexp_rpc.Session.close t.connection
    | Initialized (Session session) -> Server.Session.close session
  in
  disconnect t
;;

let create name pid ~connection_fd =
  Dune_trace.emit Action (fun () ->
    Dune_trace.Event.Action.Runner.runner_event ~name (Spawn pid));
  Scheduler.preserve_child_process pid;
  let connection = Root.Rpc.Csexp_rpc.Session.of_fd connection_fd in
  { name
  ; status = Starting { ready = Fiber.Ivar.create () }
  ; started = false
  ; pid
  ; connection
  }
;;
