open Import
open Lwt.Syntax
module Rpc_client = Dune_rpc_lwt.V1.Private.Client
module Where = Dune_rpc_lwt.V1.Where

type mode =
  | Tui
  | Plain

type config =
  { mode : mode
  ; quit_on_disconnect : bool
  ; root : string option
  ; build_dir : string option
  ; trace_file : string option
  }

type resolved_paths =
  { workspace_root : Path.External.t
  ; build_dir : Path.External.t
  }

let resolve_path ~base s =
  if Filename.is_relative s
  then Path.External.relative base s
  else Path.External.of_string s
;;

let exists path = Sys.file_exists (Path.External.to_string path)

let find_workspace_root start_dir =
  let rec loop ~fallback dir =
    if exists (Path.External.relative dir "dune-workspace")
    then dir
    else (
      let fallback =
        match fallback with
        | Some _ -> fallback
        | None ->
          if
            exists (Path.External.relative dir "dune-project")
            || exists (Path.External.relative dir "_build")
          then Some dir
          else None
      in
      match Path.External.parent dir with
      | None -> Option.value fallback ~default:start_dir
      | Some parent -> loop ~fallback parent)
  in
  loop ~fallback:None start_dir
;;

let relativize_to_cwd path =
  let abs = Path.External.to_string path in
  let rel =
    Path.reach (Path.external_ path) ~from:(Path.external_ (Path.External.cwd ()))
  in
  if String.length rel < String.length abs then rel else abs
;;

let resolve_root_and_build_dir config =
  let cwd = Path.External.cwd () in
  let workspace_root =
    match config.root with
    | Some dir -> resolve_path ~base:cwd dir
    | None -> find_workspace_root cwd
  in
  let build_dir_setting =
    match config.build_dir with
    | Some _ as d -> d
    | None -> Sys.getenv_opt "DUNE_BUILD_DIR"
  in
  let build_dir =
    match build_dir_setting with
    | None -> Path.External.relative workspace_root "_build"
    | Some dir -> resolve_path ~base:workspace_root dir
  in
  { workspace_root; build_dir }
;;

let resolve_actual_build_dir ~where ~workspace_root ~fallback reported =
  match reported with
  | None -> fallback
  | Some path when not (Filename.is_relative path) -> Path.External.of_string path
  | Some path ->
    (match where with
     | `Unix sock ->
       let suffix = "/" ^ Dune_rpc.Private.Where.rpc_socket_relative_to_build_dir in
       (match String.drop_suffix sock ~suffix with
        | Some dir when not (String.is_empty dir) ->
          resolve_path ~base:(Path.External.cwd ()) dir
        | _ -> Path.External.relative workspace_root path)
     | `Ip _ -> Path.External.relative workspace_root path)
;;

let wake_once p w = if Lwt.is_sleeping p then Lwt.wakeup_later w ()

module Stop = struct
  type t =
    { wait : unit Lwt.t
    ; trigger : unit -> unit
    }

  let of_promise wait = { wait; trigger = ignore }
  let wait t = t.wait
  let trigger t = t.trigger ()
  let is_stopped t = not (Lwt.is_sleeping t.wait)

  let with_child parent f =
    let wait, wakeup = Lwt.wait () in
    let trigger () = wake_once wait wakeup in
    let child = { wait; trigger } in
    if is_stopped parent
    then (
      trigger ();
      f child)
    else (
      let watcher =
        Lwt.bind (Lwt.protected parent.wait) (fun () ->
          trigger ();
          Lwt.return_unit)
      in
      Lwt.finalize
        (fun () -> f child)
        (fun () ->
           trigger ();
           Lwt.cancel watcher;
           Lwt.return_unit))
  ;;

  let pick t promises =
    Lwt.pick (Lwt.map (fun () -> `Stop) (Lwt.no_cancel t.wait) :: promises)
  ;;

  let sleep t span =
    if is_stopped t
    then Lwt.return `Stop
    else
      pick t [ Lwt.map (fun () -> `Continue) (Lwt_unix.sleep (Time.Span.to_secs span)) ]
  ;;
end

let is_connection_closed = function
  | Unix.Unix_error _ | End_of_file | Lwt_io.Channel_closed _ | Sys_error _
  | Dune_rpc.Private.Response.Error.E { kind = Connection_dead; _ } -> true
  | _ -> false
;;

let is_rpc_disconnect = function
  | Dune_rpc.Private.Response.Error.E _ -> true
  | exn -> is_connection_closed exn
;;

let close_chan (ic, oc) =
  let close_quiet ch = Lwt.catch (fun () -> Lwt_io.close ch) (fun _ -> Lwt.return_unit) in
  Lwt.finalize (fun () -> close_quiet oc) (fun () -> close_quiet ic)
;;

let prepare_opt client decl =
  Lwt.catch
    (fun () ->
       let+ prepared = Rpc_client.Versioned.prepare_request client decl in
       Result.to_option prepared)
    (fun exn -> if is_rpc_disconnect exn then Lwt.return_none else Lwt.fail exn)
;;

let request_opt client req arg =
  Lwt.catch
    (fun () ->
       let+ resp = Rpc_client.request client req arg in
       Result.to_option resp)
    (fun exn -> if is_rpc_disconnect exn then Lwt.return_none else Lwt.fail exn)
;;

let query_opt client decl arg =
  let* prepared = prepare_opt client decl in
  match prepared with
  | None -> Lwt.return_none
  | Some req -> request_opt client req arg
;;

type session =
  { state : Monitor_state.t
  ; client : Rpc_client.t
  ; stop : Stop.t
  }

let is_active s = not (Stop.is_stopped s.stop)
let pick_or_stop s promises = Stop.pick s.stop promises

let poll_loop s ~sub ~on_payload =
  let* poller = Rpc_client.poll s.client sub in
  match poller with
  | Error err ->
    Stop.trigger s.stop;
    Lwt.return_error (Dune_rpc.Private.Version_error.message err)
  | Ok stream ->
    let rec loop () =
      if not (is_active s)
      then Lwt.return_ok ()
      else
        let* next =
          Lwt.catch
            (fun () ->
               pick_or_stop
                 s
                 [ Lwt.map
                     (fun x -> `Next x)
                     (Lwt.protected (Rpc_client.Stream.next stream))
                 ])
            (function
              | exn when is_rpc_disconnect exn -> Lwt.return (`Next None)
              | exn ->
                Stop.trigger s.stop;
                Lwt.fail exn)
        in
        match next with
        | `Stop -> Lwt.return_ok ()
        | `Next None ->
          Stop.trigger s.stop;
          Lwt.return_ok ()
        | `Next (Some payload) ->
          on_payload payload;
          loop ()
    in
    loop ()
;;

let set_session_toast s kind message =
  if is_active s then Monitor_state.set_toast s.state kind message
;;

let rpc_path_of_string path =
  if Filename.is_relative path
  then Dune_rpc.Private.Path.relative Dune_rpc.Private.Path.dune_root path
  else Dune_rpc.Private.Path.absolute path
;;

let prepare_or_toast s ~label prepared =
  let+ res = prepared in
  match res with
  | Ok value -> Some value
  | Error err ->
    set_session_toast
      s
      Error
      (Printf.sprintf
         "%s unsupported: %s"
         label
         (Dune_rpc.Private.Version_error.message err));
    None
;;

let request_prepared_or_toast s ~label req arg =
  let+ resp = Rpc_client.request s.client req arg in
  match resp with
  | Ok value -> if is_active s then Some value else None
  | Error { kind = Connection_dead; _ } -> None
  | Error err ->
    set_session_toast s Error (Printf.sprintf "%s failed: %s" label err.message);
    None
;;

let request_or_toast s ~label decl arg =
  let* req =
    prepare_or_toast s ~label (Rpc_client.Versioned.prepare_request s.client decl)
  in
  match req with
  | None -> Lwt.return_none
  | Some req -> request_prepared_or_toast s ~label req arg
;;

let fetch_pending_promotions s ~notify_errors =
  if not (is_active s)
  then Lwt.return_unit
  else (
    let decl = Dune_rpc.Private.Public.Request.pending_promotions in
    let* items =
      if notify_errors
      then
        let* req =
          prepare_or_toast
            s
            ~label:"Pending promotions"
            (Rpc_client.Versioned.prepare_request s.client decl)
        in
        match req with
        | None -> Lwt.return_none
        | Some req -> request_prepared_or_toast s ~label:"Refresh promotions" req ()
      else
        let+ items = query_opt s.client decl () in
        if is_active s then items else None
    in
    Option.iter items ~f:(Monitor_state.set_pending_promotions s.state);
    Lwt.return_unit)
;;

let refresh_server_info s =
  if not (is_active s)
  then Lwt.return_unit
  else
    let+ info = query_opt s.client Dune_rpc.Private.Public.Request.server_info () in
    match info with
    | Some info when is_active s -> Monitor_state.set_server_info s.state (Some info)
    | Some _ | None -> ()
;;

let run_action s (action : Monitor_state.Action.t) =
  let module Req = Dune_rpc.Private.Public.Request in
  let toast = set_session_toast s in
  Lwt.catch
    (fun () ->
       match action with
       | Build_targets [] ->
         toast Error "Specify at least one target to build.";
         Lwt.return_unit
       | Build_targets targets ->
         let label_targets = String.concat ~sep:" " targets in
         toast Info (Printf.sprintf "Building %s..." label_targets);
         let+ res = request_or_toast s ~label:"Build" Req.build targets in
         (match res with
          | None -> ()
          | Some Dune_rpc.Private.Build_outcome_with_diagnostics.Success ->
            toast Info (Printf.sprintf "Build succeeded: %s." label_targets)
          | Some (Failure errs) ->
            let error_count =
              List.fold_left
                errs
                ~init:0
                ~f:(fun count { Dune_rpc.Private.Compound_user_error.severity; _ } ->
                  match severity with
                  | Error -> count + 1
                  | Warning -> count)
            in
            if error_count = 0
            then toast Error (Printf.sprintf "Build failed: %s." label_targets)
            else
              toast
                Error
                (Printf.sprintf
                   "Build failed (%d error(s)): %s."
                   error_count
                   label_targets))
       | Promote_files [] ->
         toast Error "No promotable files for selected diagnostic.";
         Lwt.return_unit
       | Promote_files files ->
         toast Info "Promoting selected file(s)...";
         let* prepared =
           prepare_or_toast
             s
             ~label:"Promote"
             (Rpc_client.Versioned.prepare_request s.client Req.promote)
         in
         (match prepared with
          | None -> Lwt.return_unit
          | Some req ->
            let rec loop ok_count = function
              | [] ->
                toast
                  Info
                  (Printf.sprintf
                     "Promoted %d file%s."
                     ok_count
                     (if ok_count = 1 then "" else "s"));
                fetch_pending_promotions s ~notify_errors:false
              | path :: rest ->
                let* resp =
                  request_prepared_or_toast
                    s
                    ~label:"Promote"
                    req
                    (rpc_path_of_string path)
                in
                (match resp with
                 | Some () -> loop (ok_count + 1) rest
                 | None -> Lwt.return_unit)
            in
            loop 0 files)
       | Promote_all ->
         toast Info "Promoting all files...";
         let* resp =
           request_or_toast
             s
             ~label:"Promote all"
             Req.promote_many
             { Dune_rpc.Private.Promote_targets.files = All; matching = Exact }
         in
         (match resp with
          | None -> ()
          | Some Dune_rpc.Private.Build_outcome_with_diagnostics.Success ->
            toast Info "Promoted all pending files."
          | Some (Failure errs) ->
            toast
              Error
              (Printf.sprintf "Promote finished with %d error(s)." (List.length errs)));
         fetch_pending_promotions s ~notify_errors:false
       | Refresh_pending_promotions { notify_errors } ->
         fetch_pending_promotions s ~notify_errors
       | Refresh_server_info -> refresh_server_info s
       | Format ->
         toast Info "Formatting workspace...";
         let+ resp =
           request_or_toast s ~label:"Format" Req.format Dune_rpc.Private.Path.dune_root
         in
         (match resp with
          | None -> ()
          | Some Dune_rpc.Private.Build_outcome_with_diagnostics.Success ->
            toast Info "Formatted workspace."
          | Some (Failure errs) ->
            toast Error (Printf.sprintf "Format failed (%d error(s))." (List.length errs)))
       | Runtest ->
         toast Info "Running tests...";
         let+ resp = request_or_toast s ~label:"Runtest" Req.runtest [ "." ] in
         (match resp with
          | None -> ()
          | Some Dune_rpc.Private.Build_outcome_with_diagnostics.Success ->
            toast Info "Tests passed."
          | Some (Failure errs) ->
            toast Error (Printf.sprintf "Tests failed (%d error(s))." (List.length errs)))
       | Flush_file_watcher ->
         let+ resp =
           request_or_toast s ~label:"Flush watcher" Req.flush_file_watcher ()
         in
         (match resp with
          | None -> ()
          | Some `Ok -> toast Info "Flushed file watcher."
          | Some `Not_in_watch_mode -> toast Info "Server is not in watch mode.")
       | Shutdown ->
         let* prepared =
           prepare_or_toast
             s
             ~label:"Shutdown"
             (Rpc_client.Versioned.prepare_notification
                s.client
                Dune_rpc.Private.Public.Notification.shutdown)
         in
         (match prepared with
          | None -> Lwt.return_unit
          | Some notif ->
            let+ () = Rpc_client.notification s.client notif () in
            toast Info "Requested Dune server shutdown.")
       | Set_concurrency n ->
         let* resp = request_or_toast s ~label:"Set concurrency" Req.set_concurrency n in
         (match resp with
          | None -> Lwt.return_unit
          | Some n ->
            Monitor_state.set_concurrency s.state (Some n);
            toast Info (Printf.sprintf "Concurrency set to -j %d" n);
            refresh_server_info s))
    (fun exn -> if is_connection_closed exn then Lwt.return_unit else Lwt.fail exn)
;;

let action_loop s =
  let rec loop () =
    if not (is_active s)
    then Lwt.return_unit
    else
      let* next =
        pick_or_stop
          s
          [ Lwt.map (fun a -> `Action a) (Monitor_state.next_action s.state) ]
      in
      match next with
      | `Stop -> Lwt.return_unit
      | `Action action ->
        let* outcome =
          pick_or_stop
            s
            [ Lwt.map (fun () -> `Done) (Lwt.protected (run_action s action)) ]
        in
        (match outcome with
         | `Stop -> Lwt.return_unit
         | `Done -> loop ())
  in
  loop ()
;;

type ping_config =
  { interval : Time.Span.t
  ; timeout : Time.Span.t
  }

let default_ping_config =
  { interval = Time.Span.of_secs 5.0; timeout = Time.Span.of_secs 3.0 }
;;

let ping_loop s { interval; timeout } =
  let* prepared = prepare_opt s.client Dune_rpc.Private.Public.Request.ping in
  match prepared with
  | None -> Lwt.return_unit
  | Some req ->
    Lwt.catch
      (fun () ->
         let rec wait_reply ~t0 ping_req =
           if not (is_active s)
           then Lwt.return `Stop
           else
             let* res =
               pick_or_stop
                 s
                 [ Lwt.map (fun r -> `Reply r) (Lwt.protected ping_req)
                 ; Lwt.map
                     (fun () -> `Timeout)
                     (Lwt_unix.sleep (Time.Span.to_secs timeout))
                 ]
             in
             match res with
             | `Stop -> Lwt.return `Stop
             | `Reply (Ok ()) ->
               let latency = Time.Span.max Time.Span.zero (Time.diff (Time.now ()) t0) in
               Monitor_state.set_rpc_health s.state (Healthy { latency });
               let+ res =
                 pick_or_stop
                   s
                   [ Lwt.map (fun () -> `Continue) (Lwt.protected (refresh_server_info s))
                   ]
               in
               res
             | `Reply (Error _) -> Lwt.return `Stop
             | `Timeout ->
               let pending = Time.Span.max Time.Span.zero (Time.diff (Time.now ()) t0) in
               Monitor_state.set_rpc_health s.state (Unresponsive { pending });
               wait_reply ~t0 ping_req
         in
         let rec loop () =
           if not (is_active s)
           then Lwt.return_unit
           else (
             let t0 = Time.now () in
             let ping_req = Lwt.protected (Rpc_client.request s.client req ()) in
             let* outcome = wait_reply ~t0 ping_req in
             match outcome with
             | `Stop -> Lwt.return_unit
             | `Continue ->
               let* next = Stop.sleep s.stop interval in
               (match next with
                | `Stop -> Lwt.return_unit
                | `Continue -> loop ()))
         in
         loop ())
      (fun exn -> if is_connection_closed exn then Lwt.return_unit else Lwt.fail exn)
;;

let job_output_max_bytes = 16384
let job_output_poll_interval = 1.0

let job_output_loop s =
  let prepared_req = ref None in
  let prepare () =
    match !prepared_req with
    | Some res -> Lwt.return res
    | None ->
      let+ res =
        Rpc_client.Versioned.prepare_request
          s.client
          Dune_rpc.Private.Public.Request.job_output
      in
      prepared_req := Some res;
      res
  in
  let fetch id =
    let* prepared = prepare_or_toast s ~label:"Job output peek" (prepare ()) in
    match prepared with
    | None ->
      if is_active s then Monitor_state.clear_peeked_job_if s.state id;
      Lwt.return_unit
    | Some req ->
      let* res =
        Rpc_client.request
          s.client
          req
          { Dune_rpc.Private.Job_output.Request.id; max_bytes = job_output_max_bytes }
      in
      (match res with
       | Error { kind = Connection_dead; _ } -> Lwt.return_unit
       | Error err ->
         if is_active s
         then (
           Monitor_state.clear_peeked_job_if s.state id;
           set_session_toast
             s
             Error
             (Printf.sprintf
                "Job output peek failed: %s"
                (Dune_rpc.Private.Response.Error.message err)));
         Lwt.return_unit
       | Ok None ->
         if is_active s then Monitor_state.clear_peeked_job_if s.state id;
         Lwt.return_unit
       | Ok (Some out) ->
         if is_active s then Monitor_state.set_peeked_job_output s.state id out;
         Lwt.return_unit)
  in
  let fetch_or_stop id =
    if not (is_active s)
    then Lwt.return `Stop
    else pick_or_stop s [ Lwt.map (fun () -> `Done) (Lwt.protected (fetch id)) ]
  in
  let rec loop () =
    if not (is_active s)
    then Lwt.return_unit
    else (
      let waiters =
        let change = Lwt.map (fun () -> `Changed) (Monitor_state.next_peek_job s.state) in
        match Monitor_state.current_peeked_job_id s.state with
        | None -> [ change ]
        | Some _ ->
          [ change; Lwt.map (fun () -> `Tick) (Lwt_unix.sleep job_output_poll_interval) ]
      in
      let* next = pick_or_stop s waiters in
      match next with
      | `Stop -> Lwt.return_unit
      | `Changed | `Tick ->
        (match Monitor_state.current_peeked_job_id s.state with
         | None -> loop ()
         | Some id ->
           let* outcome = fetch_or_stop id in
           (match outcome with
            | `Stop -> Lwt.return_unit
            | `Done -> loop ())))
  in
  Lwt.catch loop (fun exn ->
    if is_connection_closed exn then Lwt.return_unit else Lwt.fail exn)
;;

let run_session
      ~state
      ~plain
      ~quit
      ~config
      ~ping
      ~where
      ~workspace_root
      ~default_build_dir
      chan
  =
  let init =
    Dune_rpc.Private.Initialize.Request.create
      ~id:(Dune_rpc.Private.Id.make (Csexp.Atom "monitor_cmd"))
  in
  let quit_stop = Stop.of_promise quit in
  Stop.with_child quit_stop (fun session_stop ->
    let quit_closer =
      let* () = Stop.wait session_stop in
      if Stop.is_stopped quit_stop then close_chan chan else Lwt.return_unit
    in
    let handler =
      Rpc_client.Handler.create
        ~log:(fun _ -> Lwt.return_unit)
        ~abort:(fun _ -> close_chan chan)
        ()
    in
    let* result =
      Lwt.catch
        (fun () ->
           Lwt.finalize
             (fun () ->
                Rpc_client.connect ~handler chan init ~f:(fun client ->
                  if Stop.is_stopped session_stop
                  then Lwt.return `Disconnected
                  else (
                    Monitor_state.clear_rpc_state state;
                    let module Req = Dune_rpc.Private.Public.Request in
                    let* reported_build_dir =
                      let+ path = query_opt client Req.build_dir () in
                      Option.map path ~f:Dune_rpc.Private.Path.to_string_absolute
                    in
                    let* initial_server_info = query_opt client Req.server_info () in
                    let* concurrency = query_opt client Req.get_concurrency () in
                    if Stop.is_stopped session_stop
                    then Lwt.return `Disconnected
                    else (
                      Monitor_state.set_server_info state initial_server_info;
                      Monitor_state.set_concurrency state concurrency;
                      let actual_build_dir =
                        resolve_actual_build_dir
                          ~where
                          ~workspace_root
                          ~fallback:default_build_dir
                          reported_build_dir
                      in
                      Monitor_state.set_connection state Connected;
                      let refresh_promotions () =
                        Monitor_state.enqueue_action
                          state
                          (Refresh_pending_promotions { notify_errors = false })
                      in
                      refresh_promotions ();
                      Option.iter plain ~f:Plain.print_status;
                      let s = { state; client; stop = session_stop } in
                      let disconnected_watcher =
                        let* _ =
                          Stop.pick
                            session_stop
                            [ Lwt.map
                                (fun () -> `Disconnected)
                                (Lwt.protected (Rpc_client.disconnected client))
                            ]
                        in
                        Stop.trigger session_stop;
                        Lwt.return_unit
                      in
                      let trace_task =
                        match config.mode with
                        | Plain -> Lwt.return_unit
                        | Tui ->
                          let trace_path =
                            let cwd = Path.External.cwd () in
                            match config.trace_file with
                            | Some path -> resolve_path ~base:cwd path
                            | None ->
                              (match Sys.getenv_opt "DUNE_TRACE_FILE" with
                               | Some path -> resolve_path ~base:cwd path
                               | None ->
                                 Path.External.relative actual_build_dir "trace.csexp")
                          in
                          Monitor_state.set_trace_path state (Some trace_path);
                          Trace_tailer.run
                            ~path:trace_path
                            ~stop:(Stop.wait session_stop)
                            ~on_reset:(fun () -> Monitor_state.reset_trace state)
                            ~on_events:(fun evs ->
                              Monitor_state.add_trace_events state evs)
                      in
                      let module Sub = Dune_rpc.Private.Public.Sub in
                      let progress_task =
                        poll_loop s ~sub:Sub.progress ~on_payload:(fun p ->
                          Monitor_state.set_now state (Time.now ());
                          Monitor_state.set_progress state p;
                          (match (p : Dune_rpc.Private.Progress.t) with
                           | Success | Failed -> refresh_promotions ()
                           | Waiting | In_progress _ | Interrupted -> ());
                          Option.iter plain ~f:Plain.print_status)
                      in
                      let diagnostics_task =
                        poll_loop s ~sub:Sub.diagnostic ~on_payload:(fun events ->
                          (match Monitor_state.apply_diagnostics state events with
                           | `Add_only diags ->
                             Option.iter plain ~f:(fun p ->
                               Plain.print_diagnostics p diags)
                           | `Refresh -> Option.iter plain ~f:Plain.refresh);
                          if not (List.is_empty events) then refresh_promotions ())
                      in
                      let jobs_task =
                        poll_loop s ~sub:Sub.running_jobs ~on_payload:(fun events ->
                          Monitor_state.set_now state (Time.now ());
                          Monitor_state.apply_jobs state events;
                          Option.iter plain ~f:Plain.print_status)
                      in
                      let action_task = action_loop s in
                      let job_output_task = job_output_loop s in
                      let ping_task =
                        match ping with
                        | None -> Lwt.return_unit
                        | Some ping_cfg -> ping_loop s ping_cfg
                      in
                      let* results =
                        Lwt.finalize
                          (fun () ->
                             Lwt.all [ progress_task; diagnostics_task; jobs_task ])
                          (fun () ->
                             Stop.trigger session_stop;
                             Lwt.join
                               [ disconnected_watcher
                               ; trace_task
                               ; action_task
                               ; job_output_task
                               ; ping_task
                               ])
                      in
                      let first_error =
                        List.find_map results ~f:(function
                          | Error msg -> Some msg
                          | Ok () -> None)
                      in
                      match first_error with
                      | Some msg -> Lwt.return (`Version_error msg)
                      | None -> Lwt.return `Disconnected))))
             (fun () ->
                Stop.trigger session_stop;
                close_chan chan))
        (function
          | Csexp.Parser.Parse_error _ | Dune_rpc.Private.Client.Abort _ ->
            Lwt.return `Disconnected
          | exn when is_rpc_disconnect exn -> Lwt.return `Disconnected
          | exn -> Lwt.fail exn)
    in
    let* () = quit_closer in
    Lwt.return result)
;;

let connect_opt where =
  Lwt.catch
    (fun () ->
       let+ chan = Dune_rpc_lwt.V1.connect_chan where in
       Some chan)
    (function
      | Unix.Unix_error _ | Failure _ -> Lwt.return_none
      | exn -> Lwt.fail exn)
;;

type rpc_target =
  | Default of
      { workspace_root : Path.External.t
      ; build_dir : Path.External.t
      ; where_build_dir : string
      ; where_env : string -> string option
      }
  | Registry_instance of Workspace_registry.Instance.t

let rpc_loop ~state ~plain ~quit ~on_quit ~config ~retry_delay =
  let { workspace_root; build_dir } = resolve_root_and_build_dir config in
  let where_build_dir = relativize_to_cwd build_dir in
  let where_env =
    if Option.is_some config.root || Option.is_some config.build_dir
    then fun var -> if String.equal var "DUNE_RPC" then None else Sys.getenv_opt var
    else Sys.getenv_opt
  in
  let initial_target =
    Default { workspace_root; build_dir; where_build_dir; where_env }
  in
  Monitor_state.set_workspace_root state (Some workspace_root);
  let is_transient_where_error = function
    | Unix.Unix_error ((ENOENT | ENOTDIR), _, _) -> true
    | Dune_rpc.Private.Where.E (Invalid_where _) -> Option.is_none (where_env "DUNE_RPC")
    | _ -> false
  in
  let refresh_workspaces () =
    match config.mode with
    | Plain -> ()
    | Tui ->
      Monitor_state.set_workspaces state (Workspace_registry.discover ~env:Sys.getenv_opt)
  in
  let connect_or_stop stop where =
    if Stop.is_stopped stop
    then Lwt.return `Stopped
    else (
      let connect_p = connect_opt where in
      let* res = Stop.pick stop [ Lwt.map (fun chan -> `Connected chan) connect_p ] in
      match res with
      | `Connected chan ->
        if Stop.is_stopped stop
        then
          let+ () =
            match chan with
            | Some chan -> close_chan chan
            | None -> Lwt.return_unit
          in
          `Stopped
        else (
          match chan with
          | Some chan -> Lwt.return (`Connected chan)
          | None -> Lwt.return `Failed)
      | `Stop ->
        let+ () =
          Lwt.catch
            (fun () ->
               let* chan = connect_p in
               match chan with
               | Some chan -> close_chan chan
               | None -> Lwt.return_unit)
            (function
              | Lwt.Canceled -> Lwt.return_unit
              | exn -> Lwt.fail exn)
        in
        `Stopped)
  in
  let switch_to (inst : Workspace_registry.Instance.t) =
    Monitor_state.set_connection state (Waiting { attempt = 1 });
    Monitor_state.clear_rpc_state state;
    Monitor_state.set_trace_path state None;
    Monitor_state.reset_trace state;
    Monitor_state.set_workspace_root state (Some inst.root);
    Monitor_state.set_toast
      state
      Info
      (Printf.sprintf "Switched workspace to %s" (Path.External.to_string inst.root));
    Registry_instance inst
  in
  let resolve_target = function
    | Default { workspace_root; build_dir; where_build_dir; where_env } ->
      let+ where_res = Where.get ~env:where_env ~build_dir:where_build_dir in
      workspace_root, build_dir, where_res
    | Registry_instance inst ->
      let build_dir = Path.External.relative inst.root "_build" in
      let where =
        match inst.where with
        | `Unix path when not (Filename.is_relative path) ->
          `Unix (relativize_to_cwd (Path.External.of_string path))
        | (`Unix _ | `Ip _) as where -> where
      in
      Lwt.return (inst.root, build_dir, Ok (Some where))
  in
  let quit_stop = Stop.of_promise quit in
  Stop.with_child quit_stop (fun loop_stop ->
    let pending_switch = ref None in
    let take_pending_switch () =
      let inst = !pending_switch in
      pending_switch := None;
      inst
    in
    let cancel_attempt = ref ignore in
    let command_task =
      let rec loop () =
        let* next =
          Stop.pick
            loop_stop
            [ Lwt.map (fun cmd -> `Cmd cmd) (Monitor_state.next_workspace_command state) ]
        in
        match next with
        | `Stop -> Lwt.return_unit
        | `Cmd Monitor_state.Workspace_command.Refresh ->
          refresh_workspaces ();
          loop ()
        | `Cmd (Switch inst) ->
          pending_switch := Some inst;
          !cancel_attempt ();
          loop ()
      in
      loop ()
    in
    let with_attempt_stop f =
      Stop.with_child loop_stop (fun attempt_stop ->
        (cancel_attempt := fun () -> Stop.trigger attempt_stop);
        Lwt.finalize
          (fun () ->
             if Option.is_some !pending_switch then Stop.trigger attempt_stop;
             f attempt_stop)
          (fun () ->
             cancel_attempt := ignore;
             Lwt.return_unit))
    in
    let rec loop target attempt =
      if Stop.is_stopped loop_stop
      then Lwt.return_ok ()
      else (
        match take_pending_switch () with
        | Some inst -> loop (switch_to inst) 1
        | None ->
          let* next =
            with_attempt_stop (fun attempt_stop ->
              let retry () =
                if config.quit_on_disconnect
                then (
                  on_quit ();
                  Lwt.return (`Error "RPC server not running."))
                else (
                  if attempt = 1 || attempt mod 5 = 0 then refresh_workspaces ();
                  Monitor_state.set_connection state (Waiting { attempt });
                  Option.iter plain ~f:Plain.print_status;
                  let+ _ = Stop.sleep attempt_stop retry_delay in
                  `Loop (target, attempt + 1))
              in
              let* workspace_root, build_dir, where_res = resolve_target target in
              match where_res with
              | Error exn when is_transient_where_error exn -> retry ()
              | Error exn ->
                on_quit ();
                Lwt.return (`Error (Printexc.to_string exn))
              | Ok None -> retry ()
              | Ok (Some where) ->
                let* connected = connect_or_stop attempt_stop where in
                (match connected with
                 | `Stopped -> Lwt.return (`Loop (target, attempt))
                 | `Failed -> retry ()
                 | `Connected chan ->
                   let ping =
                     match config.mode with
                     | Plain -> None
                     | Tui -> Some default_ping_config
                   in
                   let* outcome =
                     run_session
                       ~state
                       ~plain
                       ~quit:(Stop.wait attempt_stop)
                       ~config
                       ~ping
                       ~where
                       ~workspace_root
                       ~default_build_dir:build_dir
                       chan
                   in
                   (match outcome with
                    | `Version_error msg ->
                      on_quit ();
                      Lwt.return (`Error msg)
                    | `Disconnected ->
                      if Stop.is_stopped loop_stop
                      then Lwt.return `Done
                      else if Option.is_some !pending_switch
                      then Lwt.return (`Loop (target, 1))
                      else (
                        Monitor_state.set_connection state Disconnected;
                        if config.quit_on_disconnect
                        then (
                          on_quit ();
                          Lwt.return (`Error "Lost connection to server."))
                        else (
                          Option.iter plain ~f:Plain.print_disconnected;
                          let+ _ = Stop.sleep attempt_stop retry_delay in
                          `Loop (target, 1))))))
          in
          (match next with
           | `Done -> Lwt.return_ok ()
           | `Error msg -> Lwt.return_error msg
           | `Loop (target, attempt) -> loop target attempt))
    in
    Lwt.finalize
      (fun () -> loop initial_target 1)
      (fun () ->
         Stop.trigger loop_stop;
         command_task))
;;

let default_retry_delay = Time.Span.of_secs 0.3

let to_exit_code = function
  | Ok () -> 0
  | Error msg ->
    Plain.print_error ~output:Format.err_formatter msg;
    1
;;

let run config =
  let state = Monitor_state.create () in
  let quit, wakeup_quit = Lwt.wait () in
  let on_quit () = wake_once quit wakeup_quit in
  let sigint_handler = Lwt_unix.on_signal Sys.sigint (fun _ -> on_quit ()) in
  let sigterm_handler = Lwt_unix.on_signal Sys.sigterm (fun _ -> on_quit ()) in
  Lwt.finalize
    (fun () ->
       match config.mode with
       | Plain ->
         let plain = Plain.create ~output:Format.err_formatter state in
         let+ res =
           rpc_loop
             ~state
             ~plain:(Some plain)
             ~quit
             ~on_quit
             ~config
             ~retry_delay:default_retry_delay
         in
         to_exit_code res
       | Tui ->
         let rpc_task =
           Lwt.finalize
             (fun () ->
                rpc_loop
                  ~state
                  ~plain:None
                  ~quit
                  ~on_quit
                  ~config
                  ~retry_delay:default_retry_delay)
             (fun () ->
                on_quit ();
                Lwt.return_unit)
         in
         let tui_task = Tui.run ~state ~quit ~on_quit in
         let+ res, () = Lwt.both rpc_task tui_task in
         to_exit_code res)
    (fun () ->
       Lwt_unix.disable_signal_handler sigint_handler;
       Lwt_unix.disable_signal_handler sigterm_handler;
       Lwt.return_unit)
;;
