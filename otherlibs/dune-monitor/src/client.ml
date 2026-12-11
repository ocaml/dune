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

let path_segments path =
  String.split_on_char path ~sep:'/' |> List.filter ~f:(fun s -> not (String.is_empty s))
;;

let relativize_to_cwd path =
  let abs = Path.External.to_string path in
  let cwd = Path.External.to_string (Path.External.cwd ()) in
  let rec drop_common xs ys =
    match xs, ys with
    | x :: xs', y :: ys' when String.equal x y -> drop_common xs' ys'
    | _ -> xs, ys
  in
  let rem_cwd, rem_path = drop_common (path_segments cwd) (path_segments abs) in
  let ups = List.map rem_cwd ~f:(fun _ -> "..") in
  let rel =
    match ups @ rem_path with
    | [] -> "."
    | segs -> String.concat ~sep:"/" segs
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

let is_connection_closed = function
  | Unix.Unix_error _ | End_of_file | Lwt_io.Channel_closed _ | Sys_error _
  | Dune_rpc.Private.Response.Error.E { kind = Connection_dead; _ } -> true
  | _ -> false
;;

let close_chan (ic, oc) =
  let close_quiet ch = Lwt.catch (fun () -> Lwt_io.close ch) (fun _ -> Lwt.return_unit) in
  Lwt.finalize (fun () -> close_quiet oc) (fun () -> close_quiet ic)
;;

let query_build_dir client =
  Lwt.catch
    (fun () ->
       let* prepared =
         Rpc_client.Versioned.prepare_request
           client
           Dune_rpc.Private.Public.Request.build_dir
       in
       match prepared with
       | Error _ -> Lwt.return_none
       | Ok req ->
         let* resp = Rpc_client.request client req () in
         (match resp with
          | Ok path -> Lwt.return_some (Dune_rpc.Private.Path.to_string_absolute path)
          | Error _ -> Lwt.return_none))
    (fun _ -> Lwt.return_none)
;;

let query_concurrency client =
  Lwt.catch
    (fun () ->
       let* prepared =
         Rpc_client.Versioned.prepare_request
           client
           Dune_rpc.Private.Public.Request.get_concurrency
       in
       match prepared with
       | Error _ -> Lwt.return_none
       | Ok req ->
         let* resp = Rpc_client.request client req () in
         (match resp with
          | Ok n -> Lwt.return_some n
          | Error _ -> Lwt.return_none))
    (function
      | Dune_rpc.Private.Response.Error.E _ -> Lwt.return_none
      | exn when is_connection_closed exn -> Lwt.return_none
      | exn -> Lwt.fail exn)
;;

let is_session_active ~quit ~session_done =
  Lwt.is_sleeping quit && Lwt.is_sleeping session_done
;;

let pick_with_stop ~quit ~session_done promises =
  Lwt.pick
    (Lwt.map (fun () -> `Stop) (Lwt.protected quit)
     :: Lwt.map (fun () -> `Stop) (Lwt.protected session_done)
     :: promises)
;;

let prepare_server_info client =
  Lwt.catch
    (fun () ->
       let+ prepared =
         Rpc_client.Versioned.prepare_request
           client
           Dune_rpc.Private.Public.Request.server_info
       in
       match prepared with
       | Ok req -> Some req
       | Error _ -> None)
    (fun _ -> Lwt.return_none)
;;

let fetch_server_info ~client req =
  Lwt.catch
    (fun () ->
       let+ resp = Rpc_client.request client req () in
       match resp with
       | Ok info -> Some info
       | Error _ -> None)
    (fun _ -> Lwt.return_none)
;;

let poll_loop ~quit ~session_done ~finish_session ~client ~sub ~on_payload =
  let* poller = Rpc_client.poll client sub in
  match poller with
  | Error err ->
    finish_session ();
    Lwt.return_error (Dune_rpc.Private.Version_error.message err)
  | Ok stream ->
    let rec loop () =
      if not (is_session_active ~quit ~session_done)
      then Lwt.return_ok ()
      else
        let* next =
          Lwt.catch
            (fun () ->
               pick_with_stop
                 ~quit
                 ~session_done
                 [ Lwt.map
                     (fun x -> `Next x)
                     (Lwt.protected (Rpc_client.Stream.next stream))
                 ])
            (function
              | Dune_rpc.Private.Response.Error.E _ -> Lwt.return (`Next None)
              | exn when is_connection_closed exn -> Lwt.return (`Next None)
              | exn ->
                finish_session ();
                Lwt.fail exn)
        in
        match next with
        | `Stop -> Lwt.return_ok ()
        | `Next None ->
          finish_session ();
          Lwt.return_ok ()
        | `Next (Some payload) ->
          on_payload payload;
          loop ()
    in
    loop ()
;;

let set_toast state kind message =
  Monitor_state.set_toast state (Some { Monitor_state.Toast.kind; message })
;;

let set_session_toast ~state ~quit ~session_done kind message =
  if is_session_active ~quit ~session_done then set_toast state kind message
;;

let rpc_path_of_string path =
  if Filename.is_relative path
  then Dune_rpc.Private.Path.relative Dune_rpc.Private.Path.dune_root path
  else Dune_rpc.Private.Path.absolute path
;;

let prepare_or_toast ~state ~quit ~session_done ~label prepared =
  let+ res = prepared in
  match res with
  | Ok value -> Some value
  | Error err ->
    set_session_toast
      ~state
      ~quit
      ~session_done
      Error
      (Printf.sprintf
         "%s unsupported: %s"
         label
         (Dune_rpc.Private.Version_error.message err));
    None
;;

let prepare_request_or_toast ~state ~quit ~session_done ~client ~label decl =
  prepare_or_toast
    ~state
    ~quit
    ~session_done
    ~label
    (Rpc_client.Versioned.prepare_request client decl)
;;

let request_prepared_or_toast ~state ~quit ~session_done ~client ~label req arg =
  let+ resp = Rpc_client.request client req arg in
  match resp with
  | Ok value -> if is_session_active ~quit ~session_done then Some value else None
  | Error { kind = Connection_dead; _ } -> None
  | Error err ->
    set_session_toast
      ~state
      ~quit
      ~session_done
      Error
      (Printf.sprintf "%s failed: %s" label err.message);
    None
;;

let request_or_toast ~state ~quit ~session_done ~client ~label decl arg =
  let* req = prepare_request_or_toast ~state ~quit ~session_done ~client ~label decl in
  match req with
  | None -> Lwt.return_none
  | Some req ->
    request_prepared_or_toast ~state ~quit ~session_done ~client ~label req arg
;;

let encode_build_target target =
  let alias kind name =
    Dune_sexp.Encoder.(constr kind string name) |> Dune_sexp.to_string
  in
  match Dune_rpc.Private.Build_target.parse_alias target with
  | Some (Alias name) -> alias "alias" name
  | Some (Alias_rec name) -> alias "alias_rec" name
  | None -> target
;;

let run_action ~state ~quit ~session_done ~client (action : Monitor_state.Action.t) =
  let module Req = Dune_rpc.Private.Public.Request in
  let toast = set_session_toast ~state ~quit ~session_done in
  Lwt.catch
    (fun () ->
       match action with
       | Build_targets [] ->
         toast Error "Specify at least one target to build.";
         Lwt.return_unit
       | Build_targets targets ->
         let label_targets = String.concat ~sep:" " targets in
         toast Info (Printf.sprintf "Building %s..." label_targets);
         let+ res =
           request_or_toast
             ~state
             ~quit
             ~session_done
             ~client
             ~label:"Build"
             Req.build
             (List.map targets ~f:encode_build_target)
         in
         (match res with
          | None -> ()
          | Some Dune_rpc.Private.Build_outcome_with_diagnostics.Success ->
            toast Info (Printf.sprintf "Build succeeded: %s." label_targets)
          | Some (Failure []) ->
            toast Error (Printf.sprintf "Build failed: %s." label_targets)
          | Some (Failure errs) ->
            toast
              Error
              (Printf.sprintf
                 "Build failed (%d error(s)): %s."
                 (List.length errs)
                 label_targets))
       | Promote_files [] ->
         toast Error "No promotable files for selected diagnostic.";
         Lwt.return_unit
       | Promote_files files ->
         toast Info "Promoting selected file(s)...";
         let* prepared =
           prepare_request_or_toast
             ~state
             ~quit
             ~session_done
             ~client
             ~label:"Promote"
             Req.promote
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
                Lwt.return_unit
              | path :: rest ->
                let* resp =
                  request_prepared_or_toast
                    ~state
                    ~quit
                    ~session_done
                    ~client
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
         let+ resp =
           request_or_toast
             ~state
             ~quit
             ~session_done
             ~client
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
              (Printf.sprintf "Promote finished with %d error(s)." (List.length errs)))
       | Format ->
         toast Info "Formatting workspace...";
         let+ resp =
           request_or_toast
             ~state
             ~quit
             ~session_done
             ~client
             ~label:"Format"
             Req.format
             Dune_rpc.Private.Path.dune_root
         in
         (match resp with
          | None -> ()
          | Some () -> toast Info "Formatted workspace.")
       | Runtest ->
         toast Info "Running tests...";
         let+ resp =
           request_or_toast
             ~state
             ~quit
             ~session_done
             ~client
             ~label:"Runtest"
             Req.runtest
             [ "." ]
         in
         (match resp with
          | None -> ()
          | Some Dune_rpc.Private.Build_outcome_with_diagnostics.Success ->
            toast Info "Tests passed."
          | Some (Failure errs) ->
            toast Error (Printf.sprintf "Tests failed (%d error(s))." (List.length errs)))
       | Flush_file_watcher ->
         let+ resp =
           request_or_toast
             ~state
             ~quit
             ~session_done
             ~client
             ~label:"Flush watcher"
             Req.flush_file_watcher
             ()
         in
         (match resp with
          | None -> ()
          | Some `Ok -> toast Info "Flushed file watcher."
          | Some `Not_in_watch_mode -> toast Info "Server is not in watch mode.")
       | Shutdown ->
         let* prepared =
           prepare_or_toast
             ~state
             ~quit
             ~session_done
             ~label:"Shutdown"
             (Rpc_client.Versioned.prepare_notification
                client
                Dune_rpc.Private.Public.Notification.shutdown)
         in
         (match prepared with
          | None -> Lwt.return_unit
          | Some notif ->
            let+ () = Rpc_client.notification client notif () in
            toast Info "Requested Dune server shutdown.")
       | Set_concurrency n ->
         let+ resp =
           request_or_toast
             ~state
             ~quit
             ~session_done
             ~client
             ~label:"Set concurrency"
             Req.set_concurrency
             n
         in
         (match resp with
          | None -> ()
          | Some n ->
            Monitor_state.set_concurrency state (Some n);
            Monitor_state.request_server_info_refresh state;
            toast Info (Printf.sprintf "Concurrency set to -j %d" n)))
    (fun exn -> if is_connection_closed exn then Lwt.return_unit else Lwt.fail exn)
;;

let action_loop ~state ~quit ~session_done ~client =
  let rec loop () =
    if not (is_session_active ~quit ~session_done)
    then Lwt.return_unit
    else
      let* next =
        pick_with_stop
          ~quit
          ~session_done
          [ Lwt.map (fun a -> `Action a) (Monitor_state.next_action state) ]
      in
      match next with
      | `Stop | `Action None -> Lwt.return_unit
      | `Action (Some action) ->
        let* outcome =
          pick_with_stop
            ~quit
            ~session_done
            [ Lwt.map
                (fun () -> `Done)
                (Lwt.protected (run_action ~state ~quit ~session_done ~client action))
            ]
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

let ping_loop ~state ~quit ~session_done ~client ~server_info_req { interval; timeout } =
  let stopped () = not (is_session_active ~quit ~session_done) in
  let sleep_or_stop span =
    if stopped ()
    then Lwt.return `Stop
    else
      pick_with_stop
        ~quit
        ~session_done
        [ Lwt.map (fun () -> `Continue) (Lwt_unix.sleep (Time.Span.to_secs span)) ]
  in
  let refresh_server_info () =
    match server_info_req with
    | None -> Lwt.return_unit
    | Some info_req ->
      if stopped ()
      then Lwt.return_unit
      else
        let* res =
          pick_with_stop
            ~quit
            ~session_done
            [ Lwt.map
                (fun info -> `Info info)
                (Lwt.protected (fetch_server_info ~client info_req))
            ]
        in
        (match res with
         | `Info (Some info) ->
           if not (stopped ()) then Monitor_state.set_server_info state (Some info);
           Lwt.return_unit
         | `Stop | `Info None -> Lwt.return_unit)
  in
  Lwt.catch
    (fun () ->
       let* prepared =
         Rpc_client.Versioned.prepare_request client Dune_rpc.Private.Public.Request.ping
       in
       match prepared with
       | Error _ -> Lwt.return_unit
       | Ok req ->
         let rec wait_reply ~t0 ping_req =
           if stopped ()
           then Lwt.return `Stop
           else
             let* res =
               pick_with_stop
                 ~quit
                 ~session_done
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
               Monitor_state.set_rpc_health state (Healthy { latency });
               let* () = refresh_server_info () in
               Lwt.return `Continue
             | `Reply (Error _) -> Lwt.return `Stop
             | `Timeout ->
               let pending = Time.Span.max Time.Span.zero (Time.diff (Time.now ()) t0) in
               Monitor_state.set_rpc_health state (Unresponsive { pending });
               wait_reply ~t0 ping_req
         in
         let rec loop () =
           if stopped ()
           then Lwt.return_unit
           else (
             let t0 = Time.now () in
             let ping_req = Lwt.protected (Rpc_client.request client req ()) in
             let* outcome = wait_reply ~t0 ping_req in
             match outcome with
             | `Stop -> Lwt.return_unit
             | `Continue ->
               let* next = sleep_or_stop interval in
               (match next with
                | `Stop -> Lwt.return_unit
                | `Continue -> loop ()))
         in
         loop ())
    (fun exn -> if is_connection_closed exn then Lwt.return_unit else Lwt.fail exn)
;;

let server_info_refresh_loop ~state ~quit ~session_done ~client ~server_info_req =
  match server_info_req with
  | None -> Lwt.return_unit
  | Some info_req ->
    let stopped () = not (is_session_active ~quit ~session_done) in
    let rec loop () =
      if stopped ()
      then Lwt.return_unit
      else
        let* next =
          pick_with_stop
            ~quit
            ~session_done
            [ Lwt.map (fun x -> `Refresh x) (Monitor_state.next_server_info_refresh state)
            ]
        in
        match next with
        | `Stop | `Refresh None -> Lwt.return_unit
        | `Refresh (Some ()) ->
          let* res =
            pick_with_stop
              ~quit
              ~session_done
              [ Lwt.map
                  (fun info -> `Info info)
                  (Lwt.protected (fetch_server_info ~client info_req))
              ]
          in
          (match res with
           | `Stop -> Lwt.return_unit
           | `Info (Some info) ->
             if not (stopped ()) then Monitor_state.set_server_info state (Some info);
             loop ()
           | `Info None -> loop ())
    in
    loop ()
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
  let session_exited, wakeup_exited = Lwt.wait () in
  let finish_exited () = wake_once session_exited wakeup_exited in
  let quit_closer =
    let* res =
      Lwt.pick
        [ Lwt.map (fun () -> `Quit) (Lwt.protected quit)
        ; Lwt.map (fun () -> `Done) (Lwt.protected session_exited)
        ]
    in
    match res with
    | `Quit -> close_chan chan
    | `Done -> Lwt.return_unit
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
                if not (Lwt.is_sleeping quit)
                then Lwt.return `Disconnected
                else (
                  Monitor_state.clear_rpc_state state;
                  let* reported_build_dir = query_build_dir client in
                  let* server_info_req = prepare_server_info client in
                  let* initial_server_info =
                    match server_info_req with
                    | None -> Lwt.return_none
                    | Some req -> fetch_server_info ~client req
                  in
                  let* concurrency = query_concurrency client in
                  if not (Lwt.is_sleeping quit)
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
                    Option.iter plain ~f:Plain.print_status;
                    let session_done, wakeup_session = Lwt.wait () in
                    let finish_session () = wake_once session_done wakeup_session in
                    let disconnected_watcher =
                      let* () =
                        Lwt.pick
                          [ Lwt.protected (Rpc_client.disconnected client)
                          ; Lwt.protected quit
                          ; Lwt.protected session_done
                          ]
                      in
                      finish_session ();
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
                          ~stop:session_done
                          ~on_reset:(fun () -> Monitor_state.reset_trace state)
                          ~on_events:(fun evs -> Monitor_state.add_trace_events state evs)
                    in
                    let module Sub = Dune_rpc.Private.Public.Sub in
                    let progress_task =
                      poll_loop
                        ~quit
                        ~session_done
                        ~finish_session
                        ~client
                        ~sub:Sub.progress
                        ~on_payload:(fun p ->
                          Monitor_state.set_now state (Time.now ());
                          Monitor_state.set_progress state p;
                          Option.iter plain ~f:Plain.print_status)
                    in
                    let diagnostics_task =
                      poll_loop
                        ~quit
                        ~session_done
                        ~finish_session
                        ~client
                        ~sub:Sub.diagnostic
                        ~on_payload:(fun events ->
                          match Monitor_state.apply_diagnostics state events with
                          | `Add_only diags ->
                            Option.iter plain ~f:(fun p ->
                              Plain.print_diagnostics p diags)
                          | `Refresh -> Option.iter plain ~f:Plain.refresh)
                    in
                    let jobs_task =
                      poll_loop
                        ~quit
                        ~session_done
                        ~finish_session
                        ~client
                        ~sub:Sub.running_jobs
                        ~on_payload:(fun events ->
                          Monitor_state.set_now state (Time.now ());
                          Monitor_state.apply_jobs state events;
                          Option.iter plain ~f:Plain.print_status)
                    in
                    let action_task = action_loop ~state ~quit ~session_done ~client in
                    let ping_task =
                      match ping with
                      | None -> Lwt.return_unit
                      | Some ping_cfg ->
                        ping_loop
                          ~state
                          ~quit
                          ~session_done
                          ~client
                          ~server_info_req
                          ping_cfg
                    in
                    let server_info_refresh_task =
                      server_info_refresh_loop
                        ~state
                        ~quit
                        ~session_done
                        ~client
                        ~server_info_req
                    in
                    let* results =
                      Lwt.finalize
                        (fun () -> Lwt.all [ progress_task; diagnostics_task; jobs_task ])
                        (fun () ->
                           finish_session ();
                           Lwt.join
                             [ disconnected_watcher
                             ; trace_task
                             ; action_task
                             ; ping_task
                             ; server_info_refresh_task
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
              finish_exited ();
              close_chan chan))
      (function
        | Csexp.Parser.Parse_error _
        | Dune_rpc.Private.Client.Abort _
        | Dune_rpc.Private.Response.Error.E _ -> Lwt.return `Disconnected
        | exn when is_connection_closed exn -> Lwt.return `Disconnected
        | exn -> Lwt.fail exn)
  in
  finish_exited ();
  let* () = quit_closer in
  Lwt.return result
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
  let loop_done, wakeup_loop_done = Lwt.wait () in
  let finish_loop () = wake_once loop_done wakeup_loop_done in
  let refresh_task =
    match config.mode with
    | Plain -> Lwt.return_unit
    | Tui ->
      let rec refresh_loop () =
        let* next =
          Lwt.pick
            [ Lwt.map (fun () -> `Stop) (Lwt.protected quit)
            ; Lwt.map (fun () -> `Stop) (Lwt.protected loop_done)
            ; Lwt.map (fun x -> `Refresh x) (Monitor_state.next_workspaces_refresh state)
            ]
        in
        match next with
        | `Stop | `Refresh None -> Lwt.return_unit
        | `Refresh (Some ()) ->
          refresh_workspaces ();
          refresh_loop ()
      in
      refresh_loop ()
  in
  let switch_pending = ref (Monitor_state.next_workspace_switch state) in
  let consume_switch () =
    match Lwt.state !switch_pending with
    | Lwt.Return (Some inst) ->
      switch_pending := Monitor_state.next_workspace_switch state;
      Some inst
    | Lwt.Return None | Lwt.Sleep | Lwt.Fail _ -> None
  in
  let sleep_or_stop span =
    if (not (Lwt.is_sleeping quit)) || not (Lwt.is_sleeping !switch_pending)
    then Lwt.return_unit
    else
      Lwt.pick
        [ Lwt_unix.sleep (Time.Span.to_secs span)
        ; Lwt.protected quit
        ; Lwt.map (fun _ -> ()) (Lwt.protected !switch_pending)
        ]
  in
  let switch_to (inst : Workspace_registry.Instance.t) =
    Monitor_state.set_connection state (Waiting { attempt = 1 });
    Monitor_state.clear_rpc_state state;
    Monitor_state.set_trace_path state None;
    Monitor_state.reset_trace state;
    Monitor_state.set_workspace_root state (Some inst.root);
    set_toast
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
  let rec wait_and_retry target attempt =
    if config.quit_on_disconnect
    then (
      on_quit ();
      Lwt.return_error "RPC server not running.")
    else (
      if attempt = 1 || attempt mod 5 = 0 then refresh_workspaces ();
      Monitor_state.set_connection state (Waiting { attempt });
      Option.iter plain ~f:Plain.print_status;
      let* () = sleep_or_stop retry_delay in
      loop target (attempt + 1))
  and loop target attempt =
    if not (Lwt.is_sleeping quit)
    then Lwt.return_ok ()
    else (
      match consume_switch () with
      | Some inst -> loop (switch_to inst) 1
      | None ->
        let* workspace_root, build_dir, where_res = resolve_target target in
        (match where_res with
         | Error exn when is_transient_where_error exn -> wait_and_retry target attempt
         | Error exn ->
           on_quit ();
           Lwt.return_error (Printexc.to_string exn)
         | Ok where ->
           let* connected =
             match where with
             | None -> Lwt.return_none
             | Some where ->
               let+ chan = connect_opt where in
               Option.map chan ~f:(fun chan -> where, chan)
           in
           (match connected with
            | Some (where, chan) ->
              let ping =
                match config.mode with
                | Plain -> None
                | Tui -> Some default_ping_config
              in
              let session_quit =
                Lwt.pick
                  [ Lwt.protected quit
                  ; Lwt.map (fun _ -> ()) (Lwt.protected !switch_pending)
                  ]
              in
              let* outcome =
                Lwt.finalize
                  (fun () ->
                     run_session
                       ~state
                       ~plain
                       ~quit:session_quit
                       ~config
                       ~ping
                       ~where
                       ~workspace_root
                       ~default_build_dir:build_dir
                       chan)
                  (fun () ->
                     Lwt.cancel session_quit;
                     Lwt.return_unit)
              in
              (match outcome with
               | `Version_error msg ->
                 on_quit ();
                 Lwt.return_error msg
               | `Disconnected ->
                 if not (Lwt.is_sleeping quit)
                 then Lwt.return_ok ()
                 else (
                   match consume_switch () with
                   | Some inst -> loop (switch_to inst) 1
                   | None ->
                     Monitor_state.set_connection state Disconnected;
                     if config.quit_on_disconnect
                     then (
                       on_quit ();
                       Lwt.return_error "Lost connection to server.")
                     else (
                       Option.iter plain ~f:Plain.print_disconnected;
                       let* () = sleep_or_stop retry_delay in
                       loop target 1)))
            | None -> wait_and_retry target attempt)))
  in
  Lwt.finalize
    (fun () ->
       let* res = loop initial_target 1 in
       finish_loop ();
       let+ () = refresh_task in
       res)
    (fun () ->
       finish_loop ();
       Lwt.return_unit)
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
         let { workspace_root; _ } = resolve_root_and_build_dir config in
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
         let tui_task =
           Lwt.finalize
             (fun () -> Tui.run ~state ~workspace_root ~quit ~on_quit)
             (fun () ->
                on_quit ();
                Lwt.return_unit)
         in
         let+ res, () = Lwt.both rpc_task tui_task in
         to_exit_code res)
    (fun () ->
       Lwt_unix.disable_signal_handler sigint_handler;
       Lwt_unix.disable_signal_handler sigterm_handler;
       Lwt.return_unit)
;;
