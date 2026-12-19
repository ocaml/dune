open Stdune
open Lwt.Syntax
open Test_helpers
module Client = Dune_monitor.Client
module Drawing = Dune_monitor.Drawing
module Monitor_state = Dune_monitor.Monitor_state
module Plain = Dune_monitor.Plain
module Priv = Dune_rpc.Private

let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore
let wake_once p w = if Lwt.is_sleeping p then Lwt.wakeup_later w ()

let chan_of_fd fd =
  let oc =
    Lwt_io.of_fd fd ~mode:Output ~close:(fun () ->
      (try Lwt_unix.shutdown fd Unix.SHUTDOWN_SEND with
       | Unix.Unix_error (ENOTCONN, _, _) -> ());
      Lwt.return_unit)
  in
  let ic =
    Lwt_io.of_fd fd ~mode:Input ~close:(fun () ->
      Lwt.finalize (fun () -> Lwt_io.close oc) (fun () -> Lwt_unix.close fd))
  in
  ic, oc
;;

let socketpair_chans () =
  let s1, s2 = Lwt_unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  chan_of_fd s1, chan_of_fd s2
;;

let read_csexp ic =
  let lexer = Csexp.Parser.Lexer.create () in
  let rec loop stack =
    let* c_opt = Lwt_io.read_char_opt ic in
    match c_opt with
    | None -> Lwt.return_none
    | Some c ->
      (match Csexp.Parser.Lexer.feed lexer c with
       | Await -> loop stack
       | Lparen -> loop (Csexp.Parser.Stack.open_paren stack)
       | Rparen ->
         let stack = Csexp.Parser.Stack.close_paren stack in
         (match stack with
          | Csexp.Parser.Stack.Sexp (sexp, Empty) -> Lwt.return_some sexp
          | _ -> loop stack)
       | Atom n ->
         let buf = Bytes.create n in
         let* () = Lwt_io.read_into_exactly ic buf 0 n in
         let stack = Csexp.Parser.Stack.add_atom (Bytes.to_string buf) stack in
         (match stack with
          | Csexp.Parser.Stack.Sexp (sexp, Empty) -> Lwt.return_some sexp
          | _ -> loop stack))
  in
  Lwt.catch
    (fun () -> loop Csexp.Parser.Stack.Empty)
    (function
      | End_of_file | Lwt_io.Channel_closed _ | Unix.Unix_error _ -> Lwt.return_none
      | exn -> Lwt.fail exn)
;;

let write_packet oc packet =
  let sexp = Conv.to_sexp Priv.Packet.sexp packet in
  Lwt.catch
    (fun () ->
       let* () = Lwt_io.write oc (Csexp.to_string sexp) in
       Lwt_io.flush oc)
    (function
      | Lwt_io.Channel_closed _ | Unix.Unix_error ((EPIPE | ECONNRESET), _, _) ->
        Lwt.return_unit
      | exn -> Lwt.fail exn)
;;

let reply_ok oc id payload = write_packet oc (Priv.Packet.Response (id, Ok payload))

let read_packet ic =
  let+ sexp = read_csexp ic in
  Option.map sexp ~f:(fun s ->
    match Conv.of_sexp Priv.Packet.sexp s with
    | Ok p -> p
    | Error _ -> Code_error.raise "invalid packet in test" [])
;;

let full_menu =
  [ Priv.Method.Name.of_string "build_dir", 1
  ; Priv.Method.Name.of_string "poll/progress", 3
  ; Priv.Method.Name.of_string "poll/diagnostic", 2
  ; Priv.Method.Name.of_string "poll/running-jobs", 2
  ; Priv.Method.Name.of_string "cancel-poll/progress", 1
  ; Priv.Method.Name.of_string "cancel-poll/diagnostic", 1
  ; Priv.Method.Name.of_string "cancel-poll/running-jobs", 1
  ]
;;

let menu_with extra =
  List.map extra ~f:(fun (name, ver) -> Priv.Method.Name.of_string name, ver) @ full_menu
;;

let string_of_outcome = function
  | `Disconnected -> "disconnected"
  | `Version_error msg -> "version_error:" ^ msg
;;

let default_config : Client.config =
  { mode = Plain
  ; quit_on_disconnect = false
  ; root = Some "/ws"
  ; build_dir = Some "_build"
  ; trace_file = None
  }
;;

let handle_handshake ~menu ~build_dir oc id method_name =
  match method_name with
  | "initialize" ->
    let+ () =
      reply_ok
        oc
        id
        (Priv.Initialize.Response.to_response (Priv.Initialize.Response.create ()))
    in
    `Handled
  | "version_menu" ->
    let+ () =
      reply_ok
        oc
        id
        (Priv.Version_negotiation.Response.to_response
           (Priv.Version_negotiation.Response.create menu))
    in
    `Handled
  | "build_dir" ->
    let+ () =
      reply_ok oc id (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute build_dir))
    in
    `Handled
  | _ -> Lwt.return `Unhandled
;;

let serve_rpc ~menu ~build_dir (ic, oc) handle =
  let rec loop () =
    let* pkt = read_packet ic in
    match pkt with
    | None -> Lwt.return_unit
    | Some (Response _) -> loop ()
    | Some (Notification { method_; params }) ->
      let* action =
        handle oc (`Notification (Priv.Method.Name.to_string method_, params))
      in
      (match action with
       | `Continue -> loop ()
       | `Stop -> Lwt.return_unit)
    | Some (Request (id, { method_; params })) ->
      let name = Priv.Method.Name.to_string method_ in
      let* handled = handle_handshake ~menu ~build_dir oc id name in
      (match handled with
       | `Handled -> loop ()
       | `Unhandled ->
         let* action = handle oc (`Request (id, name, params)) in
         (match action with
          | `Continue -> loop ()
          | `Stop -> Lwt.return_unit))
  in
  Lwt.finalize loop (fun () -> Lwt_io.close ic)
;;

let with_unix_listener sock_path f =
  let listen_fd = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Lwt.finalize
    (fun () ->
       let* () = Lwt_unix.bind listen_fd (Unix.ADDR_UNIX sock_path) in
       Lwt_unix.listen listen_fd 4;
       f listen_fd)
    (fun () ->
       let* () = Lwt_unix.close listen_fd in
       (try Unix.unlink sock_path with
        | Unix.Unix_error _ -> ());
       Lwt.return_unit)
;;

let wait_lwd_until lwd pred =
  let changed = Lwt_condition.create () in
  let root =
    Lwd.observe ~on_invalidate:(fun _ -> Lwt_condition.broadcast changed ()) lwd
  in
  let rec loop () =
    let v = Lwd.quick_sample root in
    if pred v
    then Lwt.return v
    else
      let* () = Lwt_condition.wait changed in
      loop ()
  in
  Lwt.finalize
    (fun () -> with_timeout 3.0 "timed out waiting for lwd state" (loop ()))
    (fun () ->
       Lwd.quick_release root;
       Lwt.return_unit)
;;

let run_test_session ~state ~plain ~quit ~ping client_chan =
  Client.run_session
    ~state
    ~plain
    ~quit
    ~config:default_config
    ~ping
    ~where:(`Unix "/ws/_build/.rpc/dune")
    ~workspace_root:(Path.External.of_string "/ws")
    ~default_build_dir:(Path.External.of_string "/ws/_build")
    client_chan
;;

let%expect_test
    "run_session streams progress, diagnostics, and jobs then handles disconnect"
  =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let buf = Buffer.create 256 in
     let output = Format.formatter_of_buffer buf in
     let plain = Plain.create ~output state in
     let quit, _wakeup_quit = Lwt.wait () in
     let progress_sent = ref false in
     let diag_sent = ref false in
     let job_sent = ref false in
     let server =
       serve_rpc ~menu:full_menu ~build_dir:"/ws/_build" server_chan (fun oc -> function
         | `Notification _ -> Lwt.return `Continue
         | `Request (id, "poll/progress", _) ->
           let v =
             if not !progress_sent
             then (
               progress_sent := true;
               Some Priv.Progress.Failed)
             else None
           in
           let+ () = reply_ok oc id (Conv.to_sexp (Conv.option Priv.Progress.sexp) v) in
           `Continue
         | `Request (id, "poll/diagnostic", _) ->
           let v =
             if not !diag_sent
             then (
               diag_sent := true;
               Some [ Priv.Diagnostic.Event.Add (make_diag 1 "Session error") ])
             else None
           in
           let+ () =
             reply_ok
               oc
               id
               (Conv.to_sexp (Conv.option (Conv.list Priv.Diagnostic.Event.sexp)) v)
           in
           `Continue
         | `Request (id, "poll/running-jobs", _) ->
           let v =
             if not !job_sent
             then (
               job_sent := true;
               Some [ Priv.Job.Event.Start (make_job 1 4242 "ocamlopt -c a.ml") ])
             else None
           in
           let+ () =
             reply_ok oc id (Conv.to_sexp (Conv.option (Conv.list Priv.Job.Event.sexp)) v)
           in
           `Continue
         | `Request (_, other, _) ->
           Code_error.raise "unexpected method" [ "method", Dyn.string other ])
     in
     let* outcome, () =
       Lwt.both
         (run_test_session ~state ~plain:(Some plain) ~quit ~ping:None client_chan)
         server
     in
     Format.pp_print_flush output ();
     printfn "outcome: %s" (string_of_outcome outcome);
     printfn
       "diags=%d jobs=%d"
       (List.length (Monitor_state.current_diagnostics state))
       (Monitor_state.current_job_count state);
     printfn
       "plain has error: %b"
       (Base.String.is_substring (Buffer.contents buf) ~substring:"Session error");
     Lwt.return_unit);
  [%expect
    {|
    outcome: disconnected
    diags=1 jobs=1
    plain has error: true |}]
;;

let%expect_test "run_session returns Version_error when server omits required poll" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, _wakeup_quit = Lwt.wait () in
     let partial_menu =
       List.filter full_menu ~f:(fun (m, _) ->
         not (String.equal (Priv.Method.Name.to_string m) "poll/running-jobs"))
     in
     let server =
       serve_rpc ~menu:partial_menu ~build_dir:"/ws/_build" server_chan (fun _ _ ->
         Lwt.return `Continue)
     in
     let* outcome, () =
       Lwt.both (run_test_session ~state ~plain:None ~quit ~ping:None client_chan) server
     in
     printfn
       "version error: %b"
       (match outcome with
        | `Version_error _ -> true
        | `Disconnected -> false);
     Lwt.return_unit);
  [%expect {| version error: true |}]
;;

let serve_one_connection ~sock_path ~build_dir ~diag_msg ~keep_open ~on_served =
  with_unix_listener sock_path (fun server ->
    let* client_fd, _ = Lwt_unix.accept server in
    let diag_sent = ref false in
    let progress_sent = ref false in
    let jobs_sent = ref false in
    serve_rpc ~menu:full_menu ~build_dir (chan_of_fd client_fd) (fun oc -> function
      | `Request (id, "poll/diagnostic", _) when not !diag_sent ->
        diag_sent := true;
        let+ () =
          reply_ok
            oc
            id
            (Conv.to_sexp
               (Conv.option (Conv.list Priv.Diagnostic.Event.sexp))
               (Some [ Add (make_diag 1 diag_msg) ]))
        in
        on_served ();
        if keep_open then `Continue else `Stop
      | `Request (id, "poll/progress", _) when not !progress_sent ->
        progress_sent := true;
        let+ () =
          reply_ok
            oc
            id
            (Conv.to_sexp (Conv.option Priv.Progress.sexp) (Some Priv.Progress.Failed))
        in
        `Continue
      | `Request (id, "poll/running-jobs", _) when not !jobs_sent ->
        jobs_sent := true;
        let+ () =
          reply_ok
            oc
            id
            (Conv.to_sexp (Conv.option (Conv.list Priv.Job.Event.sexp)) (Some []))
        in
        `Continue
      | _ -> Lwt.return `Continue))
;;

let%expect_test
    "rpc_loop reconnects across server restarts and respects quit_on_disconnect"
  =
  with_temp_dir ~prefix:"dm-rpc" (fun root ->
    let build_dir = Filename.concat root "_build" in
    let rpc_dir = Filename.concat build_dir ".rpc" in
    let sock_path = Filename.concat rpc_dir "dune" in
    Unix.mkdir build_dir 0o755;
    Unix.mkdir rpc_dir 0o755;
    Lwt_main.run
      (let state = Monitor_state.create () in
       let q1, w1 = Lwt.wait () in
       let on_q1 () = wake_once q1 w1 in
       let cfg_qod =
         { default_config with quit_on_disconnect = true; root = Some root }
       in
       let* res_qod =
         Client.rpc_loop
           ~state
           ~plain:None
           ~quit:q1
           ~on_quit:on_q1
           ~config:cfg_qod
           ~retry_delay:(Time.Span.of_secs 0.01)
       in
       printfn
         "quit_on_disconnect no server: %s"
         (match res_qod with
          | Ok () -> "ok"
          | Error err -> "error=" ^ err);
       let state = Monitor_state.create () in
       let quit, wakeup_quit = Lwt.wait () in
       let on_quit () = wake_once quit wakeup_quit in
       let cfg = { default_config with root = Some root } in
       let served1, wake1 = Lwt.wait () in
       let served2, wake2 = Lwt.wait () in
       let loop_p =
         Client.rpc_loop
           ~state
           ~plain:None
           ~quit
           ~on_quit
           ~config:cfg
           ~retry_delay:(Time.Span.of_secs 0.01)
       in
       let s1 =
         serve_one_connection
           ~sock_path
           ~build_dir
           ~diag_msg:"from server 1"
           ~keep_open:false
           ~on_served:(fun () -> wake_once served1 wake1)
       in
       let* () = served1 in
       let* () = s1 in
       let diag_texts diags =
         List.map diags ~f:(fun (d : Priv.Diagnostic.t) ->
           Drawing.pp_to_plain_string ~margin:max_int d.message)
       in
       let s2 =
         serve_one_connection
           ~sock_path
           ~build_dir
           ~diag_msg:"from server 2"
           ~keep_open:true
           ~on_served:(fun () -> wake_once served2 wake2)
       in
       let* () = served2 in
       let* final_diags =
         wait_lwd_until (Monitor_state.diagnostics state) (fun diags ->
           List.exists (diag_texts diags) ~f:(String.equal "from server 2"))
       in
       on_quit ();
       let* () = s2 in
       let* res = loop_p in
       printfn
         "after reconnect: %s diags=%s"
         (match res with
          | Ok () -> "ok"
          | Error err -> "error=" ^ err)
         (String.concat ~sep:"," (diag_texts final_diags));
       Lwt.return_unit));
  [%expect
    {|
    quit_on_disconnect no server: error=RPC server not running.
    after reconnect: ok diags=from server 2 |}]
;;

let%expect_test "quit cancels a stalled RPC handshake" =
  Lwt_main.run
    (let client_chan, (server_ic, _server_oc) = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
     let* _init_pkt = read_packet server_ic in
     Lwt.wakeup_later wakeup_quit ();
     let* res = wait_or_timeout 0.3 session in
     printfn "quit cancelled handshake: %b" (Option.is_some res);
     let* () = Lwt_io.close server_ic in
     let* outcome =
       Lwt.catch
         (fun () ->
            let+ o = session in
            string_of_outcome o)
         (function
           | Priv.Response.Error.E { kind = Connection_dead; _ } ->
             Lwt.return "raised Connection_dead"
           | exn -> Lwt.fail exn)
     in
     printfn "session outcome: %s" outcome;
     Lwt.return_unit);
  [%expect
    {|
    quit cancelled handshake: true
    session outcome: disconnected |}]
;;

let%expect_test "rpc_loop retries on transient empty rpc file" =
  with_temp_dir ~prefix:"dm-where" (fun root ->
    let build_dir = Filename.concat root "_build" in
    let rpc_dir = Filename.concat build_dir ".rpc" in
    let sock_path = Filename.concat rpc_dir "dune" in
    Unix.mkdir build_dir 0o755;
    Unix.mkdir rpc_dir 0o755;
    Io.String_path.write_file_exn sock_path "";
    Lwt_main.run
      (let state = Monitor_state.create () in
       let quit, wakeup_quit = Lwt.wait () in
       let on_quit () = wake_once quit wakeup_quit in
       let cfg = { default_config with root = Some root } in
       let loop_p =
         Client.rpc_loop
           ~state
           ~plain:None
           ~quit
           ~on_quit
           ~config:cfg
           ~retry_delay:(Time.Span.of_secs 0.01)
       in
       let* res = wait_or_timeout 0.1 loop_p in
       printfn "aborted on empty rpc file: %b" (Option.is_some res);
       on_quit ();
       let* _ = loop_p in
       Lwt.return_unit));
  [%expect {| aborted on empty rpc file: false |}]
;;

let%expect_test "run_session dispatches interactive actions and updates toast" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let menu = menu_with [ "format", 2; "flush-file-watcher", 1; "shutdown", 1 ] in
     let handled = ref [] in
     let ready_p, wake_ready = Lwt.wait () in
     let done_p, wake_done = Lwt.wait () in
     let server =
       serve_rpc ~menu ~build_dir:"/ws/_build" server_chan (fun oc -> function
         | `Notification (name, _) ->
           handled := name :: !handled;
           wake_once done_p wake_done;
           Lwt.return `Stop
         | `Request (_, "poll/progress", _) ->
           wake_once ready_p wake_ready;
           Lwt.return `Continue
         | `Request (id, "format", _) ->
           handled := "format" :: !handled;
           let+ () = reply_ok oc id (Conv.to_sexp Conv.unit ()) in
           `Continue
         | `Request (id, "flush-file-watcher", _) ->
           handled := "flush-file-watcher" :: !handled;
           let+ () = reply_ok oc id (Csexp.List [ Atom "ok"; List [] ]) in
           `Continue
         | `Request _ -> Lwt.return `Continue)
     in
     let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
     let* () = ready_p in
     Monitor_state.enqueue_action state Format;
     Monitor_state.enqueue_action state Flush_file_watcher;
     Monitor_state.enqueue_action state Shutdown;
     let* () = done_p in
     let* () = Lwt_unix.sleep 0.01 in
     wake_once quit wakeup_quit;
     let* _ = session in
     let* () = server in
     let toast_msg =
       match sample_lwd (Monitor_state.toast state) with
       | None -> "none"
       | Some t -> t.message
     in
     printfn "handled: %s" (List.rev !handled |> String.concat ~sep:", ");
     printfn "last toast: %s" toast_msg;
     Lwt.return_unit);
  [%expect
    {|
    handled: format, flush-file-watcher, shutdown
    last toast: Requested Dune server shutdown. |}]
;;

let%expect_test "periodic ping updates rpc health and detects unresponsive server" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let got_unresponsive, wake_unresponsive = Lwt.wait () in
     let ping_count = ref 0 in
     let server =
       serve_rpc
         ~menu:(menu_with [ "ping", 1 ])
         ~build_dir:"/ws/_build"
         server_chan
         (fun oc -> function
           | `Request (id, "ping", _) ->
             incr ping_count;
             let* () =
               if !ping_count = 1
               then Lwt.return_unit
               else
                 (* Hold the 2nd ping until client marks server unresponsive, then reply *)
                 got_unresponsive
             in
             let+ () = reply_ok oc id (Conv.to_sexp Conv.unit ()) in
             `Continue
           | _ -> Lwt.return `Continue)
     in
     let session =
       run_test_session
         ~state
         ~plain:None
         ~quit
         ~ping:
           (Some { interval = Time.Span.of_secs 0.01; timeout = Time.Span.of_secs 0.04 })
         client_chan
     in
     let health_tag (h : Monitor_state.Rpc_health.t) =
       match h with
       | Unknown -> "unknown"
       | Healthy _ -> "healthy"
       | Unresponsive _ -> "unresponsive"
     in
     let driver =
       let* h1 =
         wait_lwd_until (Monitor_state.rpc_health state) (function
           | Healthy _ -> true
           | _ -> false)
       in
       let* h2 =
         wait_lwd_until (Monitor_state.rpc_health state) (function
           | Unresponsive _ -> true
           | _ -> false)
       in
       wake_once got_unresponsive wake_unresponsive;
       let* h3 =
         wait_lwd_until (Monitor_state.rpc_health state) (function
           | Healthy _ -> true
           | _ -> false)
       in
       wake_once quit wakeup_quit;
       Lwt.return [ health_tag h1; health_tag h2; health_tag h3 ]
     in
     let* _outcome, ((), transitions) = Lwt.both session (Lwt.both server driver) in
     printfn "transitions: %s" (String.concat ~sep:" -> " transitions);
     Lwt.return_unit);
  [%expect {| transitions: healthy -> unresponsive -> healthy |}]
;;

let%expect_test "rpc_loop switches live to a workspace instance from registry" =
  with_temp_dir ~prefix:"dm-switch" (fun base ->
    let empty_root = Filename.concat base "empty" in
    let target_root = Filename.concat base "target" in
    Unix.mkdir empty_root 0o755;
    Unix.mkdir target_root 0o755;
    let sock_path = Filename.concat base "s.sock" in
    Lwt_main.run
      (with_unix_listener sock_path (fun listen_fd ->
         let connected_p, wake_connected = Lwt.wait () in
         let server =
           let* client_fd, _ = Lwt_unix.accept listen_fd in
           serve_rpc
             ~menu:full_menu
             ~build_dir:(Filename.concat target_root "_build")
             (chan_of_fd client_fd)
             (fun _ -> function
             | `Request (_, "poll/progress", _) ->
               wake_once connected_p wake_connected;
               Lwt.return `Continue
             | _ -> Lwt.return `Continue)
         in
         let state = Monitor_state.create () in
         let quit, wakeup_quit = Lwt.wait () in
         let on_quit () = wake_once quit wakeup_quit in
         let cfg = { default_config with mode = Tui; root = Some empty_root } in
         let loop_p =
           Client.rpc_loop
             ~state
             ~plain:None
             ~quit
             ~on_quit
             ~config:cfg
             ~retry_delay:(Time.Span.of_secs 0.05)
         in
         let* () = Lwt_unix.sleep 0.02 in
         Monitor_state.request_workspace_switch
           state
           { root = Path.External.of_string target_root
           ; pid = Pid.me ()
           ; where = `Unix sock_path
           };
         let* () =
           with_timeout 3.0 "timed out waiting for switched workspace" connected_p
         in
         let switched_matches =
           match sample_lwd (Monitor_state.workspace_root state) with
           | Some r -> String.equal (Path.External.to_string r) target_root
           | None -> false
         in
         printfn "switched and connected: %b" switched_matches;
         on_quit ();
         let* _ = loop_p in
         server)));
  [%expect {| switched and connected: true |}]
;;

let%expect_test "run_session Runtest action target list" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let ready_p, wake_ready = Lwt.wait () in
     let done_p, wake_done = Lwt.wait () in
     let captured = ref None in
     let server =
       serve_rpc
         ~menu:(menu_with [ "runtest", 1 ])
         ~build_dir:"/ws/_build"
         server_chan
         (fun oc -> function
           | `Request (_, "poll/progress", _) ->
             wake_once ready_p wake_ready;
             Lwt.return `Continue
           | `Request (id, "runtest", params) ->
             captured := Some (Csexp.to_string params);
             let+ () =
               reply_ok
                 oc
                 id
                 (Conv.to_sexp
                    Priv.Build_outcome_with_diagnostics.sexp
                    Priv.Build_outcome_with_diagnostics.Success)
             in
             wake_once done_p wake_done;
             `Continue
           | _ -> Lwt.return `Continue)
     in
     let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
     let* () = ready_p in
     Monitor_state.enqueue_action state Runtest;
     let* () = done_p in
     wake_once quit wakeup_quit;
     let* _ = session in
     let* () = server in
     printfn "runtest params: %s" (Option.value !captured ~default:"none");
     Lwt.return_unit);
  [%expect {| runtest params: (1:.) |}]
;;

let%expect_test "action enqueued after reconnect is delivered in second session" =
  Lwt_main.run
    (let state = Monitor_state.create () in
     let menu = menu_with [ "format", 2 ] in
     let run_one ~on_ready ~on_format ~close_on_poll =
       let client_chan, server_chan = socketpair_chans () in
       let quit, wakeup_quit = Lwt.wait () in
       let server =
         serve_rpc ~menu ~build_dir:"/ws/_build" server_chan (fun oc -> function
           | `Request (_, "poll/progress", _) ->
             on_ready ();
             if close_on_poll
             then
               let+ () = Lwt.pause () in
               `Stop
             else Lwt.return `Continue
           | `Request (id, "format", _) ->
             on_format ();
             let+ () = reply_ok oc id (Conv.to_sexp Conv.unit ()) in
             `Continue
           | _ -> Lwt.return `Continue)
       in
       let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
       session, server, wakeup_quit, quit
     in
     let s1, srv1, _, _ =
       run_one ~on_ready:ignore ~on_format:ignore ~close_on_poll:true
     in
     let* _ = s1 in
     let* () = srv1 in
     let ready2, wake_ready2 = Lwt.wait () in
     let formatted, wake_formatted = Lwt.wait () in
     let s2, srv2, wakeup_quit2, quit2 =
       run_one
         ~on_ready:(fun () -> wake_once ready2 wake_ready2)
         ~on_format:(fun () -> wake_once formatted wake_formatted)
         ~close_on_poll:false
     in
     let* () = ready2 in
     let* () = Lwt.pause () in
     Monitor_state.enqueue_action state Format;
     let* res = wait_or_timeout 0.15 formatted in
     wake_once quit2 wakeup_quit2;
     let* _ = s2 in
     let* () = srv2 in
     printfn "action delivered in session 2: %b" (Option.is_some res);
     Lwt.return_unit);
  [%expect {| action delivered in session 2: true |}]
;;

let%expect_test "poll error tears down session cleanly" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let server =
       serve_rpc ~menu:full_menu ~build_dir:"/ws/_build" server_chan (fun oc -> function
         | `Request (id, "poll/progress", _) ->
           let err =
             Priv.Response.Error.create ~kind:Invalid_request ~message:"poll failed" ()
           in
           let+ () = write_packet oc (Priv.Packet.Response (id, Error err)) in
           `Continue
         | _ -> Lwt.return `Continue)
     in
     let session =
       Lwt.catch
         (fun () ->
            let+ outcome =
              run_test_session ~state ~plain:None ~quit ~ping:None client_chan
            in
            string_of_outcome outcome)
         (function
           | Priv.Response.Error.E _ -> Lwt.return "raised Response.Error"
           | exn -> Lwt.fail exn)
     in
     let* res = wait_or_timeout 0.15 session in
     wake_once quit wakeup_quit;
     let* final_res = session in
     let* () = server in
     printfn
       "poll error teardown: probe=%s final=%s"
       (Option.value res ~default:"hung")
       final_res;
     Lwt.return_unit);
  [%expect {| poll error teardown: probe=disconnected final=disconnected |}]
;;

let%expect_test "session teardown does not hang while a slow action is in flight" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let ready_p, wake_ready = Lwt.wait () in
     let progress_id = ref None in
     let server =
       serve_rpc
         ~menu:(menu_with [ "runtest", 1 ])
         ~build_dir:"/ws/_build"
         server_chan
         (fun oc -> function
           | `Request (id, "poll/progress", _) ->
             progress_id := Some id;
             wake_once ready_p wake_ready;
             Lwt.return `Continue
           | `Request (_, "runtest", _) ->
             (* Hold runtest indefinitely while closing progress poll *)
             let+ () =
               match !progress_id with
               | None -> Lwt.return_unit
               | Some pid ->
                 reply_ok oc pid (Conv.to_sexp (Conv.option Priv.Progress.sexp) None)
             in
             `Continue
           | _ -> Lwt.return `Continue)
     in
     let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
     let* () = ready_p in
     Monitor_state.enqueue_action state Runtest;
     let* res = wait_or_timeout 0.15 session in
     wake_once quit wakeup_quit;
     let* _ = session in
     let* () = server in
     printfn
       "teardown with in-flight action: %s"
       (if Option.is_some res then "clean" else "timed_out");
     Lwt.return_unit);
  [%expect {| teardown with in-flight action: clean |}]
;;

let%expect_test "run_session handles abort, invalid responses, and Connection_dead toast" =
  Lwt_main.run
    (let run_handshake_case ~on_init =
       let client_chan, (server_ic, server_oc) = socketpair_chans () in
       let state = Monitor_state.create () in
       let quit, wakeup_quit = Lwt.wait () in
       let server =
         let rec loop () =
           let* pkt = read_packet server_ic in
           match pkt with
           | None -> Lwt.return_unit
           | Some (Notification _) | Some (Response _) -> loop ()
           | Some (Request (id, { method_; params = _ })) ->
             (match Priv.Method.Name.to_string method_ with
              | "initialize" -> on_init server_oc id
              | _ -> loop ())
         in
         Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
       in
       let session =
         Lwt.catch
           (fun () ->
              let+ outcome =
                run_test_session ~state ~plain:None ~quit ~ping:None client_chan
              in
              string_of_outcome outcome)
           (function
             | Priv.Client.Abort (Invalid_session _) ->
               Lwt.return "raised Invalid_session"
             | Priv.Client.Abort (Server_aborted _) -> Lwt.return "raised Server_aborted"
             | Priv.Response.Error.E _ -> Lwt.return "raised Response.Error"
             | exn -> Lwt.fail exn)
       in
       let* res, () = Lwt.both session server in
       wake_once quit wakeup_quit;
       Lwt.return res
     in
     let* invalid_init =
       run_handshake_case ~on_init:(fun oc id ->
         reply_ok oc id (Csexp.List [ Csexp.Atom "bogus" ]))
     in
     let* rpc_err_init =
       run_handshake_case ~on_init:(fun oc id ->
         let err =
           Priv.Response.Error.create ~kind:Invalid_request ~message:"bad init" ()
         in
         write_packet oc (Priv.Packet.Response (id, Error err)))
     in
     (* Server sends notify/abort after handshake and closes polls *)
     let* abort_res =
       let client_chan, server_chan = socketpair_chans () in
       let state = Monitor_state.create () in
       let quit, wakeup_quit = Lwt.wait () in
       let server =
         serve_rpc
           ~menu:(menu_with [ "notify/abort", 1 ])
           ~build_dir:"/ws/_build"
           server_chan
           (fun oc -> function
             | `Request (id, "poll/progress", _) ->
               let abort_call : Priv.Call.t =
                 { method_ = Priv.Method.Name.of_string "notify/abort"
                 ; params =
                     Conv.to_sexp
                       Priv.Message.sexp
                       { payload = None; message = "server abort" }
                 }
               in
               let* () = write_packet oc (Priv.Packet.Notification abort_call) in
               let+ () =
                 reply_ok oc id (Conv.to_sexp (Conv.option Priv.Progress.sexp) None)
               in
               `Stop
             | _ -> Lwt.return `Continue)
       in
       let session =
         Lwt.catch
           (fun () ->
              let+ outcome =
                run_test_session ~state ~plain:None ~quit ~ping:None client_chan
              in
              string_of_outcome outcome)
           (function
             | Priv.Client.Abort (Server_aborted _) -> Lwt.return "raised Server_aborted"
             | exn -> Lwt.fail exn)
       in
       let* res = wait_or_timeout 0.15 session in
       wake_once quit wakeup_quit;
       let* final_res = session in
       let* () = server in
       Lwt.return
         (Printf.sprintf "probe=%s final=%s" (Option.value res ~default:"hung") final_res)
     in
     (* Action interrupted by disconnect should not flash an error toast *)
     let* toast_kind =
       let client_chan, server_chan = socketpair_chans () in
       let state = Monitor_state.create () in
       let quit, _wakeup_quit = Lwt.wait () in
       let ready_p, wake_ready = Lwt.wait () in
       let server =
         serve_rpc
           ~menu:(menu_with [ "format", 2 ])
           ~build_dir:"/ws/_build"
           server_chan
           (fun _ -> function
             | `Request (_, "poll/progress", _) ->
               wake_once ready_p wake_ready;
               Lwt.return `Continue
             | `Request (_, "format", _) -> Lwt.return `Stop
             | _ -> Lwt.return `Continue)
       in
       let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
       let* () = ready_p in
       Monitor_state.enqueue_action state Format;
       let* _ = session in
       let* () = server in
       let kind =
         match sample_lwd (Monitor_state.toast state) with
         | None -> "none"
         | Some { kind = Info; _ } -> "info"
         | Some { kind = Error; _ } -> "error"
       in
       Lwt.return kind
     in
     printfn "invalid_init: %s" invalid_init;
     printfn "rpc_err_init: %s" rpc_err_init;
     printfn "abort: %s" abort_res;
     printfn "disconnect action toast: %s" toast_kind;
     Lwt.return_unit);
  [%expect
    {|
    invalid_init: disconnected
    rpc_err_init: disconnected
    abort: probe=disconnected final=disconnected
    disconnect action toast: info |}]
;;

let%expect_test "workspace switch clears connection state and trace_path immediately" =
  with_temp_dir ~prefix:"dm-sw-stale" (fun base ->
    let root1 = Filename.concat base "ws1" in
    let root2 = Filename.concat base "ws2" in
    let build1 = Filename.concat root1 "_build" in
    let rpc1 = Filename.concat build1 ".rpc" in
    Unix.mkdir root1 0o755;
    Unix.mkdir root2 0o755;
    Unix.mkdir build1 0o755;
    Unix.mkdir rpc1 0o755;
    let sock1 = Filename.concat rpc1 "dune" in
    let sock2 = Filename.concat base "s2.sock" in
    Lwt_main.run
      (with_unix_listener sock1 (fun listen1 ->
         with_unix_listener sock2 (fun listen2 ->
           let ws1_ready, wake_ws1 = Lwt.wait () in
           let ws2_accepted, wake_ws2 = Lwt.wait () in
           let server1 =
             let* fd, _ = Lwt_unix.accept listen1 in
             serve_rpc
               ~menu:full_menu
               ~build_dir:build1
               (chan_of_fd fd)
               (fun _ -> function
               | `Request (_, "poll/progress", _) ->
                 wake_once ws1_ready wake_ws1;
                 Lwt.return `Continue
               | _ -> Lwt.return `Continue)
           in
           let server2 =
             let* fd, _ = Lwt_unix.accept listen2 in
             let ic, _oc = chan_of_fd fd in
             let* _init = read_packet ic in
             wake_once ws2_accepted wake_ws2;
             let rec drain () =
               let* pkt = read_packet ic in
               match pkt with
               | None -> Lwt.return_unit
               | Some _ -> drain ()
             in
             Lwt.finalize drain (fun () -> Lwt_io.close ic)
           in
           let state = Monitor_state.create () in
           let quit, wakeup_quit = Lwt.wait () in
           let on_quit () = wake_once quit wakeup_quit in
           let cfg = { default_config with mode = Tui; root = Some root1 } in
           let loop_p =
             Client.rpc_loop
               ~state
               ~plain:None
               ~quit
               ~on_quit
               ~config:cfg
               ~retry_delay:(Time.Span.of_secs 0.02)
           in
           let* () = ws1_ready in
           Monitor_state.request_workspace_switch
             state
             { root = Path.External.of_string root2
             ; pid = Pid.me ()
             ; where = `Unix sock2
             };
           let* () = ws2_accepted in
           let status =
             Drawing.pp_to_plain_string
               ~margin:max_int
               (Monitor_state.format_status_plain state)
           in
           let has_trace_path =
             Option.is_some (sample_lwd (Monitor_state.trace_summary state)).trace_path
           in
           printfn "status during switch: %s" status;
           printfn "has stale trace_path: %b" has_trace_path;
           on_quit ();
           let* _ = loop_p in
           let* () = server1 in
           server2))));
  [%expect
    {|
    status during switch: Waiting for RPC server...
    has stale trace_path: false |}]
;;

let%expect_test "rpc_loop handles invalid IP host in switched workspace without crashing" =
  with_temp_dir ~prefix:"dm-bad-ip" (fun root ->
    Lwt_main.run
      (let state = Monitor_state.create () in
       let quit, wakeup_quit = Lwt.wait () in
       let on_quit () = wake_once quit wakeup_quit in
       let cfg = { default_config with root = Some root } in
       Monitor_state.request_workspace_switch
         state
         { root = Path.External.of_string root
         ; pid = Pid.me ()
         ; where = `Ip (`Host "not-an-ip", `Port 1234)
         };
       let loop_p =
         Lwt.catch
           (fun () ->
              let+ res =
                Client.rpc_loop
                  ~state
                  ~plain:None
                  ~quit
                  ~on_quit
                  ~config:cfg
                  ~retry_delay:(Time.Span.of_secs 0.02)
              in
              match res with
              | Ok () -> "ok"
              | Error e -> "error:" ^ e)
           (function
             | Failure msg -> Lwt.return ("raised Failure: " ^ msg)
             | exn -> Lwt.fail exn)
       in
       let* res = wait_or_timeout 0.08 loop_p in
       on_quit ();
       let* final_res = loop_p in
       printfn "probe: %s" (Option.value res ~default:"still_waiting");
       printfn "final: %s" final_res;
       Lwt.return_unit));
  [%expect
    {|
    probe: still_waiting
    final: ok |}]
;;

let%expect_test "rpc_loop relativizes deep Unix socket paths for registry instances" =
  with_temp_dir ~prefix:"dm-deep" (fun dir ->
    let seg = String.make 30 'a' in
    let deep =
      List.fold_left [ seg; seg; seg; seg ] ~init:dir ~f:(fun acc s ->
        let next = Filename.concat acc s in
        Unix.mkdir next 0o755;
        next)
    in
    let abs_sock = Filename.concat deep "s.sock" in
    let orig_cwd = Unix.getcwd () in
    Unix.chdir deep;
    Fun.protect
      ~finally:(fun () -> Unix.chdir orig_cwd)
      (fun () ->
         Lwt_main.run
           (with_unix_listener "s.sock" (fun listen_fd ->
              let connected_p, wake_connected = Lwt.wait () in
              let accept_t =
                let* client_fd, _ = Lwt_unix.accept listen_fd in
                serve_rpc
                  ~menu:full_menu
                  ~build_dir:(Filename.concat deep "_build")
                  (chan_of_fd client_fd)
                  (fun _ -> function
                  | `Request (_, "poll/progress", _) ->
                    wake_once connected_p wake_connected;
                    Lwt.return `Continue
                  | _ -> Lwt.return `Continue)
              in
              let state = Monitor_state.create () in
              let quit, wakeup_quit = Lwt.wait () in
              let on_quit () = wake_once quit wakeup_quit in
              let cfg = { default_config with root = Some deep } in
              Monitor_state.request_workspace_switch
                state
                { root = Path.External.of_string deep
                ; pid = Pid.me ()
                ; where = `Unix abs_sock
                };
              let loop_p =
                Lwt.catch
                  (fun () ->
                     let+ res =
                       Client.rpc_loop
                         ~state
                         ~plain:None
                         ~quit
                         ~on_quit
                         ~config:cfg
                         ~retry_delay:(Time.Span.of_secs 0.02)
                     in
                     match res with
                     | Ok () -> "ok"
                     | Error e -> "error:" ^ e)
                  (function
                    | Unix.Unix_error (err, _, _) ->
                      Lwt.return ("raised Unix_error: " ^ Unix.error_message err)
                    | exn -> Lwt.fail exn)
              in
              let* outcome =
                wait_or_timeout
                  0.2
                  (Lwt.pick
                     [ Lwt.map (fun () -> "connected") (Lwt.protected connected_p)
                     ; Lwt.protected loop_p
                     ])
              in
              on_quit ();
              Lwt.cancel accept_t;
              let* _ = loop_p in
              let* () =
                Lwt.catch
                  (fun () -> accept_t)
                  (function
                    | Lwt.Canceled -> Lwt.return_unit
                    | exn -> Lwt.fail exn)
              in
              printfn "deep socket switch: %s" (Option.value outcome ~default:"timed_out");
              Lwt.return_unit))));
  [%expect {| deep socket switch: connected |}]
;;

let%expect_test "run_session queries server_info on start, refresh, and ping" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let info_calls = ref 0 in
     let info_for_call n =
       { sample_server_info with
         auto_promote = true
       ; clients =
           (if n <= 1
            then [ "monitor_cmd" ]
            else if n = 2
            then [ "monitor_cmd"; "ocamllsp" ]
            else [ "monitor_cmd"; "ocamllsp"; "extra" ])
       }
     in
     let server =
       serve_rpc
         ~menu:(menu_with [ "server_info", 1; "ping", 1 ])
         ~build_dir:"/ws/_build"
         server_chan
         (fun oc -> function
           | `Request (id, "ping", _) ->
             let+ () = reply_ok oc id (Conv.to_sexp Conv.unit ()) in
             `Continue
           | `Request (id, "server_info", _) ->
             incr info_calls;
             let payload =
               Conv.to_sexp Priv.Server_info.sexp (info_for_call !info_calls)
             in
             let+ () = reply_ok oc id payload in
             `Continue
           | _ -> Lwt.return `Continue)
     in
     let session =
       run_test_session
         ~state
         ~plain:None
         ~quit
         ~ping:
           (Some { interval = Time.Span.of_secs 0.02; timeout = Time.Span.of_secs 1.0 })
         client_chan
     in
     let wait_clients n =
       let+ info =
         wait_lwd_until (Monitor_state.server_info state) (function
           | Some (info : Priv.Server_info.t) -> List.length info.clients >= n
           | None -> false)
       in
       Option.value_exn info
     in
     let driver =
       let* info1 = wait_clients 1 in
       Monitor_state.request_server_info_refresh state;
       let* info2 = wait_clients 2 in
       let* info3 = wait_clients 3 in
       wake_once quit wakeup_quit;
       Lwt.return [ info1; info2; info3 ]
     in
     let* _outcome, ((), infos) = Lwt.both session (Lwt.both server driver) in
     List.iter infos ~f:(fun (info : Priv.Server_info.t) ->
       printfn "j=%d clients=%s" info.concurrency (String.concat ~sep:"," info.clients));
     Lwt.return_unit);
  [%expect
    {|
    j=8 clients=monitor_cmd
    j=8 clients=monitor_cmd,ocamllsp
    j=8 clients=monitor_cmd,ocamllsp,extra |}]
;;

let%expect_test "run_session queries and updates live concurrency" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let concurrency_ref = ref 4 in
     let ready, wake_ready = Lwt.wait () in
     let server =
       serve_rpc
         ~menu:(menu_with [ "get-concurrency", 1; "set-concurrency", 1 ])
         ~build_dir:"/ws/_build"
         server_chan
         (fun oc -> function
           | `Request (_, "poll/progress", _) ->
             wake_once ready wake_ready;
             Lwt.return `Continue
           | `Request (id, "get-concurrency", _) ->
             let+ () = reply_ok oc id (Conv.to_sexp Conv.int !concurrency_ref) in
             `Continue
           | `Request (id, "set-concurrency", params) ->
             let n =
               match Conv.of_sexp Conv.int params with
               | Ok n -> n
               | Error _ -> Code_error.raise "bad set-concurrency" []
             in
             concurrency_ref := n;
             let+ () = reply_ok oc id (Conv.to_sexp Conv.int n) in
             `Continue
           | _ -> Lwt.return `Continue)
     in
     let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
     let show_concurrency label =
       match Monitor_state.current_concurrency state with
       | None -> printfn "%s: none" label
       | Some concurrency ->
         let toast =
           match sample_lwd (Monitor_state.toast state) with
           | None -> "none"
           | Some t -> t.message
         in
         printfn "%s: -j=%d toast=%S" label concurrency toast
     in
     let* () = ready in
     show_concurrency "initial";
     Monitor_state.clear_toast state;
     Monitor_state.enqueue_action state (Set_concurrency 8);
     let* _ = wait_lwd_until (Monitor_state.toast state) Option.is_some in
     show_concurrency "after -j 8";
     Monitor_state.clear_toast state;
     Monitor_state.enqueue_action state (Set_concurrency 2);
     let* _ = wait_lwd_until (Monitor_state.toast state) Option.is_some in
     show_concurrency "after -j 2";
     wake_once quit wakeup_quit;
     let* _ = session in
     server);
  [%expect
    {|
    initial: -j=4 toast="none"
    after -j 8: -j=8 toast="Concurrency set to -j 8"
    after -j 2: -j=2 toast="Concurrency set to -j 2" |}]
;;

let%expect_test "older server without optional RPCs keeps session healthy" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let ready, wake_ready = Lwt.wait () in
     (* full_menu omits server_info and concurrency RPCs, simulating an older server *)
     let server =
       serve_rpc ~menu:full_menu ~build_dir:"/ws/_build" server_chan (fun _ -> function
         | `Request (_, "poll/progress", _) ->
           wake_once ready wake_ready;
           Lwt.return `Continue
         | `Request (_, "server_info", _) ->
           printfn "unexpected server_info request";
           Lwt.return `Continue
         | _ -> Lwt.return `Continue)
     in
     let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
     let driver =
       let* () = ready in
       printfn
         "server_info is_none: %b"
         (Option.is_none (sample_lwd (Monitor_state.server_info state)));
       printfn
         "concurrency none: %b"
         (Option.is_none (Monitor_state.current_concurrency state));
       Monitor_state.enqueue_action state (Set_concurrency 4);
       let* toast = wait_lwd_until (Monitor_state.toast state) Option.is_some in
       let toast_msg = Option.value_exn toast |> fun t -> t.message in
       printfn "unsupported toast: %s" toast_msg;
       wake_once quit wakeup_quit;
       Lwt.return_unit
     in
     let* outcome, ((), ()) = Lwt.both session (Lwt.both server driver) in
     printfn "outcome: %s" (string_of_outcome outcome);
     Lwt.return_unit);
  [%expect
    {|
    server_info is_none: true
    concurrency none: true
    unsupported toast: Set concurrency unsupported: remote and local have no common version for method
    outcome: disconnected |}]
;;

let%expect_test "Build_targets dispatches build RPC and updates toasts" =
  let run_build_case ~with_build_in_menu steps =
    Lwt_main.run
      (let client_chan, server_chan = socketpair_chans () in
       let state = Monitor_state.create () in
       let quit, wakeup_quit = Lwt.wait () in
       let received_targets = ref [] in
       let menu = if with_build_in_menu then menu_with [ "build", 2 ] else full_menu in
       let ready_p, wake_ready = Lwt.wait () in
       let server =
         serve_rpc ~menu ~build_dir:"/ws/_build" server_chan (fun oc -> function
           | `Request (_, "poll/progress", _) ->
             wake_once ready_p wake_ready;
             Lwt.return `Continue
           | `Request (id, "build", params) ->
             let targets =
               match Conv.of_sexp (Conv.list Conv.string) params with
               | Ok ts -> ts
               | Error _ -> Code_error.raise "invalid build params" []
             in
             received_targets := targets :: !received_targets;
             let outcome : Priv.Build_outcome_with_diagnostics.t =
               match targets with
               | "bad.exe" :: _ ->
                 let err =
                   Priv.Compound_user_error.make
                     ~main:(User_message.make [ Pp.text "broken" ])
                     ~related:[]
                 in
                 Failure [ err ]
               | "mixed.exe" :: _ ->
                 let warn =
                   Priv.Compound_user_error.make_with_severity
                     ~main:(User_message.make [ Pp.text "heads up" ])
                     ~related:[]
                     ~severity:Warning
                 in
                 let err =
                   Priv.Compound_user_error.make
                     ~main:(User_message.make [ Pp.text "broken" ])
                     ~related:[]
                 in
                 Failure [ warn; err ]
               | "warn.exe" :: _ ->
                 let warn =
                   Priv.Compound_user_error.make_with_severity
                     ~main:(User_message.make [ Pp.text "heads up" ])
                     ~related:[]
                     ~severity:Warning
                 in
                 Failure [ warn ]
               | _ -> Success
             in
             let+ () =
               reply_ok
                 oc
                 id
                 (Conv.to_sexp Priv.Build_outcome_with_diagnostics.sexp_v2 outcome)
             in
             `Continue
           | _ -> Lwt.return `Continue)
       in
       let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
       let driver =
         let* () = ready_p in
         let rec run_steps acc = function
           | [] -> Lwt.return (List.rev acc)
           | (action, pred) :: rest ->
             Monitor_state.clear_toast state;
             Monitor_state.enqueue_action state action;
             let* toast =
               wait_lwd_until (Monitor_state.toast state) (function
                 | Some t -> pred t
                 | None -> false)
             in
             run_steps (Option.value_exn toast :: acc) rest
         in
         let* observed = run_steps [] steps in
         wake_once quit wakeup_quit;
         Lwt.return observed
       in
       let* _outcome, ((), observed) = Lwt.both session (Lwt.both server driver) in
       Lwt.return (List.rev !received_targets, observed))
  in
  let is_not_building (t : Monitor_state.Toast.t) =
    not (String.starts_with ~prefix:"Building " t.message)
  in
  let fmt_toast (t : Monitor_state.Toast.t) =
    Printf.sprintf
      "%s:%s"
      (match t.kind with
       | Info -> "info"
       | Error -> "error")
      t.message
  in
  let targets, toasts =
    run_build_case
      ~with_build_in_menu:true
      [ Build_targets [ "@check"; "bin/main.exe" ], is_not_building
      ; ( Build_targets [ "@@child/probe"; "@child/probe"; "@_build/default/child/probe" ]
        , is_not_building )
      ; ( Build_targets
            [ "@semi;quote\"slash\\%{name}"; "(alias probe)"; "(file @literal)" ]
        , is_not_building )
      ; Build_targets [ "bad.exe" ], is_not_building
      ; Build_targets [ "mixed.exe" ], is_not_building
      ; Build_targets [ "warn.exe" ], is_not_building
      ]
  in
  List.iter targets ~f:(fun targets ->
    printfn "received: %s" (String.concat ~sep:" | " targets));
  List.iter toasts ~f:(fun t -> printfn "toast: %s" (fmt_toast t));
  let targets_unsup, toasts_unsup =
    run_build_case
      ~with_build_in_menu:false
      [ Build_targets [ "@check" ], is_not_building ]
  in
  printfn "unsupported received count: %d" (List.length targets_unsup);
  List.iter toasts_unsup ~f:(fun t ->
    let s = fmt_toast t in
    printfn
      "unsupported toast: %s"
      (if Base.String.is_substring s ~substring:"Build unsupported:"
       then "error:Build unsupported"
       else s));
  [%expect
    {|
    received: @check | bin/main.exe
    received: @@child/probe | @child/probe | @_build/default/child/probe
    received: @semi;quote"slash\%{name} | (alias probe) | (file @literal)
    received: bad.exe
    received: mixed.exe
    received: warn.exe
    toast: info:Build succeeded: @check bin/main.exe.
    toast: info:Build succeeded: @@child/probe @child/probe @_build/default/child/probe.
    toast: info:Build succeeded: @semi;quote"slash\%{name} (alias probe) (file @literal).
    toast: error:Build failed (1 error(s)): bad.exe.
    toast: error:Build failed (1 error(s)): mixed.exe.
    toast: error:Build failed: warn.exe.
    unsupported received count: 0
    unsupported toast: error:Build unsupported |}]
;;

let with_stalled_tcp_listener f =
  let listen_fd = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  let fillers = ref [] in
  let listener_closed = ref false in
  let close_listener () =
    if !listener_closed
    then Lwt.return_unit
    else (
      listener_closed := true;
      Lwt_unix.close listen_fd)
  in
  let close_fillers () =
    let fds = !fillers in
    fillers := [];
    Lwt_list.iter_s
      (fun fd -> Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return_unit))
      fds
  in
  Lwt.finalize
    (fun () ->
       let* () = Lwt_unix.bind listen_fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
       Lwt_unix.listen listen_fd 1;
       let port =
         match Lwt_unix.getsockname listen_fd with
         | Unix.ADDR_INET (_, port) -> port
         | Unix.ADDR_UNIX _ -> Code_error.raise "expected inet socket" []
       in
       let addr = Unix.ADDR_INET (Unix.inet_addr_loopback, port) in
       let rec fill n =
         if n >= 16
         then Code_error.raise "could not saturate TCP listen backlog" []
         else (
           let fd = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
           let connect_p = Lwt_unix.connect fd addr in
           let* res = wait_or_timeout 0.05 connect_p in
           match res with
           | Some () ->
             fillers := fd :: !fillers;
             fill (n + 1)
           | None ->
             Lwt.cancel connect_p;
             let* () = Lwt.catch (fun () -> connect_p) (fun _ -> Lwt.return_unit) in
             let* () =
               Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return_unit)
             in
             Lwt.return_unit)
       in
       let* () = fill 0 in
       f ~port ~unblock:close_listener)
    (fun () ->
       let* () = close_listener () in
       close_fillers ())
;;

let make_tcp_workspace base name port =
  let root = Filename.concat base name in
  let build_dir = Filename.concat root "_build" in
  let rpc_dir = Filename.concat build_dir ".rpc" in
  Unix.mkdir root 0o755;
  Unix.mkdir build_dir 0o755;
  Unix.mkdir rpc_dir 0o755;
  let where = `Ip (`Host "127.0.0.1", `Port port) in
  Io.String_path.write_file_exn
    (Filename.concat rpc_dir "dune")
    (Priv.Where.to_string where);
  root
;;

let%expect_test "rpc_loop quit and workspace switch during stalled connect" =
  with_temp_dir ~prefix:"dm-slow-connect" (fun base ->
    let target_root = Filename.concat base "target" in
    Unix.mkdir target_root 0o755;
    let target_sock = Filename.concat base "target.sock" in
    let run_quit_case name ~quit_on_disconnect =
      with_stalled_tcp_listener (fun ~port ~unblock ->
        let root = make_tcp_workspace base name port in
        let state = Monitor_state.create () in
        let quit, wakeup_quit = Lwt.wait () in
        let on_quit () = wake_once quit wakeup_quit in
        let cfg = { default_config with quit_on_disconnect; root = Some root } in
        let loop_p =
          Client.rpc_loop
            ~state
            ~plain:None
            ~quit
            ~on_quit
            ~config:cfg
            ~retry_delay:(Time.Span.of_secs 0.01)
        in
        let* () = Lwt_unix.sleep 0.05 in
        on_quit ();
        let* res = wait_or_timeout 0.25 loop_p in
        printfn "%s interrupted slow connect: %b" name (Option.is_some res);
        let* () = if Option.is_none res then unblock () else Lwt.return_unit in
        let* final =
          with_timeout 3.0 "timed out waiting for rpc_loop after unblock" loop_p
        in
        printfn
          "%s outcome: %s"
          name
          (match final with
           | Ok () -> "ok"
           | Error err -> "error=" ^ err);
        Lwt.return_unit)
    in
    Lwt_main.run
      (let* () = run_quit_case "quit" ~quit_on_disconnect:false in
       let* () = run_quit_case "quit_on_disconnect" ~quit_on_disconnect:true in
       with_stalled_tcp_listener (fun ~port ~unblock ->
         let switch_root = make_tcp_workspace base "switch" port in
         with_unix_listener target_sock (fun listen_fd ->
           let connected_p, wake_connected = Lwt.wait () in
           let server =
             let* client_fd, _ = Lwt_unix.accept listen_fd in
             serve_rpc
               ~menu:full_menu
               ~build_dir:(Filename.concat target_root "_build")
               (chan_of_fd client_fd)
               (fun _ -> function
               | `Request (_, "poll/progress", _) ->
                 wake_once connected_p wake_connected;
                 Lwt.return `Continue
               | _ -> Lwt.return `Continue)
           in
           let state = Monitor_state.create () in
           let quit, wakeup_quit = Lwt.wait () in
           let on_quit () = wake_once quit wakeup_quit in
           let cfg = { default_config with mode = Tui; root = Some switch_root } in
           let loop_p =
             Client.rpc_loop
               ~state
               ~plain:None
               ~quit
               ~on_quit
               ~config:cfg
               ~retry_delay:(Time.Span.of_secs 0.01)
           in
           let* () = Lwt_unix.sleep 0.05 in
           Monitor_state.request_workspace_switch
             state
             { root = Path.External.of_string target_root
             ; pid = Pid.me ()
             ; where = `Unix target_sock
             };
           let* switched = wait_or_timeout 0.25 connected_p in
           printfn "switch interrupted slow connect: %b" (Option.is_some switched);
           let* () =
             if Option.is_none switched
             then
               let* () = unblock () in
               with_timeout 3.0 "timed out waiting for switched workspace" connected_p
             else Lwt.return_unit
           in
           on_quit ();
           let* _ = loop_p in
           server))));
  [%expect
    {|
    quit interrupted slow connect: true
    quit outcome: ok
    quit_on_disconnect interrupted slow connect: true
    quit_on_disconnect outcome: ok
    switch interrupted slow connect: true |}]
;;

let%expect_test "run_session refreshes pending promotions via RPC" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let menu = menu_with [ "pending_promotions", 1; "promote", 1 ] in
     let pending =
       ref
         [ { Priv.Pending_promotion.source = "/ws/a.txt"
           ; correction = Some "/ws/_build/.promotion-staging/a.txt"
           ; kind = `File
           }
         ; { Priv.Pending_promotion.source = "/ws/b.txt"
           ; correction = Some "/ws/_build/.promotion-staging/b.txt"
           ; kind = `File
           }
         ]
     in
     let server =
       serve_rpc ~menu ~build_dir:"/ws/_build" server_chan (fun oc -> function
         | `Notification _ -> Lwt.return `Continue
         | `Request (id, "pending_promotions", _) ->
           let+ () =
             reply_ok
               oc
               id
               (Conv.to_sexp (Conv.list Priv.Pending_promotion.sexp) !pending)
           in
           `Continue
         | `Request (id, "promote", params) ->
           (match params with
            | Csexp.Atom path ->
              pending
              := List.filter !pending ~f:(fun (p : Priv.Pending_promotion.t) ->
                   not (String.equal p.source path))
            | _ -> ());
           let+ () = reply_ok oc id (Conv.to_sexp Conv.unit ()) in
           `Continue
         | `Request _ -> Lwt.return `Continue)
     in
     let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
     let format_items items =
       List.map items ~f:(fun (p : Priv.Pending_promotion.t) -> p.source)
       |> String.concat ~sep:", "
     in
     let* initial =
       wait_lwd_until (Monitor_state.pending_promotions state) (fun xs ->
         List.length xs = 2)
     in
     printfn "initial pending: %s" (format_items initial);
     Monitor_state.enqueue_action state (Promote_files [ "/ws/a.txt" ]);
     let* after_promote =
       wait_lwd_until (Monitor_state.pending_promotions state) (fun xs ->
         List.length xs = 1)
     in
     printfn "after promote one: %s" (format_items after_promote);
     let toast_msg =
       match sample_lwd (Monitor_state.toast state) with
       | None -> "none"
       | Some t -> t.message
     in
     printfn "last toast: %s" toast_msg;
     pending := [];
     Monitor_state.enqueue_action
       state
       (Refresh_pending_promotions { notify_errors = true });
     let* after_refresh =
       wait_lwd_until (Monitor_state.pending_promotions state) List.is_empty
     in
     printfn "after explicit refresh: [%s]" (format_items after_refresh);
     wake_once quit wakeup_quit;
     let* _ = session in
     let* () = server in
     Lwt.return_unit);
  [%expect
    {|
    initial pending: /ws/a.txt, /ws/b.txt
    after promote one: /ws/b.txt
    last toast: Promoted 1 file.
    after explicit refresh: [] |}]
;;

let%expect_test "run_session gracefully handles server without pending_promotions" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let ready, wake_ready = Lwt.wait () in
     let server =
       serve_rpc ~menu:full_menu ~build_dir:"/ws/_build" server_chan (fun _oc -> function
         | `Request (_, "poll/progress", _) ->
           wake_once ready wake_ready;
           Lwt.return `Continue
         | `Request _ | `Notification _ -> Lwt.return `Continue)
     in
     let session = run_test_session ~state ~plain:None ~quit ~ping:None client_chan in
     let* () = ready in
     let* () = Lwt_unix.sleep 0.02 in
     let toast_msg () =
       match sample_lwd (Monitor_state.toast state) with
       | None -> "none"
       | Some t -> t.message
     in
     printfn "toast after silent auto-refresh: %s" (toast_msg ());
     Monitor_state.enqueue_action
       state
       (Refresh_pending_promotions { notify_errors = true });
     let* _ = wait_lwd_until (Monitor_state.toast state) Option.is_some in
     printfn "toast after explicit refresh: %s" (toast_msg ());
     wake_once quit wakeup_quit;
     let* _ = session in
     let* () = server in
     Lwt.return_unit);
  [%expect
    {|
    toast after silent auto-refresh: none
    toast after explicit refresh: Pending promotions unsupported: remote and local have no common version for method
    |}]
;;

let%expect_test "run_session streams running-jobs v2 metadata and stop timing" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, _wakeup_quit = Lwt.wait () in
     let job_step = ref 0 in
     let v2_job : Priv.Job.t =
       { (make_job 7 0 "_build/default/a.cmx") with
         started_at = 20.0
       ; prog = Some "/usr/bin/ocamlopt"
       ; args = [ "-c"; "a.ml" ]
       ; dir = Some "_build/default"
       ; targets = [ "_build/default/a.cmx" ]
       ; job_slots = 2
       ; categories = [ "build" ]
       }
     in
     let server =
       serve_rpc ~menu:full_menu ~build_dir:"/ws/_build" server_chan (fun oc -> function
         | `Notification _ -> Lwt.return `Continue
         | `Request (id, "poll/progress", _) ->
           let+ () =
             reply_ok oc id (Conv.to_sexp (Conv.option Priv.Progress.sexp) None)
           in
           `Continue
         | `Request (id, "poll/diagnostic", _) ->
           let+ () =
             reply_ok
               oc
               id
               (Conv.to_sexp (Conv.option (Conv.list Priv.Diagnostic.Event.sexp)) None)
           in
           `Continue
         | `Request (id, "poll/running-jobs", _) ->
           incr job_step;
           (match !job_step with
            | 1 ->
              let+ () =
                reply_ok
                  oc
                  id
                  (Conv.to_sexp
                     (Conv.option (Conv.list Priv.Job.Event.sexp))
                     (Some
                        [ Start v2_job
                        ; Stop { id = v2_job.id; elapsed = Some 1.25; exit_code = Some 0 }
                        ]))
              in
              `Continue
            | _ ->
              let* () =
                reply_ok
                  oc
                  id
                  (Conv.to_sexp (Conv.option (Conv.list Priv.Job.Event.sexp)) None)
              in
              let+ () = Lwt_io.close oc in
              `Stop)
         | `Request (_, other, _) ->
           Code_error.raise "unexpected method" [ "method", Dyn.string other ])
     in
     let* _outcome, () =
       Lwt.both (run_test_session ~state ~plain:None ~quit ~ping:None client_chan) server
     in
     let completed = Monitor_state.current_completed_jobs state in
     List.iter
       completed
       ~f:(fun { Monitor_state.Completed_job.job; elapsed; exit_code } ->
         printfn
           "completed: pid=%d prog=%s args=%s dir=%s targets=%s slots=%d cats=%s \
            elapsed=%.2fs exit=%s"
           job.pid
           (Option.value job.prog ~default:"none")
           (String.concat ~sep:" " job.args)
           (Option.value job.dir ~default:"none")
           (String.concat ~sep:"," job.targets)
           job.job_slots
           (String.concat ~sep:"," job.categories)
           (Option.map elapsed ~f:Time.Span.to_secs |> Option.value ~default:(-1.0))
           (Option.map exit_code ~f:Int.to_string |> Option.value ~default:"none"));
     Lwt.return_unit);
  [%expect
    {| completed: pid=0 prog=/usr/bin/ocamlopt args=-c a.ml dir=_build/default targets=_build/default/a.cmx slots=2 cats=build elapsed=1.25s exit=0 |}]
;;

let%expect_test "run_session stays compatible with v1 running-jobs servers" =
  Lwt_main.run
    (let client_chan, server_chan = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, _wakeup_quit = Lwt.wait () in
     let v1_menu =
       List.map full_menu ~f:(fun (m, v) ->
         if String.equal (Priv.Method.Name.to_string m) "poll/running-jobs"
         then m, 1
         else m, v)
     in
     let job_step = ref 0 in
     let v1_payload =
       list
         [ atom "Some"
         ; list
             [ list
                 [ atom "Start"
                 ; list
                     [ list
                         [ atom "description"
                         ; list [ atom "Verbatim"; atom "legacy job" ]
                         ]
                     ; kv "id" "3"
                     ; kv "pid" "555"
                     ; kv "started_at" "12.0"
                     ]
                 ]
             ; kv "Stop" "3"
             ]
         ]
     in
     let server =
       serve_rpc ~menu:v1_menu ~build_dir:"/ws/_build" server_chan (fun oc -> function
         | `Notification _ -> Lwt.return `Continue
         | `Request (id, "poll/progress", _) ->
           let+ () =
             reply_ok oc id (Conv.to_sexp (Conv.option Priv.Progress.sexp) None)
           in
           `Continue
         | `Request (id, "poll/diagnostic", _) ->
           let+ () =
             reply_ok
               oc
               id
               (Conv.to_sexp (Conv.option (Conv.list Priv.Diagnostic.Event.sexp)) None)
           in
           `Continue
         | `Request (id, "poll/running-jobs", _) ->
           incr job_step;
           (match !job_step with
            | 1 ->
              let+ () = reply_ok oc id v1_payload in
              `Continue
            | _ ->
              let* () = reply_ok oc id (list [ atom "None"; list [] ]) in
              let+ () = Lwt_io.close oc in
              `Stop)
         | `Request (_, other, _) ->
           Code_error.raise "unexpected method" [ "method", Dyn.string other ])
     in
     let* _outcome, () =
       Lwt.both (run_test_session ~state ~plain:None ~quit ~ping:None client_chan) server
     in
     let completed = Monitor_state.current_completed_jobs state in
     List.iter
       completed
       ~f:(fun { Monitor_state.Completed_job.job; elapsed; exit_code } ->
         printfn
           "v1 completed: pid=%d desc=%s prog=%b elapsed=%b exit=%b"
           job.pid
           (Format.asprintf "%a" Pp.to_fmt job.description)
           (Option.is_some job.prog)
           (Option.is_some elapsed)
           (Option.is_some exit_code));
     Lwt.return_unit);
  [%expect
    {| v1 completed: pid=555 desc=legacy job prog=false elapsed=false exit=false |}]
;;
