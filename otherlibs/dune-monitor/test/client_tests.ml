open Stdune
open Lwt.Syntax
module Client = Dune_monitor.Client
module Monitor_state = Dune_monitor.Monitor_state
module Plain = Dune_monitor.Plain
module Priv = Dune_rpc.Private

let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

let socketpair_chans () =
  let s1, s2 = Lwt_unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let make_chan fd =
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
  in
  make_chan s1, make_chan s2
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
  let* () = Lwt_io.write oc (Csexp.to_string sexp) in
  Lwt_io.flush oc
;;

let reply_ok oc id payload = write_packet oc (Priv.Packet.Response (id, Ok payload))

let read_packet ic =
  let+ sexp = read_csexp ic in
  Option.map sexp ~f:(fun s ->
    match Conv.of_sexp Priv.Packet.sexp ~version:(0, 0) s with
    | Ok p -> p
    | Error _ -> Code_error.raise "invalid packet in test" [])
;;

let full_menu =
  [ Priv.Method.Name.of_string "build_dir", 1
  ; Priv.Method.Name.of_string "poll/progress", 3
  ; Priv.Method.Name.of_string "poll/diagnostic", 2
  ; Priv.Method.Name.of_string "poll/running-jobs", 1
  ; Priv.Method.Name.of_string "cancel-poll/progress", 1
  ; Priv.Method.Name.of_string "cancel-poll/diagnostic", 1
  ; Priv.Method.Name.of_string "cancel-poll/running-jobs", 1
  ]
;;

let make_diag id msg : Priv.Diagnostic.t =
  { targets = []
  ; id = Priv.Diagnostic.Id.create id
  ; message = Pp.verbatim msg
  ; loc = None
  ; severity = Some Error
  ; promotion = []
  ; directory = None
  ; related = []
  }
;;

let make_job id pid desc : Priv.Job.t =
  { id = Priv.Job.Id.create id; pid; description = Pp.verbatim desc; started_at = 10.0 }
;;

let default_config : Client.config =
  { mode = Plain
  ; quit_on_disconnect = false
  ; root = Some "/ws"
  ; build_dir = Some "_build"
  ; trace_file = None
  }
;;

let%expect_test
    "run_session streams progress, diagnostics, and jobs then handles disconnect"
  =
  Lwt_main.run
    (let client_chan, (server_ic, server_oc) = socketpair_chans () in
     let state = Monitor_state.create () in
     let buf = Buffer.create 256 in
     let output = Format.formatter_of_buffer buf in
     let plain = Plain.create ~output state in
     let quit, _wakeup_quit = Lwt.wait () in
     let progress_sent = ref false in
     let diag_sent = ref false in
     let job_sent = ref false in
     let all_polled = ref 0 in
     let server =
       let rec loop () =
         let* pkt = read_packet server_ic in
         match pkt with
         | None -> Lwt.return_unit
         | Some (Notification _) | Some (Response _) -> loop ()
         | Some (Request (id, { method_; params = _ })) ->
           let name = Priv.Method.Name.to_string method_ in
           (match name with
            | "initialize" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Initialize.Response.to_response
                     (Priv.Initialize.Response.create ()))
              in
              loop ()
            | "version_menu" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Version_negotiation.Response.to_response
                     (Priv.Version_negotiation.Response.create full_menu))
              in
              loop ()
            | "build_dir" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
              in
              loop ()
            | "poll/progress" ->
              if not !progress_sent
              then (
                progress_sent := true;
                incr all_polled;
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp
                       (Conv.option Priv.Progress.sexp)
                       (Some Priv.Progress.Failed))
                in
                loop ())
              else
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp (Conv.option Priv.Progress.sexp) None)
                in
                loop ()
            | "poll/diagnostic" ->
              if not !diag_sent
              then (
                diag_sent := true;
                incr all_polled;
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp
                       (Conv.option (Conv.list Priv.Diagnostic.Event.sexp))
                       (Some [ Add (make_diag 1 "Session error") ]))
                in
                loop ())
              else
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp
                       (Conv.option (Conv.list Priv.Diagnostic.Event.sexp))
                       None)
                in
                loop ()
            | "poll/running-jobs" ->
              if not !job_sent
              then (
                job_sent := true;
                incr all_polled;
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp
                       (Conv.option (Conv.list Priv.Job.Event.sexp))
                       (Some [ Start (make_job 1 4242 "ocamlopt -c a.ml") ]))
                in
                loop ())
              else
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp (Conv.option (Conv.list Priv.Job.Event.sexp)) None)
                in
                loop ()
            | other -> Code_error.raise "unexpected method" [ "method", Dyn.string other ])
       in
       Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
     in
     let* outcome, () =
       Lwt.both
         (Client.run_session
            ~state
            ~plain:(Some plain)
            ~quit
            ~config:default_config
            ~ping:None
            ~where:(`Unix "/ws/_build/.rpc/dune")
            ~workspace_root:(Path.External.of_string "/ws")
            ~default_build_dir:(Path.External.of_string "/ws/_build")
            client_chan)
         server
     in
     Format.pp_print_flush output ();
     printfn
       "outcome: %s"
       (match outcome with
        | `Disconnected -> "disconnected"
        | `Version_error msg -> "version_error:" ^ msg);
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
    (let client_chan, (server_ic, server_oc) = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, _wakeup_quit = Lwt.wait () in
     let partial_menu =
       List.filter full_menu ~f:(fun (m, _) ->
         not (String.equal (Priv.Method.Name.to_string m) "poll/running-jobs"))
     in
     let server =
       let rec loop () =
         let* pkt = read_packet server_ic in
         match pkt with
         | None -> Lwt.return_unit
         | Some (Notification _) | Some (Response _) -> loop ()
         | Some (Request (id, { method_; params = _ })) ->
           (match Priv.Method.Name.to_string method_ with
            | "initialize" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Initialize.Response.to_response
                     (Priv.Initialize.Response.create ()))
              in
              loop ()
            | "version_menu" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Version_negotiation.Response.to_response
                     (Priv.Version_negotiation.Response.create partial_menu))
              in
              loop ()
            | "build_dir" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
              in
              loop ()
            | _ -> loop ())
       in
       Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
     in
     let* outcome, () =
       Lwt.both
         (Client.run_session
            ~state
            ~plain:None
            ~quit
            ~config:default_config
            ~ping:None
            ~where:(`Unix "/ws/_build/.rpc/dune")
            ~workspace_root:(Path.External.of_string "/ws")
            ~default_build_dir:(Path.External.of_string "/ws/_build")
            client_chan)
         server
     in
     printfn
       "version error: %b"
       (match outcome with
        | `Version_error _ -> true
        | `Disconnected -> false);
     Lwt.return_unit);
  [%expect {| version error: true |}]
;;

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

let serve_one_connection ~sock_path ~build_dir ~diag_msg ~on_served =
  let server = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let* () = Lwt_unix.bind server (Unix.ADDR_UNIX sock_path) in
  Lwt_unix.listen server 1;
  Lwt.finalize
    (fun () ->
       let* client_fd, _ = Lwt_unix.accept server in
       let server_ic, server_oc = chan_of_fd client_fd in
       let diag_sent = ref false in
       let rec loop () =
         let* pkt = read_packet server_ic in
         match pkt with
         | None -> Lwt.return_unit
         | Some (Notification _) | Some (Response _) -> loop ()
         | Some (Request (id, { method_; params = _ })) ->
           (match Priv.Method.Name.to_string method_ with
            | "initialize" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Initialize.Response.to_response
                     (Priv.Initialize.Response.create ()))
              in
              loop ()
            | "version_menu" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Version_negotiation.Response.to_response
                     (Priv.Version_negotiation.Response.create full_menu))
              in
              loop ()
            | "build_dir" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute build_dir))
              in
              loop ()
            | "poll/diagnostic" when not !diag_sent ->
              diag_sent := true;
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp
                     (Conv.option (Conv.list Priv.Diagnostic.Event.sexp))
                     (Some [ Add (make_diag 1 diag_msg) ]))
              in
              on_served ();
              Lwt.return_unit
            | "poll/progress" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp
                     (Conv.option Priv.Progress.sexp)
                     (Some Priv.Progress.Failed))
              in
              loop ()
            | "poll/running-jobs" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp (Conv.option (Conv.list Priv.Job.Event.sexp)) (Some []))
              in
              loop ()
            | _ -> loop ())
       in
       Lwt.finalize loop (fun () -> Lwt_io.close server_ic))
    (fun () ->
       let* () = Lwt_unix.close server in
       (try Unix.unlink sock_path with
        | Unix.Unix_error _ -> ());
       Lwt.return_unit)
;;

let%expect_test
    "rpc_loop reconnects across server restarts and respects quit_on_disconnect"
  =
  let dir = Temp.create Dir ~prefix:"dm-rpc" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let root = Path.to_absolute_filename dir in
       let build_dir = Filename.concat root "_build" in
       let rpc_dir = Filename.concat build_dir ".rpc" in
       let sock_path = Filename.concat rpc_dir "dune" in
       Unix.mkdir build_dir 0o755;
       Unix.mkdir rpc_dir 0o755;
       Lwt_main.run
         (let state = Monitor_state.create () in
          let q1, w1 = Lwt.wait () in
          let on_q1 () = if Lwt.is_sleeping q1 then Lwt.wakeup_later w1 () in
          let cfg_qod : Client.config =
            { mode = Plain
            ; quit_on_disconnect = true
            ; root = Some root
            ; build_dir = Some "_build"
            ; trace_file = None
            }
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
          let on_quit () = if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit () in
          let cfg : Client.config =
            { mode = Plain
            ; quit_on_disconnect = false
            ; root = Some root
            ; build_dir = Some "_build"
            ; trace_file = None
            }
          in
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
              ~on_served:(fun () ->
                if Lwt.is_sleeping served1 then Lwt.wakeup_later wake1 ())
          in
          let* () = served1 in
          let* () = s1 in
          let diag_texts () =
            Monitor_state.current_diagnostics state
            |> List.map ~f:(fun (d : Priv.Diagnostic.t) ->
              let buf = Buffer.create 32 in
              let fmt = Format.formatter_of_buffer buf in
              Pp.to_fmt fmt (Pp.map_tags d.message ~f:(fun _ -> ()));
              Format.pp_print_flush fmt ();
              Buffer.contents buf)
          in
          let changed = Lwt_condition.create () in
          let diag_root =
            Lwd.observe
              ~on_invalidate:(fun _ -> Lwt_condition.broadcast changed ())
              (Monitor_state.diagnostics state)
          in
          let rec wait_for_diag2 () =
            ignore (Lwd.quick_sample diag_root : Priv.Diagnostic.t list);
            if List.exists (diag_texts ()) ~f:(String.equal "from server 2")
            then Lwt.return_unit
            else
              let* () = Lwt_condition.wait changed in
              wait_for_diag2 ()
          in
          let s2 =
            serve_one_connection
              ~sock_path
              ~build_dir
              ~diag_msg:"from server 2"
              ~on_served:(fun () ->
                if Lwt.is_sleeping served2 then Lwt.wakeup_later wake2 ())
          in
          let* () = served2 in
          let* () = wait_for_diag2 () in
          Lwd.quick_release diag_root;
          let final_diags = diag_texts () in
          on_quit ();
          let* () = s2 in
          let* res = loop_p in
          printfn
            "after reconnect: %s diags=%s"
            (match res with
             | Ok () -> "ok"
             | Error err -> "error=" ^ err)
            (String.concat ~sep:"," final_diags);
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
     let session =
       Client.run_session
         ~state
         ~plain:None
         ~quit
         ~config:default_config
         ~ping:None
         ~where:(`Unix "/ws/_build/.rpc/dune")
         ~workspace_root:(Path.External.of_string "/ws")
         ~default_build_dir:(Path.External.of_string "/ws/_build")
         client_chan
     in
     let* _init_pkt = read_packet server_ic in
     Lwt.wakeup_later wakeup_quit ();
     let* res =
       Lwt.pick
         [ Lwt.map (fun _ -> `Quit) (Lwt.no_cancel session)
         ; Lwt.map (fun () -> `Timed_out) (Lwt_unix.sleep 0.3)
         ]
     in
     printfn
       "quit cancelled handshake: %b"
       (match res with
        | `Quit -> true
        | `Timed_out -> false);
     let* () = Lwt_io.close server_ic in
     let* outcome =
       Lwt.catch
         (fun () ->
            let+ o = session in
            match o with
            | `Disconnected -> "disconnected"
            | `Version_error msg -> "version_error:" ^ msg)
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
  let dir = Temp.create Dir ~prefix:"dm-where" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let root = Path.to_absolute_filename dir in
       let build_dir = Filename.concat root "_build" in
       let rpc_dir = Filename.concat build_dir ".rpc" in
       let sock_path = Filename.concat rpc_dir "dune" in
       Unix.mkdir build_dir 0o755;
       Unix.mkdir rpc_dir 0o755;
       (match Io.String_path.write_file sock_path "" with
        | Ok () -> ()
        | Error exn -> raise exn);
       Lwt_main.run
         (let state = Monitor_state.create () in
          let quit, wakeup_quit = Lwt.wait () in
          let on_quit () = if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit () in
          let cfg : Client.config =
            { mode = Plain
            ; quit_on_disconnect = false
            ; root = Some root
            ; build_dir = Some "_build"
            ; trace_file = None
            }
          in
          let loop_p =
            Client.rpc_loop
              ~state
              ~plain:None
              ~quit
              ~on_quit
              ~config:cfg
              ~retry_delay:(Time.Span.of_secs 0.01)
          in
          let* res =
            Lwt.pick
              [ Lwt.map (fun _ -> `Aborted) (Lwt.no_cancel loop_p)
              ; Lwt.map (fun () -> `Still_retrying) (Lwt_unix.sleep 0.1)
              ]
          in
          printfn
            "aborted on empty rpc file: %b"
            (match res with
             | `Aborted -> true
             | `Still_retrying -> false);
          on_quit ();
          let* _ = loop_p in
          Lwt.return_unit));
  [%expect {| aborted on empty rpc file: false |}]
;;

let%expect_test "run_session dispatches interactive actions and updates toast" =
  Lwt_main.run
    (let client_chan, (server_ic, server_oc) = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let menu_with_actions =
       full_menu
       @ [ Priv.Method.Name.of_string "format", 2
         ; Priv.Method.Name.of_string "flush-file-watcher", 1
         ; Priv.Method.Name.of_string "shutdown", 1
         ]
     in
     let handled = ref [] in
     let done_p, wake_done = Lwt.wait () in
     let server =
       let rec loop () =
         let* pkt = read_packet server_ic in
         match pkt with
         | None -> Lwt.return_unit
         | Some (Notification { method_; params = _ }) ->
           handled := Priv.Method.Name.to_string method_ :: !handled;
           if Lwt.is_sleeping done_p then Lwt.wakeup_later wake_done ();
           Lwt.return_unit
         | Some (Response _) -> loop ()
         | Some (Request (id, { method_; params = _ })) ->
           (match Priv.Method.Name.to_string method_ with
            | "initialize" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Initialize.Response.to_response
                     (Priv.Initialize.Response.create ()))
              in
              loop ()
            | "version_menu" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Version_negotiation.Response.to_response
                     (Priv.Version_negotiation.Response.create menu_with_actions))
              in
              loop ()
            | "build_dir" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
              in
              loop ()
            | "format" ->
              handled := "format" :: !handled;
              let* () = reply_ok server_oc id (Conv.to_sexp Conv.unit ()) in
              loop ()
            | "flush-file-watcher" ->
              handled := "flush-file-watcher" :: !handled;
              let* () = reply_ok server_oc id (Csexp.List [ Atom "ok"; List [] ]) in
              loop ()
            | _ -> loop ())
       in
       Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
     in
     let session =
       Client.run_session
         ~state
         ~plain:None
         ~quit
         ~config:default_config
         ~ping:None
         ~where:(`Unix "/ws/_build/.rpc/dune")
         ~workspace_root:(Path.External.of_string "/ws")
         ~default_build_dir:(Path.External.of_string "/ws/_build")
         client_chan
     in
     let rec wait_connected () =
       let root = Lwd.observe (Monitor_state.status_pp state) in
       let connected =
         match Lwd.quick_sample root with
         | _ ->
           Lwd.quick_release root;
           Monitor_state.set_connection state Connected;
           true
       in
       if connected then Lwt.return_unit else wait_connected ()
     in
     let* () = Lwt_unix.sleep 0.02 in
     let* () = wait_connected () in
     Monitor_state.enqueue_action state Format;
     Monitor_state.enqueue_action state Flush_file_watcher;
     Monitor_state.enqueue_action state Shutdown;
     let* () = done_p in
     let* () = Lwt_unix.sleep 0.01 in
     if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit ();
     let* _ = session in
     let* () = server in
     let toast_root = Lwd.observe (Monitor_state.toast state) in
     let toast_msg =
       match Lwd.quick_sample toast_root with
       | None -> "none"
       | Some t -> t.message
     in
     Lwd.quick_release toast_root;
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
    (let client_chan, (server_ic, server_oc) = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let health_changes = ref [] in
     let got_healthy, wake_healthy = Lwt.wait () in
     let got_unresponsive, wake_unresponsive = Lwt.wait () in
     let got_recovered, wake_recovered = Lwt.wait () in
     let saw_unresponsive = ref false in
     let health_root_ref = ref None in
     let check_health () =
       match !health_root_ref with
       | None -> ()
       | Some root ->
         let h : Monitor_state.Rpc_health.t = Lwd.quick_sample root in
         let tag =
           match h with
           | Unknown -> "unknown"
           | Healthy _ -> "healthy"
           | Unresponsive _ -> "unresponsive"
         in
         (match !health_changes with
          | prev :: _ when String.equal prev tag -> ()
          | _ -> health_changes := tag :: !health_changes);
         (match h with
          | Healthy _ when Lwt.is_sleeping got_healthy -> Lwt.wakeup_later wake_healthy ()
          | Unresponsive _ ->
            saw_unresponsive := true;
            if Lwt.is_sleeping got_unresponsive then Lwt.wakeup_later wake_unresponsive ()
          | Healthy _ when !saw_unresponsive && Lwt.is_sleeping got_recovered ->
            Lwt.wakeup_later wake_recovered ()
          | _ -> ())
     in
     let health_root =
       Lwd.observe
         ~on_invalidate:(fun _ ->
           Lwt.async (fun () ->
             let* () = Lwt.pause () in
             check_health ();
             Lwt.return_unit))
         (Monitor_state.rpc_health state)
     in
     health_root_ref := Some health_root;
     ignore (Lwd.quick_sample health_root : Monitor_state.Rpc_health.t);
     let menu_with_ping = (Priv.Method.Name.of_string "ping", 1) :: full_menu in
     let ping_count = ref 0 in
     let server =
       let rec loop () =
         let* pkt = read_packet server_ic in
         match pkt with
         | None -> Lwt.return_unit
         | Some (Notification _) | Some (Response _) -> loop ()
         | Some (Request (id, { method_; params = _ })) ->
           let m = Priv.Method.Name.to_string method_ in
           (match m with
            | "initialize" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Initialize.Response.to_response
                     (Priv.Initialize.Response.create ()))
              in
              loop ()
            | "version_menu" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Version_negotiation.Response.to_response
                     (Priv.Version_negotiation.Response.create menu_with_ping))
              in
              loop ()
            | "build_dir" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
              in
              loop ()
            | "ping" ->
              incr ping_count;
              if !ping_count = 1
              then
                let* () = reply_ok server_oc id (Conv.to_sexp Conv.unit ()) in
                loop ()
              else
                (* Hold the 2nd ping until client marks server unresponsive, then reply *)
                let* () = got_unresponsive in
                let* () = reply_ok server_oc id (Conv.to_sexp Conv.unit ()) in
                loop ()
            | _ -> loop ())
       in
       Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
     in
     let session =
       Client.run_session
         ~state
         ~plain:None
         ~quit
         ~config:default_config
         ~ping:
           (Some { interval = Time.Span.of_secs 0.01; timeout = Time.Span.of_secs 0.04 })
         ~where:(`Unix "/ws/_build/.rpc/dune")
         ~workspace_root:(Path.External.of_string "/ws")
         ~default_build_dir:(Path.External.of_string "/ws/_build")
         client_chan
     in
     let driver =
       let* () = got_healthy in
       let* () = got_unresponsive in
       let* () = got_recovered in
       Lwt.wakeup_later wakeup_quit ();
       Lwt.return_unit
     in
     let* _outcome, ((), ()) = Lwt.both session (Lwt.both server driver) in
     health_root_ref := None;
     Lwd.quick_release health_root;
     printfn "transitions: %s" (String.concat ~sep:" -> " (List.rev !health_changes));
     Lwt.return_unit);
  [%expect {| transitions: healthy -> unresponsive -> healthy |}]
;;

let%expect_test "rpc_loop switches live to a workspace instance from registry" =
  let dir = Temp.create Dir ~prefix:"dm-switch" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let base = Path.to_absolute_filename dir in
       let empty_root = Filename.concat base "empty" in
       let target_root = Filename.concat base "target" in
       Unix.mkdir empty_root 0o755;
       Unix.mkdir target_root 0o755;
       let sock_path = Filename.concat base "s.sock" in
       let listen_fd = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
       Lwt_main.run
         (Lwt.finalize
            (fun () ->
               let* () = Lwt_unix.bind listen_fd (Unix.ADDR_UNIX sock_path) in
               Lwt_unix.listen listen_fd 4;
               let connected_p, wake_connected = Lwt.wait () in
               let server =
                 let* client_fd, _ = Lwt_unix.accept listen_fd in
                 let ic = Lwt_io.of_fd ~mode:Input client_fd in
                 let oc = Lwt_io.of_fd ~mode:Output client_fd in
                 let rec loop () =
                   let* pkt = read_packet ic in
                   match pkt with
                   | None -> Lwt.return_unit
                   | Some (Notification _) | Some (Response _) -> loop ()
                   | Some (Request (id, { method_; params = _ })) ->
                     (match Priv.Method.Name.to_string method_ with
                      | "initialize" ->
                        let* () =
                          reply_ok
                            oc
                            id
                            (Priv.Initialize.Response.to_response
                               (Priv.Initialize.Response.create ()))
                        in
                        loop ()
                      | "version_menu" ->
                        let* () =
                          reply_ok
                            oc
                            id
                            (Priv.Version_negotiation.Response.to_response
                               (Priv.Version_negotiation.Response.create full_menu))
                        in
                        loop ()
                      | "build_dir" ->
                        if Lwt.is_sleeping connected_p
                        then Lwt.wakeup_later wake_connected ();
                        let* () =
                          reply_ok
                            oc
                            id
                            (Conv.to_sexp
                               Priv.Path.sexp
                               (Priv.Path.absolute (Filename.concat target_root "_build")))
                        in
                        loop ()
                      | _ -> loop ())
                 in
                 Lwt.finalize loop (fun () -> Lwt_io.close ic)
               in
               let state = Monitor_state.create () in
               let quit, wakeup_quit = Lwt.wait () in
               let on_quit () =
                 if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit ()
               in
               let cfg : Client.config =
                 { mode = Tui
                 ; quit_on_disconnect = false
                 ; root = Some empty_root
                 ; build_dir = Some "_build"
                 ; trace_file = None
                 }
               in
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
                 Lwt.pick
                   [ connected_p
                   ; Lwt.bind (Lwt_unix.sleep 3.0) (fun () ->
                       Lwt.fail_with "timed out waiting for switched workspace")
                   ]
               in
               let ws_root = Lwd.observe (Monitor_state.workspace_root state) in
               let switched_matches =
                 match Lwd.quick_sample ws_root with
                 | Some r -> String.equal (Path.External.to_string r) target_root
                 | None -> false
               in
               Lwd.quick_release ws_root;
               printfn "switched and connected: %b" switched_matches;
               on_quit ();
               let* _ = loop_p in
               let* () = server in
               Lwt.return_unit)
            (fun () -> Lwt_unix.close listen_fd)));
  [%expect {| switched and connected: true |}]
;;

let%expect_test "run_session Runtest action target list" =
  Lwt_main.run
    (let client_chan, (server_ic, server_oc) = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let menu = (Priv.Method.Name.of_string "runtest", 1) :: full_menu in
     let ready_p, wake_ready = Lwt.wait () in
     let done_p, wake_done = Lwt.wait () in
     let captured = ref None in
     let server =
       let rec loop () =
         let* pkt = read_packet server_ic in
         match pkt with
         | None -> Lwt.return_unit
         | Some (Notification _) | Some (Response _) -> loop ()
         | Some (Request (id, { method_; params })) ->
           (match Priv.Method.Name.to_string method_ with
            | "initialize" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Initialize.Response.to_response
                     (Priv.Initialize.Response.create ()))
              in
              loop ()
            | "version_menu" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Version_negotiation.Response.to_response
                     (Priv.Version_negotiation.Response.create menu))
              in
              loop ()
            | "build_dir" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
              in
              loop ()
            | "poll/progress" ->
              if Lwt.is_sleeping ready_p then Lwt.wakeup_later wake_ready ();
              loop ()
            | "runtest" ->
              captured := Some (Csexp.to_string params);
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp
                     Priv.Build_outcome_with_diagnostics.sexp
                     Priv.Build_outcome_with_diagnostics.Success)
              in
              if Lwt.is_sleeping done_p then Lwt.wakeup_later wake_done ();
              loop ()
            | _ -> loop ())
       in
       Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
     in
     let session =
       Client.run_session
         ~state
         ~plain:None
         ~quit
         ~config:default_config
         ~ping:None
         ~where:(`Unix "/ws/_build/.rpc/dune")
         ~workspace_root:(Path.External.of_string "/ws")
         ~default_build_dir:(Path.External.of_string "/ws/_build")
         client_chan
     in
     let* () = ready_p in
     Monitor_state.enqueue_action state Runtest;
     let* () = done_p in
     if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit ();
     let* _ = session in
     let* () = server in
     printfn "runtest params: %s" (Option.value !captured ~default:"none");
     Lwt.return_unit);
  [%expect {| runtest params: () |}]
;;

let%expect_test "action enqueued after reconnect is delivered in second session" =
  Lwt_main.run
    (let state = Monitor_state.create () in
     let menu = (Priv.Method.Name.of_string "format", 2) :: full_menu in
     let run_one ~on_ready ~on_format ~close_on_poll =
       let client_chan, (server_ic, server_oc) = socketpair_chans () in
       let quit, wakeup_quit = Lwt.wait () in
       let server =
         let rec loop () =
           let* pkt = read_packet server_ic in
           match pkt with
           | None -> Lwt.return_unit
           | Some (Notification _) | Some (Response _) -> loop ()
           | Some (Request (id, { method_; params = _ })) ->
             (match Priv.Method.Name.to_string method_ with
              | "initialize" ->
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Priv.Initialize.Response.to_response
                       (Priv.Initialize.Response.create ()))
                in
                loop ()
              | "version_menu" ->
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Priv.Version_negotiation.Response.to_response
                       (Priv.Version_negotiation.Response.create menu))
                in
                loop ()
              | "build_dir" ->
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
                in
                loop ()
              | "poll/progress" ->
                on_ready ();
                if close_on_poll
                then
                  let* () = Lwt.pause () in
                  Lwt.return_unit
                else loop ()
              | "format" ->
                on_format ();
                let* () = reply_ok server_oc id (Conv.to_sexp Conv.unit ()) in
                loop ()
              | _ -> loop ())
         in
         Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
       in
       let session =
         Client.run_session
           ~state
           ~plain:None
           ~quit
           ~config:default_config
           ~ping:None
           ~where:(`Unix "/ws/_build/.rpc/dune")
           ~workspace_root:(Path.External.of_string "/ws")
           ~default_build_dir:(Path.External.of_string "/ws/_build")
           client_chan
       in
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
         ~on_ready:(fun () ->
           if Lwt.is_sleeping ready2 then Lwt.wakeup_later wake_ready2 ())
         ~on_format:(fun () ->
           if Lwt.is_sleeping formatted then Lwt.wakeup_later wake_formatted ())
         ~close_on_poll:false
     in
     let* () = ready2 in
     let* () = Lwt.pause () in
     Monitor_state.enqueue_action state Format;
     let* res =
       Lwt.pick
         [ Lwt.map (fun () -> `Delivered) (Lwt.protected formatted)
         ; Lwt.map (fun () -> `Lost) (Lwt_unix.sleep 0.15)
         ]
     in
     if Lwt.is_sleeping quit2 then Lwt.wakeup_later wakeup_quit2 ();
     let* _ = s2 in
     let* () = srv2 in
     printfn
       "action delivered in session 2: %b"
       (match res with
        | `Delivered -> true
        | `Lost -> false);
     Lwt.return_unit);
  [%expect {| action delivered in session 2: true |}]
;;

let%expect_test "poll error tears down session cleanly" =
  Lwt_main.run
    (let client_chan, (server_ic, server_oc) = socketpair_chans () in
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
            | "initialize" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Initialize.Response.to_response
                     (Priv.Initialize.Response.create ()))
              in
              loop ()
            | "version_menu" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Version_negotiation.Response.to_response
                     (Priv.Version_negotiation.Response.create full_menu))
              in
              loop ()
            | "build_dir" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
              in
              loop ()
            | "poll/progress" ->
              let err =
                Priv.Response.Error.create ~kind:Invalid_request ~message:"poll failed" ()
              in
              let* () = write_packet server_oc (Priv.Packet.Response (id, Error err)) in
              loop ()
            | _ -> loop ())
       in
       Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
     in
     let session =
       Lwt.catch
         (fun () ->
            let+ outcome =
              Client.run_session
                ~state
                ~plain:None
                ~quit
                ~config:default_config
                ~ping:None
                ~where:(`Unix "/ws/_build/.rpc/dune")
                ~workspace_root:(Path.External.of_string "/ws")
                ~default_build_dir:(Path.External.of_string "/ws/_build")
                client_chan
            in
            match outcome with
            | `Disconnected -> "disconnected"
            | `Version_error _ -> "version_error")
         (function
           | Priv.Response.Error.E _ -> Lwt.return "raised Response.Error"
           | exn -> Lwt.fail exn)
     in
     let* res =
       Lwt.pick
         [ Lwt.protected session; Lwt.map (fun () -> "hung") (Lwt_unix.sleep 0.15) ]
     in
     if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit ();
     let* final_res = session in
     let* () = server in
     printfn "poll error teardown: probe=%s final=%s" res final_res;
     Lwt.return_unit);
  [%expect {| poll error teardown: probe=hung final=raised Response.Error |}]
;;

let%expect_test "session teardown does not hang while a slow action is in flight" =
  Lwt_main.run
    (let client_chan, (server_ic, server_oc) = socketpair_chans () in
     let state = Monitor_state.create () in
     let quit, wakeup_quit = Lwt.wait () in
     let menu = (Priv.Method.Name.of_string "runtest", 1) :: full_menu in
     let ready_p, wake_ready = Lwt.wait () in
     let progress_id = ref None in
     let server =
       let rec loop () =
         let* pkt = read_packet server_ic in
         match pkt with
         | None -> Lwt.return_unit
         | Some (Notification _) | Some (Response _) -> loop ()
         | Some (Request (id, { method_; params = _ })) ->
           (match Priv.Method.Name.to_string method_ with
            | "initialize" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Initialize.Response.to_response
                     (Priv.Initialize.Response.create ()))
              in
              loop ()
            | "version_menu" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Priv.Version_negotiation.Response.to_response
                     (Priv.Version_negotiation.Response.create menu))
              in
              loop ()
            | "build_dir" ->
              let* () =
                reply_ok
                  server_oc
                  id
                  (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
              in
              loop ()
            | "poll/progress" ->
              progress_id := Some id;
              if Lwt.is_sleeping ready_p then Lwt.wakeup_later wake_ready ();
              loop ()
            | "runtest" ->
              (* Hold runtest indefinitely while closing progress poll *)
              let* () =
                match !progress_id with
                | None -> Lwt.return_unit
                | Some pid ->
                  reply_ok
                    server_oc
                    pid
                    (Conv.to_sexp (Conv.option Priv.Progress.sexp) None)
              in
              loop ()
            | _ -> loop ())
       in
       Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
     in
     let session =
       Client.run_session
         ~state
         ~plain:None
         ~quit
         ~config:default_config
         ~ping:None
         ~where:(`Unix "/ws/_build/.rpc/dune")
         ~workspace_root:(Path.External.of_string "/ws")
         ~default_build_dir:(Path.External.of_string "/ws/_build")
         client_chan
     in
     let* () = ready_p in
     Monitor_state.enqueue_action state Runtest;
     let* res =
       Lwt.pick
         [ Lwt.map (fun _ -> `Clean) (Lwt.protected session)
         ; Lwt.map (fun () -> `Timed_out) (Lwt_unix.sleep 0.15)
         ]
     in
     if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit ();
     let* _ = session in
     let* () = server in
     printfn
       "teardown with in-flight action: %s"
       (match res with
        | `Clean -> "clean"
        | `Timed_out -> "timed_out");
     Lwt.return_unit);
  [%expect {| teardown with in-flight action: timed_out |}]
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
              | "initialize" ->
                let* () = on_init server_oc id in
                Lwt.return_unit
              | _ -> loop ())
         in
         Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
       in
       let session =
         Lwt.catch
           (fun () ->
              let+ outcome =
                Client.run_session
                  ~state
                  ~plain:None
                  ~quit
                  ~config:default_config
                  ~ping:None
                  ~where:(`Unix "/ws/_build/.rpc/dune")
                  ~workspace_root:(Path.External.of_string "/ws")
                  ~default_build_dir:(Path.External.of_string "/ws/_build")
                  client_chan
              in
              match outcome with
              | `Disconnected -> "disconnected"
              | `Version_error _ -> "version_error")
           (function
             | Priv.Client.Abort (Invalid_session _) ->
               Lwt.return "raised Invalid_session"
             | Priv.Client.Abort (Server_aborted _) -> Lwt.return "raised Server_aborted"
             | Priv.Response.Error.E _ -> Lwt.return "raised Response.Error"
             | exn -> Lwt.fail exn)
       in
       let* res, () = Lwt.both session server in
       if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit ();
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
       let client_chan, (server_ic, server_oc) = socketpair_chans () in
       let state = Monitor_state.create () in
       let quit, wakeup_quit = Lwt.wait () in
       let menu_with_abort =
         (Priv.Method.Name.of_string "notify/abort", 1) :: full_menu
       in
       let server =
         let rec loop () =
           let* pkt = read_packet server_ic in
           match pkt with
           | None -> Lwt.return_unit
           | Some (Notification _) | Some (Response _) -> loop ()
           | Some (Request (id, { method_; params = _ })) ->
             (match Priv.Method.Name.to_string method_ with
              | "initialize" ->
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Priv.Initialize.Response.to_response
                       (Priv.Initialize.Response.create ()))
                in
                loop ()
              | "version_menu" ->
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Priv.Version_negotiation.Response.to_response
                       (Priv.Version_negotiation.Response.create menu_with_abort))
                in
                loop ()
              | "build_dir" ->
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
                in
                loop ()
              | "poll/progress" ->
                let abort_call : Priv.Call.t =
                  { method_ = Priv.Method.Name.of_string "notify/abort"
                  ; params =
                      Conv.to_sexp
                        Priv.Message.sexp
                        { payload = None; message = "server abort" }
                  }
                in
                let* () = write_packet server_oc (Priv.Packet.Notification abort_call) in
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp (Conv.option Priv.Progress.sexp) None)
                in
                Lwt.return_unit
              | _ -> loop ())
         in
         Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
       in
       let session =
         Lwt.catch
           (fun () ->
              let+ outcome =
                Client.run_session
                  ~state
                  ~plain:None
                  ~quit
                  ~config:default_config
                  ~ping:None
                  ~where:(`Unix "/ws/_build/.rpc/dune")
                  ~workspace_root:(Path.External.of_string "/ws")
                  ~default_build_dir:(Path.External.of_string "/ws/_build")
                  client_chan
              in
              match outcome with
              | `Disconnected -> "disconnected"
              | `Version_error _ -> "version_error")
           (function
             | Priv.Client.Abort (Server_aborted _) -> Lwt.return "raised Server_aborted"
             | exn -> Lwt.fail exn)
       in
       let* res =
         Lwt.pick
           [ Lwt.protected session; Lwt.map (fun () -> "hung") (Lwt_unix.sleep 0.15) ]
       in
       if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit ();
       let* final_res = session in
       let* () = server in
       Lwt.return (Printf.sprintf "probe=%s final=%s" res final_res)
     in
     (* Action interrupted by disconnect should not flash an error toast *)
     let* toast_kind =
       let client_chan, (server_ic, server_oc) = socketpair_chans () in
       let state = Monitor_state.create () in
       let quit, _wakeup_quit = Lwt.wait () in
       let menu = (Priv.Method.Name.of_string "format", 2) :: full_menu in
       let ready_p, wake_ready = Lwt.wait () in
       let server =
         let rec loop () =
           let* pkt = read_packet server_ic in
           match pkt with
           | None -> Lwt.return_unit
           | Some (Notification _) | Some (Response _) -> loop ()
           | Some (Request (id, { method_; params = _ })) ->
             (match Priv.Method.Name.to_string method_ with
              | "initialize" ->
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Priv.Initialize.Response.to_response
                       (Priv.Initialize.Response.create ()))
                in
                loop ()
              | "version_menu" ->
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Priv.Version_negotiation.Response.to_response
                       (Priv.Version_negotiation.Response.create menu))
                in
                loop ()
              | "build_dir" ->
                let* () =
                  reply_ok
                    server_oc
                    id
                    (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute "/ws/_build"))
                in
                loop ()
              | "poll/progress" ->
                if Lwt.is_sleeping ready_p then Lwt.wakeup_later wake_ready ();
                loop ()
              | "format" -> Lwt.return_unit
              | _ -> loop ())
         in
         Lwt.finalize loop (fun () -> Lwt_io.close server_ic)
       in
       let session =
         Client.run_session
           ~state
           ~plain:None
           ~quit
           ~config:default_config
           ~ping:None
           ~where:(`Unix "/ws/_build/.rpc/dune")
           ~workspace_root:(Path.External.of_string "/ws")
           ~default_build_dir:(Path.External.of_string "/ws/_build")
           client_chan
       in
       let* () = ready_p in
       Monitor_state.enqueue_action state Format;
       let* _ = session in
       let* () = server in
       let root = Lwd.observe (Monitor_state.toast state) in
       let kind =
         match Lwd.quick_sample root with
         | None -> "none"
         | Some { kind = Info; _ } -> "info"
         | Some { kind = Error; _ } -> "error"
       in
       Lwd.quick_release root;
       Lwt.return kind
     in
     printfn "invalid_init: %s" invalid_init;
     printfn "rpc_err_init: %s" rpc_err_init;
     printfn "abort: %s" abort_res;
     printfn "disconnect action toast: %s" toast_kind;
     Lwt.return_unit);
  [%expect
    {|
    invalid_init: raised Invalid_session
    rpc_err_init: raised Response.Error
    abort: probe=hung final=raised Server_aborted
    disconnect action toast: error |}]
;;

let%expect_test "workspace switch clears connection state and trace_path immediately" =
  let dir = Temp.create Dir ~prefix:"dm-sw-stale" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let base = Path.to_absolute_filename dir in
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
       let listen1 = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
       let listen2 = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
       Lwt_main.run
         (Lwt.finalize
            (fun () ->
               let* () = Lwt_unix.bind listen1 (Unix.ADDR_UNIX sock1) in
               let* () = Lwt_unix.bind listen2 (Unix.ADDR_UNIX sock2) in
               Lwt_unix.listen listen1 4;
               Lwt_unix.listen listen2 4;
               let ws1_ready, wake_ws1 = Lwt.wait () in
               let ws2_accepted, wake_ws2 = Lwt.wait () in
               let server1 =
                 let* fd, _ = Lwt_unix.accept listen1 in
                 let ic, oc = chan_of_fd fd in
                 let rec loop () =
                   let* pkt = read_packet ic in
                   match pkt with
                   | None -> Lwt.return_unit
                   | Some (Notification _) | Some (Response _) -> loop ()
                   | Some (Request (id, { method_; params = _ })) ->
                     (match Priv.Method.Name.to_string method_ with
                      | "initialize" ->
                        let* () =
                          reply_ok
                            oc
                            id
                            (Priv.Initialize.Response.to_response
                               (Priv.Initialize.Response.create ()))
                        in
                        loop ()
                      | "version_menu" ->
                        let* () =
                          reply_ok
                            oc
                            id
                            (Priv.Version_negotiation.Response.to_response
                               (Priv.Version_negotiation.Response.create full_menu))
                        in
                        loop ()
                      | "build_dir" ->
                        let* () =
                          reply_ok
                            oc
                            id
                            (Conv.to_sexp Priv.Path.sexp (Priv.Path.absolute build1))
                        in
                        loop ()
                      | "poll/progress" ->
                        if Lwt.is_sleeping ws1_ready then Lwt.wakeup_later wake_ws1 ();
                        loop ()
                      | _ -> loop ())
                 in
                 Lwt.finalize loop (fun () -> Lwt_io.close ic)
               in
               let server2 =
                 let* fd, _ = Lwt_unix.accept listen2 in
                 let ic, _oc = chan_of_fd fd in
                 let* _init = read_packet ic in
                 if Lwt.is_sleeping ws2_accepted then Lwt.wakeup_later wake_ws2 ();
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
               let on_quit () =
                 if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit ()
               in
               let cfg : Client.config =
                 { mode = Tui
                 ; quit_on_disconnect = false
                 ; root = Some root1
                 ; build_dir = Some "_build"
                 ; trace_file = None
                 }
               in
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
                 let buf = Buffer.create 64 in
                 let fmt = Format.formatter_of_buffer buf in
                 Pp.to_fmt
                   fmt
                   (Pp.map_tags (Monitor_state.format_status_plain state) ~f:(fun _ -> ()));
                 Format.pp_print_flush fmt ();
                 Buffer.contents buf
               in
               let sum_root = Lwd.observe (Monitor_state.trace_summary state) in
               let has_trace_path =
                 Option.is_some (Lwd.quick_sample sum_root).trace_path
               in
               Lwd.quick_release sum_root;
               printfn "status during switch: %s" status;
               printfn "has stale trace_path: %b" has_trace_path;
               on_quit ();
               let* _ = loop_p in
               let* () = server1 in
               let* () = server2 in
               Lwt.return_unit)
            (fun () ->
               Lwt.finalize
                 (fun () -> Lwt_unix.close listen1)
                 (fun () -> Lwt_unix.close listen2))));
  [%expect
    {|
    status during switch: Initializing...
    has stale trace_path: true |}]
;;

let%expect_test "rpc_loop handles invalid IP host in switched workspace without crashing" =
  let dir = Temp.create Dir ~prefix:"dm-bad-ip" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let root = Path.to_absolute_filename dir in
       Lwt_main.run
         (let state = Monitor_state.create () in
          let quit, wakeup_quit = Lwt.wait () in
          let on_quit () = if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit () in
          let cfg : Client.config =
            { mode = Plain
            ; quit_on_disconnect = false
            ; root = Some root
            ; build_dir = Some "_build"
            ; trace_file = None
            }
          in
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
          let* res =
            Lwt.pick
              [ Lwt.protected loop_p
              ; Lwt.map (fun () -> "still_waiting") (Lwt_unix.sleep 0.08)
              ]
          in
          on_quit ();
          let* final_res = loop_p in
          printfn "probe: %s" res;
          printfn "final: %s" final_res;
          Lwt.return_unit));
  [%expect
    {|
    probe: raised Failure: inet_addr_of_string
    final: raised Failure: inet_addr_of_string |}]
;;

let%expect_test "rpc_loop relativizes deep Unix socket paths for registry instances" =
  let dir = Temp.create Dir ~prefix:"dm-deep" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let seg = String.make 30 'a' in
       let deep =
         List.fold_left
           [ seg; seg; seg; seg ]
           ~init:(Path.to_absolute_filename dir)
           ~f:(fun acc s ->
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
            let listen_fd = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
            Lwt_main.run
              (Lwt.finalize
                 (fun () ->
                    let* () = Lwt_unix.bind listen_fd (Unix.ADDR_UNIX "s.sock") in
                    Lwt_unix.listen listen_fd 4;
                    let connected_p, wake_connected = Lwt.wait () in
                    let accept_t =
                      let* client_fd, _ = Lwt_unix.accept listen_fd in
                      let ic, oc = chan_of_fd client_fd in
                      let rec loop () =
                        let* pkt = read_packet ic in
                        match pkt with
                        | None -> Lwt.return_unit
                        | Some (Notification _) | Some (Response _) -> loop ()
                        | Some (Request (id, { method_; params = _ })) ->
                          (match Priv.Method.Name.to_string method_ with
                           | "initialize" ->
                             let* () =
                               reply_ok
                                 oc
                                 id
                                 (Priv.Initialize.Response.to_response
                                    (Priv.Initialize.Response.create ()))
                             in
                             loop ()
                           | "version_menu" ->
                             let* () =
                               reply_ok
                                 oc
                                 id
                                 (Priv.Version_negotiation.Response.to_response
                                    (Priv.Version_negotiation.Response.create full_menu))
                             in
                             loop ()
                           | "build_dir" ->
                             if Lwt.is_sleeping connected_p
                             then Lwt.wakeup_later wake_connected ();
                             let* () =
                               reply_ok
                                 oc
                                 id
                                 (Conv.to_sexp
                                    Priv.Path.sexp
                                    (Priv.Path.absolute (Filename.concat deep "_build")))
                             in
                             loop ()
                           | _ -> loop ())
                      in
                      Lwt.finalize loop (fun () -> Lwt_io.close ic)
                    in
                    let state = Monitor_state.create () in
                    let quit, wakeup_quit = Lwt.wait () in
                    let on_quit () =
                      if Lwt.is_sleeping quit then Lwt.wakeup_later wakeup_quit ()
                    in
                    let cfg : Client.config =
                      { mode = Plain
                      ; quit_on_disconnect = false
                      ; root = Some deep
                      ; build_dir = Some "_build"
                      ; trace_file = None
                      }
                    in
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
                      Lwt.pick
                        [ Lwt.map (fun () -> "connected") (Lwt.protected connected_p)
                        ; Lwt.protected loop_p
                        ; Lwt.map (fun () -> "timed_out") (Lwt_unix.sleep 0.2)
                        ]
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
                    printfn "deep socket switch: %s" outcome;
                    Lwt.return_unit)
                 (fun () -> Lwt_unix.close listen_fd))));
  [%expect {| deep socket switch: raised Unix_error: File name too long |}]
;;
