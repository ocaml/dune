open Stdune
open Fiber.O
module Dune_rpc = Dune_rpc.Private
open Dune_rpc
open Rpc.Server
open Common

let print pp = Format.printf "%a@." Pp.to_fmt pp
let print_dyn dyn = print (Dyn.pp dyn)
let decl = simple_request ~method_:(Method.Name.of_string "double") Conv.unit Conv.unit
let witness = Decl.Request.witness decl

let server_request_decl =
  simple_request ~method_:(Method.Name.of_string "server-request") Conv.unit Conv.unit
;;

let () = Printexc.record_backtrace false

type callback =
  | Print
  | Fail

let dyn_of_callback =
  let open Dyn in
  function
  | Print -> variant "Print" []
  | Fail -> variant "Fail" []
;;

type callbacks =
  { on_init : callback
  ; on_terminate : callback
  ; on_upgrade : callback
  }

let dyn_of_callback { on_init; on_terminate; on_upgrade } =
  Dyn.record
    [ "on_init", dyn_of_callback on_init
    ; "on_terminate", dyn_of_callback on_terminate
    ; "on_upgrade", dyn_of_callback on_upgrade
    ]
;;

let handler { on_init; on_terminate; on_upgrade } =
  let f name what =
    printfn "server: %s" name;
    match what with
    | Print -> Fiber.return ()
    | Fail -> raise Dune_util.Report_error.Already_reported
  in
  let on_init _ _ = f "init" on_init in
  let on_terminate _ = f "terminate" on_terminate in
  let on_upgrade _ _ = f "upgrade" on_upgrade in
  Handler.create ~on_terminate ~on_init ~on_upgrade ~version:(1, 1) ()
;;

let test callback =
  let handler =
    let rpc = handler callback in
    let () =
      let cb _ () = failwith "never works" in
      Handler.implement_request rpc decl cb
    in
    rpc
  in
  let client client =
    printfn "client: sending request";
    let+ resp = request_exn client witness () in
    match resp with
    | Error error -> print_dyn @@ Response.Error.to_dyn error
    | Ok _ -> assert false
  in
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  test ~init ~client ~handler ~private_menu:[ Request decl ] ()
;;

let%expect_test "termination is always called" =
  let kind = [ Print; Fail ] in
  let callbacks =
    List.concat_map kind ~f:(fun on_init ->
      List.concat_map kind ~f:(fun on_terminate ->
        List.concat_map kind ~f:(fun on_upgrade ->
          [ { on_init; on_terminate; on_upgrade } ])))
  in
  List.iter callbacks ~f:(fun callback ->
    dyn_of_callback callback |> print_dyn;
    (try test callback with
     | exn ->
       let exn = Exn_with_backtrace.capture exn in
       Format.printf "%a@.@." Exn_with_backtrace.pp_uncaught exn);
    print_endline "---------------");
  [%expect
    {|
    { on_init = Print; on_terminate = Print; on_upgrade = Print }
    server: init
    server: upgrade
    client: sending request
    { payload =
        Some [ [ [ "exn"; "Failure(\"never works\")" ]; [ "backtrace"; "" ] ] ]
    ; message = "server error"
    ; kind = Code_error
    }
    server: terminate
    server: finished.
    ---------------
    { on_init = Print; on_terminate = Print; on_upgrade = Fail }
    server: init
    server: upgrade
    server: terminate
    server: finished.
    /-----------------------------------------------------------------------
    | Internal error: Uncaught exception.
    | Response.E
    |   { payload = None
    |   ; message = "connection terminated before session started"
    |   ; kind = Connection_dead
    |   }
    \-----------------------------------------------------------------------


    ---------------
    { on_init = Print; on_terminate = Fail; on_upgrade = Print }
    server: init
    server: upgrade
    client: sending request
    { payload =
        Some [ [ [ "exn"; "Failure(\"never works\")" ]; [ "backtrace"; "" ] ] ]
    ; message = "server error"
    ; kind = Code_error
    }
    server: terminate
    server: finished.
    ---------------
    { on_init = Print; on_terminate = Fail; on_upgrade = Fail }
    server: init
    server: upgrade
    server: terminate
    server: finished.
    /-----------------------------------------------------------------------
    | Internal error: Uncaught exception.
    | Response.E
    |   { payload = None
    |   ; message = "connection terminated before session started"
    |   ; kind = Connection_dead
    |   }
    \-----------------------------------------------------------------------


    ---------------
    { on_init = Fail; on_terminate = Print; on_upgrade = Print }
    server: init
    server: terminate
    server: finished.
    /-----------------------------------------------------------------------
    | Internal error: Uncaught exception.
    | Response.E
    |   { payload = Some [ [ "id"; [ "initialize" ] ] ]
    |   ; message =
    |       "Connection terminated. This request will never receive a response."
    |   ; kind = Connection_dead
    |   }
    \-----------------------------------------------------------------------


    ---------------
    { on_init = Fail; on_terminate = Print; on_upgrade = Fail }
    server: init
    server: terminate
    server: finished.
    /-----------------------------------------------------------------------
    | Internal error: Uncaught exception.
    | Response.E
    |   { payload = Some [ [ "id"; [ "initialize" ] ] ]
    |   ; message =
    |       "Connection terminated. This request will never receive a response."
    |   ; kind = Connection_dead
    |   }
    \-----------------------------------------------------------------------


    ---------------
    { on_init = Fail; on_terminate = Fail; on_upgrade = Print }
    server: init
    server: terminate
    server: finished.
    /-----------------------------------------------------------------------
    | Internal error: Uncaught exception.
    | Response.E
    |   { payload = Some [ [ "id"; [ "initialize" ] ] ]
    |   ; message =
    |       "Connection terminated. This request will never receive a response."
    |   ; kind = Connection_dead
    |   }
    \-----------------------------------------------------------------------


    ---------------
    { on_init = Fail; on_terminate = Fail; on_upgrade = Fail }
    server: init
    server: terminate
    server: finished.
    /-----------------------------------------------------------------------
    | Internal error: Uncaught exception.
    | Response.E
    |   { payload = Some [ [ "id"; [ "initialize" ] ] ]
    |   ; message =
    |       "Connection terminated. This request will never receive a response."
    |   ; kind = Connection_dead
    |   }
    \-----------------------------------------------------------------------


    ---------------
    |}]
;;

let%expect_test "server-side pending request fails on client disconnect" =
  let module Client = struct
    include
      Dune_rpc.Client.Make
        (Rpc.Private.Fiber)
        (struct
          include Chan

          let write t packets =
            write t packets
            >>| function
            | Ok () -> ()
            | Error `Closed ->
              (* Keep this test focused on the server-side pending request path.
                 The default test client raises [Already_reported] here instead. *)
              ()
          ;;
        end)
  end
  in
  let upgraded_session = Fiber.Ivar.create () in
  let client_request_started = Fiber.Ivar.create () in
  let release_client_request = Fiber.Ivar.create () in
  let handler =
    let on_upgrade session _menu = Fiber.Ivar.fill upgraded_session session in
    let rpc = Handler.create ~on_init ~on_upgrade ~version:(1, 1) () in
    let () = Handler.declare_request rpc server_request_decl in
    rpc
  in
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let run =
    let client_chan, sessions = setup_direct_client_server () in
    let client () =
      let private_menu =
        [ Client.Handle_request
            ( server_request_decl
            , fun () ->
                let* () = Fiber.Ivar.fill client_request_started () in
                Fiber.Ivar.read release_client_request )
        ]
      in
      Client.connect_with_menu client_chan init ~private_menu ~f:(fun _client ->
        let* () = Fiber.Ivar.read client_request_started in
        let* () =
          printfn "client: closing channel";
          Chan.close client_chan
        in
        Fiber.Ivar.fill release_client_request ())
    in
    let requester () =
      let* session = Fiber.Ivar.read upgraded_session in
      let id = Id.make (Atom "server-request") in
      let* result =
        Fiber.collect_errors (fun () ->
          Session.request session (Decl.Request.witness server_request_decl) id ())
      in
      match result with
      | Ok () -> Code_error.raise "server request unexpectedly completed" []
      | Error exns ->
        printfn "server: request failed";
        print_dyn (Dyn.list Exn_with_backtrace.to_dyn exns);
        Fiber.return ()
    in
    let server () =
      let+ () = Drpc.Server.serve sessions (Rpc.Server.make handler) in
      printfn "server: finished."
    in
    Fiber.parallel_iter [ client; requester; server ] ~f:(fun f -> f ())
  in
  Scheduler.run (Scheduler.create ()) run;
  [%expect
    {|
    client: closing channel
    server: finished.
    server: request failed
    [ { exn =
          "Response.E\n\
          \  { payload = Some [ [ \"id\"; \"server-request\" ] ]\n\
          \  ; message =\n\
          \      \"Connection terminated. This request will never receive a response.\"\n\
          \  ; kind = Connection_dead\n\
          \  }"
      ; backtrace = ""
      }
    ]
    |}]
;;

let%expect_test "server-side pending request keeps a response read before close" =
  let server_request_id = Id.make (Atom "server-request") in
  let upgraded_session = Fiber.Ivar.create () in
  let response_written = Fiber.Ivar.create () in
  let module Client = struct
    include
      Dune_rpc.Client.Make
        (Rpc.Private.Fiber)
        (struct
          include Chan

          let is_server_request_response sexp =
            match Conv.of_sexp ~version:(1, 1) Packet.sexp sexp with
            | Ok (Response (id, _)) -> Id.equal id server_request_id
            | Ok _ | Error _ -> false
          ;;

          let write t packets =
            let close_after_write = List.exists packets ~f:is_server_request_response in
            let* () =
              Chan.write t packets
              >>| function
              | Ok () -> ()
              | Error `Closed -> ()
            in
            if close_after_write
            then (
              printfn "client: closing channel";
              let* () = Chan.close t in
              Fiber.Ivar.fill response_written ())
            else Fiber.return ()
          ;;
        end)
  end
  in
  let handler =
    let on_upgrade session _menu = Fiber.Ivar.fill upgraded_session session in
    let rpc = Handler.create ~on_init ~on_upgrade ~version:(1, 1) () in
    let () = Handler.declare_request rpc server_request_decl in
    rpc
  in
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let run =
    let client_chan, sessions = setup_direct_client_server () in
    let client () =
      let private_menu =
        [ Client.Handle_request (server_request_decl, fun () -> Fiber.return ()) ]
      in
      Client.connect_with_menu client_chan init ~private_menu ~f:(fun _client ->
        Fiber.Ivar.read response_written)
    in
    let requester () =
      let* session = Fiber.Ivar.read upgraded_session in
      let* result =
        Fiber.collect_errors (fun () ->
          Session.request
            session
            (Decl.Request.witness server_request_decl)
            server_request_id
            ())
      in
      match result with
      | Ok () ->
        printfn "server: request completed";
        Fiber.return ()
      | Error exns ->
        printfn "server: request failed";
        print_dyn (Dyn.list Exn_with_backtrace.to_dyn exns);
        Fiber.return ()
    in
    let server () =
      let+ () = Drpc.Server.serve sessions (Rpc.Server.make handler) in
      printfn "server: finished."
    in
    Fiber.parallel_iter [ client; requester; server ] ~f:(fun f -> f ())
  in
  Scheduler.run (Scheduler.create ()) run;
  [%expect
    {|
    client: closing channel
    server: request completed
    server: finished.
    |}]
;;

let%expect_test "client-side reply write raises on disconnect" =
  let upgraded_session = Fiber.Ivar.create () in
  let client_request_started = Fiber.Ivar.create () in
  let release_client_request = Fiber.Ivar.create () in
  let handler =
    let on_upgrade session _menu = Fiber.Ivar.fill upgraded_session session in
    let rpc = Handler.create ~on_init ~on_upgrade ~version:(1, 1) () in
    let () = Handler.declare_request rpc server_request_decl in
    rpc
  in
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let run =
    let client_chan, sessions = setup_direct_client_server () in
    let client () =
      let private_menu =
        [ Drpc.Client.Handle_request
            ( server_request_decl
            , fun () ->
                let* () = Fiber.Ivar.fill client_request_started () in
                Fiber.Ivar.read release_client_request )
        ]
      in
      Drpc.Client.connect_with_menu client_chan init ~private_menu ~f:(fun _client ->
        let* () = Fiber.Ivar.read client_request_started in
        let* () =
          printfn "client: closing channel";
          Chan.close client_chan
        in
        let* () = Fiber.Ivar.fill release_client_request () in
        Fiber.return ())
    in
    let requester () =
      let* session = Fiber.Ivar.read upgraded_session in
      let id = Id.make (Atom "server-request") in
      let* result =
        Fiber.collect_errors (fun () ->
          Session.request session (Decl.Request.witness server_request_decl) id ())
      in
      match result with
      | Ok () -> Code_error.raise "server request unexpectedly completed" []
      | Error exns ->
        printfn "server: request failed";
        print_dyn (Dyn.list Exn_with_backtrace.to_dyn exns);
        Fiber.return ()
    in
    let server () =
      let+ () = Drpc.Server.serve sessions (Rpc.Server.make handler) in
      printfn "server: finished."
    in
    Fiber.parallel_iter [ client; requester; server ] ~f:(fun f -> f ())
  in
  Scheduler.run (Scheduler.create ()) run;
  [%expect
    {|
    client: closing channel
    server: finished.
    server: request failed
    [ { exn =
          "Response.E\n\
          \  { payload = Some [ [ \"id\"; \"server-request\" ] ]\n\
          \  ; message =\n\
          \      \"Connection terminated. This request will never receive a response.\"\n\
          \  ; kind = Connection_dead\n\
          \  }"
      ; backtrace = ""
      }
    ]
    |}]
;;

let%expect_test "client-side request write raises after close" =
  let handler =
    let rpc = Handler.create ~on_init ~version:(1, 1) () in
    let () = Handler.implement_request rpc decl (fun _ () -> Fiber.return ()) in
    rpc
  in
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let run =
    let client_chan, sessions = setup_direct_client_server () in
    let client () =
      Drpc.Client.connect_with_menu
        client_chan
        init
        ~private_menu:[ Request decl ]
        ~f:(fun client ->
          let* () =
            printfn "client: closing channel";
            Chan.close client_chan
          in
          printfn "client: sending request";
          request_exn client witness ()
          >>| function
          | Error error -> print_dyn @@ Response.Error.to_dyn error
          | Ok _ -> assert false)
    in
    let server () =
      let+ () = Drpc.Server.serve sessions (Rpc.Server.make handler) in
      printfn "server: finished."
    in
    Fiber.parallel_iter [ client; server ] ~f:(fun f -> f ())
  in
  Scheduler.run (Scheduler.create ()) run;
  [%expect.unreachable]
[@@expect.uncaught_exn
  {|
  (Dune_util__Report_error.Already_reported)
  Trailing output
  ---------------
  client: closing channel
  client: sending request
  |}]
;;

let%expect_test "buffered packet read after session close" =
  let handler =
    let rpc = Handler.create ~on_init ~version:(1, 1) () in
    Handler.implement_request rpc decl (fun _ () ->
      printfn "server: handling request";
      Fiber.return ());
    rpc
  in
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let run =
    let client_chan, sessions = setup_direct_client_server () in
    let client () =
      let module Client =
        Dune_rpc.Client.Make
          (Rpc.Private.Fiber)
          (struct
            include Chan

            let write t packets =
              write t packets
              >>| function
              | Ok () -> ()
              | Error `Closed -> ()
            ;;
          end)
      in
      Client.connect_with_menu
        client_chan
        init
        ~private_menu:[ Request decl ]
        ~f:(fun _client ->
          let unexpected_resp =
            Packet.Response (Id.make (Atom "unknown"), Ok (Sexp.Atom "unexpected"))
            |> Conv.to_sexp Packet.sexp
          in
          let req_pkt =
            Packet.Request
              ( Id.make (Atom "r1")
              , { Call.method_ = Method.Name.of_string "double"; params = Sexp.List [] }
              )
            |> Conv.to_sexp Packet.sexp
          in
          let* (_ : (unit, [ `Closed ]) result) =
            Chan.write client_chan [ unexpected_resp; req_pkt ]
          in
          Chan.close client_chan)
    in
    let server () =
      let+ () = Drpc.Server.serve sessions (Rpc.Server.make handler) in
      printfn "server: finished."
    in
    Fiber.parallel_iter [ client; server ] ~f:(fun f -> f ())
  in
  Scheduler.run (Scheduler.create ()) run;
  [%expect {| server: finished. |}]
;;

module Mock_chan = struct
  type t =
    { mutable reads : (unit -> Sexp.t option Fiber.t) list
    ; on_write : Sexp.t list -> unit Fiber.t
    ; mutable closed : bool
    ; closed_ivar : unit Fiber.Ivar.t
    }

  let create ~reads ~on_write =
    { reads; on_write; closed = false; closed_ivar = Fiber.Ivar.create () }
  ;;

  let read t =
    match t.reads with
    | [] ->
      let+ () = Fiber.Ivar.read t.closed_ivar in
      None
    | f :: rest ->
      t.reads <- rest;
      f ()
  ;;

  let write t packets = t.on_write packets

  let close t =
    if t.closed
    then Fiber.return ()
    else (
      t.closed <- true;
      Fiber.Ivar.fill t.closed_ivar ())
  ;;
end

module Mock_client = Dune_rpc.Client.Make (Rpc.Private.Fiber) (Mock_chan)

let%expect_test "connect_with_menu closes channel on handshake failure" =
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let init_written = Fiber.Ivar.create () in
  let err = Response.Error.create ~kind:Invalid_request ~message:"bad init" () in
  let bad_init_resp =
    Conv.to_sexp
      Packet.sexp
      (Packet.Response (Id.make (List [ Atom "initialize" ]), Error err))
  in
  let chan =
    Mock_chan.create
      ~reads:
        [ (fun () ->
            let+ () = Fiber.Ivar.read init_written in
            Some bad_init_resp)
        ]
      ~on_write:(fun _ -> Fiber.Ivar.fill init_written ())
  in
  let outcome =
    try
      Scheduler.run
        (Scheduler.create ())
        (Mock_client.connect_with_menu chan init ~private_menu:[] ~f:(fun _ ->
           Fiber.return ()));
      "ok"
    with
    | Response.Error.E e -> e.message
    | exn -> Printexc.to_string exn
  in
  printfn "closed=%b outcome=%s" chan.closed outcome;
  [%expect {| closed=true outcome=bad init |}]
;;

let%expect_test "connect_with_menu closes channel on preemptive abort" =
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let init_written = Fiber.Ivar.create () in
  let abort_pkt =
    let params =
      Conv.to_sexp Message.sexp { Message.payload = None; message = "server abort" }
    in
    let call = { Call.method_ = Procedures.Server_side.abort.decl.method_; params } in
    Conv.to_sexp Packet.sexp (Packet.Notification call)
  in
  let chan =
    Mock_chan.create
      ~reads:
        [ (fun () ->
            let+ () = Fiber.Ivar.read init_written in
            Some abort_pkt)
        ]
      ~on_write:(fun _ -> Fiber.Ivar.fill init_written ())
  in
  let outcome =
    try
      Scheduler.run
        (Scheduler.create ())
        (Mock_client.connect_with_menu chan init ~private_menu:[] ~f:(fun _ ->
           Fiber.return ()));
      "ok"
    with
    | Dune_rpc.Client.Abort (Server_aborted { message; _ }) -> "aborted: " ^ message
    | exn -> Printexc.to_string exn
  in
  printfn "closed=%b outcome=%s" chan.closed outcome;
  [%expect {| closed=true outcome=aborted: server abort |}]
;;

let%expect_test "connect_with_menu closes channel when Chan.read raises" =
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let init_written = Fiber.Ivar.create () in
  let chan =
    Mock_chan.create
      ~reads:
        [ (fun () ->
            let* () = Fiber.Ivar.read init_written in
            failwith "read boom")
        ]
      ~on_write:(fun _ -> Fiber.Ivar.fill init_written ())
  in
  let outcome =
    try
      Scheduler.run
        (Scheduler.create ())
        (Mock_client.connect_with_menu chan init ~private_menu:[] ~f:(fun _ ->
           Fiber.return ()));
      "ok"
    with
    | exn -> Printexc.to_string exn
  in
  printfn "closed=%b outcome=%s" chan.closed outcome;
  [%expect {| closed=true outcome=Failure("read boom") |}]
;;

let%expect_test "on_terminate raising after on_upgrade failure does not kill server" =
  let client1_id = Id.make (Atom "client-1") in
  let client2_id = Id.make (Atom "client-2") in
  let client1_done = Fiber.Ivar.create () in
  let handler =
    let on_upgrade session _menu =
      let id = Initialize.Request.id (Session.initialize session) in
      if Id.equal id client1_id
      then (
        printfn "server: upgrade client-1";
        raise Dune_util.Report_error.Already_reported)
      else (
        printfn "server: upgrade client-2";
        Fiber.return ())
    in
    let on_terminate session =
      let id = Initialize.Request.id (Session.Stage1.initialize session) in
      if Id.equal id client1_id
      then (
        printfn "server: terminate client-1";
        raise Dune_util.Report_error.Already_reported)
      else (
        printfn "server: terminate client-2";
        Fiber.return ())
    in
    let rpc = Handler.create ~on_init ~on_upgrade ~on_terminate ~version:(1, 1) () in
    Handler.implement_request rpc decl (fun _ () ->
      printfn "server: handled client-2 request";
      Fiber.return ());
    rpc
  in
  let make_init id =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id
    }
  in
  let run =
    let client1_chan, server1_chan = Chan.create_pair () in
    let client2_chan, server2_chan = Chan.create_pair () in
    let sessions = Fiber.Stream.In.of_list [ server1_chan; server2_chan ] in
    let client1 () =
      let* (_ : (unit, Exn_with_backtrace.t list) result) =
        Fiber.collect_errors (fun () ->
          Drpc.Client.connect_with_menu
            client1_chan
            (make_init client1_id)
            ~private_menu:[ Request decl ]
            ~f:(fun _ -> Chan.close client1_chan))
      in
      Fiber.Ivar.fill client1_done ()
    in
    let client2 () =
      let* () = Fiber.Ivar.read client1_done in
      Drpc.Client.connect_with_menu
        client2_chan
        (make_init client2_id)
        ~private_menu:[ Request decl ]
        ~f:(fun client ->
          let* resp = request_exn client witness () in
          (match resp with
           | Ok () -> printfn "client-2: request ok"
           | Error error -> print_dyn @@ Response.Error.to_dyn error);
          Chan.close client2_chan)
    in
    let server () =
      let+ () = Drpc.Server.serve sessions (Rpc.Server.make handler) in
      printfn "server: finished."
    in
    Fiber.parallel_iter [ client1; client2; server ] ~f:(fun f -> f ())
  in
  (try Scheduler.run (Scheduler.create ()) run with
   | exn ->
     let exn = Exn_with_backtrace.capture exn in
     Format.printf "%a@.@." Exn_with_backtrace.pp_uncaught exn);
  [%expect
    {|
    server: upgrade client-1
    server: terminate client-1
    server: upgrade client-2
    server: handled client-2 request
    client-2: request ok
    server: terminate client-2
    server: finished.
    |}]
;;

let%expect_test "Lifecycle.run stops server when run_server raises" =
  let addr = Unix.ADDR_INET (Unix.inet_addr_loopback, 0) in
  let server =
    match Rpc.Csexp_rpc.Server.create [ addr ] ~backlog:10 with
    | Ok server -> server
    | Error `Already_in_use -> Code_error.raise "unexpected Already_in_use" []
  in
  let where : Dune_rpc.Where.t = `Ip (`Host "127.0.0.1", `Port 0) in
  let lifecycle = Rpc.Server.Lifecycle.create ~root:"." ~where ~registry:`Skip ~server in
  let handler = Rpc.Server.make (Handler.create ~on_init ~version:(1, 1) ()) in
  let config =
    { Dune_scheduler.Scheduler.Config.concurrency = 1
    ; print_ctrl_c_warning = false
    ; watch_exclusions = []
    }
  in
  Dune_scheduler.Scheduler.Run.go config (fun () ->
    let* (_sessions : Rpc.Csexp_rpc.Session.t Fiber.Stream.In.t) =
      Rpc.Csexp_rpc.Server.serve server
    in
    let* res =
      Fiber.collect_errors (fun () -> Rpc.Server.Lifecycle.run lifecycle handler)
    in
    printfn "run raised: %b" (Result.is_error res);
    let stopped =
      match Rpc.Csexp_rpc.Server.listening_address server with
      | _ -> false
      | exception Code_error.E _ -> true
    in
    printfn "server stopped: %b" stopped;
    if stopped then Fiber.return () else Rpc.Csexp_rpc.Server.stop server);
  [%expect
    {|
    Uncaught RPC Error
    ("already running", {})
    backtrace:

    run raised: true
    server stopped: true
    |}]
;;

let%expect_test "buffered log followed by abort after version menu does not deadlock" =
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let init_resp =
    Conv.to_sexp
      Packet.sexp
      (Packet.Response
         ( Id.make (List [ Atom "initialize" ])
         , Ok (Initialize.Response.to_response (Initialize.Response.create ())) ))
  in
  let menu_resp =
    let menu =
      Conv.to_sexp
        Version_negotiation.Response.sexp
        (Version_negotiation.Response.create
           [ Procedures.Server_side.log.decl.method_, 1
           ; Procedures.Server_side.abort.decl.method_, 1
           ])
    in
    Conv.to_sexp
      Packet.sexp
      (Packet.Response (Id.make (List [ Atom "version menu" ]), Ok menu))
  in
  let log_pkt =
    let params =
      Conv.to_sexp Message.sexp { Message.payload = None; message = "hello" }
    in
    let call = { Call.method_ = Procedures.Server_side.log.decl.method_; params } in
    Conv.to_sexp Packet.sexp (Packet.Notification call)
  in
  let abort_pkt =
    let params = Conv.to_sexp Message.sexp { Message.payload = None; message = "bye" } in
    let call = { Call.method_ = Procedures.Server_side.abort.decl.method_; params } in
    Conv.to_sexp Packet.sexp (Packet.Notification call)
  in
  let step = ref 0 in
  let init_written = Fiber.Ivar.create () in
  let menu_written = Fiber.Ivar.create () in
  let chan =
    Mock_chan.create
      ~reads:
        [ (fun () ->
            let+ () = Fiber.Ivar.read init_written in
            Some init_resp)
        ; (fun () ->
            let+ () = Fiber.Ivar.read menu_written in
            Some menu_resp)
        ; (fun () -> Fiber.return (Some log_pkt))
        ; (fun () -> Fiber.return (Some abort_pkt))
        ; (fun () -> Fiber.return None)
        ]
      ~on_write:(fun _ ->
        incr step;
        match !step with
        | 1 -> Fiber.Ivar.fill init_written ()
        | 2 -> Fiber.Ivar.fill menu_written ()
        | _ -> Fiber.return ())
  in
  let log_ivar = Fiber.Ivar.create () in
  let log_received = ref None in
  let handler =
    Mock_client.Handler.create
      ~log:(fun msg ->
        log_received := Some msg.message;
        Fiber.Ivar.fill log_ivar msg.message)
      ()
  in
  let outcome =
    try
      let res =
        Scheduler.run
          (Scheduler.create ())
          (Fiber.collect_errors (fun () ->
             Mock_client.connect_with_menu
               ~handler
               chan
               init
               ~private_menu:[]
               ~f:(fun _ ->
                 let+ (_ : string) = Fiber.Ivar.read log_ivar in
                 ())))
      in
      match res with
      | Ok () -> "ok"
      | Error [ { Exn_with_backtrace.exn = Dune_rpc.Client.Abort (Server_aborted m); _ } ]
        -> "aborted: " ^ m.message
      | Error exns ->
        String.concat
          ~sep:", "
          (List.map exns ~f:(fun (e : Exn_with_backtrace.t) -> Printexc.to_string e.exn))
    with
    | exn -> Printexc.to_string exn
  in
  printfn "log=%s outcome=%s" (Option.value !log_received ~default:"<none>") outcome;
  [%expect {| log=hello outcome=aborted: bye |}]
;;

let%expect_test "buffered log followed by error after version menu does not deadlock" =
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let init_resp =
    Conv.to_sexp
      Packet.sexp
      (Packet.Response
         ( Id.make (List [ Atom "initialize" ])
         , Ok (Initialize.Response.to_response (Initialize.Response.create ())) ))
  in
  let menu_resp =
    let menu =
      Conv.to_sexp
        Version_negotiation.Response.sexp
        (Version_negotiation.Response.create
           [ Procedures.Server_side.log.decl.method_, 1 ])
    in
    Conv.to_sexp
      Packet.sexp
      (Packet.Response (Id.make (List [ Atom "version menu" ]), Ok menu))
  in
  let log_pkt =
    let params =
      Conv.to_sexp Message.sexp { Message.payload = None; message = "hello" }
    in
    let call = { Call.method_ = Procedures.Server_side.log.decl.method_; params } in
    Conv.to_sexp Packet.sexp (Packet.Notification call)
  in
  let bad_resp =
    Conv.to_sexp Packet.sexp (Packet.Response (Id.make (Atom "unknown"), Ok (List [])))
  in
  let step = ref 0 in
  let init_written = Fiber.Ivar.create () in
  let menu_written = Fiber.Ivar.create () in
  let chan =
    Mock_chan.create
      ~reads:
        [ (fun () ->
            let+ () = Fiber.Ivar.read init_written in
            Some init_resp)
        ; (fun () ->
            let+ () = Fiber.Ivar.read menu_written in
            Some menu_resp)
        ; (fun () -> Fiber.return (Some log_pkt))
        ; (fun () -> Fiber.return (Some bad_resp))
        ; (fun () -> Fiber.return None)
        ]
      ~on_write:(fun _ ->
        incr step;
        match !step with
        | 1 -> Fiber.Ivar.fill init_written ()
        | 2 -> Fiber.Ivar.fill menu_written ()
        | _ -> Fiber.return ())
  in
  let log_ivar = Fiber.Ivar.create () in
  let f_entered = ref false in
  let handler =
    Mock_client.Handler.create ~log:(fun msg -> Fiber.Ivar.fill log_ivar msg.message) ()
  in
  let outcome =
    try
      let res =
        Scheduler.run
          (Scheduler.create ())
          (Fiber.collect_errors (fun () ->
             Mock_client.connect_with_menu
               ~handler
               chan
               init
               ~private_menu:[]
               ~f:(fun _ ->
                 f_entered := true;
                 let+ (_ : string) = Fiber.Ivar.read log_ivar in
                 ())))
      in
      match res with
      | Ok () -> "ok"
      | Error [ { Exn_with_backtrace.exn = Code_error.E e; _ } ] ->
        "Code_error: " ^ e.message
      | Error exns ->
        String.concat
          ~sep:", "
          (List.map exns ~f:(fun (e : Exn_with_backtrace.t) -> Printexc.to_string e.exn))
    with
    | exn -> Printexc.to_string exn
  in
  printfn "f_entered=%b outcome=%s" !f_entered outcome;
  [%expect {| f_entered=false outcome=Code_error: unexpected response |}]
;;

let%expect_test "buffered response after terminate does not raise unexpected response" =
  let init =
    { Initialize.Request.dune_version = 1, 1
    ; protocol_version = Protocol.latest_version
    ; id = Id.make (Atom "test-client")
    }
  in
  let init_resp =
    Conv.to_sexp
      Packet.sexp
      (Packet.Response
         ( Id.make (List [ Atom "initialize" ])
         , Ok (Initialize.Response.to_response (Initialize.Response.create ())) ))
  in
  let menu_resp =
    let menu =
      Conv.to_sexp
        Version_negotiation.Response.sexp
        (Version_negotiation.Response.create [ Method.Name.of_string "double", 1 ])
    in
    Conv.to_sexp
      Packet.sexp
      (Packet.Response (Id.make (List [ Atom "version menu" ]), Ok menu))
  in
  let req1_id = Id.make (Atom "r1") in
  let req1_resp = Conv.to_sexp Packet.sexp (Packet.Response (req1_id, Ok (List []))) in
  let step = ref 0 in
  let init_written = Fiber.Ivar.create () in
  let menu_written = Fiber.Ivar.create () in
  let release_buffered_resp = Fiber.Ivar.create () in
  let chan =
    Mock_chan.create
      ~reads:
        [ (fun () ->
            let+ () = Fiber.Ivar.read init_written in
            Some init_resp)
        ; (fun () ->
            let+ () = Fiber.Ivar.read menu_written in
            Some menu_resp)
        ; (fun () ->
            let+ () = Fiber.Ivar.read release_buffered_resp in
            Some req1_resp)
        ; (fun () -> Fiber.return None)
        ]
      ~on_write:(fun _ ->
        incr step;
        match !step with
        | 1 -> Fiber.Ivar.fill init_written ()
        | 2 -> Fiber.Ivar.fill menu_written ()
        | 3 -> Fiber.return ()
        | _ -> raise Dune_util.Report_error.Already_reported)
  in
  let outcome =
    try
      Scheduler.run
        (Scheduler.create ())
        (Mock_client.connect_with_menu
           chan
           init
           ~private_menu:[ Request decl ]
           ~f:(fun client ->
             let* staged = Mock_client.Versioned.prepare_request client witness in
             let staged =
               match staged with
               | Ok s -> s
               | Error e -> raise (Version_error.E e)
             in
             Fiber.fork_and_join_unit
               (fun () ->
                  let* _ =
                    Fiber.collect_errors (fun () ->
                      Mock_client.request ~id:req1_id client staged ())
                  in
                  Fiber.return ())
               (fun () ->
                  let* _ =
                    Fiber.collect_errors (fun () -> Mock_client.request client staged ())
                  in
                  Fiber.Ivar.fill release_buffered_resp ())));
      "ok"
    with
    | Code_error.E e -> "Code_error: " ^ e.message
    | exn -> Printexc.to_string exn
  in
  printfn "outcome=%s" outcome;
  [%expect {| outcome=ok |}]
;;

let%expect_test "server rejects duplicate in-flight request id with Invalid_request" =
  let release = Fiber.Ivar.create () in
  let started = Fiber.Ivar.create () in
  let block_decl =
    simple_request ~method_:(Method.Name.of_string "block") Conv.unit Conv.unit
  in
  let handler =
    let rpc = Handler.create ~on_init:(fun _ _ -> Fiber.return ()) ~version:(3, 0) () in
    Handler.implement_request rpc block_decl (fun _ () ->
      let* () = Fiber.Ivar.fill started () in
      Fiber.Ivar.read release);
    rpc
  in
  let c_client, c_server = Chan.create_pair () in
  let write_packet pkt =
    Chan.write c_client [ Conv.to_sexp Packet.sexp pkt ]
    >>| function
    | Ok () -> ()
    | Error `Closed -> Code_error.raise "unexpected closed channel" []
  in
  let read_packet () =
    let+ sexp = Chan.read c_client in
    Option.map sexp ~f:(fun sexp ->
      match Conv.of_sexp Packet.sexp ~version:(3, 0) sexp with
      | Ok pkt -> pkt
      | Error e -> Code_error.raise "unexpected decode error" [ "e", Conv.dyn_of_error e ])
  in
  let raw_client () =
    let init_id = Id.make (Atom "init") in
    let init_req =
      Initialize.Request.to_call
        { dune_version = 3, 0
        ; protocol_version = Protocol.latest_version
        ; id = Id.make (Atom "raw")
        }
    in
    let* () = write_packet (Request (init_id, init_req)) in
    let* _init_resp = read_packet () in
    let menu_id = Id.make (Atom "menu") in
    let menu_req =
      Version_negotiation.Request.create [ Method.Name.of_string "block", [ 1 ] ]
      |> Version_negotiation.Request.to_call
    in
    let* () = write_packet (Request (menu_id, menu_req)) in
    let* _menu_resp = read_packet () in
    let dup_id = Id.make (Atom "dup") in
    let call =
      { Call.method_ = Method.Name.of_string "block"; params = Conv.to_sexp Conv.unit () }
    in
    let* () = write_packet (Request (dup_id, call)) in
    let* () = Fiber.Ivar.read started in
    let* () = write_packet (Request (dup_id, call)) in
    let* first_resp = read_packet () in
    (match first_resp with
     | None -> print_endline "first_resp: EOF"
     | Some (Response (_, Error e)) ->
       let kind =
         match e.kind with
         | Invalid_request -> "Invalid_request"
         | Code_error -> "Code_error"
         | Connection_dead -> "Connection_dead"
       in
       printfn "first_resp: %s (%s)" kind e.message
     | Some (Response (_, Ok _)) -> print_endline "first_resp: Ok"
     | Some _ -> print_endline "first_resp: other");
    let* () = Fiber.Ivar.fill release () in
    let* second_resp = read_packet () in
    (match second_resp with
     | None -> print_endline "second_resp: EOF"
     | Some (Response (_, Ok _)) -> print_endline "second_resp: Ok"
     | Some (Response (_, Error e)) -> printfn "second_resp: error %s" e.message
     | Some _ -> print_endline "second_resp: other");
    Chan.close c_client
  in
  let server () =
    let sessions = Fiber.Stream.In.of_list [ c_server ] in
    Fiber.collect_errors (fun () -> Drpc.Server.serve sessions (Rpc.Server.make handler))
    >>| function
    | Ok () -> print_endline "server: ok"
    | Error ({ Exn_with_backtrace.exn = Code_error.E e; _ } :: _) ->
      printfn "server: Code_error %s" e.message
    | Error ({ Exn_with_backtrace.exn; _ } :: _) ->
      printfn "server: %s" (Printexc.to_string exn)
    | Error [] -> print_endline "server: error"
  in
  Scheduler.run (Scheduler.create ()) (Fiber.fork_and_join_unit server raw_client);
  [%expect
    {|
    first_resp: Invalid_request (request with this id is already in flight)
    second_resp: Ok
    server: ok |}]
;;

let%expect_test "server aborts session cleanly on invalid notifications" =
  let unnegotiated_decl =
    Decl.Notification.make
      ~method_:(Method.Name.of_string "unnegotiated")
      ~generations:[ Decl.Notification.make_current_gen ~conv:Conv.unit ~version:1 ]
  in
  let int_decl =
    Decl.Notification.make
      ~method_:(Method.Name.of_string "notify-int")
      ~generations:[ Decl.Notification.make_current_gen ~conv:Conv.int ~version:1 ]
  in
  let upgrade_decl =
    Decl.Notification.make
      ~method_:(Method.Name.of_string "notify-upgrade")
      ~generations:
        [ Decl.Notification.make_gen
            ~conv:Conv.int
            ~upgrade:(fun _ -> failwith "upgrade boom")
            ~downgrade:Fun.id
            ~version:1
        ]
  in
  let run_case label call =
    printfn "=== %s ===" label;
    let handler =
      let rpc = Handler.create ~on_init:(fun _ _ -> Fiber.return ()) ~version:(3, 0) () in
      Handler.declare_notification rpc Procedures.Server_side.abort;
      Handler.implement_notification rpc unnegotiated_decl (fun _ () -> Fiber.return ());
      Handler.implement_notification rpc int_decl (fun _ _ -> Fiber.return ());
      Handler.implement_notification rpc upgrade_decl (fun _ _ -> Fiber.return ());
      rpc
    in
    let c_client, c_server = Chan.create_pair () in
    let write_packet pkt =
      Chan.write c_client [ Conv.to_sexp Packet.sexp pkt ]
      >>| function
      | Ok () -> ()
      | Error `Closed -> Code_error.raise "unexpected closed channel" []
    in
    let read_packet () =
      let+ sexp = Chan.read c_client in
      Option.map sexp ~f:(fun sexp ->
        match Conv.of_sexp Packet.sexp ~version:(3, 0) sexp with
        | Ok pkt -> pkt
        | Error e ->
          Code_error.raise "unexpected decode error" [ "e", Conv.dyn_of_error e ])
    in
    let rec drain () =
      read_packet ()
      >>= function
      | None ->
        print_endline "client: EOF";
        Fiber.return ()
      | Some (Notification { Call.method_; params }) ->
        printfn
          "client: notify %s %s"
          (Method.Name.to_string method_)
          (Sexp.to_string params);
        drain ()
      | Some _ ->
        print_endline "client: other packet";
        drain ()
    in
    let raw_client () =
      let init_req =
        Initialize.Request.to_call
          { dune_version = 3, 0
          ; protocol_version = Protocol.latest_version
          ; id = Id.make (Atom "raw")
          }
      in
      let* () = write_packet (Request (Id.make (Atom "init"), init_req)) in
      let* _init_resp = read_packet () in
      let menu_req =
        Version_negotiation.Request.create
          [ Procedures.Server_side.abort.decl.method_, [ 1 ]
          ; Method.Name.of_string "notify-int", [ 1 ]
          ; Method.Name.of_string "notify-upgrade", [ 1 ]
          ]
        |> Version_negotiation.Request.to_call
      in
      let* () = write_packet (Request (Id.make (Atom "menu"), menu_req)) in
      let* _menu_resp = read_packet () in
      let* () = write_packet (Notification call) in
      let* () = drain () in
      Chan.close c_client
    in
    let server () =
      let sessions = Fiber.Stream.In.of_list [ c_server ] in
      Fiber.collect_errors (fun () ->
        Drpc.Server.serve sessions (Rpc.Server.make handler))
      >>| function
      | Ok () -> print_endline "server: ok"
      | Error ({ Exn_with_backtrace.exn; _ } :: _) ->
        printfn "server: %s" (Printexc.to_string exn)
      | Error [] -> print_endline "server: error"
    in
    Scheduler.run (Scheduler.create ()) (Fiber.fork_and_join_unit server raw_client)
  in
  run_case
    "unknown"
    { Call.method_ = Method.Name.of_string "unknown"; params = Conv.to_sexp Conv.unit () };
  run_case
    "unnegotiated"
    { Call.method_ = Method.Name.of_string "unnegotiated"
    ; params = Conv.to_sexp Conv.unit ()
    };
  run_case
    "malformed params"
    { Call.method_ = Method.Name.of_string "notify-int"; params = Atom "not-an-int" };
  run_case
    "upgrade raises"
    { Call.method_ = Method.Name.of_string "notify-upgrade"
    ; params = Conv.to_sexp Conv.int 1
    };
  [%expect
    {|
    === unknown ===
    Internal error! Please report to https://github.com/ocaml/dune/issues,
    providing the file _build/trace.csexp, if possible. This includes build
    commands, message logs, and file paths.
    Description:
      ("received badly-versioned notification",
       { notification = { method_ = "unknown"; params = [] }
       ; description =
           { payload = Some [ [ "method"; "unknown" ] ]
           ; message = "invalid method"
           ; kind = Invalid_request
           }
       })

    I must not crash.  Uncertainty is the mind-killer. Exceptions are the
    little-death that brings total obliteration.  I will fully express my cases.
    Execution will pass over me and through me.  And when it has gone past, I
    will unwind the stack along its path.  Where the cases are handled there will
    be nothing.  Only I will remain.
    client: EOF
    server: ok
    === unnegotiated ===
    Internal error! Please report to https://github.com/ocaml/dune/issues,
    providing the file _build/trace.csexp, if possible. This includes build
    commands, message logs, and file paths.
    Description:
      ("received badly-versioned notification",
       { notification = { method_ = "unnegotiated"; params = [] }
       ; description =
           { payload = Some [ [ "method"; "unnegotiated" ] ]
           ; message = "remote and local have no common version for method"
           ; kind = Invalid_request
           }
       })
    client: EOF
    server: ok
    === malformed params ===
    Internal error! Please report to https://github.com/ocaml/dune/issues,
    providing the file _build/trace.csexp, if possible. This includes build
    commands, message logs, and file paths.
    Description:
      ("received badly-versioned notification",
       { notification = { method_ = "notify-int"; params = "not-an-int" }
       ; description =
           { payload = None
           ; message = "unable to read int"
           ; kind = Invalid_request
           }
       })
    client: EOF
    server: ok
    === upgrade raises ===
    Error: exception Failure("upgrade boom")
    client: EOF
    server: ok |}]
;;

let%expect_test "client validates version_menu response against offered versions" =
  let run_case ~label ~menu_entries ~extra_reads ~f =
    let init =
      { Initialize.Request.dune_version = 1, 1
      ; protocol_version = Protocol.latest_version
      ; id = Id.make (Atom "test-client")
      }
    in
    let init_resp =
      Conv.to_sexp
        Packet.sexp
        (Packet.Response
           ( Id.make (List [ Atom "initialize" ])
           , Ok (Initialize.Response.to_response (Initialize.Response.create ())) ))
    in
    let menu_resp =
      let menu =
        Conv.to_sexp
          Version_negotiation.Response.sexp
          (Version_negotiation.Response.create menu_entries)
      in
      Conv.to_sexp
        Packet.sexp
        (Packet.Response (Id.make (List [ Atom "version menu" ]), Ok menu))
    in
    let step = ref 0 in
    let init_written = Fiber.Ivar.create () in
    let menu_written = Fiber.Ivar.create () in
    let chan =
      Mock_chan.create
        ~reads:
          ([ (fun () ->
               let+ () = Fiber.Ivar.read init_written in
               Some init_resp)
           ; (fun () ->
               let+ () = Fiber.Ivar.read menu_written in
               Some menu_resp)
           ]
           @ extra_reads)
        ~on_write:(fun _ ->
          incr step;
          match !step with
          | 1 -> Fiber.Ivar.fill init_written ()
          | 2 -> Fiber.Ivar.fill menu_written ()
          | _ -> Fiber.return ())
    in
    let entered = ref false in
    let outcome =
      match
        Scheduler.run
          (Scheduler.create ())
          (Fiber.collect_errors (fun () ->
             Mock_client.connect_with_menu chan init ~private_menu:[] ~f:(fun client ->
               entered := true;
               f client)))
      with
      | Ok () -> "ok"
      | Error [ { Exn_with_backtrace.exn = Code_error.E e; _ } ] ->
        "Code_error: " ^ e.message
      | Error exns ->
        String.concat
          ~sep:", "
          (List.map exns ~f:(fun (e : Exn_with_backtrace.t) -> Printexc.to_string e.exn))
    in
    printfn "%s: entered=%b closed=%b outcome=%s" label !entered chan.closed outcome
  in
  run_case
    ~label:"unoffered version"
    ~menu_entries:[ Method.Name.of_string "ping", 99 ]
    ~extra_reads:[]
    ~f:(fun client ->
      let+ _ = Mock_client.Versioned.prepare_request client Public.Request.ping in
      ());
  run_case
    ~label:"unoffered method"
    ~menu_entries:[ Method.Name.of_string "unknown-method", 1 ]
    ~extra_reads:[]
    ~f:(fun _ -> Fiber.return ());
  let log_pkt =
    let params = Conv.to_sexp Message.sexp { Message.payload = None; message = "hi" } in
    let call = { Call.method_ = Procedures.Server_side.log.decl.method_; params } in
    Conv.to_sexp Packet.sexp (Packet.Notification call)
  in
  run_case
    ~label:"unoffered server notification version"
    ~menu_entries:[ Procedures.Server_side.log.decl.method_, 99 ]
    ~extra_reads:[ (fun () -> Fiber.return (Some log_pkt)) ]
    ~f:(fun _ -> Fiber.return ());
  [%expect
    {|
    unoffered version: entered=true closed=true outcome=Code_error: bug with version negotiation; selected bad method version
    unoffered method: entered=true closed=true outcome=ok
    unoffered server notification version: entered=true closed=true outcome=Code_error: bug with version negotiation; selected bad method version
    |}]
;;
