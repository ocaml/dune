open Stdune
module Rpc_registry = Registry
open Dune_rpc.Private
open Fiber.O
module Session_id = Stdune.Id.Make ()
module V = Versioned.Make (Fiber)

module type Session = Server_intf.Session

module Session = struct
  module Id = Session_id

  let id_repr = Repr.abstract Id.to_dyn
  let rpc_id_repr = Repr.abstract Dune_rpc.Private.Id.to_dyn
  let rpc_call_repr = Repr.abstract Dune_rpc.Private.Call.to_dyn

  let request_repr =
    Repr.record
      "Request"
      [ Repr.field "id" rpc_id_repr ~get:fst; Repr.field "call" rpc_call_repr ~get:snd ]
  ;;

  module Close : sig
    type t

    val create : unit -> t
    val is_open : t -> bool
    val closed : t -> unit Fiber.t
    val start : t -> [ `Already_closed | `Closing of unit Fiber.Ivar.t | `Start ]
    val finish : t -> unit Fiber.t
    val repr : t Repr.t
  end = struct
    type state =
      | Open
      | Closing
      | Closed

    type t =
      { ivar : unit Fiber.Ivar.t
      ; mutable state : state
      }

    let create () = { ivar = Fiber.Ivar.create (); state = Open }

    let is_open t =
      match t.state with
      | Open -> true
      | Closing | Closed -> false
    ;;

    let closed t = Fiber.Ivar.read t.ivar

    let state_repr =
      Repr.variant
        "Close.state"
        [ Repr.case0 "Open" ~test:(function
            | Open -> true
            | Closed | Closing -> false)
        ; Repr.case0 "Closed" ~test:(function
            | Closed -> true
            | Open | Closing -> false)
        ; Repr.case0 "Closing" ~test:(function
            | Closing -> true
            | Open | Closed -> false)
        ]
    ;;

    let repr = Repr.view state_repr ~to_:(fun { state; ivar = _ } -> state)

    let transition t next =
      match t.state, next with
      | Open, Closing | Closing, Closed -> t.state <- next
      | from, to_ ->
        Code_error.raise
          "invalid session close state transition"
          [ "from", Repr.to_dyn state_repr from; "to", Repr.to_dyn state_repr to_ ]
    ;;

    let start t =
      match t.state with
      | Closing -> `Closing t.ivar
      | Closed -> `Already_closed
      | Open ->
        transition t Closing;
        `Start
    ;;

    let finish t =
      transition t Closed;
      Fiber.Ivar.fill t.ivar ()
    ;;
  end

  type 'a state =
    | Uninitialized
    | Initialized of
        { init : Initialize.Request.t
        ; state : 'a
        ; menu : Menu.t option
        }

  module Pending_response = struct
    type t =
      | Response of Response.t
      | Closed
  end

  module Pending_request = struct
    type t =
      { request : Request.t
      ; ivar : Pending_response.t Fiber.Ivar.t
      }

    let create request ivar = { request; ivar }
    let repr = Repr.view request_repr ~to_:(fun { request; ivar = _ } -> request)
  end

  let initialize_request_repr =
    Repr.record
      "Initialize.Request"
      [ Repr.field "id" rpc_id_repr ~get:Initialize.Request.id
      ; Repr.field
          "dune_version"
          (Repr.pair Repr.int Repr.int)
          ~get:Initialize.Request.dune_version
      ; Repr.field "protocol_version" Repr.int ~get:Initialize.Request.protocol_version
      ]
  ;;

  let initialized_state_repr state_repr =
    Repr.record
      "Initialized"
      [ Repr.field "init" initialize_request_repr ~get:fst
      ; Repr.field "state" state_repr ~get:snd
      ]
  ;;

  let session_state_repr state_repr =
    Repr.variant
      "Session.state"
      [ Repr.case0 "Uninitialized" ~test:(function
          | Uninitialized -> true
          | Initialized _ -> false)
      ; Repr.case "Initialized" (initialized_state_repr state_repr) ~proj:(function
          | Uninitialized -> None
          | Initialized { init; state; menu = _ } -> Some (init, state))
      ]
  ;;

  type 's chan' = (module Session with type t = 's) * 's
  type chan = Chan : 's chan' -> chan

  module Stage1 = struct
    type 'a t =
      { id : Id.t
      ; close : Close.t
      ; chan : chan
      ; on_terminate : 'a t -> unit Fiber.t
      ; pool : Fiber.Pool.t
      ; mutable state : 'a state
      ; pending : (Dune_rpc.Private.Id.t, Pending_request.t) Table.t
        (** Pending requests sent to the client. When a response is
          received, the ivar for the response will be filled. *)
      ; mutable requests_in_flight : Request.t Dune_rpc.Private.Id.Map.t
      ; mutable pollers : Long_poll.Poller.t Dune_rpc.Private.Id.Map.t
      ; active_sets : Long_poll.Active_sets.t
      ; name : string
      }

    let set t state =
      match t.state with
      | Initialized s -> t.state <- Initialized { s with state }
      | Uninitialized -> Code_error.raise "set: state not available" []
    ;;

    let set_initialized t init state =
      match t.state with
      | Uninitialized -> t.state <- Initialized { init; state; menu = None }
      | Initialized _ ->
        Code_error.raise "session already initialized" [ "id", Id.to_dyn t.id ]
    ;;

    let set_menu t menu =
      match t.state with
      | Initialized ({ menu = None; _ } as s) ->
        t.state <- Initialized { s with menu = Some menu }
      | Uninitialized ->
        Code_error.raise
          "cannot set session menu before initialization"
          [ "id", Id.to_dyn t.id ]
      | Initialized { menu = Some _; _ } ->
        Code_error.raise "session menu already set" [ "id", Id.to_dyn t.id ]
    ;;

    let get t =
      match t.state with
      | Initialized s -> s.state
      | Uninitialized -> Code_error.raise "get: state not available" []
    ;;

    let initialize t =
      match t.state with
      | Initialized s -> s.init
      | Uninitialized -> Code_error.raise "initialize: request not available" []
    ;;

    let close_pending_requests pending =
      let pending_list = Table.to_list pending in
      Table.clear pending;
      Fiber.parallel_iter pending_list ~f:(fun (_, { Pending_request.ivar; _ }) ->
        Fiber.Ivar.fill ivar Pending_response.Closed)
    ;;

    let create ~id ~pool ~name ~on_terminate chan =
      { chan
      ; on_terminate
      ; close = Close.create ()
      ; state = Uninitialized
      ; id
      ; pool
      ; pending = Table.create (module Dune_rpc.Private.Id) 16
      ; requests_in_flight = Dune_rpc.Private.Id.Map.empty
      ; pollers = Dune_rpc.Private.Id.Map.empty
      ; active_sets = Long_poll.Active_sets.create ()
      ; name
      }
    ;;

    let menu t =
      match t.state with
      | Uninitialized -> None
      | Initialized s -> s.menu
    ;;

    let close t =
      match Close.start t.close with
      | `Closing ivar -> Fiber.Ivar.read ivar
      | `Already_closed -> Fiber.return ()
      | `Start ->
        Fiber.finalize
          (fun () ->
             let (Chan (chan, s)) = t.chan in
             let module Chan = (val chan) in
             let+ () = Chan.close s
             and+ () = Fiber.of_thunk (fun () -> t.on_terminate t)
             and+ () = Fiber.Pool.close t.pool
             and+ () = close_pending_requests t.pending
             and+ () =
               Dune_rpc.Private.Id.Map.values t.pollers
               |> Fiber.parallel_iter ~f:Long_poll.Poller.fire_cancel
             in
             ())
          ~finally:(fun () ->
            Long_poll.Active_sets.clear t.active_sets;
            Close.finish t.close)
    ;;

    let id t = t.id

    let write t packet =
      let (Chan (chan, s)) = t.chan in
      let module Chan = (val chan) in
      let sexp = Conv.to_sexp Packet.sexp packet in
      Chan.write s [ sexp ]
      >>= function
      | Ok () -> Fiber.return `Ok
      | Error `Closed ->
        let+ () = close t in
        `Closed
    ;;

    let write_unit t packet =
      let+ (_ : [ `Closed | `Ok ]) = write t packet in
      ()
    ;;

    let read t =
      let (Chan (chan, s)) = t.chan in
      let module Chan = (val chan) in
      Chan.read s
      >>= function
      | None ->
        let+ () = close t in
        None
      | Some sexp ->
        (match Conv.of_sexp Packet.sexp sexp with
         | Ok message -> Fiber.return (Some message)
         | Error error ->
           Log.log (fun () ->
             Log.Message.create
               `Warn
               "invalid RPC packet from sesion"
               [ "error", Conv.dyn_of_error error ]);
           let+ () = close t in
           None)
    ;;

    let request t ((id, _) as req) =
      if not (Close.is_open t.close)
      then Fiber.return (Fiber.Ivar.create_full Pending_response.Closed)
      else (
        match Table.find t.pending id with
        | Some _ ->
          Code_error.raise
            "request with this id is already pending"
            [ "request", Repr.to_dyn request_repr req ]
        | None ->
          let ivar = Fiber.Ivar.create () in
          Table.add_exn t.pending id (Pending_request.create req ivar);
          let+ () = Fiber.Pool.task t.pool ~f:(fun () -> write_unit t (Request req)) in
          ivar)
    ;;

    let response t (id, response) =
      match Table.find t.pending id with
      | None ->
        if not (Close.is_open t.close)
        then Fiber.return ()
        else (
          Log.log (fun () ->
            Log.Message.create
              `Warn
              "unexpected response from rpc client"
              [ "response", Response.to_dyn response ]);
          close t)
      | Some { Pending_request.ivar; _ } ->
        Table.remove t.pending id;
        Fiber.Ivar.fill ivar (Pending_response.Response response)
    ;;

    let request_started t ((id, _) as request) =
      match Dune_rpc.Private.Id.Map.find t.requests_in_flight id with
      | Some _ ->
        Code_error.raise
          "request with this id is already in flight"
          [ "request", Repr.to_dyn request_repr request ]
      | None ->
        t.requests_in_flight
        <- Dune_rpc.Private.Id.Map.add_exn t.requests_in_flight id request
    ;;

    let request_finished t id =
      t.requests_in_flight <- Dune_rpc.Private.Id.Map.remove t.requests_in_flight id
    ;;

    let compare x y = Id.compare x.id y.id

    let pending_requests_repr =
      Repr.view (Repr.list Pending_request.repr) ~to_:(fun pending ->
        Table.to_list pending
        |> Dune_rpc.Private.Id.Map.of_list_exn
        |> Dune_rpc.Private.Id.Map.values)
    ;;

    let requests_in_flight_repr =
      Repr.view (Repr.list request_repr) ~to_:Dune_rpc.Private.Id.Map.values
    ;;

    let repr state_repr =
      Repr.record
        "Stage1"
        [ Repr.field "id" id_repr ~get:(fun { id; _ } -> id)
        ; Repr.mutable_field
            "state"
            (session_state_repr state_repr)
            ~get:(fun { state; _ } -> state)
        ; Repr.mutable_field "menu" (Repr.option (Repr.abstract Menu.to_dyn)) ~get:menu
        ; Repr.field "name" Repr.string ~get:(fun { name; _ } -> name)
        ; Repr.field "close" Close.repr ~get:(fun { close; _ } -> close)
        ; Repr.mutable_field
            "requests_in_flight"
            requests_in_flight_repr
            ~get:(fun { requests_in_flight; _ } -> requests_in_flight)
        ; Repr.field "pending_requests" pending_requests_repr ~get:(fun { pending; _ } ->
            pending)
        ]
    ;;

    let to_dyn f = Repr.to_dyn (repr (Repr.abstract f))
    let name t = t.name
  end

  type 'a t =
    { base : 'a Stage1.t
    ; handler : 'a t V.Handler.t
    }

  let get t = Stage1.get t.base
  let set t = Stage1.set t.base
  let initialize t = Stage1.initialize t.base
  let closed t = Close.closed t.base.close
  let close t = Stage1.close t.base
  let compare x y = Stage1.compare x.base y.base
  let id t = t.base.id
  let of_stage1 (base : _ Stage1.t) handler = { base; handler }
  let prepare_notification t decl = V.Handler.prepare_notification t.handler decl

  let send_notification t { Versioned.Staged.encode } n =
    Stage1.write_unit t.base (Notification (encode n))
  ;;

  let raise_connection_dead id =
    let payload = Sexp.record [ "id", Dune_rpc.Private.Id.to_sexp id ] in
    let error =
      Response.Error.create
        ~kind:Connection_dead
        ~payload
        ~message:"Connection terminated. This request will never receive a response."
        ()
    in
    raise (Response.Error.E error)
  ;;

  let prepare_request t decl = V.Handler.prepare_request t.handler decl

  let send_request t { Versioned.Staged.encode_req; decode_resp } id req =
    let req = encode_req req in
    let* ivar = Stage1.request t.base (id, req) in
    Fiber.Ivar.read ivar
    >>| function
    | Pending_response.Closed -> raise_connection_dead id
    | Response response ->
      (match response with
       | Error error -> raise (Response.Error.E error)
       | Ok resp ->
         (match decode_resp resp with
          | Ok s -> s
          | Error error ->
            (* CR-soon rgrinberg: this is not a code error *)
            Code_error.raise
              "unexpected response"
              [ "error", Response.Error.to_dyn error ]))
  ;;

  let request t decl id req =
    let* () = Fiber.return () in
    match prepare_request t decl with
    | Error error ->
      Code_error.raise
        "client doesn't support request"
        [ "id", Dune_rpc.Private.Id.to_dyn id
        ; "error", Dune_rpc.Private.Version_error.to_dyn error
        ]
    | Ok staged -> send_request t staged id req
  ;;

  let repr state_repr =
    Repr.record
      "Session"
      [ Repr.field "handler" Repr.string ~get:(fun _ -> "<handler>")
      ; Repr.field "base" (Stage1.repr state_repr) ~get:(fun { base; _ } -> base)
      ]
  ;;

  let to_dyn f = Repr.to_dyn (repr (Repr.abstract f))

  let find_or_create_poller t id =
    match Dune_rpc.Private.Id.Map.find t.base.pollers id with
    | Some poller -> poller
    | None ->
      let poller = Long_poll.Poller.create () in
      t.base.pollers <- Dune_rpc.Private.Id.Map.add_exn t.base.pollers id poller;
      poller
  ;;

  let cancel_poller t id =
    match Dune_rpc.Private.Id.Map.find t.base.pollers id with
    | None -> None
    | Some poller ->
      t.base.pollers <- Dune_rpc.Private.Id.Map.remove t.base.pollers id;
      Some poller
  ;;

  let name t = t.base.name
end

type message_kind =
  | Request of Dune_rpc.Private.Id.t
  | Notification

module Event = struct
  type t =
    | Session of Dune_trace.Event.Rpc.stage
    | Message of
        { kind : message_kind
        ; meth_ : Method.Name.t
        ; stage : Dune_trace.Event.Rpc.stage
        }

  let emit t id =
    Dune_trace.emit Rpc (fun () ->
      let id = Session_id.to_int id in
      match t with
      | Session stage -> Dune_trace.Event.Rpc.session ~id stage
      | Message { kind; meth_; stage } ->
        let kind =
          match kind with
          | Request id -> `Request (Dune_rpc.Private.Id.to_sexp id)
          | Notification -> `Notification
        in
        Dune_trace.Event.Rpc.message kind ~meth_:(Method.Name.to_string meth_) ~id stage)
  ;;
end

module Handler = struct
  type 's t =
    { mutable builder : 's Session.t V.Builder.t
    ; on_terminate : 's Session.Stage1.t -> unit Fiber.t
    ; on_init : 's Session.Stage1.t -> Initialize.Request.t -> 's Fiber.t
    ; on_upgrade : 's Session.t -> Menu.t -> unit Fiber.t
    }

  let create
        ?(on_terminate = fun _ -> Fiber.return ())
        ~on_init
        ?(on_upgrade = fun _ _ -> Fiber.return ())
        ()
    =
    { builder = V.Builder.create (); on_init; on_terminate; on_upgrade }
  ;;

  let implement_request (t : _ t) = V.Builder.implement_request t.builder
  let implement_request_with_id (t : _ t) = V.Builder.implement_request_with_id t.builder
  let implement_notification (t : _ t) = V.Builder.implement_notification t.builder
  let declare_notification (t : _ t) = V.Builder.declare_notification t.builder
  let declare_request (t : _ t) = V.Builder.declare_request t.builder

  let implement_poll (t : _ t) (sub : _ Procedures.Poll.t) ~on_poll ~on_cancel =
    let on_poll session id =
      let { Session.base; handler = _ } = session in
      if not (Session.Close.is_open base.close)
      then raise Long_poll.Poll_cancelled
      else (
        let poller = Session.find_or_create_poller session id in
        let+ res = on_poll session poller in
        if Long_poll.Poller.cancelled poller
        then raise Long_poll.Poll_cancelled
        else (
          match res with
          | Some _ -> ()
          | None ->
            let (_ : Long_poll.Poller.t option) = Session.cancel_poller session id in
            ());
        res)
    in
    let on_cancel session id =
      match Session.cancel_poller session id with
      | None -> Fiber.return () (* XXX log *)
      | Some poller ->
        Log.verbose_message
          "rpc poll request cancelled"
          [ "id", Dune_rpc.Private.Id.to_dyn id ];
        let* () = Long_poll.Poller.fire_cancel poller in
        on_cancel session poller
    in
    let builder = V.Builder.copy t.builder in
    V.Builder.implement_request builder (Procedures.Poll.poll sub) on_poll;
    V.Builder.implement_notification builder (Procedures.Poll.cancel sub) on_cancel;
    t.builder <- builder
  ;;

  let implement_long_poll (rpc : _ t) proc source ~equal ~diff =
    let key =
      Long_poll.Active_sets.make_key
        ~name:(Method.Name.to_string (Procedures.Poll.poll proc).decl.method_)
    in
    implement_poll
      rpc
      proc
      ~on_cancel:(fun session poller ->
        Option.iter
          (Long_poll.Active_sets.find session.base.active_sets key)
          ~f:(fun active_set -> Long_poll.Active_set.cancel active_set poller);
        Fiber.return ())
      ~on_poll:(fun session poller ->
        let active_set =
          Long_poll.Active_sets.find_or_create session.base.active_sets key
        in
        Long_poll.make_on_poll active_set source ~equal ~diff session poller)
  ;;

  type registered_procedures = Versioned.registered_procedures =
    { requests : (Method.Name.t * Method.Version.t list) list
    ; notifications : (Method.Name.t * Method.Version.t list) list
    }

  let registered_procedures (t : _ t) = V.Builder.registered_procedures_by_kind t.builder

  module For_tests = struct
    let implement_poll t poll ~on_poll ~on_cancel =
      let on_poll session _poller = on_poll session in
      let on_cancel session _poller = on_cancel session in
      implement_poll t poll ~on_poll ~on_cancel
    ;;
  end
end

module H = struct
  type 'a stage1 =
    { handler : 'a Handler.t
    ; known_versions : Int.Set.t Method.Name.Map.t
    }

  let of_builder (handler : _ Handler.t) : _ stage1 =
    let handler = { handler with builder = V.Builder.copy handler.builder } in
    let known_versions =
      V.Builder.registered_procedures handler.builder
      |> Method.Name.Map.of_list_map_exn ~f:(fun (name, gens) ->
        name, Int.Set.of_list gens)
    in
    { handler; known_versions }
  ;;

  let abort ?payload (session : _ Session.Stage1.t) ~message =
    let open Fiber.O in
    let msg = { Message.message; payload } in
    let call =
      { Call.params = Message.to_sexp_unversioned msg
      ; method_ = Procedures.Server_side.abort_method
      }
    in
    let* () = Session.Stage1.write_unit session (Notification call) in
    Session.Stage1.close session
  ;;

  (* TODO catch and convert dispatch users *)

  let dispatch_notification (type a) (session : a Session.t) (n : Call.t) =
    let kind = Notification in
    Event.emit (Message { kind; meth_ = n.method_; stage = `Start }) (Session.id session);
    let* result = V.Handler.handle_notification session.handler session n in
    Event.emit (Message { kind; meth_ = n.method_; stage = `Stop }) (Session.id session);
    match result with
    | Ok () -> Fiber.return ()
    | Error ({ Response.Error.message; payload; kind = _ } as e) ->
      if not (Session.Close.is_open session.base.close)
      then Fiber.return ()
      else (
        Log.warn
          "received invalid notification from rpc client"
          [ "notification", Call.to_dyn n; "error", Response.Error.to_dyn e ];
        abort session.base ?payload ~message)
  ;;

  let dispatch_request (type a) (session : a Session.t) (r : Call.t) id =
    let kind = Request id in
    Event.emit (Message { kind; meth_ = r.method_; stage = `Start }) (Session.id session);
    if Dune_rpc.Private.Id.Map.mem session.base.requests_in_flight id
    then (
      let err =
        Response.Error.create
          ~kind:Invalid_request
          ~message:"request with this id is already in flight"
          ~payload:(Id.to_sexp id)
          ()
      in
      let+ () = Session.Stage1.write_unit session.base (Response (id, Error err)) in
      Event.emit (Message { kind; meth_ = r.method_; stage = `Stop }) (Session.id session))
    else (
      let () = Session.Stage1.request_started session.base (id, r) in
      Fiber.finalize_now
        (fun () ->
           let* response =
             let+ result =
               Fiber.collect_errors (fun () ->
                 V.Handler.handle_request session.handler session (id, r))
             in
             match result with
             | Ok response -> `Response response
             | Error
                 [ { Exn_with_backtrace.exn = Long_poll.Poll_cancelled; backtrace = _ } ]
               -> `Cancelled
             | Error [ { Exn_with_backtrace.exn = Response.Error.E e; backtrace = _ } ] ->
               `Response (Error e)
             | Error xs ->
               let payload =
                 Sexp.List
                   (List.map xs ~f:(fun x -> Exn_with_backtrace.to_dyn x |> Sexp.of_dyn))
               in
               `Response
                 (Error
                    (Response.Error.create
                       ~kind:Code_error
                       ~message:"server error"
                       ~payload
                       ()))
           in
           Event.emit
             (Message { kind; meth_ = r.method_; stage = `Stop })
             (Session.id session);
           match response with
           | `Cancelled -> Fiber.return ()
           | `Response response ->
             Session.Stage1.write_unit session.base (Response (id, response)))
        ~finally:(fun () -> Session.Stage1.request_finished session.base id))
  ;;

  let run_session (type a) (session : a Session.t) =
    let open Fiber.O in
    let dispatch_in_pool f =
      if Session.Close.is_open session.base.close
      then Fiber.Pool.task session.base.pool ~f
      else Fiber.return ()
    in
    let rec loop () =
      if not (Session.Close.is_open session.base.close)
      then Fiber.return ()
      else
        Session.Stage1.read session.base
        >>= function
        | None -> Fiber.return ()
        | Some (message : Packet.t) ->
          let* () =
            match message with
            | Response resp -> Session.Stage1.response session.base resp
            | Notification n ->
              dispatch_in_pool (fun () -> dispatch_notification session n)
            | Request (id, r) ->
              dispatch_in_pool (fun () -> dispatch_request session r id)
          in
          loop ()
    in
    loop ()
  ;;

  let negotiate_version (type a) (t : a stage1) (session : a Session.Stage1.t) =
    let open Fiber.O in
    Session.Stage1.read session
    >>= function
    | None -> Fiber.return ()
    | Some client_versions ->
      (match (client_versions : Packet.t) with
       | Response _ ->
         abort session ~message:"Response unexpected. No requests before negotiation"
       | Notification _ ->
         abort
           session
           ~message:
             "Notification unexpected. You must complete version negotiation first."
       | Request (id, call) ->
         (match Version_negotiation.Request.of_call call with
          | Error e -> Session.Stage1.write_unit session (Response (id, Error e))
          | Ok (Menu client_versions) ->
            (match
               Menu.select_common
                 ~remote_versions:client_versions
                 ~local_versions:t.known_versions
             with
             | Error method_ ->
               abort
                 session
                 ~message:"Client sent duplicate method in version menu"
                 ~payload:(Sexp.record [ "method", Atom (Method.Name.to_string method_) ])
             | Ok None ->
               abort
                 session
                 ~message:"Server and client have no method versions in common"
             | Ok (Some menu) ->
               let response =
                 Version_negotiation.(
                   Conv.to_sexp Response.sexp (Response.create (Menu.to_list menu)))
               in
               Session.Stage1.write session (Response (id, Ok response))
               >>= (function
                | `Closed -> Fiber.return ()
                | `Ok ->
                  let handler = V.Builder.to_handler t.handler.builder ~menu in
                  Session.Stage1.set_menu session menu;
                  let session = Session.of_stage1 session handler in
                  let* () = t.handler.on_upgrade session menu in
                  run_session session))))
  ;;

  let handle (type a) (t : a stage1) (session : a Session.Stage1.t) =
    let open Fiber.O in
    let* () = Fiber.return () in
    Session.Stage1.read session
    >>= function
    | None -> Fiber.return ()
    | Some init ->
      (match (init : Packet.t) with
       | Response _ ->
         abort session ~message:"Response unexpected. You must initialize first."
       | Notification _ ->
         abort session ~message:"Notification unexpected. You must initialize first."
       | Request (id, call) ->
         (match Initialize.Request.of_call call with
          | Error e -> Session.Stage1.write_unit session (Response (id, Error e))
          | Ok init ->
            let protocol_ver = Initialize.Request.protocol_version init in
            if protocol_ver <> Protocol.latest_version
            then
              abort session ~message:"The server and client use incompatible protocols."
            else
              let* a = t.handler.on_init session init in
              Session.Stage1.set_initialized session init a;
              let response =
                Ok (Initialize.Response.to_response (Initialize.Response.create ()))
              in
              Session.Stage1.write session (Response (id, response))
              >>= (function
               | `Closed -> Fiber.return ()
               | `Ok -> negotiate_version t session)))
  ;;
end

type t = Server : 'a H.stage1 -> t

let make (type a) (h : a Handler.t) : t = Server (H.of_builder h)

type active_session = Active_session : _ Session.Stage1.t -> active_session

let close_all active_sessions =
  let sessions = Table.values active_sessions in
  Table.clear active_sessions;
  Console.Status_line.refresh ();
  Fiber.parallel_iter sessions ~f:(fun (Active_session session) ->
    Session.Stage1.close session)
;;

let serve_with_active_sessions
      (type s)
      (module S : Session with type t = s)
      active_sessions
      sessions
      (Server stage1)
  =
  Fiber.Stream.In.parallel_iter sessions ~f:(fun raw_session ->
    let id = Session.Id.gen () in
    let pool = Fiber.Pool.create () in
    let session =
      Session.Stage1.create
        ~id
        ~pool
        ~name:(S.name raw_session)
        ~on_terminate:stage1.handler.on_terminate
        (Session.Chan ((module S), raw_session))
    in
    Table.set active_sessions id (Active_session session);
    Console.Status_line.refresh ();
    Fiber.finalize_now
      (fun () ->
         Event.emit (Session `Start) id;
         let+ res =
           Fiber.map_reduce_errors
             (module Monoid.Unit)
             (fun () ->
                Fiber.fork_and_join_unit
                  (fun () -> Fiber.Pool.run pool)
                  (fun () ->
                     Fiber.finalize
                       (fun () -> H.handle stage1 session)
                       ~finally:(fun () -> Session.Stage1.close session)))
             ~on_error:(fun exn ->
               (* TODO report errors in dune_stats as well *)
               (match exn.exn with
                | Dune_util.Report_error.Already_reported -> ()
                | _ ->
                  Log.warn
                    "encountered error serving rpc client"
                    [ "id", Dyn.int (Session.Id.to_int id)
                    ; "error", Exn_with_backtrace.to_dyn exn
                    ];
                  Dune_util.Report_error.report exn);
               Session.Stage1.close session)
         in
         Event.emit (Session `Stop) id;
         match res with
         | Ok () -> ()
         | Error () ->
           (* already reported above *)
           ())
      ~finally:(fun () ->
        session.pollers <- Dune_rpc.Private.Id.Map.empty;
        Table.remove active_sessions id;
        Console.Status_line.refresh ()))
;;

module Make (S : Session) = struct
  let serve sessions server =
    serve_with_active_sessions
      (module S)
      (Table.create (module Session.Id) 16)
      sessions
      server
  ;;
end

module Csexp_session = struct
  include Csexp_rpc.Session

  let name _ = "dune"
end

let serve_csexp active_sessions sessions server =
  serve_with_active_sessions (module Csexp_session) active_sessions sessions server
;;

let serve sessions server =
  serve_csexp (Table.create (module Session.Id) 16) sessions server
;;

module Lifecycle = struct
  type nonrec t =
    { registry : Rpc_registry.t
    ; server : Csexp_rpc.Server.t
    ; active_sessions : (Session.Id.t, active_session) Table.t
    }

  let active_where = ref None
  let current_where () = !active_where

  let create ~root ~where ~registry:registry_mode ~server =
    let registry = Rpc_registry.create ~root ~where registry_mode in
    Rpc_registry.register registry;
    active_where := Some where;
    { registry; server; active_sessions = Table.create (module Session.Id) 16 }
  ;;

  let print_uncaught_rpc_error exn =
    Console.print [ Pp.text "Uncaught RPC Error"; Exn_with_backtrace.pp exn ]
  ;;

  let pp_active_sessions t =
    match Table.length t.active_sessions with
    | 0 -> Pp.nop
    | count -> Pp.textf "[rpc %d]" count
  ;;

  let stop t =
    Fiber.finalize_now
      (fun () ->
         Fiber.finalize
           (fun () -> Csexp_rpc.Server.stop t.server)
           ~finally:(fun () -> close_all t.active_sessions))
      ~finally:(fun () ->
        active_where := None;
        Rpc_registry.cleanup t.registry)
  ;;

  let run t handler =
    let run_server () =
      let* sessions = Csexp_rpc.Server.serve t.server in
      serve_csexp t.active_sessions sessions handler
    in
    let run_with_cleanup () =
      Fiber.finalize
        (fun () ->
           Fiber.with_error_handler run_server ~on_error:(fun exn ->
             print_uncaught_rpc_error exn;
             Exn_with_backtrace.reraise exn))
        ~finally:(fun () -> stop t)
    in
    let section =
      Console.Status_line.add_section (Live (fun () -> pp_active_sessions t))
    in
    Fiber.finalize_now run_with_cleanup ~finally:(fun () ->
      Console.Status_line.remove_section section)
  ;;
end
