open Import
open Types
open Exported_types

module type Public = sig
  type t
  type 'a fiber
  type chan

  module Handler : sig
    type t

    val create
      :  ?log:(Message.t -> unit fiber)
      -> ?abort:(Message.t -> unit fiber)
      -> unit
      -> t
  end

  module Versioned : sig
    type ('a, 'b) request
    type 'a notification

    val prepare_request
      :  t
      -> ('a, 'b) Decl.Request.witness
      -> (('a, 'b) request, Version_error.t) result fiber

    val prepare_notification
      :  t
      -> 'a Decl.Notification.witness
      -> ('a notification, Version_error.t) result fiber
  end

  val request
    :  ?id:Id.t
    -> t
    -> ('a, 'b) Versioned.request
    -> 'a
    -> ('b, Response.Error.t) result fiber

  val notification : t -> 'a Versioned.notification -> 'a -> unit fiber
  val disconnected : t -> unit fiber

  module Stream : sig
    type 'a t

    val cancel : _ t -> unit fiber
    val next : 'a t -> 'a option fiber
  end

  val poll : ?id:Id.t -> t -> 'a Sub.t -> ('a Stream.t, Version_error.t) result fiber

  module Batch : sig
    type client := t
    type t

    val create : client -> t

    val request
      :  ?id:Id.t
      -> t
      -> ('a, 'b) Versioned.request
      -> 'a
      -> ('b, Response.Error.t) result fiber

    val notification : t -> 'a Versioned.notification -> 'a -> unit
    val submit : t -> unit fiber
  end

  val connect
    :  ?handler:Handler.t
    -> chan
    -> Initialize.Request.t
    -> f:(t -> 'a fiber)
    -> 'a fiber
end

module type S = sig
  include
    Public
    with type ('a, 'b) Versioned.request = ('a, 'b) Versioned_intf.Staged.request
     and type 'a Versioned.notification = 'a Versioned_intf.Staged.notification

  type proc =
    | Request : ('a, 'b) Decl.request -> proc
    | Notification : 'a Decl.notification -> proc
    | Poll : 'a Procedures.Poll.t -> proc
    | Handle_request : ('a, 'b) Decl.request * ('a -> 'b fiber) -> proc

  val connect_with_menu
    :  ?handler:Handler.t
    -> private_menu:proc list
    -> chan
    -> Initialize.Request.t
    -> f:(t -> 'a fiber)
    -> 'a fiber
end

type abort =
  | Invalid_session of Conv.error
  | Server_aborted of Message.t

exception Abort of abort

let () =
  Printexc.register_printer (function
    | Abort error ->
      let dyn =
        match error with
        | Invalid_session e -> Dyn.variant "Invalid_session" [ Conv.dyn_of_error e ]
        | Server_aborted e ->
          Dyn.variant "Server_aborted" [ Sexp.to_dyn (Message.to_sexp_unversioned e) ]
      in
      Some (Dyn.to_string dyn)
    | _ -> None)
;;

module Make
    (Fiber : Fiber_intf.S)
    (Chan : sig
       type t

       val write : t -> Sexp.t list -> unit Fiber.t
       val close : t -> unit Fiber.t
       val read : t -> Sexp.t option Fiber.t
     end) =
struct
  open Fiber.O
  module V = Versioned.Make (Fiber)

  let collect_first_error ~where f =
    let+ res = Fiber.collect_errors f in
    match res with
    | Ok x -> Ok x
    | Error (exn :: _) -> Error exn
    | Error [] -> Code_error.raise (where ^ " failed with no exception") []
  ;;

  module Chan = struct
    type t =
      { mutable closed_write : bool
      ; mutable disconnected : [ `Pending of unit Fiber.Ivar.t | `Filled ]
      ; chan : Chan.t
      }

    let of_chan c =
      let disconnected = `Pending (Fiber.Ivar.create ()) in
      { chan = c; closed_write = false; disconnected }
    ;;

    let disconnected t =
      match t.disconnected with
      | `Pending ivar -> Fiber.Ivar.read ivar
      | `Filled -> Fiber.return ()
    ;;

    let mark_disconnected t =
      match t.disconnected with
      | `Filled -> Fiber.return ()
      | `Pending ivar ->
        t.disconnected <- `Filled;
        Fiber.Ivar.fill ivar ()
    ;;

    let read t =
      let* () = Fiber.return () in
      match t.disconnected with
      | `Filled -> Fiber.return None
      | `Pending _ ->
        let* result =
          collect_first_error ~where:"Chan.read" (fun () -> Chan.read t.chan)
        in
        (match result with
         | Ok (Some _ as res) -> Fiber.return res
         | Ok None ->
           let+ () = mark_disconnected t in
           None
         | Error exn ->
           let* () = mark_disconnected t in
           raise exn)
    ;;

    let close t =
      let* () = Fiber.return () in
      if t.closed_write
      then mark_disconnected t
      else (
        t.closed_write <- true;
        Fiber.finalize
          (fun () -> Chan.close t.chan)
          ~finally:(fun () -> mark_disconnected t))
    ;;

    let write (t : t) packet =
      let* () = Fiber.return () in
      if t.closed_write
      then Fiber.return `Closed
      else
        (* CR-soon rgrinberg: catch [Chan.write] errors here *)
        let+ res =
          collect_first_error ~where:"Chan.write" (fun () ->
            List.map ~f:(Conv.to_sexp Packet.sexp) packet |> Chan.write t.chan)
        in
        match res with
        | Ok () -> `Ok
        | Error exn -> `Exn exn
    ;;
  end

  module Handler_state : sig
    type t

    val create : unit -> t
    val is_pre_handshake : t -> bool
    val mark_negotiated : t -> unit
    val await : t -> unit V.Handler.t option Fiber.t
    val initialize : t -> unit V.Handler.t -> unit Fiber.t
    val close : t -> unit Fiber.t
  end = struct
    type state =
      | Pre_handshake
      | Negotiated of unit V.Handler.t option Fiber.Ivar.t
      | Initialized of unit V.Handler.t
      | Closed

    type t = { mutable state : state }

    let create () = { state = Pre_handshake }

    let is_pre_handshake t =
      match t.state with
      | Pre_handshake -> true
      | Negotiated _ | Initialized _ | Closed -> false
    ;;

    let state_name = function
      | Pre_handshake -> "Pre_handshake"
      | Negotiated _ -> "Negotiated"
      | Initialized _ -> "Initialized"
      | Closed -> "Closed"
    ;;

    let transition t next =
      match t.state, next with
      | Pre_handshake, Negotiated _
      | Pre_handshake, Closed
      | Negotiated _, Initialized _
      | Negotiated _, Closed
      | Initialized _, Closed
      | Closed, Closed -> t.state <- next
      | from, to_ ->
        Code_error.raise
          "invalid client handler state transition"
          [ "from", Dyn.string (state_name from); "to", Dyn.string (state_name to_) ]
    ;;

    let mark_negotiated t =
      match t.state with
      | Pre_handshake -> transition t (Negotiated (Fiber.Ivar.create ()))
      | Negotiated _ | Initialized _ | Closed -> ()
    ;;

    let await t =
      match t.state with
      | Initialized handler -> Fiber.return (Some handler)
      | Closed -> Fiber.return None
      | Negotiated ivar -> Fiber.Ivar.read ivar
      | Pre_handshake -> Code_error.raise "await_handler called before handshake" []
    ;;

    let initialize t handler =
      match t.state with
      | Negotiated ivar ->
        transition t (Initialized handler);
        Fiber.Ivar.fill ivar (Some handler)
      | Pre_handshake | Initialized _ | Closed ->
        transition t (Initialized handler);
        Fiber.return ()
    ;;

    let close t =
      match t.state with
      | Negotiated ivar ->
        transition t Closed;
        Fiber.Ivar.fill ivar None
      | Pre_handshake | Initialized _ | Closed ->
        transition t Closed;
        Fiber.return ()
    ;;
  end

  type state =
    | Running
    | Terminated of [ `Connection_dead | `Exn of exn ]

  type t =
    { chan : Chan.t
    ; requests :
        ( Id.t
          , [ `Completed of Response.t | `Connection_dead | `Cancelled | `Exn of exn ]
              Fiber.Ivar.t )
          Table.t
    ; initialize : Initialize.Request.t
    ; mutable next_id : int
    ; mutable max_cancelled_poll_id : int
    ; mutable state : state
    ; handler : Handler_state.t
    ; on_preemptive_abort : Message.t -> unit Fiber.t
    }

  let connection_dead_error ?payload ~message () =
    Response.Error.create ?payload ~message ~kind:Connection_dead ()
  ;;

  let await_handler t = Handler_state.await t.handler

  let require_handler t =
    let+ handler = await_handler t in
    match handler with
    | Some handler -> handler
    | None ->
      raise (Response.Error.E (connection_dead_error ~message:"connection terminated" ()))
  ;;

  (* When the client is terminated via this function, the session is
     considered to be dead without a way to recover. *)
  let terminate t error =
    let* () = Fiber.return () in
    match t.state with
    | Terminated _ -> Fiber.return ()
    | Running ->
      t.state <- Terminated error;
      let ivars =
        Table.fold t.requests ~init:[] ~f:(fun ivar acc -> ivar :: acc) |> ref
      in
      Table.clear t.requests;
      let next_ivar () =
        Fiber.return
          (match !ivars with
           | [] -> None
           | x :: xs ->
             ivars := xs;
             Some x)
      in
      let error_result =
        (error
          :> [ `Connection_dead | `Exn of exn | `Completed of Response.t | `Cancelled ])
      in
      Fiber.fork_and_join_unit
        (fun () ->
           Fiber.fork_and_join_unit
             (fun () -> Chan.close t.chan)
             (fun () -> Handler_state.close t.handler))
        (fun () ->
           Fiber.parallel_iter next_ivar ~f:(fun ivar ->
             Fiber.Ivar.fill ivar error_result))
  ;;

  let terminate_on_error t ~where f =
    let* res = collect_first_error ~where f in
    match res with
    | Ok x -> Fiber.return x
    | Error exn ->
      let* () = terminate t (`Exn exn) in
      raise exn
  ;;

  let terminate_with_error t message info =
    (* TODO stop using code error here. If [terminate_with_error] is
       called, it's because the other side is doing something unexpected,
       not because we have a bug *)
    let exn = Code_error.E (Code_error.create message info) in
    let* () = terminate t (`Exn exn) in
    raise exn
  ;;

  let write_packets t packets =
    let* res = Chan.write t.chan packets in
    match res with
    | `Ok -> Fiber.return `Ok
    | `Exn exn ->
      let+ () = terminate t (`Exn exn) in
      `Closed
    | `Closed ->
      let+ () = terminate t `Connection_dead in
      `Closed
  ;;

  let write_packets_unit t packets =
    let+ (_ : [ `Ok | `Closed ]) = write_packets t packets in
    ()
  ;;

  let create ~chan ~initialize ~on_preemptive_abort =
    let requests = Table.create (module Id) 16 in
    { chan
    ; requests
    ; next_id = 0
    ; max_cancelled_poll_id = -1
    ; initialize
    ; state = Running
    ; handler = Handler_state.create ()
    ; on_preemptive_abort
    }
  ;;

  let prepare_request' conn (id, req) =
    match conn.state with
    | Terminated _ ->
      let payload =
        Sexp.record
          [ "id", Id.to_sexp id; "req", Conv.to_sexp (Conv.record Call.fields) req ]
      in
      Error
        (connection_dead_error
           ~payload
           ~message:"request sent while connection is dead"
           ())
    | Running ->
      let ivar = Fiber.Ivar.create () in
      (match Table.add conn.requests id ivar with
       | Ok () -> ()
       | Error _ -> Code_error.raise "duplicate id" [ "id", Id.to_dyn id ]);
      Ok ivar
  ;;

  let request_untyped conn (id, req) =
    let* () = Fiber.return () in
    match prepare_request' conn (id, req) with
    | Error e -> Fiber.return (`Completed (Error e))
    | Ok ivar ->
      let* () = write_packets_unit conn [ Request (id, req) ] in
      Fiber.Ivar.read ivar
  ;;

  let parse_response t decode = function
    | Error e -> Fiber.return (Error e)
    | Ok res ->
      (match decode res with
       | Ok s -> Fiber.return (Ok s)
       | Error e ->
         terminate_with_error
           t
           "response not matched by decl"
           [ "e", Response.Error.to_dyn e ])
  ;;

  let gen_id t = function
    | Some id -> id
    | None ->
      let id = Sexp.List [ Atom "auto"; Atom (Int.to_string t.next_id) ] in
      t.next_id <- t.next_id + 1;
      Id.make id
  ;;

  let gen_poll_id t =
    let n = t.next_id in
    t.next_id <- n + 1;
    let id = Sexp.List [ Atom "auto-poll"; Atom (Int.to_string n) ] in
    n, Id.make id
  ;;

  let is_cancelled_poll_id t id =
    match Id.to_sexp id with
    | Sexp.List [ Atom "auto-poll"; Atom n ] ->
      (match Int.of_string n with
       | Some n -> n >= 0 && n <= t.max_cancelled_poll_id
       | None -> false)
    | _ -> false
  ;;

  module Versioned = struct
    type ('a, 'b) request = ('a, 'b) Versioned_intf.Staged.request
    type 'a notification = 'a Versioned_intf.Staged.notification

    let prepare_request t (decl : _ Decl.Request.witness) =
      let+ handler = require_handler t in
      V.Handler.prepare_request handler decl
    ;;

    let prepare_notification (type a) t (decl : a Decl.Notification.witness) =
      let+ handler = require_handler t in
      V.Handler.prepare_notification handler decl
    ;;
  end

  let request t id ({ encode_req; decode_resp } : _ Versioned.request) req =
    let req = encode_req req in
    let* res = request_untyped t (id, req) in
    match res with
    | `Exn exn -> raise exn
    | `Connection_dead -> Fiber.return `Connection_dead
    | `Cancelled -> Fiber.return `Cancelled
    | `Completed res ->
      let+ res = parse_response t decode_resp res in
      `Completed res
  ;;

  let cancel t n id =
    match Table.find t.requests id with
    | None -> Fiber.return ()
    | Some ivar ->
      Table.remove t.requests id;
      t.max_cancelled_poll_id <- Int.max t.max_cancelled_poll_id n;
      Fiber.Ivar.fill ivar `Cancelled
  ;;

  let encode_notification (type a) t ({ encode } : a Versioned.notification) (n : a)
    : Call.t
    =
    let call = encode n in
    match t.state with
    | Running -> call
    | Terminated _ ->
      let err =
        let payload = Conv.to_sexp (Conv.record Call.fields) call in
        connection_dead_error
          ~payload
          ~message:"notification sent while connection is dead"
          ()
      in
      raise (Response.Error.E err)
  ;;

  let notification (type a) t (stg : a Versioned.notification) (n : a) =
    let* () = Fiber.return () in
    let call = encode_notification t stg n in
    let* res = write_packets t [ Notification call ] in
    match res with
    | `Ok -> Fiber.return ()
    | `Closed ->
      let payload = Conv.to_sexp (Conv.record Call.fields) call in
      raise
        (Response.Error.E
           (connection_dead_error
              ~payload
              ~message:"connection terminated while sending notification"
              ()))
  ;;

  let disconnected t = Chan.disconnected t.chan

  module Stream = struct
    type nonrec 'a t =
      { poll : (Id.t, 'a option) Versioned.request
      ; cancel : Id.t Versioned.notification
      ; client : t
      ; id : Id.t
      ; mutable pending_request_id : (int * Id.t) option
      ; mutable active : bool
      }

    let create sub client id =
      let+ handler = require_handler client in
      let open Result.O in
      let+ poll = V.Handler.prepare_request handler (Sub.poll sub)
      and+ cancel = V.Handler.prepare_notification handler (Sub.poll_cancel sub) in
      { poll; cancel; client; id; pending_request_id = None; active = true }
    ;;

    let check_active t =
      if not t.active then Code_error.raise "polling is inactive" [ "id", Id.to_dyn t.id ]
    ;;

    let next t =
      let* () = Fiber.return () in
      check_active t;
      (match t.pending_request_id with
       | Some _ ->
         Code_error.raise "Poll.next: previous Poll.next did not terminate yet" []
       | None -> ());
      let n, id = gen_poll_id t.client in
      t.pending_request_id <- Some (n, id);
      let+ res = request t.client id t.poll t.id in
      t.pending_request_id <- None;
      match res with
      | `Connection_dead | `Cancelled -> None
      | `Completed (Ok res) -> res
      | `Completed (Error e) ->
        (* cwong: Should this really be a raise? *)
        raise (Response.Error.E e)
    ;;

    let cancel t =
      let* () = Fiber.return () in
      check_active t;
      t.active <- false;
      (* XXX should we add a pool to stop waiting for the notification to
           reach the server? *)
      let notify () = notification t.client t.cancel t.id in
      match t.pending_request_id with
      | None -> notify ()
      | Some (n, id) -> Fiber.fork_and_join_unit (fun () -> cancel t.client n id) notify
    ;;
  end

  let no_cancel_raise_connection_dead id = function
    | `Cancelled -> Code_error.raise "unexpected cancellation" [ "id", Id.to_dyn id ]
    | `Exn exn -> raise exn
    | `Completed s -> s
    | `Connection_dead ->
      let payload = Sexp.record [ "id", Id.to_sexp id ] in
      Error
        (connection_dead_error
           ~payload
           ~message:"Connection terminated. This request will never receive a response."
           ())
  ;;

  let request ?id t spec req =
    let id = gen_id t id in
    let+ res = request t id spec req in
    no_cancel_raise_connection_dead id res
  ;;

  let poll ?id client sub =
    let* () = Fiber.return () in
    let id = gen_id client id in
    Stream.create sub client id
  ;;

  module Batch = struct
    type nonrec t =
      { client : t
      ; mutable pending : Packet.t list
      }

    let create client = { client; pending = [] }

    let notification t n a =
      let call = encode_notification t.client n a in
      t.pending <- Notification call :: t.pending
    ;;

    let request
          (type a b)
          ?id
          t
          ({ encode_req; decode_resp } : (a, b) Versioned.request)
          (req : a)
      : (b, _) result Fiber.t
      =
      let* () = Fiber.return () in
      let id = gen_id t.client id in
      let call = encode_req req in
      let ivar = prepare_request' t.client (id, call) in
      match ivar with
      | Error e -> Fiber.return (Error e)
      | Ok ivar ->
        t.pending <- Packet.Request (id, call) :: t.pending;
        let* res = Fiber.Ivar.read ivar in
        (* currently impossible because there's no batching for polling and
             cancellation is only available for polled requests *)
        let res = no_cancel_raise_connection_dead id res in
        parse_response t.client decode_resp res
    ;;

    let submit t =
      let* () = Fiber.return () in
      let pending = List.rev t.pending in
      t.pending <- [];
      write_packets_unit t.client pending
    ;;
  end

  let initialize_id = Id.make (List [ Atom "initialize" ])
  let version_menu_id = Id.make (List [ Atom "version menu" ])

  let read_packets t packets =
    let handle_packet packet =
      terminate_on_error t ~where:"packet handler" (fun () ->
        match packet with
        | Packet.Notification n ->
          if Handler_state.is_pre_handshake t.handler
          then
            if Method.Name.equal n.method_ Procedures.Server_side.abort.decl.method_
            then (
              match Conv.of_sexp Message.sexp n.params with
              | Ok msg -> t.on_preemptive_abort msg
              | Error error ->
                terminate_with_error
                  t
                  "fatal: server aborted connection, but couldn't parse reason"
                  [ "reason", Sexp.to_dyn n.params; "error", Conv.dyn_of_error error ])
            else
              terminate_with_error
                t
                "received unexpected notification before handshake completed"
                [ "notification", Call.to_dyn n ]
          else
            let* handler = await_handler t in
            (match handler with
             | None -> Fiber.return ()
             | Some handler ->
               let* result = V.Handler.handle_notification handler () n in
               (match result with
                | Error e ->
                  terminate_with_error
                    t
                    "received bad notification from server"
                    [ "error", Response.Error.to_dyn e; "notification", Call.to_dyn n ]
                | Ok () -> Fiber.return ()))
        | Request (id, req) ->
          if Handler_state.is_pre_handshake t.handler
          then
            terminate_with_error
              t
              "received unexpected request before handshake completed"
              [ "id", Id.to_dyn id; "request", Call.to_dyn req ]
          else
            let* handler = await_handler t in
            (match handler with
             | None -> Fiber.return ()
             | Some handler ->
               let* result =
                 Fiber.collect_errors (fun () ->
                   V.Handler.handle_request handler () (id, req))
               in
               let result =
                 match result with
                 | Ok r -> r
                 | Error [ Response.Error.E t ] -> Error t
                 | Error exns ->
                   let payload =
                     Sexp.List
                       (List.map exns ~f:(fun exn -> Sexp.Atom (Printexc.to_string exn)))
                   in
                   Error
                     (Response.Error.create
                        ~payload
                        ~kind:Code_error
                        ~message:"unexpected error"
                        ())
               in
               write_packets_unit t [ Response (id, result) ])
        | Response (id, response) ->
          (match Table.find t.requests id with
           | Some ivar ->
             Table.remove t.requests id;
             if Id.equal id version_menu_id then Handler_state.mark_negotiated t.handler;
             Fiber.Ivar.fill ivar (`Completed response)
           | None ->
             if is_cancelled_poll_id t id
             then Fiber.return ()
             else
               terminate_with_error
                 t
                 "unexpected response"
                 [ "id", Id.to_dyn id; "response", Response.to_dyn response ]))
    in
    let* () =
      terminate_on_error t ~where:"read_packets" (fun () ->
        Fiber.parallel_iter packets ~f:(fun packet ->
          match t.state with
          | Running -> handle_packet packet
          | Terminated _ -> Fiber.return ()))
    in
    terminate t `Connection_dead
  ;;

  module Handler = struct
    type nonrec t =
      { log : Message.t -> unit Fiber.t
      ; abort : Message.t -> unit Fiber.t
      }

    let log { Message.payload; message } =
      let+ () = Fiber.return () in
      match payload with
      | None -> Format.eprintf "%s@." message
      | Some payload -> Format.eprintf "%s: %s@." message (Sexp.to_string payload)
    ;;

    let abort m = raise (Abort (Server_aborted m))
    let default = { log; abort }
    let create ?(log = log) ?(abort = abort) () = { log; abort }
  end

  type proc =
    | Request : ('a, 'b) Decl.request -> proc
    | Notification : 'a Decl.notification -> proc
    | Poll : 'a Procedures.Poll.t -> proc
    | Handle_request : ('a, 'b) Decl.request * ('a -> 'b Fiber.t) -> proc

  let setup_versioning ~private_menu ~(handler : Handler.t) =
    let module Builder = V.Builder in
    let t : unit Builder.t = Builder.create () in
    List.iter Procedures.Builtin.declared_by_client ~f:(function
      | Procedures.Builtin.Request { decl; _ } -> Builder.declare_request t decl
      | Procedures.Builtin.Notification { decl; _ } -> Builder.declare_notification t decl);
    Builder.implement_notification t Procedures.Server_side.abort (fun () ->
      handler.abort);
    Builder.implement_notification t Procedures.Server_side.log (fun () -> handler.log);
    List.iter private_menu ~f:(function
      | Handle_request (r, h) -> Builder.implement_request t r (fun () -> h)
      | Request r -> Builder.declare_request t r
      | Notification n -> Builder.declare_notification t n
      | Poll p ->
        Builder.declare_request t (Procedures.Poll.poll p);
        Builder.declare_notification t (Procedures.Poll.cancel p));
    t
  ;;

  let connect_raw
        chan
        (initialize : Initialize.Request.t)
        ~(private_menu : proc list)
        ~(handler : Handler.t)
        ~f
    =
    let builder = setup_versioning ~handler ~private_menu in
    let client =
      let on_preemptive_abort = handler.abort in
      create ~initialize ~chan ~on_preemptive_abort
    in
    let packets () =
      match client.state with
      | Terminated _ -> Fiber.return None
      | Running ->
        let+ read = Chan.read chan in
        (match client.state with
         | Terminated _ -> None
         | Running ->
           Option.map read ~f:(fun sexp ->
             match Conv.of_sexp Packet.sexp sexp with
             | Error e -> raise (Abort (Invalid_session e))
             | Ok message -> message))
    in
    let handshake () =
      let request_or_raise id call =
        let+ res = request_untyped client (id, call) in
        match no_cancel_raise_connection_dead id res with
        | Ok sexp -> sexp
        | Error e -> raise (Response.Error.E e)
      in
      let decode conv sexp =
        match Conv.of_sexp conv sexp with
        | Ok x -> x
        | Error e -> raise (Abort (Invalid_session e))
      in
      let* init_resp =
        request_or_raise initialize_id (Initialize.Request.to_call initialize)
      in
      let (_ : Initialize.Response.t) = decode Initialize.Response.sexp init_resp in
      let offered = V.Builder.registered_procedures builder in
      let supported_versions =
        Version_negotiation.Request.create offered |> Version_negotiation.Request.to_call
      in
      let* menu_resp = request_or_raise version_menu_id supported_versions in
      let (Selected methods) = decode Version_negotiation.Response.sexp menu_resp in
      match Menu.of_list methods with
      | Error (method_, a, b) ->
        terminate_with_error
          client
          "server responded with invalid version menu"
          [ "duplicated", Dyn.Tuple [ Method.Name.to_dyn method_; Dyn.Int a; Dyn.Int b ] ]
      | Ok menu ->
        let offered_versions =
          List.fold_left
            offered
            ~init:Method.Name.Map.empty
            ~f:(fun acc (method_, versions) ->
              let versions = Method.Version.Set.of_list versions in
              Method.Name.Map.update acc method_ ~f:(function
                | None -> Some versions
                | Some existing -> Some (Method.Version.Set.union existing versions)))
        in
        let unsupported =
          List.filter methods ~f:(fun (method_, version) ->
            match Method.Name.Map.find offered_versions method_ with
            | None -> true
            | Some versions -> not (Method.Version.Set.mem versions version))
        in
        (match unsupported with
         | [] -> Fiber.return menu
         | _ :: _ ->
           terminate_with_error
             client
             "server responded with invalid version menu"
             [ ( "unsupported"
               , Dyn.list
                   (fun (method_, version) ->
                      Dyn.Tuple [ Method.Name.to_dyn method_; Dyn.Int version ])
                   unsupported )
             ])
    in
    let run () =
      Fiber.finalize
        (fun () ->
           let* menu = handshake () in
           let handler = V.Builder.to_handler builder ~menu in
           match client.state with
           | Terminated (`Exn _) -> Fiber.return None
           | Terminated `Connection_dead ->
             raise
               (Response.Error.E
                  (connection_dead_error
                     ~message:"connection terminated before session started"
                     ()))
           | Running ->
             let* () = Handler_state.initialize client.handler handler in
             let+ res = f client in
             Some res)
        ~finally:(fun () -> terminate client `Connection_dead)
    in
    let+ res = Fiber.fork_and_join_unit (fun () -> read_packets client packets) run in
    match res with
    | Some res -> res
    | None -> Code_error.raise "client terminated with exception without raising" []
  ;;

  let connect_with_menu ?(handler = Handler.default) ~private_menu chan init ~f =
    connect_raw (Chan.of_chan chan) init ~handler ~private_menu ~f
  ;;

  let connect = connect_with_menu ~private_menu:[]
end
