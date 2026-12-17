open Stdune
open Fiber.O
open Dune_scheduler

module Socket = struct
  external pthread_chdir : string -> unit = "dune_pthread_chdir"
  external reset_pthread_cwd : unit -> unit = "dune_reset_pthread_cwd"
  external set_nosigpipe : Unix.file_descr -> unit = "dune_set_nosigpipe"
  external is_osx : unit -> bool = "dune_pthread_chdir_is_osx" [@@noalloc]

  let max_len = 104 (* 108 on some systems but we keep it conservative *)

  let with_sockaddr ~name (sa : Unix.sockaddr) ~f =
    match sa with
    | ADDR_UNIX socket when String.length socket > max_len ->
      let dir = Filename.dirname socket in
      let sock = Unix.ADDR_UNIX (Filename.basename socket) in
      if is_osx ()
      then (
        pthread_chdir dir;
        Exn.protect ~f:(fun () -> f sock) ~finally:reset_pthread_cwd)
      else if Sys.unix
      then (
        let old = Sys.getcwd () in
        Sys.chdir dir;
        Exn.protect ~f:(fun () -> f sock) ~finally:(fun () -> Sys.chdir old))
      else Code_error.raise name [ "socket", Dyn.string socket ]
    | _ -> f sa
  ;;

  let connect fd sa =
    with_sockaddr ~name:"Socket.connect" sa ~f:(fun sa ->
      Unix.connect (Fd.unsafe_to_unix_file_descr fd) sa)
  ;;

  let bind fd sa =
    with_sockaddr ~name:"Socket.bind" sa ~f:(fun sa ->
      Unix.bind (Fd.unsafe_to_unix_file_descr fd) sa)
  ;;

  let maybe_set_nosigpipe fd =
    if is_osx () then set_nosigpipe (Fd.unsafe_to_unix_file_descr fd)
  ;;

  let prepare_fd fd =
    match maybe_set_nosigpipe fd with
    | exception exn ->
      Fd.close fd;
      Error exn
    | () ->
      Fd.set_nonblock fd;
      Ok ()
  ;;
end

let unlink_socket_path (addr : Unix.sockaddr) =
  match addr with
  | ADDR_UNIX path -> Fpath.unlink_no_err path
  | _ -> ()
;;

let close_bound_socket_sync (addr, fd) =
  Exn.try_all [ (fun () -> Fd.close fd); (fun () -> unlink_socket_path addr) ]
;;

let close_bound_socket (addr, fd) =
  let+ () = Async_io.close fd in
  unlink_socket_path addr
;;

module Session = struct
  module Id = Stdune.Id.Make ()

  module State = struct
    type t =
      | Closed
      | Open of
          { out_buf : Io_buffer.t
          ; in_buf : Io_buffer.t
          ; fd : Fd.t
          ; mutable read_eof : bool
          ; write_mutex : Fiber.Mutex.t
          ; read_mutex : Fiber.Mutex.t
          }
  end

  open State

  type t =
    { id : Id.t
    ; mutable state : State.t
    }

  let create fd =
    let id = Id.gen () in
    Dune_trace.emit Rpc (fun () -> Dune_trace.Event.Rpc.session ~id:(Id.to_int id) `Start);
    let state =
      let size = 8192 in
      Open
        { fd
        ; in_buf = Io_buffer.create ~size
        ; out_buf = Io_buffer.create ~size
        ; read_eof = false
        ; write_mutex = Fiber.Mutex.create ()
        ; read_mutex = Fiber.Mutex.create ()
        }
    in
    { id; state }
  ;;

  let of_fd fd =
    Socket.prepare_fd fd
    |> Result.map ~f:(fun () ->
      Fd.set_close_on_exec fd;
      create fd)
    |> Result.ok_exn
  ;;

  let is_closed t =
    match t.state with
    | Closed -> true
    | Open _ -> false
  ;;

  let close_fd t =
    let* () = Fiber.return () in
    match t.state with
    | Closed -> Fiber.return ()
    | Open { fd; _ } ->
      t.state <- Closed;
      Async_io.close fd
  ;;

  module Lexer = Csexp.Parser.Lexer
  module Stack = Csexp.Parser.Stack

  let min_read = 8192

  let emit_packet_read t ~success ~error =
    Dune_trace.emit Rpc (fun () ->
      Dune_trace.Event.Rpc.packet_read ~id:(Id.to_int t.id) ~success ~error)
  ;;

  let read t =
    let* () = Fiber.return () in
    match t.state with
    | Closed ->
      emit_packet_read t ~success:true ~error:None;
      Fiber.return None
    | Open ({ fd; in_buf; read_mutex; _ } as open_) ->
      let lexer = Lexer.create () in
      let buf = Buffer.create 16 in
      let eof parser =
        match parser with
        | Stack.Empty ->
          (match Lexer.feed_eoi lexer with
           | () -> Ok None
           | exception exn -> Error exn)
        | _ -> Error (Csexp.Parser.Parse_error Csexp.Parser.premature_end_of_input)
      in
      let rec refill () =
        if Io_buffer.length in_buf > 0
        then Fiber.return (Ok `Continue)
        else if open_.read_eof || is_closed t
        then Fiber.return (Ok `Eof)
        else (
          Io_buffer.maybe_resize_to_fit in_buf min_read;
          let pos = Io_buffer.write_pos in_buf in
          let len = Io_buffer.max_write_len in_buf in
          match
            Unix.read (Fd.unsafe_to_unix_file_descr fd) (Io_buffer.bytes in_buf) pos len
          with
          | exception Unix.Unix_error (EINTR, _, _) -> refill ()
          | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) ->
            let task = Async_io.ready fd `Read ~f:ignore in
            Async_io.Task.await task
            >>= (function
             | Ok () -> refill ()
             | Error `Cancelled -> Fiber.return (Ok `Eof)
             | Error (`Exn e) -> Fiber.return (Error e))
          | (exception Unix.Unix_error (ECONNRESET, _, _)) | 0 ->
            open_.read_eof <- true;
            Fiber.return (Ok `Eof)
          | exception exn -> Fiber.return (Error exn)
          | len ->
            Io_buffer.commit_write in_buf ~len;
            Fiber.return (Ok `Continue))
      and read parser =
        let* res = refill () in
        match res with
        | Error _ as e -> Fiber.return e
        | Ok `Eof -> Fiber.return (eof parser)
        | Ok `Continue ->
          let char = Io_buffer.read_char_exn in_buf in
          (match Lexer.feed lexer char with
           | exception (Csexp.Parser.Parse_error _ as exn) -> Fiber.return (Error exn)
           | Atom n ->
             Buffer.clear buf;
             atom parser n
           | (Lparen | Rparen | Await) as token ->
             (match Stack.add_token token parser with
              | exception (Csexp.Parser.Parse_error _ as exn) -> Fiber.return (Error exn)
              | Sexp (sexp, Empty) -> Fiber.return (Ok (Some sexp))
              | parser -> read parser))
      and atom parser n =
        if n = 0
        then (
          let atom = Buffer.contents buf in
          match Stack.add_atom atom parser with
          | Sexp (sexp, Empty) -> Fiber.return (Ok (Some sexp))
          | parser -> read parser)
        else
          refill ()
          >>= function
          | Error _ as e -> Fiber.return e
          | Ok `Eof ->
            Fiber.return
              (Error (Csexp.Parser.Parse_error Csexp.Parser.premature_end_of_input))
          | Ok `Continue ->
            let n' = Io_buffer.read_into_buffer in_buf buf ~max_len:n in
            atom parser (n - n')
      in
      Fiber.Mutex.with_lock read_mutex ~f:(fun () ->
        let* res = if is_closed t then Fiber.return (Ok None) else read Stack.Empty in
        match res with
        | Error exn ->
          let error = Printexc.to_string exn in
          emit_packet_read t ~success:false ~error:(Some error);
          (match exn with
           | Csexp.Parser.Parse_error _ ->
             Log.warn
               "malformed csexp rpc packet"
               [ "id", Dyn.int (Id.to_int t.id); "error", Dyn.string error ]
           | _ -> Dune_util.Report_error.report_exception exn);
          let+ () = close_fd t in
          None
        | Ok None ->
          emit_packet_read t ~success:true ~error:None;
          let+ () = close_fd t in
          None
        | Ok (Some sexp) ->
          emit_packet_read t ~success:true ~error:None;
          Fiber.return (Some sexp))
  ;;

  external send : Unix.file_descr -> Bytes.t -> int -> int -> int = "dune_send"

  let write fd bytes pos len =
    let fd = Fd.unsafe_to_unix_file_descr fd in
    match Platform.OS.value with
    | Linux -> send fd bytes pos len
    | _ -> Unix.single_write fd bytes pos len
  ;;

  let rec csexp_write_loop t fd out_buf token =
    if Io_buffer.flushed out_buf token
    then Fiber.return (Ok ())
    else if is_closed t
    then Fiber.return (Error `Cancelled)
    else (
      (* We always make sure to try and write the entire buffer.
         This should minimize the amount of [write] calls we need
         to do *)
      let bytes = Io_buffer.bytes out_buf in
      let pos = Io_buffer.pos out_buf in
      let len = Io_buffer.length out_buf in
      match write fd bytes pos len with
      | written ->
        Io_buffer.read out_buf written;
        csexp_write_loop t fd out_buf token
      | exception Unix.Unix_error (EINTR, _, _) -> csexp_write_loop t fd out_buf token
      | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) ->
        let task = Async_io.ready fd `Write ~f:ignore in
        Async_io.Task.await task
        >>= (function
         | Ok () -> csexp_write_loop t fd out_buf token
         | Error _ as e -> Fiber.return e)
      | exception Unix.Unix_error (EPIPE, _, _) -> Fiber.return (Error `Cancelled)
      | exception exn -> Fiber.return (Error (`Exn exn)))
  ;;

  let write t sexps =
    let* () = Fiber.return () in
    Dune_trace.emit Rpc (fun () ->
      Dune_trace.Event.Rpc.packet_write ~id:(Id.to_int t.id) ~count:(List.length sexps));
    match t.state with
    | Closed -> Fiber.return (Error `Closed)
    | Open { fd; out_buf; write_mutex; _ } ->
      Fiber.Mutex.with_lock write_mutex ~f:(fun () ->
        if is_closed t
        then Fiber.return (Error `Closed)
        else (
          Io_buffer.write_csexps out_buf sexps;
          let flush_token = Io_buffer.flush_token out_buf in
          csexp_write_loop t fd out_buf flush_token
          >>= function
          | Ok () -> Fiber.return (Ok ())
          | Error error ->
            (match error with
             | `Cancelled -> ()
             | `Exn exn ->
               Dune_trace.emit Rpc (fun () ->
                 Dune_trace.Event.Rpc.dropped_write_client_disconnect exn));
            let+ () = close_fd t in
            Error `Closed))
  ;;

  let close t =
    let* () = Fiber.return () in
    Dune_trace.emit Rpc (fun () -> Dune_trace.Event.Rpc.close ~id:(Id.to_int t.id));
    match t.state with
    | Closed -> Fiber.return ()
    | Open { fd; _ } ->
      (try
         (* TODO this hack is temporary until we get rid of dune rpc init *)
         Unix.shutdown (Fd.unsafe_to_unix_file_descr fd) Unix.SHUTDOWN_ALL
       with
       | Unix.Unix_error (_, _, _) -> ());
      close_fd t
  ;;
end

module Server = struct
  module Id = Stdune.Id.Make ()

  module Transport = struct
    type state =
      [ `Running
      | `Stopping
      | `Stopped
      ]

    type t =
      { sockets : (Unix.sockaddr * Fd.t) list
      ; mutable task : unit Async_io.Task.t option
      ; mutable state : state
      ; closed : unit Fiber.Ivar.t
      }

    let state_name = function
      | `Running -> "Running"
      | `Stopping -> "Stopping"
      | `Stopped -> "Stopped"
    ;;

    let transition t next =
      match t.state, next with
      | `Running, (`Stopping | `Stopped) | `Stopping, `Stopped -> t.state <- next
      | from, to_ ->
        Code_error.raise
          "invalid transport state transition"
          [ "from", Dyn.string (state_name from); "to", Dyn.string (state_name to_) ]
    ;;

    let create sockets ~backlog =
      List.iter sockets ~f:(fun (_, fd) ->
        Unix.listen (Fd.unsafe_to_unix_file_descr fd) backlog);
      { sockets; task = None; state = `Running; closed = Fiber.Ivar.create () }
    ;;

    let close_sync t =
      match t.state with
      | `Stopped -> ()
      | `Stopping -> Code_error.raise "close_sync called on a stopping transport" []
      | `Running ->
        transition t `Stopped;
        List.iter t.sockets ~f:close_bound_socket_sync
    ;;

    let stop t =
      let* () = Fiber.return () in
      match t.state with
      | `Stopped -> Fiber.return ()
      | `Stopping -> Fiber.Ivar.read t.closed
      | `Running ->
        transition t `Stopping;
        Fiber.finalize
          (fun () ->
             let* () =
               match t.task with
               | None -> Fiber.return ()
               | Some task ->
                 t.task <- None;
                 let* () = Async_io.Task.cancel task in
                 let+ (_ : (unit, [ `Cancelled | `Exn of exn ]) result) =
                   Async_io.Task.await task
                 in
                 ()
             in
             Fiber.parallel_iter t.sockets ~f:close_bound_socket)
          ~finally:(fun () ->
            transition t `Stopped;
            Fiber.Ivar.fill t.closed ())
    ;;

    let rec try_accept = function
      | [] -> `Would_block
      | ((_, fd) as socket) :: rest ->
        (match Unix.accept ~cloexec:true (Fd.unsafe_to_unix_file_descr fd) with
         | fd, _ ->
           let fd = Fd.unsafe_of_unix_file_descr fd in
           let () = Result.ok_exn (Socket.prepare_fd fd) in
           `Accepted fd
         | exception Unix.Unix_error (EINTR, _, _) -> try_accept (socket :: rest)
         | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> try_accept rest
         | exception Unix.Unix_error (Unix.EINVAL, _, _) when Platform.OS.(value = Darwin)
           -> try_accept rest
         | exception exn -> `Exn (Exn_with_backtrace.capture exn))
    ;;

    let rec accept t =
      let* () = Fiber.return () in
      match t.state with
      | `Stopping | `Stopped -> Fiber.return (Ok None)
      | `Running ->
        if Option.is_some t.task
        then Code_error.raise "concurrent Csexp_rpc.Server.Transport.accept" [];
        (match try_accept t.sockets with
         | `Accepted fd -> Fiber.return (Ok (Some fd))
         | `Exn exn ->
           let+ () = stop t in
           Error exn
         | `Would_block ->
           let task = Async_io.ready_one t.sockets `Read ~f:(fun _ _ -> ()) in
           t.task <- Some task;
           let* res = Async_io.Task.await task in
           t.task <- None;
           (match res with
            | Ok () -> accept t
            | Error `Cancelled ->
              let+ () = stop t in
              Ok None
            | Error (`Exn exn) ->
              let+ () = stop t in
              Error (Exn_with_backtrace.capture exn)))
    ;;
  end

  type state =
    [ `Listening of Transport.t
    | `Serving of Transport.t
    | `Closing of unit Fiber.Ivar.t
    | `Closed
    ]

  type t =
    { id : Id.t
    ; mutable state : state
    }

  let state_name = function
    | `Listening _ -> "Listening"
    | `Serving _ -> "Serving"
    | `Closing _ -> "Closing"
    | `Closed -> "Closed"
  ;;

  let transition t next =
    match t.state, next with
    | `Listening _, (`Serving _ | `Closed)
    | (`Listening _ | `Serving _), `Closing _
    | `Closing _, `Closed -> t.state <- next
    | from, to_ ->
      Code_error.raise
        "invalid csexp rpc server state transition"
        [ "from", Dyn.string (state_name from); "to", Dyn.string (state_name to_) ]
  ;;

  let create sockaddrs ~backlog =
    let bound = ref [] in
    let cleanup () =
      List.iter !bound ~f:close_bound_socket_sync;
      bound := []
    in
    let bind_socket sockaddr =
      let fd =
        Unix.socket ~cloexec:true (Unix.domain_of_sockaddr sockaddr) Unix.SOCK_STREAM 0
        |> Fd.unsafe_of_unix_file_descr
      in
      match
        Fd.set_nonblock fd;
        (match (sockaddr : Unix.sockaddr) with
         | ADDR_UNIX _ -> ()
         | ADDR_INET _ ->
           Unix.setsockopt (Fd.unsafe_to_unix_file_descr fd) Unix.SO_REUSEADDR true);
        Socket.bind fd sockaddr
      with
      | () ->
        bound := (sockaddr, fd) :: !bound;
        sockaddr, fd
      | exception exn ->
        Fd.close fd;
        raise exn
    in
    try
      Exn.protect ~finally:cleanup ~f:(fun () ->
        let sockets = List.map sockaddrs ~f:bind_socket in
        let transport = Transport.create sockets ~backlog in
        bound := [];
        Ok { id = Id.gen (); state = `Listening transport })
    with
    | Unix.Unix_error (EADDRINUSE, _, _) -> Error `Already_in_use
  ;;

  let serve (t : t) =
    let transport =
      match t.state with
      | `Closed -> Code_error.raise "already closed" []
      | `Closing _ -> Code_error.raise "already closing" []
      | `Serving _ -> Code_error.raise "already running" []
      | `Listening transport -> transport
    in
    transition t (`Serving transport);
    let loop () =
      Dune_trace.emit Rpc (fun () ->
        Dune_trace.Event.Rpc.accept ~id:(Id.to_int t.id) `Start None);
      let+ accept = Transport.accept transport in
      Dune_trace.emit Rpc (fun () ->
        let res =
          match accept with
          | Error exn -> `Error exn
          | Ok None -> `Close
          | Ok (Some _) -> `Accept
        in
        Dune_trace.Event.Rpc.accept ~id:(Id.to_int t.id) `Stop (Some res));
      match accept with
      | Error _ | Ok None -> None
      | Ok (Some fd) -> Some (Session.create fd)
    in
    Fiber.return (Fiber.Stream.In.create loop)
  ;;

  let stop t =
    let* () = Fiber.return () in
    match t.state with
    | `Closed -> Fiber.return ()
    | `Closing closed -> Fiber.Ivar.read closed
    | `Listening transport | `Serving transport ->
      let closed = Fiber.Ivar.create () in
      transition t (`Closing closed);
      Dune_trace.emit Rpc (fun () ->
        Dune_trace.Event.Rpc.shutdown ~id:(Id.to_int t.id) `Start);
      Fiber.finalize
        (fun () -> Transport.stop transport)
        ~finally:(fun () ->
          transition t `Closed;
          Dune_trace.emit Rpc (fun () ->
            Dune_trace.Event.Rpc.shutdown ~id:(Id.to_int t.id) `Stop);
          Fiber.Ivar.fill closed ())
  ;;

  let close_unserved t =
    match t.state with
    | `Closed -> ()
    | `Listening transport ->
      transition t `Closed;
      Transport.close_sync transport
    | `Closing _ -> Code_error.raise "close_unserved called on a closing server" []
    | `Serving _ -> Code_error.raise "close_unserved called on a serving server" []
  ;;

  let socket_name ((addr, fd) : Unix.sockaddr * Fd.t) =
    match addr with
    | ADDR_UNIX _ -> addr
    | ADDR_INET _ -> Unix.getsockname (Fd.unsafe_to_unix_file_descr fd)
  ;;

  let listening_address t =
    match t.state with
    | `Listening { Transport.sockets; _ } | `Serving { Transport.sockets; _ } ->
      List.map ~f:socket_name sockets
    | `Closing _ | `Closed -> Code_error.raise "server is already closed" []
  ;;
end

module Client = struct
  type t =
    { mutable fd : Fd.t option
    ; sockaddr : Unix.sockaddr
    }

  let create sockaddr = { sockaddr; fd = None }

  let create_fd sockaddr =
    let fd =
      Unix.socket ~cloexec:true (Unix.domain_of_sockaddr sockaddr) Unix.SOCK_STREAM 0
      |> Fd.unsafe_of_unix_file_descr
    in
    Result.map (Socket.prepare_fd fd) ~f:(fun () -> fd)
  ;;

  let close_fd t =
    match t.fd with
    | None -> Fiber.return ()
    | Some fd ->
      t.fd <- None;
      Async_io.close fd
  ;;

  let connect t =
    let* () = Fiber.return () in
    let backtrace = Printexc.get_callstack 10 in
    let error exn = Error { Exn_with_backtrace.exn; backtrace } in
    let cancelled () = error (Failure "connect cancelled") in
    match create_fd t.sockaddr with
    | Error exn -> Fiber.return (error exn)
    | Ok fd ->
      t.fd <- Some fd;
      Fiber.finalize
        ~finally:(fun () -> close_fd t)
        (fun () ->
           Async_io.connect Socket.connect fd t.sockaddr
           >>| function
           | Ok () ->
             (match t.fd with
              | Some fd' when Fd.equal fd fd' ->
                t.fd <- None;
                Ok (Session.create fd)
              | _ -> cancelled ())
           | Error `Cancelled -> cancelled ()
           | Error (`Exn exn) -> error exn)
  ;;

  let connect_exn t =
    connect t
    >>| function
    | Ok s -> s
    | Error e -> Exn_with_backtrace.reraise e
  ;;

  let stop t =
    let* () = Fiber.return () in
    close_fd t
  ;;
end
