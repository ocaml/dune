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
        let old = Unix.getcwd () in
        Unix.chdir dir;
        Exn.protect ~f:(fun () -> f sock) ~finally:(fun () -> Unix.chdir old))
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
    if not (is_osx ())
    then Ok ()
    else (
      match set_nosigpipe (Fd.unsafe_to_unix_file_descr fd) with
      | () -> Ok ()
      | exception Unix.Unix_error (EINVAL, _, _) -> Error `Peer_closed)
  ;;

  let prepare_fd fd =
    try
      let write_closed =
        match maybe_set_nosigpipe fd with
        | Ok () -> false
        | Error `Peer_closed -> true
      in
      Fd.set_nonblock fd;
      Ok (`Write_closed write_closed)
    with
    | exn ->
      Fd.close fd;
      Error exn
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

  module Fds = struct
    type t =
      | Empty
      | Range of
          { first : int
          ; count : int
          }
  end

  type fd_passing =
    { received : (int, Fd.t) Table.t
    ; mutable next_received : int
    ; mutable next_sent : int
    }

  module State = struct
    type t =
      | Closed
      | Closing of unit Fiber.Ivar.t
      | Open of
          { out_buf : Io_buffer.t
          ; in_buf : Io_buffer.t
          ; fd : Fd.t
          ; mutable read_eof : bool
          ; write_closed : bool
          ; write_mutex : Fiber.Mutex.t
          ; read_mutex : Fiber.Mutex.t
          ; fd_passing : fd_passing option
          }
  end

  open State

  type t =
    { id : Id.t
    ; mutable state : State.t
    }

  let create ~write_closed ~fd_passing fd =
    if Fd.is_closed fd
    then
      Code_error.raise
        "Csexp_rpc.Session.create called on closed fd"
        [ "fd", Fd.to_dyn fd ];
    let id = Id.gen () in
    Dune_trace.emit Rpc (fun () -> Dune_trace.Event.Rpc.session ~id:(Id.to_int id) `Start);
    let state =
      let size = 65536 in
      Open
        { fd
        ; in_buf = Io_buffer.create ~size
        ; out_buf = Io_buffer.create ~size
        ; read_eof = false
        ; write_closed
        ; write_mutex = Fiber.Mutex.create ()
        ; read_mutex = Fiber.Mutex.create ()
        ; fd_passing
        }
    in
    { id; state }
  ;;

  let of_fd fd =
    Socket.prepare_fd fd
    |> Result.map ~f:(fun (`Write_closed write_closed) ->
      Fd.set_close_on_exec fd;
      let fd_passing =
        Some { received = Table.create (module Int) 16; next_received = 0; next_sent = 0 }
      in
      create ~write_closed ~fd_passing fd)
    |> Result.ok_exn
  ;;

  let is_closed t =
    match t.state with
    | Closed | Closing _ -> true
    | Open _ -> false
  ;;

  let close_fd t =
    let* () = Fiber.return () in
    match t.state with
    | Closed -> Fiber.return ()
    | Closing closed -> Fiber.Ivar.read closed
    | Open { fd; fd_passing; _ } ->
      let closed = Fiber.Ivar.create () in
      t.state <- Closing closed;
      Option.iter fd_passing ~f:(fun { received; _ } ->
        Table.iter received ~f:Fd.close;
        Table.clear received);
      Fiber.finalize
        (fun () -> Async_io.close fd)
        ~finally:(fun () ->
          (match t.state with
           | Closing _ -> t.state <- Closed
           | Open _ | Closed -> Code_error.raise "expected Closing session state" []);
          Fiber.Ivar.fill closed ())
  ;;

  external send_fds_syscall
    :  Unix.file_descr
    -> Unix.file_descr array
    -> int
    -> int
    -> unit
    = "dune_rpc_send_fds"

  external recv_fds_syscall
    :  Unix.file_descr
    -> Bytes.t
    -> int
    -> int
    -> int * Unix.file_descr list
    = "dune_rpc_recv_fds"

  let max_send_fds = 16

  let rec record_received_fds passing = function
    | [] -> ()
    | fd :: rest ->
      (match
         Table.add_exn
           passing.received
           passing.next_received
           (Fd.unsafe_of_unix_file_descr fd)
       with
       | () ->
         passing.next_received <- passing.next_received + 1;
         record_received_fds passing rest
       | exception exn ->
         let exn = Exn_with_backtrace.capture exn in
         Exn.try_all (List.map (fd :: rest) ~f:(fun fd () -> Unix.close fd));
         Exn_with_backtrace.reraise exn)
  ;;

  (* A NUL between packets carries SCM_RIGHTS. Both ends number the descriptors
     in stream order; requests refer to those numbers so calls can overlap. *)
  let send_fds t fds =
    let* () = Fiber.return () in
    match t.state with
    | Closed | Closing _ -> Fiber.return (Error `Closed)
    | Open { fd_passing = None; _ } ->
      Code_error.raise "file descriptor passing not enabled" []
    | Open { write_closed = true; write_mutex; _ } ->
      Fiber.Mutex.with_lock write_mutex ~f:(fun () ->
        let+ () = close_fd t in
        Error `Closed)
    | Open { fd; fd_passing = Some passing; write_mutex; write_closed = false; _ } ->
      (match fds with
       | [] -> Fiber.return (Ok Fds.Empty)
       | _ :: _ ->
         let fds = Array.of_list fds in
         let raw_fds = Array.map fds ~f:Fd.unsafe_to_unix_file_descr in
         let total = Array.length fds in
         let check_open pos len =
           for i = pos to pos + len - 1 do
             if Fd.is_closed fds.(i)
             then
               Code_error.raise
                 "Csexp_rpc.Session.send_fds called on closed fd"
                 [ "fd", Fd.to_dyn fds.(i) ]
           done
         in
         check_open 0 total;
         let close_and_return () =
           let+ () = close_fd t in
           Error `Closed
         in
         Fiber.Mutex.with_lock write_mutex ~f:(fun () ->
           let first = passing.next_sent in
           let rec send pos =
             if pos = total
             then Fiber.return (Ok (Fds.Range { first; count = total }))
             else (
               match t.state with
               | Closed | Closing _ -> Fiber.return (Error `Closed)
               | Open { write_closed; _ } ->
                 if write_closed
                 then close_and_return ()
                 else (
                   let len = Int.min max_send_fds (total - pos) in
                   match check_open pos len with
                   | exception exn ->
                     let exn = Exn_with_backtrace.capture exn in
                     let* () = if pos > 0 then close_fd t else Fiber.return () in
                     Exn_with_backtrace.reraise exn
                   | () ->
                     (match
                        send_fds_syscall (Fd.unsafe_to_unix_file_descr fd) raw_fds pos len
                      with
                      | () ->
                        passing.next_sent <- passing.next_sent + len;
                        send (pos + len)
                      | exception Unix.Unix_error (EINTR, _, _) -> send pos
                      | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) ->
                        let task = Async_io.ready fd `Write in
                        Async_io.Task.await task
                        >>= (function
                         | Ok () -> send pos
                         | Error `Cancelled -> close_and_return ())
                      | exception Unix.Unix_error ((EPIPE | ECONNRESET), _, _) ->
                        close_and_return ()
                      | exception exn ->
                        Dune_trace.emit Rpc (fun () ->
                          Dune_trace.Event.Rpc.dropped_write_client_disconnect exn);
                        close_and_return ())))
           in
           send 0))
  ;;

  let take_fds t (fds : Fds.t) =
    match t.state with
    | Closed | Closing _ -> Error `Closed
    | Open { fd_passing = None; _ } ->
      Code_error.raise "file descriptor passing not enabled" []
    | Open { fd_passing = Some { received; _ }; _ } ->
      (match fds with
       | Empty -> Ok [||]
       | Range { first; count } ->
         let fds = Array.init count ~f:(fun i -> Table.find_exn received (first + i)) in
         for i = first to first + count - 1 do
           Table.remove received i
         done;
         Ok fds)
  ;;

  module Stack = Csexp.Parser.Stack

  let min_read = 16384
  let premature_eof = Error (Csexp.Parser.Parse_error Csexp.Parser.premature_end_of_input)

  let emit_packet_read t ~success ~error =
    Dune_trace.emit Rpc (fun () ->
      Dune_trace.Event.Rpc.packet_read ~id:(Id.to_int t.id) ~success ~error)
  ;;

  let read t =
    let* () = Fiber.return () in
    match t.state with
    | Closed | Closing _ ->
      emit_packet_read t ~success:true ~error:None;
      Fiber.return None
    | Open ({ fd; in_buf; read_mutex; _ } as open_) ->
      let eof = function
        | Stack.Empty -> Ok None
        | Open _ | Sexp _ -> premature_eof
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
            let fd = Fd.unsafe_to_unix_file_descr fd in
            let bytes = Io_buffer.bytes in_buf in
            match open_.fd_passing with
            | None -> Unix.read fd bytes pos len
            | Some passing ->
              (* Keep recvmsg and the CLOEXEC fallback on the scheduler thread,
                 where the worker spawns its children. *)
              let len, fds = recv_fds_syscall fd bytes pos len in
              record_received_fds passing fds;
              len
          with
          | exception Unix.Unix_error (EINTR, _, _) -> refill ()
          | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) ->
            let task = Async_io.ready fd `Read in
            Async_io.Task.await task
            >>= (function
             | Ok () -> refill ()
             | Error `Cancelled -> Fiber.return (Ok `Eof))
          | (exception Unix.Unix_error (ECONNRESET, _, _)) | 0 ->
            open_.read_eof <- true;
            Fiber.return (Ok `Eof)
          | exception exn -> Fiber.return (Error exn)
          | len ->
            Io_buffer.commit_write in_buf ~len;
            Fiber.return (Ok `Continue))
      in
      let parse_tokens ~resume_len parser =
        let bytes = Io_buffer.bytes in_buf in
        let start_pos = Io_buffer.pos in_buf in
        let limit = Io_buffer.write_pos in_buf in
        let rec finish_atom parser pos n =
          if limit - pos >= n
          then (
            let atom = Bytes.sub_string bytes ~pos ~len:n in
            let pos = pos + n in
            match Stack.add_atom atom parser with
            | Sexp (sexp, Empty) ->
              Io_buffer.read in_buf (pos - start_pos);
              `Done sexp
            | parser -> loop parser pos)
          else (
            Io_buffer.read in_buf (pos - start_pos);
            let b = Buffer.create (Int.min n 65536) in
            let n' = Io_buffer.read_into_buffer in_buf b ~max_len:n in
            `Refill_atom (parser, b, n - n'))
        and scan_len parser pos n =
          if pos >= limit
          then (
            if pos > start_pos then Io_buffer.read in_buf (pos - start_pos);
            `Refill_len (parser, n))
          else (
            match Bytes.unsafe_get bytes pos with
            | ':' -> finish_atom parser (pos + 1) n
            | '0' .. '9' as c ->
              let n' = (n * 10) + (Char.code c - Char.code '0') in
              if n' > Sys.max_string_length
              then `Error (Csexp.Parser.Parse_error "atom too big to represent")
              else scan_len parser (pos + 1) n'
            | c ->
              `Error
                (Csexp.Parser.Parse_error
                   (Printf.sprintf
                      "invalid character %C while parsing atom length, expected '0'..'9' \
                       or ':'"
                      c)))
        and loop parser pos =
          if pos >= limit
          then (
            if pos > start_pos then Io_buffer.read in_buf (pos - start_pos);
            `Refill_token parser)
          else (
            match Bytes.unsafe_get bytes pos with
            | '\000'
              when Option.is_some open_.fd_passing
                   &&
                   match parser with
                   | Stack.Empty -> true
                   | Open _ | Sexp _ -> false -> loop parser (pos + 1)
            | '(' -> loop (Stack.open_paren parser) (pos + 1)
            | ')' ->
              let pos = pos + 1 in
              (match Stack.close_paren parser with
               | Sexp (sexp, Empty) ->
                 Io_buffer.read in_buf (pos - start_pos);
                 `Done sexp
               | parser -> loop parser pos)
            | '0' .. '9' as c -> scan_len parser (pos + 1) (Char.code c - Char.code '0')
            | c ->
              `Error
                (Csexp.Parser.Parse_error
                   (Printf.sprintf
                      "invalid character %C, expected '(', ')' or '0'..'9'"
                      c)))
        in
        match
          match resume_len with
          | None -> loop parser start_pos
          | Some n -> scan_len parser start_pos n
        with
        | res -> res
        | exception (Csexp.Parser.Parse_error _ as exn) -> `Error exn
      in
      let rec read ~resume_len parser =
        match parse_tokens ~resume_len parser with
        | `Done sexp -> Fiber.return (Ok (Some sexp))
        | `Error exn -> Fiber.return (Error exn)
        | `Refill_token parser ->
          refill ()
          >>= (function
           | Error _ as e -> Fiber.return e
           | Ok `Eof -> Fiber.return (eof parser)
           | Ok `Continue -> read ~resume_len:None parser)
        | `Refill_len (parser, n) ->
          refill ()
          >>= (function
           | Error _ as e -> Fiber.return e
           | Ok `Eof -> Fiber.return premature_eof
           | Ok `Continue -> read ~resume_len:(Some n) parser)
        | `Refill_atom (parser, b, n) -> atom parser b n
      and atom parser b n =
        if n = 0
        then (
          let atom = Buffer.contents b in
          match Stack.add_atom atom parser with
          | Sexp (sexp, Empty) -> Fiber.return (Ok (Some sexp))
          | parser -> read ~resume_len:None parser)
        else
          refill ()
          >>= function
          | Error _ as e -> Fiber.return e
          | Ok `Eof -> Fiber.return premature_eof
          | Ok `Continue ->
            let n' = Io_buffer.read_into_buffer in_buf b ~max_len:n in
            atom parser b (n - n')
      in
      Fiber.Mutex.with_lock read_mutex ~f:(fun () ->
        let* res =
          if is_closed t
          then Fiber.return (Ok None)
          else read ~resume_len:None Stack.Empty
        in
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

  let rec csexp_write_loop t fd out_buf =
    if Io_buffer.length out_buf = 0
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
      | written when written <= 0 ->
        Code_error.raise
          "Csexp_rpc.Session.write: non-positive write"
          [ "written", Dyn.int written; "len", Dyn.int len ]
      | written ->
        Io_buffer.read out_buf written;
        csexp_write_loop t fd out_buf
      | exception Unix.Unix_error (EINTR, _, _) -> csexp_write_loop t fd out_buf
      | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) ->
        let task = Async_io.ready fd `Write in
        Async_io.Task.await task
        >>= (function
         | Ok () -> csexp_write_loop t fd out_buf
         | Error `Cancelled as e -> Fiber.return e)
      | exception Unix.Unix_error (EPIPE, _, _) -> Fiber.return (Error `Cancelled)
      | exception exn -> Fiber.return (Error (`Exn exn)))
  ;;

  let write t sexps =
    let* () = Fiber.return () in
    Dune_trace.emit Rpc (fun () ->
      Dune_trace.Event.Rpc.packet_write ~id:(Id.to_int t.id) ~count:(List.length sexps));
    match t.state with
    | Closed | Closing _ -> Fiber.return (Error `Closed)
    | Open { write_closed = true; write_mutex; _ } ->
      Fiber.Mutex.with_lock write_mutex ~f:(fun () ->
        let+ () = close_fd t in
        Error `Closed)
    | Open { fd; out_buf; write_mutex; write_closed = false; _ } ->
      Fiber.Mutex.with_lock write_mutex ~f:(fun () ->
        if is_closed t
        then Fiber.return (Error `Closed)
        else (
          Io_buffer.write_csexps out_buf sexps;
          csexp_write_loop t fd out_buf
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
    | Closing closed -> Fiber.Ivar.read closed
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

  type serving =
    { sockets : (Unix.sockaddr * Fd.t) list
    ; mutable task : (Unix.sockaddr * Fd.t) Async_io.Task.t option
    }

  type state =
    | Listening of (Unix.sockaddr * Fd.t) list
    | Serving of serving
    | Closing of unit Fiber.Ivar.t
    | Closed

  type t =
    { id : Id.t
    ; mutable state : state
    }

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
        List.iter sockets ~f:(fun (_, fd) ->
          Unix.listen (Fd.unsafe_to_unix_file_descr fd) backlog);
        bound := [];
        Ok { id = Id.gen (); state = Listening sockets })
    with
    | Unix.Unix_error (EADDRINUSE, _, _) -> Error `Already_in_use
  ;;

  let stop t =
    let* () = Fiber.return () in
    match t.state with
    | Closed -> Fiber.return ()
    | Closing closed -> Fiber.Ivar.read closed
    | Listening sockets ->
      t.state <- Closed;
      Dune_trace.emit Rpc (fun () ->
        Dune_trace.Event.Rpc.shutdown ~id:(Id.to_int t.id) `Start);
      Exn.protect
        ~f:(fun () -> List.iter sockets ~f:close_bound_socket_sync)
        ~finally:(fun () ->
          Dune_trace.emit Rpc (fun () ->
            Dune_trace.Event.Rpc.shutdown ~id:(Id.to_int t.id) `Stop));
      Fiber.return ()
    | Serving ({ sockets; _ } as serving) ->
      let closed = Fiber.Ivar.create () in
      t.state <- Closing closed;
      Dune_trace.emit Rpc (fun () ->
        Dune_trace.Event.Rpc.shutdown ~id:(Id.to_int t.id) `Start);
      Fiber.finalize
        (fun () ->
           let* () =
             match serving.task with
             | None -> Fiber.return ()
             | Some task ->
               serving.task <- None;
               let* () = Async_io.Task.cancel task in
               let+ (_ : (Unix.sockaddr * Fd.t, [ `Cancelled ]) result) =
                 Async_io.Task.await task
               in
               ()
           in
           Fiber.parallel_iter sockets ~f:close_bound_socket)
        ~finally:(fun () ->
          (match t.state with
           | Closing _ -> t.state <- Closed
           | Listening _ | Serving _ | Closed ->
             Code_error.raise "expected Closing server state" []);
          Dune_trace.emit Rpc (fun () ->
            Dune_trace.Event.Rpc.shutdown ~id:(Id.to_int t.id) `Stop);
          Fiber.Ivar.fill closed ())
  ;;

  let rec try_accept = function
    | [] -> `Would_block
    | ((_, fd) as socket) :: rest ->
      (match Unix.accept ~cloexec:true (Fd.unsafe_to_unix_file_descr fd) with
       | fd, _ ->
         let fd = Fd.unsafe_of_unix_file_descr fd in
         (match Socket.prepare_fd fd with
          | Ok (`Write_closed write_closed) -> `Accepted (fd, write_closed)
          | Error exn -> `Exn (Exn_with_backtrace.capture exn))
       | exception Unix.Unix_error ((EINTR | ECONNABORTED | ECONNRESET), _, _) ->
         try_accept (socket :: rest)
       | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> try_accept rest
       | exception Unix.Unix_error (Unix.EINVAL, _, _) when Platform.OS.(value = Darwin)
         -> try_accept rest
       | exception exn -> `Exn (Exn_with_backtrace.capture exn))
  ;;

  let rec accept t =
    let* () = Fiber.return () in
    match t.state with
    | Closing _ | Closed -> Fiber.return (Ok None)
    | Listening _ -> Code_error.raise "Csexp_rpc.Server.accept called before serve" []
    | Serving ({ sockets; _ } as serving) ->
      if Option.is_some serving.task
      then Code_error.raise "concurrent Csexp_rpc.Server.accept" [];
      (match try_accept sockets with
       | `Accepted fd -> Fiber.return (Ok (Some fd))
       | `Exn exn ->
         let+ () = stop t in
         Error exn
       | `Would_block ->
         let task = Async_io.ready_one sockets `Read in
         serving.task <- Some task;
         let* res = Async_io.Task.await task in
         serving.task <- None;
         (match res with
          | Ok _ -> accept t
          | Error `Cancelled ->
            let+ () = stop t in
            Ok None))
  ;;

  let serve (t : t) =
    let sockets =
      match t.state with
      | Closed -> Code_error.raise "already closed" []
      | Closing _ -> Code_error.raise "already closing" []
      | Serving _ -> Code_error.raise "already running" []
      | Listening sockets -> sockets
    in
    t.state <- Serving { sockets; task = None };
    let loop () =
      Dune_trace.emit Rpc (fun () ->
        Dune_trace.Event.Rpc.accept ~id:(Id.to_int t.id) `Start None);
      let+ res = accept t in
      Dune_trace.emit Rpc (fun () ->
        let res =
          match res with
          | Error exn -> `Error exn
          | Ok None -> `Close
          | Ok (Some _) -> `Accept
        in
        Dune_trace.Event.Rpc.accept ~id:(Id.to_int t.id) `Stop (Some res));
      match res with
      | Error _ | Ok None -> None
      | Ok (Some (fd, write_closed)) ->
        Some (Session.create ~write_closed ~fd_passing:None fd)
    in
    Fiber.return (Fiber.Stream.In.create loop)
  ;;

  let close_unserved t =
    match t.state with
    | Closed -> ()
    | Listening sockets ->
      t.state <- Closed;
      List.iter sockets ~f:close_bound_socket_sync
    | Closing _ -> Code_error.raise "close_unserved called on a closing server" []
    | Serving _ -> Code_error.raise "close_unserved called on a serving server" []
  ;;

  let socket_name ((addr, fd) : Unix.sockaddr * Fd.t) =
    match addr with
    | ADDR_UNIX _ -> addr
    | ADDR_INET _ -> Unix.getsockname (Fd.unsafe_to_unix_file_descr fd)
  ;;

  let listening_address t =
    match t.state with
    | Listening sockets | Serving { sockets; _ } -> List.map ~f:socket_name sockets
    | Closing _ -> Code_error.raise "server is closing" []
    | Closed -> Code_error.raise "server is already closed" []
  ;;
end

module Client = struct
  type state =
    | Idle
    | Connecting of Fd.t
    | Stopped

  type t =
    { mutable state : state
    ; sockaddr : Unix.sockaddr
    }

  let create sockaddr = { sockaddr; state = Idle }

  let create_fd sockaddr =
    match
      Unix.socket ~cloexec:true (Unix.domain_of_sockaddr sockaddr) Unix.SOCK_STREAM 0
    with
    | exception (Unix.Unix_error _ as exn) -> Error exn
    | fd ->
      let fd = Fd.unsafe_of_unix_file_descr fd in
      Result.map (Socket.prepare_fd fd) ~f:(fun (`Write_closed write_closed) ->
        fd, write_closed)
  ;;

  let connect t =
    let* () = Fiber.return () in
    let backtrace = Printexc.get_callstack 10 in
    let error exn = Error { Exn_with_backtrace.exn; backtrace } in
    let cancelled () = error (Failure "connect cancelled") in
    match t.state with
    | Stopped -> Fiber.return (cancelled ())
    | Connecting _ -> Code_error.raise "Csexp_rpc.Client.connect already in progress" []
    | Idle ->
      (match create_fd t.sockaddr with
       | Error exn -> Fiber.return (error exn)
       | Ok (fd, write_closed) ->
         t.state <- Connecting fd;
         let close_if_still_owned () =
           match t.state with
           | Connecting fd' when Fd.equal fd fd' ->
             t.state <- Idle;
             Async_io.close fd
           | Idle | Connecting _ | Stopped -> Fiber.return ()
         in
         Fiber.finalize ~finally:close_if_still_owned (fun () ->
           Async_io.connect Socket.connect fd t.sockaddr
           >>| function
           | Ok () ->
             (match t.state with
              | Connecting fd' when Fd.equal fd fd' ->
                t.state <- Idle;
                Ok (Session.create ~write_closed ~fd_passing:None fd)
              | Idle | Connecting _ | Stopped -> cancelled ())
           | Error `Cancelled -> cancelled ()
           | Error (`Exn exn) -> error exn))
  ;;

  let connect_exn t =
    connect t
    >>| function
    | Ok s -> s
    | Error e -> Exn_with_backtrace.reraise e
  ;;

  let stop t =
    let* () = Fiber.return () in
    match t.state with
    | Stopped -> Fiber.return ()
    | Idle ->
      t.state <- Stopped;
      Fiber.return ()
    | Connecting fd ->
      t.state <- Stopped;
      Async_io.close fd
  ;;
end
