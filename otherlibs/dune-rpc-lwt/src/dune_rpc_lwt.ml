open Dune_rpc.V1
open Lwt.Syntax

module V1 = struct
  module Fiber = struct
    include Lwt

    let collect_errors f =
      Lwt.catch
        (fun () -> f () |> Lwt.map (fun x -> Ok x))
        (fun exn -> Lwt.return_error [ exn ])
    ;;

    let fork_and_join_unit (x : unit -> unit Lwt.t) y =
      let open Lwt in
      let px = Lwt.apply x () in
      let py = Lwt.apply y () in
      Lwt.both px py >|= snd
    ;;

    let finalize f ~finally = Lwt.finalize f finally

    let parallel_iter ls ~f =
      let stream = Lwt_stream.from ls in
      Lwt_stream.iter_p f stream
    ;;

    module Ivar = struct
      type 'a t = 'a Lwt.t * 'a Lwt.u

      let create () = Lwt.wait ()

      let fill (_, u) x =
        Lwt.wakeup u x;
        Lwt.return_unit
      ;;

      let read (x, _) = x
    end

    module O = Syntax
  end

  module Channel = struct
    type t = Lwt_io.input_channel * Lwt_io.output_channel

    let read (i, _) =
      let open Csexp.Parser in
      let lexer = Lexer.create () in
      let eoi stack =
        match stack with
        | Stack.Empty ->
          Lexer.feed_eoi lexer;
          Lwt.return_none
        | _ -> Lwt.fail (Parse_error premature_end_of_input)
      in
      let read_from (da : Lwt_io.direct_access) =
        let rec loop stack ptr max =
          if ptr < max
          then (
            let c = Lwt_bytes.unsafe_get da.da_buffer ptr in
            let ptr = ptr + 1 in
            match Lexer.feed lexer c with
            | Await -> loop stack ptr max
            | (Lparen | Rparen) as token ->
              (match Stack.add_token token stack with
               | Sexp (sexp, Empty) ->
                 da.da_ptr <- ptr;
                 Lwt.return_some sexp
               | stack -> loop stack ptr max)
            | Atom count ->
              let bytes = Bytes.create count in
              if max - ptr >= count
              then (
                Lwt_bytes.blit_to_bytes da.da_buffer ptr bytes 0 count;
                let atom = Bytes.unsafe_to_string bytes in
                match Stack.add_atom atom stack with
                | Sexp (sexp, Empty) ->
                  da.da_ptr <- ptr + count;
                  Lwt.return_some sexp
                | stack -> loop stack (ptr + count) max)
              else (
                let avail = max - ptr in
                if avail > 0 then Lwt_bytes.blit_to_bytes da.da_buffer ptr bytes 0 avail;
                da.da_ptr <- max;
                read_atom stack bytes avail (count - avail)))
          else (
            da.da_ptr <- ptr;
            let* n = da.da_perform () in
            if n = 0 then eoi stack else loop stack da.da_ptr da.da_max)
        and read_atom stack bytes pos remaining =
          if remaining = 0
          then (
            let atom = Bytes.unsafe_to_string bytes in
            match Stack.add_atom atom stack with
            | Sexp (sexp, Empty) -> Lwt.return_some sexp
            | stack -> loop stack da.da_ptr da.da_max)
          else (
            let avail = da.da_max - da.da_ptr in
            if avail > 0
            then (
              let len = Int.min avail remaining in
              Lwt_bytes.blit_to_bytes da.da_buffer da.da_ptr bytes pos len;
              da.da_ptr <- da.da_ptr + len;
              read_atom stack bytes (pos + len) (remaining - len))
            else
              let* n = da.da_perform () in
              if n = 0
              then Lwt.fail (Parse_error premature_end_of_input)
              else read_atom stack bytes pos remaining)
        in
        loop Stack.Empty da.da_ptr da.da_max
      in
      Lwt.catch
        (fun () -> Lwt_io.direct_access i read_from)
        (function
          | Lwt_io.Channel_closed _
          | Unix.Unix_error (ECONNRESET, _, _)
          | Csexp.Parser.Parse_error _ -> Lwt.return_none
          | exn -> Lwt.fail exn)
    ;;

    let close (i, o) = Lwt.finalize (fun () -> Lwt_io.close o) (fun () -> Lwt_io.close i)

    let write (_, o) csexps =
      match csexps with
      | [] -> Lwt.return_unit
      | [ sexp ] -> Lwt_io.write o (Csexp.to_string sexp)
      | _ :: _ ->
        let len =
          List.fold_left (fun acc sexp -> acc + Csexp.serialised_length sexp) 0 csexps
        in
        let buf = Buffer.create len in
        List.iter (Csexp.to_buffer buf) csexps;
        Lwt_io.write o (Buffer.contents buf)
    ;;
  end

  module Client = Client.Make (Fiber) (Channel)

  module Private = struct
    module Fiber = Fiber
    module Client = Dune_rpc.Private.Client.Make (Fiber) (Channel)
  end

  module Where =
    Where.Make
      (Fiber)
      (struct
        let read_file s : (string, exn) result Lwt.t =
          Lwt.catch
            (fun () -> Lwt_result.ok (Lwt_io.with_file ~mode:Input s Lwt_io.read))
            Lwt_result.fail
        ;;

        let analyze_path s =
          Lwt.try_bind
            (fun () -> Lwt_unix.stat s)
            (fun stat ->
               Lwt.return
                 (match stat.st_kind with
                  | Unix.S_SOCK -> Ok `Unix_socket
                  | S_REG -> Ok `Normal_file
                  | _ -> Ok `Other))
            (function
              | Unix.Unix_error (Unix.ENOENT, _, _) -> Lwt.return (Ok `Other)
              | e -> Lwt.return (Error e))
        ;;
      end)

  let max_unix_socket_len = 104

  let relativize_socket_path socket =
    if Filename.is_relative socket
    then socket
    else (
      match Sys.getcwd () with
      | exception Sys_error _ -> socket
      | cwd ->
        let prefix =
          if String.ends_with ~suffix:Filename.dir_sep cwd
          then cwd
          else cwd ^ Filename.dir_sep
        in
        (match Stdune.String.drop_prefix socket ~prefix with
         | Some rel when String.length rel <= max_unix_socket_len -> rel
         | _ -> socket))
  ;;

  let connect_unix_long fd socket =
    let dir = Filename.dirname socket in
    let base = Filename.basename socket in
    if String.length base > max_unix_socket_len
    then Lwt_unix.connect fd (Unix.ADDR_UNIX socket)
    else (
      ignore (Unix.stat dir : Unix.stats);
      Lwt_unix.set_blocking fd false;
      let unix_fd = Lwt_unix.unix_file_descr fd in
      let in_progress =
        let old = Sys.getcwd () in
        Sys.chdir dir;
        Fun.protect
          ~finally:(fun () -> Sys.chdir old)
          (fun () ->
             let rec try_connect () =
               match Unix.connect unix_fd (Unix.ADDR_UNIX base) with
               | () -> false
               | exception Unix.Unix_error (Unix.EINTR, _, _) -> try_connect ()
               | exception Unix.Unix_error (Unix.EINPROGRESS, _, _) -> true
             in
             try_connect ())
      in
      if not in_progress
      then Lwt.return_unit
      else
        let* () = Lwt_unix.wait_write fd in
        match Unix.getsockopt_error unix_fd with
        | None -> Lwt.return_unit
        | Some err -> Lwt.fail (Unix.Unix_error (err, "connect", socket)))
  ;;

  let connect_unix socket =
    let socket = relativize_socket_path socket in
    let fd = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Lwt.catch
      (fun () ->
         let+ () =
           if Sys.unix && String.length socket > max_unix_socket_len
           then connect_unix_long fd socket
           else Lwt_unix.connect fd (Unix.ADDR_UNIX socket)
         in
         fd)
      (fun exn ->
         let* () = Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return_unit) in
         Lwt.fail exn)
  ;;

  let connect_ip ~host ~port =
    let* addrs =
      Lwt_unix.getaddrinfo host (Int.to_string port) [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
    in
    match addrs with
    | [] ->
      Lwt.fail_with
        (Printf.sprintf "Unable to resolve dune rpc host %S (port %d)" host port)
    | first :: rest ->
      let rec try_addrs { Unix.ai_family; ai_socktype; ai_protocol; ai_addr; _ } rest =
        let fallback exn =
          match rest with
          | [] -> Lwt.fail exn
          | next :: rest -> try_addrs next rest
        in
        match Lwt_unix.socket ai_family ai_socktype ai_protocol with
        | exception exn -> fallback exn
        | fd ->
          Lwt.catch
            (fun () ->
               let+ () = Lwt_unix.connect fd ai_addr in
               fd)
            (fun exn ->
               let* () =
                 Lwt.catch (fun () -> Lwt_unix.close fd) (fun _ -> Lwt.return_unit)
               in
               fallback exn)
      in
      try_addrs first rest
  ;;

  let connect_chan where =
    let+ fd =
      match where with
      | `Unix socket -> connect_unix socket
      | `Ip (`Host host, `Port port) -> connect_ip ~host ~port
    in
    let output =
      Lwt_io.of_fd fd ~mode:Output ~close:(fun () ->
        (try Lwt_unix.shutdown fd Unix.SHUTDOWN_SEND with
         | Unix.Unix_error ((ENOTCONN | EINVAL | ECONNRESET | EPIPE), _, _) -> ());
        Lwt.return_unit)
    in
    let input =
      Lwt_io.of_fd fd ~mode:Input ~close:(fun () ->
        Lwt.finalize (fun () -> Lwt_io.close output) (fun () -> Lwt_unix.close fd))
    in
    input, output
  ;;

  module Action_plugin = struct
    module Dep = Dune_rpc.V1.Action_plugin.Dep
    module Glob = Dune_rpc.V1.Action_plugin.Glob
    module Core = Dune_rpc.V1.Action_plugin

    module Chan = struct
      type t = Lwt_io.input_channel * Lwt_io.output_channel
    end

    module Plugin = Dune_rpc.V1.Action_plugin.Make (Fiber) (Chan) (Client)

    type t = Plugin.t

    module Error = Core.Error

    let outside_of_dune = Plugin.outside_of_dune
    let build_deps = Plugin.build_deps
    let read_file = Plugin.read_file
    let read_directory_with_glob = Plugin.read_directory_with_glob

    let connection_error exn =
      match exn with
      | Unix.Unix_error (error, syscall, arg) ->
        let message =
          Stdune.Unix_error.Detailed.create error ~syscall ~arg
          |> Stdune.Unix_error.Detailed.to_string_hum
        in
        Error.E ("unable to connect to dune rpc server: " ^ message)
      | exn -> exn
    ;;

    let connect where =
      Lwt.catch
        (fun () -> connect_chan where)
        (fun exn -> Lwt.fail (connection_error exn))
    ;;

    let run f =
      Lwt.catch
        (fun () ->
           match Core.run_context () with
           | Outside_of_dune -> f outside_of_dune
           | Under_dune { action_id; where } ->
             let* chan = connect where in
             Plugin.run chan ~action_id ~f)
        Lwt.fail
    ;;
  end
end
