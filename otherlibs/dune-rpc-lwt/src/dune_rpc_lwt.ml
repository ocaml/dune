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
      let pending = ref 1 in
      let finished, wake_finished = Lwt.wait () in
      let failed = ref false in
      let fail exn =
        if not !failed
        then (
          failed := true;
          Lwt.wakeup_later_exn wake_finished exn)
      in
      let finish_one () =
        decr pending;
        if !pending = 0 && not !failed then Lwt.wakeup_later wake_finished ()
      in
      let spawn x =
        let p = Lwt.apply f x in
        match Lwt.state p with
        | Return () -> ()
        | Fail exn -> fail exn
        | Sleep ->
          incr pending;
          Lwt.on_any p finish_one fail
      in
      let rec loop () =
        if !failed
        then finished
        else (
          match ls () with
          | exception exn ->
            fail exn;
            finished
          | next ->
            (match Lwt.state next with
             | Return None ->
               finish_one ();
               finished
             | Return (Some x) ->
               spawn x;
               loop ()
             | Fail exn ->
               fail exn;
               finished
             | Sleep ->
               Lwt.on_any
                 next
                 (function
                   | None -> finish_one ()
                   | Some x ->
                     if not !failed
                     then (
                       spawn x;
                       ignore (loop () : unit Lwt.t)))
                 fail;
               finished))
      in
      loop ()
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
      let eoi stack =
        match stack with
        | Stack.Empty -> Lwt.return_none
        | _ -> Lwt.fail (Parse_error premature_end_of_input)
      in
      let read_from (da : Lwt_io.direct_access) =
        let buf = da.da_buffer in
        let rec loop stack ptr max =
          if ptr < max
          then (
            match Lwt_bytes.unsafe_get buf ptr with
            | '(' -> loop (Stack.open_paren stack) (ptr + 1) max
            | ')' ->
              let ptr = ptr + 1 in
              (match Stack.close_paren stack with
               | Sexp (sexp, Empty) ->
                 da.da_ptr <- ptr;
                 Lwt.return_some sexp
               | stack -> loop stack ptr max)
            | '0' .. '9' as c -> scan_len stack (ptr + 1) max (Char.code c - Char.code '0')
            | _ ->
              da.da_ptr <- ptr;
              Lwt.fail (Parse_error "invalid character"))
          else (
            da.da_ptr <- ptr;
            let* n = da.da_perform () in
            if n = 0 then eoi stack else loop stack da.da_ptr da.da_max)
        and scan_len stack ptr max len =
          if ptr < max
          then (
            match Lwt_bytes.unsafe_get buf ptr with
            | ':' -> finish_atom stack (ptr + 1) max len
            | '0' .. '9' as c ->
              let len' = (len * 10) + (Char.code c - Char.code '0') in
              if len' > Sys.max_string_length
              then (
                da.da_ptr <- ptr;
                Lwt.fail (Parse_error "atom too big to represent"))
              else scan_len stack (ptr + 1) max len'
            | _ ->
              da.da_ptr <- ptr;
              Lwt.fail (Parse_error "invalid character while parsing atom length"))
          else (
            da.da_ptr <- ptr;
            let* n = da.da_perform () in
            if n = 0
            then Lwt.fail (Parse_error premature_end_of_input)
            else scan_len stack da.da_ptr da.da_max len)
        and finish_atom stack ptr max count =
          let avail = max - ptr in
          if avail >= count
          then (
            let atom =
              if count = 0
              then ""
              else (
                let bytes = Bytes.create count in
                Lwt_bytes.blit_to_bytes buf ptr bytes 0 count;
                Bytes.unsafe_to_string bytes)
            in
            let ptr = ptr + count in
            match Stack.add_atom atom stack with
            | Sexp (sexp, Empty) ->
              da.da_ptr <- ptr;
              Lwt.return_some sexp
            | stack -> loop stack ptr max)
          else (
            let bytes = Bytes.create count in
            if avail > 0 then Lwt_bytes.blit_to_bytes buf ptr bytes 0 avail;
            da.da_ptr <- max;
            read_atom_slow stack bytes avail (count - avail))
        and read_atom_slow stack bytes pos remaining =
          let* n = da.da_perform () in
          if n = 0
          then Lwt.fail (Parse_error premature_end_of_input)
          else (
            let ptr = da.da_ptr in
            let max = da.da_max in
            let len = Int.min (max - ptr) remaining in
            Lwt_bytes.blit_to_bytes buf ptr bytes pos len;
            let ptr = ptr + len in
            let remaining = remaining - len in
            if remaining = 0
            then (
              let atom = Bytes.unsafe_to_string bytes in
              match Stack.add_atom atom stack with
              | Sexp (sexp, Empty) ->
                da.da_ptr <- ptr;
                Lwt.return_some sexp
              | stack -> loop stack ptr max)
            else (
              da.da_ptr <- ptr;
              read_atom_slow stack bytes (pos + len) remaining))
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

    let rec nat_digits digits x =
      if x < 10 then digits else nat_digits (digits + 1) (x / 10)
    ;;

    let rec fill_nat bytes pos i x =
      Bytes.set bytes i (Char.chr (Char.code '0' + (x mod 10)));
      if i > pos then fill_nat bytes pos (i - 1) (x / 10)
    ;;

    let write_nat_into bytes pos n =
      if n < 10
      then (
        Bytes.set bytes pos (Char.chr (Char.code '0' + n));
        pos + 1)
      else (
        let end_pos = pos + nat_digits 1 n in
        fill_nat bytes pos (end_pos - 1) n;
        end_pos)
    ;;

    let serialize_csexps =
      let rec loop bytes pos (csexp : Csexp.t) =
        match csexp with
        | Atom str ->
          let len = String.length str in
          let pos = write_nat_into bytes pos len in
          Bytes.set bytes pos ':';
          let pos = pos + 1 in
          Bytes.blit_string str 0 bytes pos len;
          pos + len
        | List e ->
          Bytes.set bytes pos '(';
          let pos = loop_list bytes (pos + 1) e in
          Bytes.set bytes pos ')';
          pos + 1
      and loop_list bytes pos = function
        | [] -> pos
        | csexp :: rest -> loop_list bytes (loop bytes pos csexp) rest
      in
      fun csexps ->
        let len =
          List.fold_left (fun acc sexp -> acc + Csexp.serialised_length sexp) 0 csexps
        in
        let bytes = Bytes.create len in
        let (_ : int) = loop_list bytes 0 csexps in
        Bytes.unsafe_to_string bytes
    ;;

    let write (_, o) csexps =
      match csexps with
      | [] -> Lwt.return_unit
      | _ :: _ -> Lwt_io.write o (serialize_csexps csexps)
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
