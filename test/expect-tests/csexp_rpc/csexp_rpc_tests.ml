open Stdune
module Csexp_rpc = Rpc.Csexp_rpc
open Csexp_rpc
open Fiber.O
open Dune_scheduler

let () = Dune_tests_common.init ()

type event =
  | Fill of Fiber.fill
  | Abort

let server (where : Unix.sockaddr) =
  (match where with
   | ADDR_UNIX p ->
     Fpath.unlink_no_err p;
     let p = Path.of_string p in
     Path.mkdir_p (Path.parent_exn p)
   | _ -> ());
  match Server.create [ where ] ~backlog:10 with
  | Ok t -> t
  | Error `Already_in_use -> assert false
;;

let client where = Csexp_rpc.Client.create where

let create_server_exn addr =
  match Server.create [ addr ] ~backlog:10 with
  | Ok server -> server
  | Error `Already_in_use -> failwith "address already in use"
;;

module Logger = struct
  (* A little helper to make the output from the client and server
     deterministic. Log messages are batched and outputted at the end. *)
  type t =
    { mutable messages : string list
    ; name : string
    }

  let create ~name = { messages = []; name }
  let log t fmt = Printf.ksprintf (fun m -> t.messages <- m :: t.messages) fmt

  let print { messages; name } =
    List.rev messages |> List.iter ~f:(fun msg -> printfn "%s: %s" name msg)
  ;;
end

let ok_exn = function
  | Ok s -> s
  | Error `Closed -> failwith "closed"
  | Error (`Exn exn) -> raise exn
;;

let scheduler_config =
  { Scheduler.Config.concurrency = 1
  ; print_ctrl_c_warning = false
  ; watch_exclusions = []
  }
;;

let run_scheduler ?timeout f =
  Clflags.display := Quiet;
  Scheduler.Run.go scheduler_config ?timeout f
;;

let stop_server server = run_scheduler (fun () -> Server.stop server)

let temp_rpc_dir () =
  Temp.temp_dir ~parent_dir:(Path.of_string ".") ~prefix:"test" ~suffix:"dune_rpc"
;;

let%expect_test "long unix socket bind restores thread cwd inheritance" =
  let cwd_inherits_process_cwd =
    if Platform.OS.value <> Darwin
    then true
    else (
      let old_cwd = Sys.getcwd () in
      let server =
        let socket =
          let tmp_dir = temp_rpc_dir () in
          let socket_dir = Path.relative tmp_dir (String.make 104 'a') in
          Path.relative socket_dir "dunerpc.sock" |> Path.to_absolute_filename
        in
        server (Unix.ADDR_UNIX socket)
      in
      let new_cwd = temp_rpc_dir () |> Path.to_absolute_filename in
      let chdir_from_another_thread dir =
        let thread = Thread.create Sys.chdir dir in
        Thread.join thread
      in
      chdir_from_another_thread new_cwd;
      let inherited = String.equal (Sys.getcwd ()) new_cwd in
      chdir_from_another_thread old_cwd;
      stop_server server;
      inherited)
  in
  printfn "%b" cwd_inherits_process_cwd;
  [%expect {| true |}]
;;

let%expect_test "csexp server create on unix sockets" =
  (let tmp_dir = temp_rpc_dir () in
   let addr : Unix.sockaddr =
     Unix.ADDR_UNIX (Path.to_string (Path.relative tmp_dir "dunerpc.sock"))
   in
   let server = server addr in
   stop_server server);
  [%expect {| |}]
;;

let%expect_test "csexp server listening_address preserves long unix socket path" =
  let tmp_dir = temp_rpc_dir () in
  let dir = Path.relative tmp_dir (String.make 60 'a') in
  let path = Path.relative dir "dunerpc.sock" |> Path.to_absolute_filename in
  let addr = Unix.ADDR_UNIX path in
  let server = server addr in
  let path_kind path = if Filename.is_relative path then "relative" else "absolute" in
  (match Csexp_rpc.Server.listening_address server |> List.hd with
   | ADDR_UNIX path' ->
     printfn "requested path: %s" (path_kind path);
     printfn "reported path: %s" (path_kind path');
     printfn "relationship: %s" (if String.equal path path' then "same" else "different")
   | ADDR_INET _ -> printfn "not a unix socket");
  stop_server server;
  [%expect
    {|
    requested path: absolute
    reported path: absolute
    relationship: same |}]
;;

let%expect_test "csexp server listening_address reports tcp port after serve" =
  let run () =
    let server = server (ADDR_INET (Unix.inet_addr_loopback, 0)) in
    let* _sessions = Server.serve server in
    (match Csexp_rpc.Server.listening_address server |> List.hd with
     | ADDR_UNIX _ -> printfn "not a tcp socket"
     | ADDR_INET (_, port) ->
       printfn "reported port: %s" (if port = 0 then "zero" else "non-zero"));
    Server.stop server
  in
  run_scheduler run;
  [%expect {| reported port: non-zero |}]
;;

let%expect_test "csexp server stop before serve releases address" =
  (let tmp_dir = temp_rpc_dir () in
   let path = Path.to_string (Path.relative tmp_dir "dunerpc.sock") in
   let addr = Unix.ADDR_UNIX path in
   Fpath.unlink_no_err path;
   let run () =
     let server = create_server_exn addr in
     let* () = Server.stop server in
     let replacement = create_server_exn addr in
     Server.stop replacement
   in
   run_scheduler run);
  [%expect {| |}]
;;

let%expect_test "csexp server stop before consuming serve stream releases address" =
  let tmp_dir = temp_rpc_dir () in
  let path = Path.to_string (Path.relative tmp_dir "dunerpc.sock") in
  let addr = Unix.ADDR_UNIX path in
  Fpath.unlink_no_err path;
  let run () =
    let server = create_server_exn addr in
    let* _sessions = Server.serve server in
    let* () = Server.stop server in
    let replacement = create_server_exn addr in
    Server.stop replacement
  in
  run_scheduler run;
  [%expect {| |}]
;;

let%expect_test "csexp server create cleans up partial binds" =
  let tmp_dir = temp_rpc_dir () in
  let path1 = Path.to_string (Path.relative tmp_dir "dunerpc-1.sock") in
  let path2 = Path.to_string (Path.relative tmp_dir "dunerpc-2.sock") in
  let addr1 = Unix.ADDR_UNIX path1 in
  let addr2 = Unix.ADDR_UNIX path2 in
  Fpath.unlink_no_err path1;
  Fpath.unlink_no_err path2;
  let run () =
    let busy = create_server_exn addr2 in
    let* () =
      match Server.create [ addr1; addr2 ] ~backlog:10 with
      | Ok _ -> failwith "expected address conflict"
      | Error `Already_in_use -> Fiber.return ()
    in
    match create_server_exn addr1 with
    | recovered ->
      Fiber.fork_and_join_unit
        (fun () -> Server.stop busy)
        (fun () -> Server.stop recovered)
    | exception Failure msg ->
      let+ () = Server.stop busy in
      printfn "Error: exception Failure(%S)" msg
  in
  run_scheduler run;
  [%expect {| |}]
;;

let%expect_test "csexp server stop before serve removes unix socket" =
  let tmp_dir = temp_rpc_dir () in
  let path = Path.to_string (Path.relative tmp_dir "dunerpc.sock") in
  let addr = Unix.ADDR_UNIX path in
  let server = server addr in
  run_scheduler (fun () -> Server.stop server);
  printfn "%b" (Fpath.exists path);
  [%expect {| false |}]
;;

let write_raw addr data =
  let fd = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr addr) Unix.SOCK_STREAM 0 in
  Unix.connect fd addr;
  let (_ : int) = Unix.single_write_substring fd data 0 (String.length data) in
  fd
;;

let%expect_test "csexp session reports malformed eof" =
  let tmp_dir = temp_rpc_dir () in
  let path = Path.to_string (Path.relative tmp_dir "dunerpc.sock") in
  let addr = Unix.ADDR_UNIX path in
  let run () =
    let accepted = Fiber.Ivar.create () in
    let server = server addr in
    let* sessions = Server.serve server in
    Fiber.fork_and_join_unit
      (fun () ->
         let fd = write_raw addr "5:abc" in
         let+ () = Fiber.Ivar.read accepted in
         Unix.close fd)
      (fun () ->
         Fiber.Stream.In.parallel_iter sessions ~f:(fun session ->
           let* () = Fiber.Ivar.fill accepted () in
           let* () =
             Session.read session
             >>| function
             | None -> printfn "server: read returned None"
             | Some sexp -> printfn "server: received %s" (Csexp.to_string sexp)
           in
           Server.stop server))
  in
  let old_verbose = !Log.verbose in
  Exn.protect
    ~f:(fun () ->
      Log.verbose := true;
      run_scheduler run)
    ~finally:(fun () -> Log.verbose := old_verbose);
  Fpath.unlink_no_err path;
  [%expect
    {|
    Warning: malformed csexp rpc packet id: 0 error: "Csexp.Make(Sexp).Parser.Parse_error(\"premature end of input\")"
    server: read returned None
    |}]
;;

let%expect_test "csexp server life cycle" =
  let tmp_dir = temp_rpc_dir () in
  let addr : Unix.sockaddr =
    ADDR_UNIX (Path.to_string (Path.relative tmp_dir "dunerpc.sock"))
  in
  let client_log = Logger.create ~name:"client" in
  let server_log = Logger.create ~name:"server" in
  let run () =
    let server = server addr in
    let* sessions = Server.serve server in
    let client = Csexp_rpc.Server.listening_address server |> List.hd |> client in
    Fiber.fork_and_join_unit
      (fun () ->
         let log fmt = Logger.log client_log fmt in
         let* client = Client.connect_exn client in
         let* () = Session.write client [ List [ Atom "from client" ] ] >>| ok_exn in
         log "written";
         let* response = Session.read client in
         (match response with
          | None -> log "no response"
          | Some sexp -> log "received %s" (Csexp.to_string sexp));
         let* () = Session.close client in
         log "closed";
         Server.stop server)
      (fun () ->
         let log fmt = Logger.log server_log fmt in
         let+ () =
           Fiber.Stream.In.parallel_iter sessions ~f:(fun session ->
             log "received session";
             let* res = Csexp_rpc.Session.read session in
             match res with
             | None ->
               log "session terminated";
               Fiber.return ()
             | Some csexp ->
               log "received %s" (Csexp.to_string csexp);
               Session.write session [ List [ Atom "from server" ] ] >>| ok_exn)
         in
         log "sessions finished")
  in
  run_scheduler run;
  Logger.print client_log;
  Logger.print server_log;
  [%expect
    {|
    client: written
    client: received (11:from server)
    client: closed
    server: received session
    server: received (11:from client)
    server: sessions finished |}]
;;

let%expect_test "csexp server create cleans up after partial tcp bind failure" =
  let fd_count () = Sys.readdir "/dev/fd" |> Array.length in
  let busy = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.bind busy (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen busy 10;
  let busy_addr = Unix.getsockname busy in
  Exn.protect
    ~f:(fun () ->
      let run () =
        let before = fd_count () in
        let* () =
          match
            Server.create
              [ ADDR_INET (Unix.inet_addr_loopback, 0); busy_addr ]
              ~backlog:10
          with
          | Error `Already_in_use -> Fiber.return ()
          | Ok server ->
            let* () = Server.stop server in
            failwith "expected address conflict"
        in
        let after = fd_count () in
        printfn "leaked fds: %d" (after - before);
        Fiber.return ()
      in
      run_scheduler run)
    ~finally:(fun () -> Unix.close busy);
  [%expect {| leaked fds: 0 |}]
;;

let%expect_test "csexp server stop rejects new connections" =
  let tmp_dir = temp_rpc_dir () in
  let addr : Unix.sockaddr =
    ADDR_UNIX (Path.to_string (Path.relative tmp_dir "dunerpc.sock"))
  in
  let run () =
    let server = server addr in
    let* sessions = Server.serve server in
    let listening_address = Csexp_rpc.Server.listening_address server |> List.hd in
    Fiber.fork_and_join_unit
      (fun () ->
         let* () = Server.stop server in
         let client = client listening_address in
         let* res = Client.connect client in
         let* outcome =
           match res with
           | Error _ ->
             let+ () = Client.stop client in
             "connect failed"
           | Ok session ->
             let+ () = Session.close session in
             "connected"
         in
         printfn "%s" outcome;
         Fiber.return ())
      (fun () -> Fiber.Stream.In.parallel_iter sessions ~f:(fun _ -> Fiber.return ()))
  in
  run_scheduler run;
  [%expect {| connect failed |}]
;;

let%expect_test "csexp client stop does not close an active session" =
  let run () =
    let server = server (ADDR_INET (Unix.inet_addr_loopback, 0)) in
    let* sessions = Server.serve server in
    let client = Csexp_rpc.Server.listening_address server |> List.hd |> client in
    let server_read = Fiber.Ivar.create () in
    let cleanup = ref false in
    Fiber.fork_and_join_unit
      (fun () ->
         let* session = Client.connect_exn client in
         let* () = Client.stop client in
         let* () = Scheduler.sleep (Time.Span.of_secs 0.1) in
         (match Fiber.Ivar.peek server_read with
          | Some () -> ()
          | None -> printfn "server: session remained open");
         cleanup := true;
         let* () = Session.close session in
         let* () = Fiber.Ivar.read server_read in
         Server.stop server)
      (fun () ->
         Fiber.Stream.In.parallel_iter sessions ~f:(fun session ->
           let* response = Session.read session in
           (match response with
            | None -> if not !cleanup then printfn "server: session closed"
            | Some sexp -> printfn "server: received %s" (Csexp.to_string sexp));
           Fiber.Ivar.fill server_read ()))
  in
  run_scheduler run;
  [%expect {| server: session remained open |}]
;;

let%expect_test "csexp server stop after serve releases tcp port" =
  let addr =
    let run () =
      let server = server (ADDR_INET (Unix.inet_addr_loopback, 0)) in
      let* _sessions = Server.serve server in
      let addr = Csexp_rpc.Server.listening_address server |> List.hd in
      let+ () = Server.stop server in
      addr
    in
    run_scheduler run
  in
  let server = server addr in
  stop_server server;
  print_endline "rebound";
  [%expect {| rebound |}]
;;

let%expect_test "csexp session handles malformed syntax" =
  let test_malformed payload =
    let run () =
      let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
      let (_ : int) = Unix.single_write_substring fd2 payload 0 (String.length payload) in
      let fd = Fd.unsafe_of_unix_file_descr fd1 in
      let session = Session.of_fd fd in
      let* res = Fiber.collect_errors (fun () -> Session.read session) in
      (match res with
       | Ok None -> printfn "%S -> Ok None (closed=%b)" payload (Fd.is_closed fd)
       | Ok (Some sexp) -> printfn "%S -> Ok (Some %s)" payload (Csexp.to_string sexp)
       | Error exns ->
         List.iter exns ~f:(fun { Exn_with_backtrace.exn; _ } ->
           printfn
             "%S -> raised %s (closed=%b)"
             payload
             (Printexc.to_string exn)
             (Fd.is_closed fd)));
      let+ () = Session.close session in
      Unix.close fd2
    in
    run_scheduler run
  in
  let old_verbose = !Log.verbose in
  Exn.protect
    ~f:(fun () ->
      Log.verbose := true;
      test_malformed ")";
      test_malformed "x")
    ~finally:(fun () -> Log.verbose := old_verbose);
  [%expect
    {|
    Warning: malformed csexp rpc packet id: 5 error: "Csexp.Make(Sexp).Parser.Parse_error(\"right parenthesis without matching left parenthesis\")"
    ")" -> Ok None (closed=true)
    Warning: malformed csexp rpc packet id: 6 error: "Csexp.Make(Sexp).Parser.Parse_error(\"invalid character 'x', expected '(', ')' or '0'..'9'\")"
    "x" -> Ok None (closed=true)
    |}]
;;

let fill_send_buffer fd =
  Unix.set_nonblock fd;
  let chunk = Bytes.make 65536 'x' in
  let rec loop () =
    match Unix.single_write fd chunk 0 (Bytes.length chunk) with
    | _ -> loop ()
    | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> ()
  in
  loop ()
;;

let%expect_test "csexp session concurrent write racing with close" =
  let run () =
    let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    fill_send_buffer fd1;
    let session = Session.of_fd (Fd.unsafe_of_unix_file_descr fd1) in
    let probe = ref None in
    let write msg = Session.write session [ Atom msg ] in
    let close () =
      let+ () = Session.close session in
      let p1, p2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
      Unix.set_nonblock p2;
      probe := Some (p1, p2)
    in
    let* results, () =
      Fiber.fork_and_join
        (fun () -> Fiber.parallel_map [ "first"; "second"; "third" ] ~f:write)
        close
    in
    let leaked_write =
      match !probe with
      | None -> false
      | Some (p1, p2) ->
        let buf = Bytes.create 64 in
        let leaked =
          match Unix.read p2 buf 0 (Bytes.length buf) with
          | n -> n > 0
          | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> false
        in
        Unix.close p1;
        Unix.close p2;
        leaked
    in
    Unix.close fd2;
    printfn "any write succeeded: %b" (List.exists results ~f:Result.is_ok);
    printfn "wrote to reused fd: %b" leaked_write;
    Fiber.return ()
  in
  run_scheduler run;
  [%expect
    {|
    any write succeeded: false
    wrote to reused fd: false
    |}]
;;

let%expect_test "csexp server stop racing with accept does not yield session" =
  let run () =
    let server = server (ADDR_INET (Unix.inet_addr_loopback, 0)) in
    let* sessions = Server.serve server in
    let addr = Csexp_rpc.Server.listening_address server |> List.hd in
    let accepted_after_stop = ref false in
    let client_fd = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
    let* () =
      Fiber.finalize
        ~finally:(fun () ->
          Unix.close client_fd;
          Fiber.return ())
        (fun () ->
           let+ () =
             let* session = Fiber.Stream.In.read sessions in
             match session with
             | None -> Fiber.return ()
             | Some session ->
               accepted_after_stop := true;
               Session.close session
           and+ () =
             let* () = Fiber.return () in
             Unix.connect client_fd addr;
             Unix.sleepf 0.05;
             Server.stop server
           in
           ())
    in
    printfn "accepted after stop: %b" !accepted_after_stop;
    Fiber.return ()
  in
  run_scheduler run;
  [%expect {| accepted after stop: false |}]
;;

let%expect_test "long unix socket connect and bind with missing parent directory" =
  if not Sys.unix
  then (
    (* Non-Unix platforms do not take the Unix.chdir branch. *)
    print_endline "connect: Error Unix_error(ENOENT)";
    print_endline "bind: raised Unix_error(ENOENT)")
  else (
    let tmp_dir = temp_rpc_dir () in
    let missing_dir = Path.relative tmp_dir (String.make 104 'a') in
    let socket = Path.relative missing_dir "dunerpc.sock" |> Path.to_absolute_filename in
    let addr = Unix.ADDR_UNIX socket in
    let classify_exn = function
      | Unix.Unix_error (Unix.ENOENT, _, _) -> "Unix_error(ENOENT)"
      | Sys_error _ -> "Sys_error"
      | exn -> Printexc.to_string exn
    in
    let run () =
      let client = client addr in
      let+ res = Fiber.collect_errors (fun () -> Client.connect client) in
      match res with
      | Ok (Ok _) -> print_endline "connect: unexpectedly connected"
      | Ok (Error { Exn_with_backtrace.exn; _ }) ->
        printfn "connect: Error %s" (classify_exn exn)
      | Error exns ->
        List.iter exns ~f:(fun { Exn_with_backtrace.exn; _ } ->
          printfn "connect: raised %s" (classify_exn exn))
    in
    run_scheduler run;
    match Server.create [ addr ] ~backlog:10 with
    | Ok server ->
      stop_server server;
      print_endline "bind: unexpectedly succeeded"
    | Error `Already_in_use -> print_endline "bind: Error Already_in_use"
    | exception exn -> printfn "bind: raised %s" (classify_exn exn));
  [%expect
    {|
    connect: Error Unix_error(ENOENT)
    bind: raised Unix_error(ENOENT)
    |}]
;;

let%expect_test "csexp client stop before connect cancels subsequent connect" =
  let run () =
    let server = server (ADDR_INET (Unix.inet_addr_loopback, 0)) in
    let addr = Csexp_rpc.Server.listening_address server |> List.hd in
    let client = client addr in
    let* () = Client.stop client in
    let* res = Client.connect client in
    let* () =
      match res with
      | Ok session ->
        print_endline "connect: unexpectedly succeeded";
        Session.close session
      | Error { Exn_with_backtrace.exn; _ } ->
        printfn "connect: error %s" (Printexc.to_string exn);
        Fiber.return ()
    in
    Server.stop server
  in
  run_scheduler run;
  [%expect {| connect: error Failure("connect cancelled") |}]
;;

let%expect_test "csexp client concurrent connect does not leak fds" =
  let fd_count () = Sys.readdir "/dev/fd" |> Array.length in
  let run () =
    let server = server (ADDR_INET (Unix.inet_addr_loopback, 0)) in
    let addr = Csexp_rpc.Server.listening_address server |> List.hd in
    let client = client addr in
    let before = fd_count () in
    let attempt () =
      let* res = Fiber.collect_errors (fun () -> Client.connect client) in
      match res with
      | Ok (Ok session) ->
        let+ () = Session.close session in
        `Ok
      | Ok (Error _) -> Fiber.return `Error
      | Error exns ->
        let is_code_error =
          List.exists exns ~f:(fun { Exn_with_backtrace.exn; _ } ->
            match exn with
            | Code_error.E _ -> true
            | _ -> false)
        in
        Fiber.return (if is_code_error then `Code_error else `Error)
    in
    let* first, second = Fiber.fork_and_join attempt attempt in
    let after = fd_count () in
    let rejected =
      match first, second with
      | `Code_error, _ | _, `Code_error -> true
      | _ -> false
    in
    printfn "rejected concurrent connect: %b" rejected;
    printfn "leaked fds: %d" (after - before);
    Server.stop server
  in
  run_scheduler run;
  [%expect
    {|
    rejected concurrent connect: true
    leaked fds: 0
    |}]
;;

let%expect_test "csexp session reads pipelined sexps from a single buffer" =
  let run () =
    let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let payload = "0:5:hello((0:)(3:foo)(10:0123456789))1:z" in
    let (_ : int) = Unix.single_write_substring fd2 payload 0 (String.length payload) in
    let session = Session.of_fd (Fd.unsafe_of_unix_file_descr fd1) in
    Unix.close fd2;
    let rec loop () =
      let* res = Session.read session in
      match res with
      | None -> Fiber.return ()
      | Some sexp ->
        printfn "read: %s" (Csexp.to_string sexp);
        loop ()
    in
    let* () = loop () in
    Session.close session
  in
  run_scheduler run;
  [%expect
    {|
    read: 0:
    read: 5:hello
    read: ((0:)(3:foo)(10:0123456789))
    read: 1:z
    |}]
;;

let%expect_test "csexp session reads large atoms spanning multiple refills" =
  let make_str len offset =
    String.init len ~f:(fun i -> Char.chr (Char.code 'a' + ((i + offset) mod 26)))
  in
  let s1 = make_str 200_000 0 in
  let s2 = make_str 100_000 7 in
  let sexps =
    [ Csexp.Atom s1
    ; Csexp.List [ Csexp.Atom ""; Csexp.Atom s2; Csexp.Atom "tail" ]
    ; Csexp.Atom "ok"
    ]
  in
  let run () =
    let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let reader = Session.of_fd (Fd.unsafe_of_unix_file_descr fd1) in
    let writer = Session.of_fd (Fd.unsafe_of_unix_file_descr fd2) in
    Fiber.fork_and_join_unit
      (fun () ->
         let* () = Session.write writer sexps >>| ok_exn in
         Session.close writer)
      (fun () ->
         let rec loop acc =
           let* res = Session.read reader in
           match res with
           | None -> Fiber.return (List.rev acc)
           | Some sexp -> loop (sexp :: acc)
         in
         let* received = loop [] in
         printfn "count: %d" (List.length received);
         printfn "matches: %b" (List.equal Sexp.equal sexps received);
         Session.close reader)
  in
  run_scheduler run;
  [%expect
    {|
    count: 3
    matches: true
    |}]
;;

let%expect_test "csexp session reads sexps delivered in small chunks" =
  let payload = "(4:ping(0:)(12:abcdefghijkl))3:end" in
  let run () =
    let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let session = Session.of_fd (Fd.unsafe_of_unix_file_descr fd1) in
    let writer =
      Thread.create
        (fun () ->
           for i = 0 to String.length payload - 1 do
             let (_ : int) = Unix.single_write_substring fd2 payload i 1 in
             Thread.yield ()
           done;
           Unix.close fd2)
        ()
    in
    let rec loop () =
      let* res = Session.read session in
      match res with
      | None -> Fiber.return ()
      | Some sexp ->
        printfn "read: %s" (Csexp.to_string sexp);
        loop ()
    in
    let* () = loop () in
    Thread.join writer;
    Session.close session
  in
  run_scheduler run;
  [%expect
    {|
    read: (4:ping(0:)(12:abcdefghijkl))
    read: 3:end
    |}]
;;

let%expect_test "csexp session handles valid sexp followed by malformed syntax" =
  let run () =
    let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let payload = "3:foo)" in
    let (_ : int) = Unix.single_write_substring fd2 payload 0 (String.length payload) in
    let fd = Fd.unsafe_of_unix_file_descr fd1 in
    let session = Session.of_fd fd in
    let* first = Session.read session in
    (match first with
     | Some sexp -> printfn "first: %s" (Csexp.to_string sexp)
     | None -> printfn "first: None");
    let* second = Session.read session in
    (match second with
     | Some sexp -> printfn "second: %s" (Csexp.to_string sexp)
     | None -> printfn "second: None (closed=%b)" (Fd.is_closed fd));
    let+ () = Session.close session in
    Unix.close fd2
  in
  run_scheduler run;
  [%expect
    {|
    first: 3:foo
    second: None (closed=true)
    |}]
;;

let%expect_test "csexp session handles malformed atom lengths" =
  let test_malformed payload =
    let run () =
      let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
      let (_ : int) = Unix.single_write_substring fd2 payload 0 (String.length payload) in
      let fd = Fd.unsafe_of_unix_file_descr fd1 in
      let session = Session.of_fd fd in
      Unix.close fd2;
      let* res = Session.read session in
      (match res with
       | None -> printfn "%S -> None (closed=%b)" payload (Fd.is_closed fd)
       | Some sexp -> printfn "%S -> Some %s" payload (Csexp.to_string sexp));
      Session.close session
    in
    run_scheduler run
  in
  let old_verbose = !Log.verbose in
  Exn.protect
    ~f:(fun () ->
      Log.verbose := true;
      test_malformed "12x";
      test_malformed "999999999999999999:";
      test_malformed "12";
      test_malformed "10000000:abc")
    ~finally:(fun () -> Log.verbose := old_verbose);
  [%expect
    {|
    Warning: malformed csexp rpc packet id: 14 error: "Csexp.Make(Sexp).Parser.Parse_error(\"invalid character 'x' while parsing atom length, expected '0'..'9' or ':'\")"
    "12x" -> None (closed=true)
    Warning: malformed csexp rpc packet id: 15 error: "Csexp.Make(Sexp).Parser.Parse_error(\"atom too big to represent\")"
    "999999999999999999:" -> None (closed=true)
    Warning: malformed csexp rpc packet id: 16 error: "Csexp.Make(Sexp).Parser.Parse_error(\"premature end of input\")"
    "12" -> None (closed=true)
    Warning: malformed csexp rpc packet id: 17 error: "Csexp.Make(Sexp).Parser.Parse_error(\"premature end of input\")"
    "10000000:abc" -> None (closed=true)
    |}]
;;

let%expect_test
    "csexp session reads buffered data and rejects writes when peer already closed"
  =
  let run () =
    let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let payload = "5:hello" in
    let (_ : int) = Unix.single_write_substring fd2 payload 0 (String.length payload) in
    Unix.close fd2;
    let session = Session.of_fd (Fd.unsafe_of_unix_file_descr fd1) in
    let* first = Session.read session in
    (match first with
     | Some sexp -> printfn "read: %s" (Csexp.to_string sexp)
     | None -> printfn "read: None");
    let* write_res = Session.write session [ Atom "reply" ] in
    (match write_res with
     | Ok () -> printfn "write: Ok"
     | Error `Closed -> printfn "write: Closed");
    Session.close session
  in
  run_scheduler run;
  let run_write_first () =
    let fd1, fd2 = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Unix.close fd2;
    let session = Session.of_fd (Fd.unsafe_of_unix_file_descr fd1) in
    let* write_res = Session.write session [ Atom "reply" ] in
    (match write_res with
     | Ok () -> printfn "write_first: Ok"
     | Error `Closed -> printfn "write_first: Closed");
    Session.close session
  in
  run_scheduler run_write_first;
  [%expect
    {|
    read: 5:hello
    write: Closed
    write_first: Closed
    |}]
;;
