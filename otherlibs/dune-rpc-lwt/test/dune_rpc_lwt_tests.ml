(* end to end tests of dune_rpc. Verify that whatever is exposed to the client
   is usable *)

open Stdune
open Lwt.Syntax
open Dune_rpc.V1
open Dune_rpc_lwt.V1

let _XDG_DATA_HOME = Env.Var.of_string "XDG_DATA_HOME"
let _XDG_RUNTIME_DIR = Env.Var.of_string "XDG_RUNTIME_DIR"

let xdg_env =
  let data_dir = Temp.create Dir ~prefix:"lwt" ~suffix:"dune" in
  let data_dir = Stdune.Path.to_absolute_filename data_dir in
  Env.initial
  |> Env.remove ~var:_XDG_RUNTIME_DIR
  |> Env.add ~var:_XDG_DATA_HOME ~value:data_dir
;;

let connect ~root_dir =
  let build_dir = Filename.concat root_dir "_build" in
  let env var = Env.get xdg_env (Env.Var.of_string var) in
  let* res = Where.get ~env ~build_dir in
  match res with
  | Error e -> Lwt.fail e
  | Ok None -> Lwt.fail_with (sprintf "unable to establish to connection in %s" build_dir)
  | Ok (Some where) ->
    let where =
      match where with
      | `Unix addr ->
        (* this hackery is needed because the temp dir we wrote the socket to is
           symlinked on a mac *)
        let addr =
          match Unix.realpath addr with
          | s -> s
          | exception Unix.Unix_error _ -> addr
        in
        `Unix
          (match String.drop_prefix addr ~prefix:(Sys.getcwd () ^ "/") with
           | None -> addr
           | Some addr -> Filename.concat "." addr)
      | _ as s -> s
    in
    connect_chan where
;;

let build_watch ~root_dir =
  Lwt_process.open_process_none
    ~env:(Env.to_unix xdg_env |> Array.of_list)
    ~stdin:`Close
    ~stderr:`Dev_null
    ( "dune"
    , [| "dune"
       ; "build"
       ; "--no-print-directory"
       ; "--root"
       ; root_dir
       ; "-w"
       ; "--file-watcher"
       ; "manual"
       ; "@install"
      |] )
;;

let run_with_timeout f =
  Lwt.catch
    (fun () ->
       let+ () =
         Lwt_unix.with_timeout 3.0 (fun () ->
           let+ _ = f () in
           ())
       in
       print_endline "success")
    (fun exn ->
       (match exn with
        | Lwt_unix.Timeout -> print_endline "timeout"
        | _ -> ());
       Lwt.return_unit)
;;

let initial_cwd = Sys.getcwd ()

let%expect_test "run and connect" =
  let initialize = Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "test")) in
  Sys.chdir initial_cwd;
  Lwt_main.run
    (let* root_dir = Lwt_io.create_temp_dir () in
     Sys.chdir root_dir;
     let build = build_watch ~root_dir in
     let rpc =
       let* () = Lwt_unix.sleep 0.5 in
       connect ~root_dir
     in
     let run_client =
       let* rpc = rpc in
       Client.connect rpc initialize ~f:(fun t ->
         print_endline "started session";
         let* ping = Client.Versioned.prepare_request t Request.ping in
         let ping =
           match ping with
           | Ok p -> p
           | Error _ -> assert false
         in
         let* res = Client.request t ping () in
         match res with
         | Error _ -> failwith "unexpected"
         | Ok () ->
           print_endline "received ping. shutting down.";
           let* shutdown =
             Client.Versioned.prepare_notification t Notification.shutdown
           in
           let shutdown =
             match shutdown with
             | Ok s -> s
             | Error _ -> assert false
           in
           Client.notification t shutdown ())
     in
     let run_build =
       let+ res = build#status in
       match res with
       | WEXITED i -> printfn "dune build finished with %i" i
       | _ -> assert false
     in
     Lwt.finalize
       (fun () -> run_with_timeout (fun () -> Lwt.all [ run_client; run_build ]))
       (fun () ->
          build#terminate;
          Lwt.return_unit));
  [%expect
    {|
    started session
    received ping. shutting down.
    dune build finished with 0
    success |}]
;;

let with_unix_socket_server f =
  let* dir = Lwt_io.create_temp_dir () in
  let server = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Lwt.finalize
    (fun () ->
       let socket_path = Filename.concat dir "socket" in
       let* () = Lwt_unix.bind server (Unix.ADDR_UNIX socket_path) in
       Lwt_unix.listen server 1;
       f ~socket_path ~server)
    (fun () -> Lwt_unix.close server)
;;

let%expect_test "closing output channel leaves input usable" =
  Sys.chdir initial_cwd;
  Lwt_main.run
    (with_unix_socket_server (fun ~socket_path ~server ->
       let server_conn =
         let buffer = Bytes.create 1 in
         let* client, _ = Lwt_unix.accept server in
         let* (_ : int) = Lwt_unix.read client buffer 0 1 in
         Lwt_unix.close client
       in
       let* input, output = connect_chan (`Unix socket_path) in
       let* () = Lwt_io.close output in
       let* () = server_conn in
       let* res = Lwt_io.read_char_opt input in
       printfn "input eof: %b" (Option.is_none res);
       Lwt_io.close input));
  [%expect {| input eof: true |}]
;;

let%expect_test "closing input channel closes output channel" =
  Sys.chdir initial_cwd;
  Lwt_main.run
    (with_unix_socket_server (fun ~socket_path ~server ->
       let server_conn =
         let* client, (_ : Unix.sockaddr) = Lwt_unix.accept server in
         Lwt_unix.close client
       in
       let* input, output = connect_chan (`Unix socket_path) in
       let* () = server_conn in
       let* eof = Lwt_io.read_char_opt input in
       printfn "input eof: %b" (Option.is_none eof);
       let* () = Lwt_io.close input in
       printfn "output closed: %b" (Lwt_io.is_closed output);
       Lwt.return_unit));
  [%expect
    {|
    input eof: true
    output closed: true |}]
;;

let%expect_test "closing channels after peer reset" =
  Lwt_main.run
    (let server = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
     Lwt.finalize
       (fun () ->
          let* () = Lwt_unix.bind server (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
          Lwt_unix.listen server 1;
          let port =
            match Lwt_unix.getsockname server with
            | Unix.ADDR_INET (_, port) -> port
            | Unix.ADDR_UNIX _ -> Code_error.raise "expected TCP socket" []
          in
          let* chan = connect_chan (`Ip (`Host "127.0.0.1", `Port port)) in
          let* peer, (_ : Unix.sockaddr) = Lwt_unix.accept server in
          Lwt_unix.setsockopt_optint peer Unix.SO_LINGER (Some 0);
          let* () = Lwt_unix.close peer in
          let input, _ = chan in
          let* () =
            Lwt.catch
              (fun () -> Lwt_io.read_char_opt input |> Lwt.map (fun _ -> ()))
              (function
                | Unix.Unix_error (ECONNRESET, _, _) -> Lwt.return_unit
                | exn -> Lwt.fail exn)
          in
          let+ () = Lwt_io.close input in
          print_endline "closed")
       (fun () -> Lwt_unix.close server));
  [%expect {| closed |}]
;;

let%expect_test "connect_chan does not leak file descriptors on failure" =
  let probe_fd () =
    let fd = Unix.dup Unix.stdin in
    Unix.close fd;
    fd
  in
  let dir = Temp.create Dir ~prefix:"dune-rpc-lwt-fd" ~suffix:"" in
  let sock_path = Filename.concat (Stdune.Path.to_absolute_filename dir) "stale.sock" in
  let stale = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.bind stale (Unix.ADDR_UNIX sock_path);
  Unix.close stale;
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       Lwt_main.run
         (let before = probe_fd () in
          let rec loop n =
            if n = 0
            then Lwt.return_unit
            else
              let* () =
                Lwt.catch
                  (fun () ->
                     let* ic, _ = connect_chan (`Unix sock_path) in
                     Lwt_io.close ic)
                  (function
                    | Unix.Unix_error ((ECONNREFUSED | ENOENT), _, _) -> Lwt.return_unit
                    | exn -> Lwt.fail exn)
              in
              loop (n - 1)
          in
          let* () = loop 16 in
          let after = probe_fd () in
          printfn "fd reused: %b" (Poly.equal before after);
          Lwt.return_unit));
  [%expect {| fd reused: true |}]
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

let%expect_test "Where.get returns Ok None when rpc socket does not exist" =
  Lwt_main.run
    (let* dir = Lwt_io.create_temp_dir () in
     let* res = Where.get ~env:(fun _ -> None) ~build_dir:dir in
     (match res with
      | Ok None -> print_endline "Ok None"
      | Ok (Some _) -> print_endline "Ok Some"
      | Error (Unix.Unix_error (Unix.ENOENT, _, _)) -> print_endline "Error ENOENT"
      | Error exn -> printfn "Error %s" (Printexc.to_string exn));
     Lwt.return_unit);
  [%expect {| Error ENOENT |}]
;;

let%expect_test "connect_chan resolves hostnames" =
  Lwt_main.run
    (let server = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
     Lwt.finalize
       (fun () ->
          let* () = Lwt_unix.bind server (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
          Lwt_unix.listen server 1;
          let port =
            match Lwt_unix.getsockname server with
            | Unix.ADDR_INET (_, port) -> port
            | Unix.ADDR_UNIX _ -> Code_error.raise "expected TCP socket" []
          in
          let accept =
            let* peer, _ = Lwt_unix.accept server in
            Lwt_unix.close peer
          in
          Lwt.catch
            (fun () ->
               let* ic, _ = connect_chan (`Ip (`Host "localhost", `Port port)) in
               let* () = accept in
               let+ () = Lwt_io.close ic in
               print_endline "connected")
            (fun exn ->
               Lwt.cancel accept;
               printfn "error: %s" (Printexc.to_string exn);
               Lwt.return_unit))
       (fun () -> Lwt_unix.close server));
  [%expect {| error: Failure("inet_addr_of_string") |}]
;;

let%expect_test "connect_chan supports long Unix socket paths" =
  Sys.chdir initial_cwd;
  Lwt_main.run
    (let* base = Lwt_io.create_temp_dir () in
     let long_dir =
       List.fold_left
         [ "segment_01_aaaaaaaaaa"
         ; "segment_02_bbbbbbbbbb"
         ; "segment_03_cccccccccc"
         ; "segment_04_dddddddddd"
         ; "segment_05_eeeeeeeeee"
         ; "segment_06_ffffffffff"
         ]
         ~init:base
         ~f:(fun acc seg ->
           let dir = Filename.concat acc seg in
           Unix.mkdir dir 0o755;
           dir)
     in
     let socket_path = Filename.concat long_dir "dune.sock" in
     assert (String.length socket_path > 110);
     let server = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
     Lwt.finalize
       (fun () ->
          let old = Sys.getcwd () in
          Sys.chdir long_dir;
          Fun.protect
            ~finally:(fun () -> Sys.chdir old)
            (fun () ->
               Unix.bind (Lwt_unix.unix_file_descr server) (Unix.ADDR_UNIX "dune.sock"));
          Lwt_unix.listen server 1;
          let accept =
            let* peer, _ = Lwt_unix.accept server in
            Lwt_unix.close peer
          in
          Lwt.catch
            (fun () ->
               let* ic, _ = connect_chan (`Unix socket_path) in
               let* () = accept in
               let+ () = Lwt_io.close ic in
               print_endline "connected")
            (fun exn ->
               Lwt.cancel accept;
               (match exn with
                | Unix.Unix_error ((Unix.EINVAL | Unix.ENAMETOOLONG), _, _) ->
                  print_endline "error: path too long"
                | _ -> printfn "error: %s" (Printexc.to_string exn));
               Lwt.return_unit))
       (fun () -> Lwt_unix.close server));
  [%expect {| error: path too long |}]
;;

let%expect_test "concurrent Client.Batch.submit does not interleave" =
  let module Rpc = Dune_rpc.Private in
  let module Canonical = Csexp.Make (Stdune.Sexp) in
  let read_packet ic =
    let open Canonical.Parser in
    let lexer = Lexer.create () in
    let rec loop stack =
      let* c = Lwt_io.read_char_opt ic in
      match c with
      | None -> Lwt.return_none
      | Some c ->
        (match Lexer.feed lexer c with
         | Await -> loop stack
         | (Lparen | Rparen) as tok ->
           (match Stack.add_token tok stack with
            | Sexp (sexp, Empty) ->
              (match
                 Stdune.Conv.of_sexp Rpc.Packet.sexp ~version:Rpc.Version.latest sexp
               with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack)
         | Atom n ->
           let bytes = Bytes.create n in
           let* () = Lwt_io.read_into_exactly ic bytes 0 n in
           (match Stack.add_atom (Bytes.unsafe_to_string bytes) stack with
            | Sexp (sexp, Empty) ->
              (match
                 Stdune.Conv.of_sexp Rpc.Packet.sexp ~version:Rpc.Version.latest sexp
               with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack))
    in
    loop Stack.Empty
  in
  let write_response oc id payload =
    let pkt = Rpc.Packet.Response (id, Ok payload) in
    let sexp = Stdune.Conv.to_sexp Rpc.Packet.sexp pkt in
    let* () = Lwt_io.write oc (Canonical.to_string sexp) in
    Lwt_io.flush oc
  in
  let id_tag id =
    match Rpc.Id.to_sexp id with
    | Stdune.Sexp.List (Stdune.Sexp.Atom tag :: _) -> tag
    | Stdune.Sexp.Atom tag -> tag
    | _ -> "?"
  in
  let respond_handshake ic oc =
    let* init_pkt = read_packet ic in
    let init_id =
      match init_pkt with
      | Some (Rpc.Packet.Request (id, _)) -> id
      | _ -> Code_error.raise "expected initialize" []
    in
    let* () =
      write_response
        oc
        init_id
        (Rpc.Initialize.Response.to_response (Rpc.Initialize.Response.create ()))
    in
    let* menu_pkt = read_packet ic in
    let menu_id =
      match menu_pkt with
      | Some (Rpc.Packet.Request (id, _)) -> id
      | _ -> Code_error.raise "expected version_menu" []
    in
    let menu_resp =
      Stdune.Conv.to_sexp
        Rpc.Version_negotiation.Response.sexp
        (Rpc.Version_negotiation.Response.create [ Rpc.Method.Name.of_string "ping", 1 ])
    in
    write_response oc menu_id menu_resp
  in
  Sys.chdir initial_cwd;
  Lwt_main.run
    (with_unix_socket_server (fun ~socket_path ~server ->
       let server_loop =
         let* peer, _ = Lwt_unix.accept server in
         let ic = Lwt_io.of_fd ~mode:Input peer in
         let oc = Lwt_io.of_fd ~mode:Output ~close:(fun () -> Lwt.return_unit) peer in
         Lwt.finalize
           (fun () ->
              let* () = respond_handshake ic oc in
              let rec read_n acc = function
                | 0 -> Lwt.return (List.rev acc)
                | n ->
                  let* pkt = read_packet ic in
                  (match pkt with
                   | Some (Rpc.Packet.Request (id, _)) ->
                     let* () = write_response oc id (Stdune.Sexp.List []) in
                     read_n (id_tag id :: acc) (n - 1)
                   | _ -> Code_error.raise "expected request" [])
              in
              let+ tags = read_n [] 4 in
              printfn "order: %s" (String.concat ~sep:", " tags))
           (fun () ->
              Lwt.finalize (fun () -> Lwt_io.close oc) (fun () -> Lwt_io.close ic))
       in
       let client_loop =
         let* ic, real_oc = connect_chan (`Unix socket_path) in
         let oc =
           Lwt_io.make
             ~mode:Output
             ~buffer:(Lwt_bytes.create 16)
             ~close:(fun () -> Lwt_io.close real_oc)
             (fun buf pos len ->
                let* () = Lwt.pause () in
                let+ () = Lwt_io.write_from_exactly_bigstring real_oc buf pos len in
                len)
         in
         let init =
           Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "batch"))
         in
         Client.connect (ic, oc) init ~f:(fun client ->
           let* ping = Client.Versioned.prepare_request client Request.ping in
           let ping =
             match ping with
             | Ok p -> p
             | Error e -> raise (Version_error.E e)
           in
           let make_id tag = Request.Id.make (Csexp.Atom tag) in
           let submit_batch t1 t2 =
             let batch = Client.Batch.create client in
             let r1 = Client.Batch.request ~id:(make_id t1) batch ping () in
             let r2 = Client.Batch.request ~id:(make_id t2) batch ping () in
             let* () = Client.Batch.submit batch in
             let* _ = r1 in
             let+ _ = r2 in
             ()
           in
           Lwt.join [ submit_batch "A1" "A2"; submit_batch "B1" "B2" ])
       in
       Lwt.join [ server_loop; client_loop ]));
  [%expect {| order: B1, B2, A1, A2 |}]
;;

let%expect_test "buffered Channel.read handles large payloads spanning refills" =
  let module Rpc = Dune_rpc.Private in
  let module Canonical = Csexp.Make (Stdune.Sexp) in
  let read_packet ic =
    let open Canonical.Parser in
    let lexer = Lexer.create () in
    let rec loop stack =
      let* c = Lwt_io.read_char_opt ic in
      match c with
      | None -> Lwt.return_none
      | Some c ->
        (match Lexer.feed lexer c with
         | Await -> loop stack
         | (Lparen | Rparen) as tok ->
           (match Stack.add_token tok stack with
            | Sexp (sexp, Empty) ->
              (match
                 Stdune.Conv.of_sexp Rpc.Packet.sexp ~version:Rpc.Version.latest sexp
               with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack)
         | Atom n ->
           let bytes = Bytes.create n in
           let* () = Lwt_io.read_into_exactly ic bytes 0 n in
           (match Stack.add_atom (Bytes.unsafe_to_string bytes) stack with
            | Sexp (sexp, Empty) ->
              (match
                 Stdune.Conv.of_sexp Rpc.Packet.sexp ~version:Rpc.Version.latest sexp
               with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack))
    in
    loop Stack.Empty
  in
  let write_response oc id payload =
    let pkt = Rpc.Packet.Response (id, Ok payload) in
    let sexp = Stdune.Conv.to_sexp Rpc.Packet.sexp pkt in
    let* () = Lwt_io.write oc (Canonical.to_string sexp) in
    Lwt_io.flush oc
  in
  let large_payload =
    String.init 20_000 ~f:(fun i -> Char.chr (Char.code 'a' + (i mod 26)))
  in
  Sys.chdir initial_cwd;
  Lwt_main.run
    (with_unix_socket_server (fun ~socket_path ~server ->
       let server_loop =
         let* peer, _ = Lwt_unix.accept server in
         let ic = Lwt_io.of_fd ~mode:Input peer in
         let oc = Lwt_io.of_fd ~mode:Output ~close:(fun () -> Lwt.return_unit) peer in
         Lwt.finalize
           (fun () ->
              let* init_pkt = read_packet ic in
              let init_id =
                match init_pkt with
                | Some (Rpc.Packet.Request (id, _)) -> id
                | _ -> Code_error.raise "expected initialize" []
              in
              let* () =
                write_response
                  oc
                  init_id
                  (Rpc.Initialize.Response.to_response
                     (Rpc.Initialize.Response.create ()))
              in
              let* menu_pkt = read_packet ic in
              let menu_id =
                match menu_pkt with
                | Some (Rpc.Packet.Request (id, _)) -> id
                | _ -> Code_error.raise "expected version_menu" []
              in
              let menu_resp =
                Stdune.Conv.to_sexp
                  Rpc.Version_negotiation.Response.sexp
                  (Rpc.Version_negotiation.Response.create
                     [ Rpc.Method.Name.of_string "build_dir", 1 ])
              in
              let* () = write_response oc menu_id menu_resp in
              let* req_pkt = read_packet ic in
              let req_id =
                match req_pkt with
                | Some (Rpc.Packet.Request (id, _)) -> id
                | _ -> Code_error.raise "expected build_dir request" []
              in
              write_response oc req_id (Stdune.Sexp.Atom large_payload))
           (fun () ->
              Lwt.finalize (fun () -> Lwt_io.close oc) (fun () -> Lwt_io.close ic))
       in
       let client_loop =
         let* real_ic, oc = connect_chan (`Unix socket_path) in
         let ic =
           Lwt_io.make
             ~mode:Input
             ~buffer:(Lwt_bytes.create 16)
             ~close:(fun () -> Lwt_io.close real_ic)
             (fun buf pos len ->
                let chunk = Int.min len 13 in
                Lwt_io.read_into_bigstring real_ic buf pos chunk)
         in
         let init =
           Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "large"))
         in
         Client.connect (ic, oc) init ~f:(fun client ->
           let* req = Client.Versioned.prepare_request client Request.build_dir in
           let req =
             match req with
             | Ok r -> r
             | Error e -> raise (Version_error.E e)
           in
           let+ res = Client.request client req () in
           match res with
           | Ok path ->
             let s = Dune_rpc.V1.Path.to_string_absolute path in
             printfn
               "matches: %b (len=%d)"
               (String.equal s large_payload)
               (String.length s)
           | Error e -> raise (Response.Error.E e))
       in
       Lwt.join [ server_loop; client_loop ]));
  [%expect {| matches: true (len=20000) |}]
;;
