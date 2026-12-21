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
  [%expect {| Ok None |}]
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
  [%expect {| connected |}]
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
  [%expect {| connected |}]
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
              (match Stdune.Conv.of_sexp Rpc.Packet.sexp sexp with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack)
         | Atom n ->
           let bytes = Bytes.create n in
           let* () = Lwt_io.read_into_exactly ic bytes 0 n in
           (match Stack.add_atom (Bytes.unsafe_to_string bytes) stack with
            | Sexp (sexp, Empty) ->
              (match Stdune.Conv.of_sexp Rpc.Packet.sexp sexp with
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
              (match Stdune.Conv.of_sexp Rpc.Packet.sexp sexp with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack)
         | Atom n ->
           let bytes = Bytes.create n in
           let* () = Lwt_io.read_into_exactly ic bytes 0 n in
           (match Stack.add_atom (Bytes.unsafe_to_string bytes) stack with
            | Sexp (sexp, Empty) ->
              (match Stdune.Conv.of_sexp Rpc.Packet.sexp sexp with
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

let%expect_test "V1 build, runtest, promote_many, and running_jobs" =
  let initialize =
    Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "v1-api-test"))
  in
  Sys.chdir initial_cwd;
  Lwt_main.run
    (let* root_dir = Lwt_io.create_temp_dir () in
     let write_file name content =
       Out_channel.with_open_text (Filename.concat root_dir name) (fun oc ->
         Out_channel.output_string oc content)
     in
     write_file "dune-project" "(lang dune 3.17)\n";
     write_file
       "dune"
       "(rule\n\
       \ (target ok.txt)\n\
       \ (action (write-file %{target} \"ok\\n\")))\n\
        (rule\n\
       \ (alias runtest)\n\
       \ (action (diff expected.txt ok.txt)))\n";
     write_file "expected.txt" "old\n";
     Sys.chdir root_dir;
     let build =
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
            ; "--passive-watch-mode"
            ; "--file-watcher"
            ; "manual"
           |] )
     in
     let rec connect_retry n =
       Lwt.catch
         (fun () -> connect ~root_dir)
         (fun exn ->
            if n = 0
            then Lwt.fail exn
            else
              let* () = Lwt_unix.sleep 0.05 in
              connect_retry (n - 1))
     in
     let prepare_req t decl =
       let+ res = Client.Versioned.prepare_request t decl in
       match res with
       | Ok r -> r
       | Error e -> raise (Version_error.E e)
     in
     let prepare_notif t decl =
       let+ res = Client.Versioned.prepare_notification t decl in
       match res with
       | Ok n -> n
       | Error e -> raise (Version_error.E e)
     in
     let req_exn t decl arg =
       let* r = prepare_req t decl in
       let+ res = Client.request t r arg in
       match res with
       | Ok x -> x
       | Error e -> raise (Response.Error.E e)
     in
     let run_client =
       let* chan = connect_retry 60 in
       Client.connect chan initialize ~f:(fun t ->
         (* Prepare format and poll running_jobs to verify V1 exposure *)
         let* _format = prepare_req t Request.format in
         let* jobs = Client.poll t Sub.running_jobs in
         let jobs =
           match jobs with
           | Ok j -> j
           | Error e -> raise (Version_error.E e)
         in
         let* initial_jobs = Client.Stream.next jobs in
         let job_pids =
           match initial_jobs with
           | None -> []
           | Some events ->
             List.filter_map events ~f:(function
               | Job.Event.Start job -> Some (Job.pid job)
               | Job.Event.Stop _ -> None)
         in
         printfn "initial running jobs: %d" (List.length job_pids);
         let* () = Client.Stream.cancel jobs in
         (* Trigger build via Request.build *)
         let* build_res = req_exn t Request.build [ "ok.txt" ] in
         (match build_res with
          | Build_outcome_with_diagnostics.Success ->
            print_endline "build ok.txt: success"
          | Failure _ -> print_endline "build ok.txt: failure");
         (* Trigger failing runtest via Request.runtest and inspect Compound_user_error *)
         let* test_res = req_exn t Request.runtest [ "." ] in
         (match test_res with
          | Build_outcome_with_diagnostics.Success -> print_endline "runtest 1: success"
          | Failure errors ->
            let has_msg =
              List.exists errors ~f:(fun err ->
                let main = Compound_user_error.main err in
                let _severity = Compound_user_error.severity err in
                let _related = Compound_user_error.related err in
                String.length (User_message.to_string main) > 0)
            in
            printfn "runtest 1: failure (has_msg=%b)" has_msg);
         (* Promote via Request.promote_many *)
         let targets =
           Promote_targets.create
             ~files:(Files_to_promote.these [ "expected.txt" ])
             ~matching:Promote_targets.Matching.Exact
         in
         let* promote_res = req_exn t Request.promote_many targets in
         (match promote_res with
          | Build_outcome_with_diagnostics.Success ->
            print_endline "promote_many: success"
          | Failure _ -> print_endline "promote_many: failure");
         let promoted =
           In_channel.with_open_text
             (Filename.concat root_dir "expected.txt")
             In_channel.input_all
         in
         printfn "expected.txt after promote: %s" (String.trim promoted);
         let* shutdown = prepare_notif t Notification.shutdown in
         Client.notification t shutdown ())
     in
     let run_build =
       let+ res = build#status in
       match res with
       | WEXITED 0 -> ()
       | _ -> print_endline "unexpected server exit"
     in
     run_with_timeout (fun () -> Lwt.both run_client run_build));
  [%expect
    {|
    initial running jobs: 0
    build ok.txt: success
    runtest 1: failure (has_msg=true)
    promote_many: success
    expected.txt after promote: ok
    success
    |}]
;;

let%expect_test "Fiber.fork_and_join_unit runs left when right raises synchronously" =
  let left_ran = ref false in
  let err =
    Lwt_main.run
      (Lwt.catch
         (fun () ->
            Dune_rpc_lwt.V1.Private.Fiber.fork_and_join_unit
              (fun () ->
                 let+ () = Lwt.pause () in
                 left_ran := true)
              (fun () -> failwith "sync boom"))
         (function
           | Failure msg -> Lwt.return msg
           | exn -> Lwt.fail exn))
  in
  printfn "left_ran=%b err=%s" !left_ran err;
  [%expect {| left_ran=true err=sync boom |}]
;;

let%expect_test "Fiber.Ivar is not poisoned when a waiter is cancelled" =
  let module Ivar = Dune_rpc_lwt.V1.Private.Fiber.Ivar in
  let res =
    Lwt_main.run
      (let ivar = Ivar.create () in
       let* _ = Lwt.pick [ Ivar.read ivar; Lwt.return "picked" ] in
       Lwt.catch
         (fun () ->
            let* () = Ivar.fill ivar "value" in
            Ivar.read ivar)
         (function
           | Lwt.Canceled -> Lwt.return "Canceled"
           | exn -> Lwt.return (Printexc.to_string exn)))
  in
  printfn "result: %s" res;
  [%expect {| result: value |}]
;;

let%expect_test "Fiber.parallel_iter handles large synchronous bursts and concurrency" =
  let module Fiber = Dune_rpc_lwt.V1.Private.Fiber in
  Lwt_main.run
    (let remaining = ref 200_000 in
     let count = ref 0 in
     let* () =
       Fiber.parallel_iter
         (fun () ->
            if !remaining = 0
            then Lwt.return_none
            else (
              decr remaining;
              Lwt.return_some !remaining))
         ~f:(fun _ ->
           incr count;
           Lwt.return_unit)
     in
     printfn "sync_burst=%d" !count;
     let gate, wake_gate = Lwt.wait () in
     let items = ref [ 1; 2 ] in
     let order = ref [] in
     let* () =
       Fiber.parallel_iter
         (fun () ->
            match !items with
            | [] -> Lwt.return_none
            | x :: xs ->
              items := xs;
              Lwt.return_some x)
         ~f:(fun x ->
           if x = 1
           then
             let+ () = gate in
             order := 1 :: !order
           else (
             order := 2 :: !order;
             Lwt.wakeup_later wake_gate ();
             Lwt.return_unit))
     in
     printfn
       "concurrent=%s"
       (String.concat ~sep:"," (List.rev_map !order ~f:Int.to_string));
     Lwt.return_unit);
  [%expect
    {|
    sync_burst=200000
    concurrent=2,1
    |}]
;;

let%expect_test "Fiber.parallel_iter fails fast without hanging on blocked producer" =
  let module Fiber = Dune_rpc_lwt.V1.Private.Fiber in
  Lwt_main.run
    (let run_case label ls ~f =
       let* res =
         Lwt.catch
           (fun () ->
              let+ () = Lwt_unix.with_timeout 0.2 (fun () -> Fiber.parallel_iter ls ~f) in
              "ok")
           (function
             | Failure msg -> Lwt.return msg
             | Lwt_unix.Timeout -> Lwt.return "timeout"
             | exn -> Lwt.return (Printexc.to_string exn))
       in
       printfn "%s: %s" label res;
       Lwt.return_unit
     in
     let sent = ref false in
     let blocked, _wake_blocked = Lwt.wait () in
     let* () =
       run_case
         "sync_handler_exn"
         (fun () ->
            if !sent
            then blocked
            else (
              sent := true;
              Lwt.return_some ()))
         ~f:(fun () -> failwith "sync handler fail")
     in
     let sent = ref false in
     let blocked, _wake_blocked = Lwt.wait () in
     let* () =
       run_case
         "async_handler_exn"
         (fun () ->
            if !sent
            then blocked
            else (
              sent := true;
              Lwt.return_some ()))
         ~f:(fun () ->
           let* () = Lwt.pause () in
           Lwt.fail_with "async handler fail")
     in
     let in_flight, wake_in_flight = Lwt.wait () in
     let step = ref 0 in
     let* () =
       run_case
         "producer_exn"
         (fun () ->
            incr step;
            match !step with
            | 1 -> Lwt.return_some ()
            | _ -> Lwt.fail_with "producer fail")
         ~f:(fun () -> in_flight)
     in
     Lwt.wakeup_later wake_in_flight ();
     let* () = Lwt.pause () in
     Lwt.return_unit);
  [%expect
    {|
    sync_handler_exn: sync handler fail
    async_handler_exn: async handler fail
    producer_exn: producer fail
    |}]
;;

let%expect_test "Client.connect rejects notification before handshake without hanging" =
  let module Rpc = Dune_rpc.Private in
  let module Canonical = Csexp.Make (Stdune.Sexp) in
  Sys.chdir initial_cwd;
  let initialize =
    Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "early-notif"))
  in
  Lwt_main.run
    (with_unix_socket_server (fun ~socket_path ~server ->
       let server_loop =
         let* peer, _ = Lwt_unix.accept server in
         let buf = Bytes.create 1 in
         let* (_ : int) = Lwt_unix.read peer buf 0 1 in
         let oc = Lwt_io.of_fd ~mode:Output peer in
         let log_pkt =
           let params =
             Stdune.Conv.to_sexp
               Rpc.Message.sexp
               { Rpc.Message.payload = None; message = "too early" }
           in
           let call =
             { Rpc.Call.method_ = Rpc.Procedures.Server_side.log.decl.method_; params }
           in
           Stdune.Conv.to_sexp Rpc.Packet.sexp (Rpc.Packet.Notification call)
         in
         let* () = Lwt_io.write oc (Canonical.to_string log_pkt) in
         let* () = Lwt_io.flush oc in
         Lwt_io.close oc
       in
       let client_loop =
         let* chan = connect_chan (`Unix socket_path) in
         Lwt.catch
           (fun () ->
              Lwt_unix.with_timeout 0.2 (fun () ->
                Client.connect chan initialize ~f:(fun _ -> Lwt.return "connected")))
           (function
             | Lwt_unix.Timeout -> Lwt.return "timeout"
             | Code_error.E e -> Lwt.return ("Code_error: " ^ e.message)
             | exn -> Lwt.return (Printexc.to_string exn))
       in
       let* res, () = Lwt.both client_loop server_loop in
       printfn "result: %s" res;
       Lwt.return_unit));
  [%expect
    {| result: Code_error: received unexpected notification before handshake completed |}]
;;

let%expect_test "Client.connect treats malformed csexp as clean disconnect" =
  Sys.chdir initial_cwd;
  let initialize =
    Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "malformed"))
  in
  Lwt_main.run
    (with_unix_socket_server (fun ~socket_path ~server ->
       let server_loop =
         let* peer, _ = Lwt_unix.accept server in
         let buf = Bytes.create 1 in
         let* (_ : int) = Lwt_unix.read peer buf 0 1 in
         let oc = Lwt_io.of_fd ~mode:Output peer in
         let* () = Lwt_io.write oc "not-a-csexp" in
         let* () = Lwt_io.flush oc in
         Lwt_io.close oc
       in
       let client_loop =
         let* chan = connect_chan (`Unix socket_path) in
         Lwt.catch
           (fun () ->
              Lwt_unix.with_timeout 0.2 (fun () ->
                Client.connect chan initialize ~f:(fun _ -> Lwt.return "connected")))
           (function
             | Lwt_unix.Timeout -> Lwt.return "timeout"
             | Csexp.Parser.Parse_error _ -> Lwt.return "Parse_error"
             | Response.Error.E err ->
               Lwt.return
                 (match Response.Error.kind err with
                  | Connection_dead -> "Connection_dead"
                  | _ -> "other Response.Error")
             | exn -> Lwt.return (Printexc.to_string exn))
       in
       let* res, () = Lwt.both client_loop server_loop in
       printfn "result: %s" res;
       Lwt.return_unit));
  [%expect {| result: Connection_dead |}]
;;

let%expect_test "Client.connect treats peer reset as clean disconnect" =
  let initialize =
    Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "peer-reset"))
  in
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
          let server_loop =
            let* peer, _ = Lwt_unix.accept server in
            let buf = Bytes.create 1 in
            let* (_ : int) = Lwt_unix.read peer buf 0 1 in
            Lwt_unix.setsockopt_optint peer Unix.SO_LINGER (Some 0);
            Lwt_unix.close peer
          in
          let client_loop =
            let* chan = connect_chan (`Ip (`Host "127.0.0.1", `Port port)) in
            Lwt.catch
              (fun () ->
                 Lwt_unix.with_timeout 0.2 (fun () ->
                   Client.connect chan initialize ~f:(fun _ -> Lwt.return "connected")))
              (function
                | Lwt_unix.Timeout -> Lwt.return "timeout"
                | Unix.Unix_error (ECONNRESET, _, _) -> Lwt.return "ECONNRESET"
                | Response.Error.E err ->
                  Lwt.return
                    (match Response.Error.kind err with
                     | Connection_dead -> "Connection_dead"
                     | _ -> "other Response.Error")
                | exn -> Lwt.return (Printexc.to_string exn))
          in
          let* res, () = Lwt.both client_loop server_loop in
          printfn "result: %s" res;
          Lwt.return_unit)
       (fun () -> Lwt_unix.close server));
  [%expect {| result: Connection_dead |}]
;;

let%expect_test "buffered Channel.read handles pipelined responses and exact boundaries" =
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
              (match Stdune.Conv.of_sexp Rpc.Packet.sexp sexp with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack)
         | Atom n ->
           let bytes = Bytes.create n in
           let* () = Lwt_io.read_into_exactly ic bytes 0 n in
           (match Stack.add_atom (Bytes.unsafe_to_string bytes) stack with
            | Sexp (sexp, Empty) ->
              (match Stdune.Conv.of_sexp Rpc.Packet.sexp sexp with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack))
    in
    loop Stack.Empty
  in
  let encode_response id payload =
    let pkt = Rpc.Packet.Response (id, Ok payload) in
    Canonical.to_string (Stdune.Conv.to_sexp Rpc.Packet.sexp pkt)
  in
  let write_response oc id payload =
    let* () = Lwt_io.write oc (encode_response id payload) in
    Lwt_io.flush oc
  in
  let values = [ ""; "x"; "exact-boundary-payload"; String.make 40 'z' ] in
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
              let rec read_ids acc = function
                | 0 -> Lwt.return (List.rev acc)
                | n ->
                  let* pkt = read_packet ic in
                  (match pkt with
                   | Some (Rpc.Packet.Request (id, _)) -> read_ids (id :: acc) (n - 1)
                   | _ -> Code_error.raise "expected request" [])
              in
              let* req_ids = read_ids [] (List.length values) in
              let pipelined =
                List.map2 req_ids values ~f:(fun id v ->
                  encode_response id (Stdune.Sexp.Atom v))
                |> String.concat ~sep:""
              in
              let* () = Lwt_io.write oc pipelined in
              Lwt_io.flush oc)
           (fun () ->
              Lwt.finalize (fun () -> Lwt_io.close oc) (fun () -> Lwt_io.close ic))
       in
       let client_loop =
         let* real_ic, oc = connect_chan (`Unix socket_path) in
         let ic =
           Lwt_io.make
             ~mode:Input
             ~buffer:(Lwt_bytes.create 32)
             ~close:(fun () -> Lwt_io.close real_ic)
             (fun buf pos len -> Lwt_io.read_into_bigstring real_ic buf pos len)
         in
         let init =
           Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "pipelined"))
         in
         Client.connect (ic, oc) init ~f:(fun client ->
           let* req = Client.Versioned.prepare_request client Request.build_dir in
           let req =
             match req with
             | Ok r -> r
             | Error e -> raise (Version_error.E e)
           in
           let batch = Client.Batch.create client in
           let promises =
             List.mapi values ~f:(fun i _ ->
               Client.Batch.request
                 ~id:(Request.Id.make (Csexp.Atom (sprintf "r%d" i)))
                 batch
                 req
                 ())
           in
           let* () = Client.Batch.submit batch in
           let+ results = Lwt.all promises in
           List.iter2 values results ~f:(fun expected res ->
             match res with
             | Ok path ->
               let actual = Dune_rpc.V1.Path.to_string_absolute path in
               printfn
                 "len=%d matches=%b"
                 (String.length actual)
                 (String.equal actual expected)
             | Error e -> raise (Response.Error.E e)))
       in
       Lwt.join [ server_loop; client_loop ]));
  [%expect
    {|
    len=0 matches=true
    len=1 matches=true
    len=22 matches=true
    len=40 matches=true
    |}]
;;

let%expect_test "Channel.read treats premature eof and top-level atoms cleanly" =
  let test_wire wire =
    let initialize =
      Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "wire"))
    in
    let ready, wake_ready = Lwt.wait () in
    let pos = ref 0 in
    let ic =
      Lwt_io.make ~mode:Input ~buffer:(Lwt_bytes.create 16) (fun buf dst len ->
        let* () = ready in
        let remaining = String.length wire - !pos in
        let n = Int.min len remaining in
        if n > 0
        then (
          Lwt_bytes.blit_from_bytes (Bytes.unsafe_of_string wire) !pos buf dst n;
          pos := !pos + n);
        Lwt.return n)
    in
    let oc =
      Lwt_io.make ~mode:Output (fun _ _ len ->
        if Lwt.is_sleeping ready then Lwt.wakeup_later wake_ready ();
        Lwt.return len)
    in
    Lwt.catch
      (fun () ->
         Lwt_unix.with_timeout 0.2 (fun () ->
           Client.connect (ic, oc) initialize ~f:(fun _ -> Lwt.return "connected")))
      (function
        | Lwt_unix.Timeout -> Lwt.return "timeout"
        | Code_error.E _ -> Lwt.return "Code_error"
        | Response.Error.E err ->
          Lwt.return
            (match Response.Error.kind err with
             | Connection_dead -> "Connection_dead"
             | _ -> "other Response.Error")
        | exn -> Lwt.return (Printexc.to_string exn))
  in
  Lwt_main.run
    (let* r1 = test_wire "10:abc" in
     let* r2 = test_wire "(3:foo" in
     let* r3 = test_wire "4:abcd" in
     let* r4 = test_wire "12" in
     let* r5 = test_wire "12x" in
     let* r6 = test_wire "999999999999999999999999999999:a" in
     let* r7 = test_wire ")" in
     printfn "truncated atom: %s" r1;
     printfn "truncated list: %s" r2;
     printfn "top-level atom: %s" r3;
     printfn "truncated length: %s" r4;
     printfn "invalid length char: %s" r5;
     printfn "overflow length: %s" r6;
     printfn "unmatched rparen: %s" r7;
     Lwt.return_unit);
  [%expect
    {|
    truncated atom: Connection_dead
    truncated list: Connection_dead
    top-level atom: Invalid_session { message = "Unexpected atom"; payload = [] }
    truncated length: Connection_dead
    invalid length char: Connection_dead
    overflow length: Connection_dead
    unmatched rparen: Connection_dead
    |}]
;;

let%expect_test "Channel.read handles 1-byte buffer refills mid-length and mid-atom" =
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
              (match Stdune.Conv.of_sexp Rpc.Packet.sexp sexp with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack)
         | Atom n ->
           let bytes = Bytes.create n in
           let* () = Lwt_io.read_into_exactly ic bytes 0 n in
           (match Stack.add_atom (Bytes.unsafe_to_string bytes) stack with
            | Sexp (sexp, Empty) ->
              (match Stdune.Conv.of_sexp Rpc.Packet.sexp sexp with
               | Ok pkt -> Lwt.return_some pkt
               | Error err ->
                 Code_error.raise "invalid packet" [ "err", Stdune.Conv.dyn_of_error err ])
            | stack -> loop stack))
    in
    loop Stack.Empty
  in
  let encode_response id payload =
    let pkt = Rpc.Packet.Response (id, Ok payload) in
    Canonical.to_string (Stdune.Conv.to_sexp Rpc.Packet.sexp pkt)
  in
  let payload = String.make 123 'z' in
  Lwt_main.run
    (let fd1, fd2 = Lwt_unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
     let s_ic = Lwt_io.of_fd ~mode:Input fd1 in
     let s_oc = Lwt_io.of_fd ~mode:Output ~close:(fun () -> Lwt.return_unit) fd1 in
     let c_ic =
       Lwt_io.make
         ~mode:Input
         ~buffer:(Lwt_bytes.create 16)
         ~close:(fun () -> Lwt_unix.close fd2)
         (fun buf dst _len -> Lwt_bytes.read fd2 buf dst 1)
     in
     let c_oc = Lwt_io.of_fd ~mode:Output ~close:(fun () -> Lwt.return_unit) fd2 in
     let server_loop =
       let* init_pkt = read_packet s_ic in
       let init_id =
         match init_pkt with
         | Some (Rpc.Packet.Request (id, _)) -> id
         | _ -> assert false
       in
       let* () =
         Lwt_io.write
           s_oc
           (encode_response
              init_id
              (Rpc.Initialize.Response.to_response (Rpc.Initialize.Response.create ())))
       in
       let* () = Lwt_io.flush s_oc in
       let* menu_pkt = read_packet s_ic in
       let menu_id =
         match menu_pkt with
         | Some (Rpc.Packet.Request (id, _)) -> id
         | _ -> assert false
       in
       let menu_resp =
         Stdune.Conv.to_sexp
           Rpc.Version_negotiation.Response.sexp
           (Rpc.Version_negotiation.Response.create
              [ Rpc.Procedures.Public.format_dune_file.decl.method_, 1 ])
       in
       let* () = Lwt_io.write s_oc (encode_response menu_id menu_resp) in
       let* () = Lwt_io.flush s_oc in
       let* req_pkt = read_packet s_ic in
       let req_id =
         match req_pkt with
         | Some (Rpc.Packet.Request (id, _)) -> id
         | _ -> assert false
       in
       let* () = Lwt_io.write s_oc (encode_response req_id (Stdune.Sexp.Atom payload)) in
       let* () = Lwt_io.flush s_oc in
       Lwt_io.close s_ic
     in
     let initialize =
       Request.Initialize.create ~id:(Request.Id.make (Csexp.Atom "one-byte"))
     in
     let client_loop =
       Client.connect (c_ic, c_oc) initialize ~f:(fun client ->
         let* fmt = Client.Versioned.prepare_request client Request.format_dune_file in
         let fmt =
           match fmt with
           | Ok r -> r
           | Error e -> raise (Version_error.E e)
         in
         let* res =
           Client.request
             client
             fmt
             (Dune_rpc.V1.Path.relative Dune_rpc.V1.Path.dune_root "dune", `Contents "")
         in
         match res with
         | Ok actual ->
           printfn
             "len=%d matches=%b"
             (String.length actual)
             (String.equal actual payload);
           Lwt.return_unit
         | Error e -> raise (Response.Error.E e))
     in
     Lwt.join [ server_loop; client_loop ]);
  [%expect {| len=123 matches=true |}]
;;
