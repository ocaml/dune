open Stdune
open Fiber.O
open Dune_scheduler
module Where = Dune_rpc.Private.Where
module Registry = Dune_rpc.Private.Registry
module Poll_active = Rpc.Poll_active
open Dune_rpc_e2e

let try_ ~times ~delay_seconds ~f =
  let rec loop = function
    | 0 -> Fiber.return None
    | n ->
      let* res = f () in
      (match res with
       | Some s -> Fiber.return (Some s)
       | None ->
         let* () = Scheduler.sleep (Time.Span.of_secs delay_seconds) in
         loop (n - 1))
  in
  loop times
;;

let run =
  let cwd = Sys.getcwd () in
  Clflags.display := Quiet;
  let config =
    { Scheduler.Config.concurrency = 1
    ; print_ctrl_c_warning = false
    ; watch_exclusions = []
    }
  in
  fun run ->
    let dir = Temp.create Dir ~prefix:"dune" ~suffix:"rpc_test" in
    let run () =
      Fiber.with_error_handler run ~on_error:(fun exn ->
        Exn_with_backtrace.pp_uncaught Format.err_formatter exn;
        Format.pp_print_flush Format.err_formatter ();
        Exn_with_backtrace.reraise exn)
    in
    Exn.protect
      ~finally:(fun () -> Sys.chdir cwd)
      ~f:(fun () ->
        Sys.chdir (Path.to_string dir);
        Scheduler.Run.go config run ~timeout:(Time.Span.of_secs 5.0))
;;

let%expect_test "registry record wire format" =
  let config =
    Registry.Config.create
      (Xdg.create
         ~env:(function
           | "XDG_RUNTIME_DIR" -> Some "/runtime"
           | _ -> None)
         ())
  in
  List.iter
    [ `Unix "rpc"; `Ip (`Host "localhost", `Port 8587) ]
    ~f:(fun where ->
      let dune = Registry.Dune.create ~where ~root:"project" ~pid:(Pid.of_int_exn 123) in
      let (`Caller_should_write file) = Registry.Config.register config dune in
      print_endline file.contents;
      let round_trip =
        match Registry.Dune.of_file file with
        | Error _ -> false
        | Ok decoded -> Ordering.is_eq (Registry.Dune.compare dune decoded)
      in
      printfn "round trip: %b" round_trip);
  [%expect
    {|
    ((3:pid3:123)(4:root7:project)(5:where13:unix:path=rpc))
    round trip: true
    ((3:pid3:123)(4:root7:project)(5:where28:tcp:host=localhost,port=8587))
    round trip: true |}]
;;

let%expect_test "poll skips scans after the registry mtime changes" =
  let module IO = struct
    let mtime = ref 0.0
    let file : Registry.File.t option ref = ref None
    let scans = ref 0
    let stat _ = Fiber.return (Ok (`Mtime !mtime))

    let scandir _ =
      incr scans;
      let files =
        match !file with
        | None -> []
        | Some { Registry.File.path; _ } -> [ Filename.basename path ]
      in
      Fiber.return (Ok files)
    ;;

    let read_file path =
      match !file with
      | Some { Registry.File.path = registered_path; contents }
        when String.equal path registered_path -> Fiber.return (Ok contents)
      | None | Some _ -> Fiber.return (Error (Failure path))
    ;;
  end
  in
  let module Poll = Registry.Poll (Fiber) (IO) in
  let case () =
    let config =
      Registry.Config.create
        (Xdg.create
           ~env:(function
             | "XDG_RUNTIME_DIR" -> Some "/runtime"
             | _ -> None)
           ())
    in
    let registry = Registry.create config in
    let poll description =
      let+ result = Poll.poll registry in
      match result with
      | Error exn -> raise exn
      | Ok refresh ->
        printfn
          "%s: scans=%d added=%d current=%d"
          description
          !IO.scans
          (List.length (Registry.Refresh.added refresh))
          (List.length (Registry.current registry))
    in
    let* () = poll "initial" in
    let dune =
      Registry.Dune.create ~where:(`Unix "rpc") ~root:"." ~pid:(Pid.of_int_exn 1)
    in
    let (`Caller_should_write file) = Registry.Config.register config dune in
    IO.file := Some file;
    IO.mtime := 1.0;
    let* () = poll "after change" in
    poll "subsequent poll"
  in
  run case;
  [%expect
    {|
    initial: scans=1 added=0 current=0
    after change: scans=2 added=1 current=1
    subsequent poll: scans=2 added=0 current=1 |}]
;;

let%expect_test "turn on dune watch and wait until the connection is listed" =
  let case () =
    let runtime_dir = "_runtime_dir" in
    Unix.mkdir runtime_dir 0o777;
    let xdg_runtime_dir = Filename.concat (Sys.getcwd ()) runtime_dir in
    let config =
      Registry.Config.create
        (Xdg.create
           ~env:(function
             | "XDG_RUNTIME_DIR" -> Some xdg_runtime_dir
             | _ -> None)
           ())
    in
    let poll = Registry.create config in
    let+ dune =
      let env =
        ("XDG_RUNTIME_DIR=" ^ xdg_runtime_dir) :: Array.to_list (Unix.environment ())
      in
      with_dune_watch ~env (fun pid ->
        let+ res =
          try_ ~times:5 ~delay_seconds:0.2 ~f:(fun () ->
            let+ refresh = Poll_active.poll poll in
            match refresh with
            | Error _ -> None
            | Ok r ->
              if List.is_non_empty (Registry.Refresh.removed r)
              then Code_error.raise "removed should be empty" [];
              (match Registry.Refresh.errored r with
               | [] -> ()
               | errors ->
                 List.map errors ~f:(fun (name, exn) -> name, Exn.to_dyn exn)
                 |> Code_error.raise "errored should be empty");
              (match Registry.Refresh.added r with
               | [ a ] -> Some a
               | [] -> None
               | _ :: _ ->
                 Code_error.raise "added returned more than one dune instance" []))
        in
        Unix.kill (Stdune.Pid.to_int pid) Sys.sigint;
        res)
    in
    match dune with
    | None -> printfn "[FAILURE] unable to find connection"
    | Some dune ->
      let cwd = Sys.getcwd () in
      let scrub s =
        match String.drop_prefix s ~prefix:cwd with
        | None -> s
        | Some s -> "$CWD" ^ s
      in
      let root = Registry.Dune.root dune |> scrub in
      let where =
        match Registry.Dune.where dune with
        | `Ip (host, port) -> `Ip (host, port)
        | `Unix path -> `Unix (scrub path)
      in
      printfn "[PASS] found %s at %s" root (Where.to_string where)
  in
  run case;
  [%expect
    {|
    $PATH/dune build --root . --passive-watch-mode returned 130
    [PASS] found $CWD at unix:path=%24CWD/_build/.rpc/dune |}]
;;

let%expect_test "poll ignores temporary dot-hash files in the registry directory" =
  let module IO = struct
    let stat _ = Fiber.return (Ok (`Mtime 1.0))
    let scandir _ = Fiber.return (Ok [ "."; ".."; ".#dune_123456_tmp" ])
    let read_file path = Fiber.return (Error (Failure ("unexpected read: " ^ path)))
  end
  in
  let module Poll = Registry.Poll (Fiber) (IO) in
  let case () =
    let config =
      Registry.Config.create
        (Xdg.create
           ~env:(function
             | "XDG_RUNTIME_DIR" -> Some "/runtime"
             | _ -> None)
           ())
    in
    let registry = Registry.create config in
    let+ refresh = Poll.poll registry in
    match refresh with
    | Error exn -> raise exn
    | Ok refresh ->
      printfn
        "added=%d removed=%d errored=%d"
        (List.length (Registry.Refresh.added refresh))
        (List.length (Registry.Refresh.removed refresh))
        (List.length (Registry.Refresh.errored refresh))
  in
  run case;
  [%expect {| added=0 removed=0 errored=0 |}]
;;

let%expect_test "Rpc.Registry.register with relative roots" =
  let case () =
    let runtime_dir = Temp.create Dir ~prefix:"dune" ~suffix:"rpc_registry_root" in
    let xdg =
      Xdg.create
        ~env:(function
          | "XDG_RUNTIME_DIR" -> Some (Path.to_string runtime_dir)
          | _ -> None)
        ()
    in
    Dune_util.override_xdg xdg;
    let config = Registry.Config.create xdg in
    let cwd = Sys.getcwd () in
    let scrub s =
      match String.drop_prefix s ~prefix:cwd with
      | None -> s
      | Some suffix -> "$CWD" ^ suffix
    in
    Unix.mkdir "subproj" 0o777;
    List.iter [ "."; "subproj" ] ~f:(fun root ->
      let reg = Rpc.Registry.create ~root ~where:(`Unix "rpc.sock") `Watch in
      Exn.protect
        ~finally:(fun () -> Rpc.Registry.cleanup reg)
        ~f:(fun () ->
          Rpc.Registry.register reg;
          let dir = Registry.Config.watch_dir config in
          let files = Sys.readdir dir |> Array.to_list in
          List.iter files ~f:(fun fname ->
            let path = Filename.concat dir fname in
            let contents = Io.String_path.read_file_exn path in
            match Registry.Dune.of_file { path; contents } with
            | Error _ ->
              Code_error.raise "failed to parse registry entry" [ "path", String path ]
            | Ok dune -> printfn "%s -> %s" root (scrub (Registry.Dune.root dune)))));
    Fiber.return ()
  in
  run case;
  [%expect
    {|
    . -> $CWD
    subproj -> $CWD/subproj |}]
;;

let%expect_test "poll retries after transient scandir failure" =
  let config =
    Registry.Config.create
      (Xdg.create
         ~env:(function
           | "XDG_RUNTIME_DIR" -> Some "."
           | _ -> None)
         ())
  in
  let dune =
    Registry.Dune.create ~where:(`Unix "rpc") ~root:"." ~pid:(Pid.of_int_exn 1)
  in
  let (`Caller_should_write file) = Registry.Config.register config dune in
  let module IO = struct
    let scans = ref 0
    let stat _ = Fiber.return (Ok (`Mtime 1.0))

    let scandir _ =
      incr scans;
      if !scans = 1
      then Fiber.return (Error (Failure "transient"))
      else Fiber.return (Ok [ Filename.basename file.path ])
    ;;

    let read_file path =
      if String.equal path file.path
      then Fiber.return (Ok file.contents)
      else Fiber.return (Error (Failure path))
    ;;
  end
  in
  let module Poll = Registry.Poll (Fiber) (IO) in
  let case () =
    let registry = Registry.create config in
    let* first = Poll.poll registry in
    (match first with
     | Ok _ -> print_endline "first: ok"
     | Error exn -> printfn "first: error %s" (Printexc.to_string exn));
    let+ second = Poll.poll registry in
    match second with
    | Error exn -> printfn "second: error %s" (Printexc.to_string exn)
    | Ok refresh ->
      printfn
        "second: scans=%d added=%d"
        !IO.scans
        (List.length (Registry.Refresh.added refresh))
  in
  run case;
  [%expect
    {|
    first: error Failure("transient")
    second: scans=2 added=1 |}]
;;

let%expect_test "batch registry uses dune/rpc-batch and does not affect Poll" =
  let case () =
    let cwd = Sys.getcwd () in
    let scrub s =
      match String.drop_prefix s ~prefix:cwd with
      | None -> s
      | Some suffix -> "$CWD" ^ suffix
    in
    let xdg_runtime_dir = Filename.concat cwd "_runtime_dir" in
    Unix.mkdir xdg_runtime_dir 0o777;
    let config =
      Registry.Config.create
        (Xdg.create
           ~env:(function
             | "XDG_RUNTIME_DIR" -> Some xdg_runtime_dir
             | _ -> None)
           ())
    in
    printfn "watch_dir=%s" (scrub (Registry.Config.watch_dir config));
    printfn "batch_dir=%s" (scrub (Registry.Config.batch_dir config));
    let dune =
      Registry.Dune.create ~where:(`Unix "rpc") ~root:"project" ~pid:(Pid.of_int_exn 456)
    in
    let (`Caller_should_write file) = Registry.Config.register_batch config dune in
    printfn "batch_file=%s" (scrub file.path);
    let round_trip =
      match Registry.Dune.of_file file with
      | Error _ -> false
      | Ok decoded -> Ordering.is_eq (Registry.Dune.compare dune decoded)
    in
    printfn "round trip: %b" round_trip;
    let (_ : Fpath.mkdir_p_result) = Fpath.mkdir_p (Filename.dirname file.path) in
    Io.String_path.write_file_exn file.path file.contents;
    let (_ : Fpath.mkdir_p_result) = Fpath.mkdir_p (Registry.Config.watch_dir config) in
    let registry = Registry.create config in
    let+ refresh = Poll_active.poll registry in
    match refresh with
    | Error exn -> raise exn
    | Ok refresh ->
      printfn
        "added=%d removed=%d errored=%d"
        (List.length (Registry.Refresh.added refresh))
        (List.length (Registry.Refresh.removed refresh))
        (List.length (Registry.Refresh.errored refresh))
  in
  run case;
  [%expect
    {|
    watch_dir=$CWD/_runtime_dir/dune/rpc
    batch_dir=$CWD/_runtime_dir/dune/rpc-batch
    batch_file=$CWD/_runtime_dir/dune/rpc-batch/456.csexp
    round trip: true
    added=0 removed=0 errored=0 |}]
;;
