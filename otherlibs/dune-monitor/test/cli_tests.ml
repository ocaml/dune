open Stdune
open Test_helpers
module Cli = Dune_monitor.Cli
module Client = Dune_monitor.Client

let write_registry_entry rpc_dir name ~where ~root ~pid =
  let sexp =
    list
      [ list [ atom "where"; Conv.to_sexp Dune_rpc.Private.Where.sexp where ]
      ; kv "root" root
      ; kv "pid" (Int.to_string pid)
      ]
  in
  Result.ok_exn
    (Io.String_path.write_file (Filename.concat rpc_dir name) (Csexp.to_string sexp))
;;

let with_unix_socket sock_path f =
  let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close fd with
       | Unix.Unix_error _ -> ());
      try Unix.unlink sock_path with
      | Unix.Unix_error _ -> ())
    (fun () ->
       Unix.bind fd (Unix.ADDR_UNIX sock_path);
       f ())
;;

let%expect_test "split_eq_options splits known options and stops after --" =
  let show argv =
    Cli.split_eq_options (Array.of_list argv)
    |> Array.to_list
    |> List.map ~f:(Printf.sprintf "%S")
    |> String.concat ~sep:", "
    |> printfn "[%s]"
  in
  show [ "dune-monitor"; "--root=/tmp/ws"; "--build-dir=" ];
  show [ "dune-monitor"; "--trace-file=a.csexp"; "--unknown=1"; "--"; "--root=/x" ];
  show [ "dune-monitor"; "--root"; "--build-dir=foo" ];
  show [ "dune-monitor"; "--root"; "--"; "--build-dir=foo" ];
  show [];
  [%expect
    {|
    ["dune-monitor", "--root", "/tmp/ws", "--build-dir", ""]
    ["dune-monitor", "--trace-file", "a.csexp", "--unknown=1", "--", "--root=/x"]
    ["dune-monitor", "--root", "--build-dir=foo"]
    ["dune-monitor", "--root", "--", "--build-dir", "foo"]
    [] |}]
;;

let%expect_test "resolve_mode precedence across plain, tty, and emacs" =
  let show_mode = function
    | Client.Tui -> "Tui"
    | Client.Plain -> "Plain"
  in
  let cases =
    [ false, true, false
    ; false, true, true
    ; false, false, false
    ; true, true, false
    ; true, false, false
    ]
  in
  List.iter cases ~f:(fun (plain, is_tty, inside_emacs) ->
    printfn
      "plain=%b tty=%b emacs=%b -> %s"
      plain
      is_tty
      inside_emacs
      (show_mode (Cli.resolve_mode ~plain ~is_tty ~inside_emacs)));
  [%expect
    {|
    plain=false tty=true emacs=false -> Tui
    plain=false tty=true emacs=true -> Plain
    plain=false tty=false emacs=false -> Plain
    plain=true tty=true emacs=false -> Plain
    plain=true tty=false emacs=false -> Plain |}]
;;

let%expect_test "client path helpers resolve workspace root and actual build dir" =
  with_temp_dir ~prefix:"dune-monitor-ws" (fun root_s ->
    let sub = Filename.concat root_s "a/b" in
    Unix.mkdir (Filename.concat root_s "a") 0o755;
    Unix.mkdir sub 0o755;
    let write_file path data = Result.ok_exn (Io.String_path.write_file path data) in
    let root_p = Path.External.of_string root_s in
    let sub_p = Path.External.relative root_p "a/b" in
    write_file (Filename.concat root_s "dune-project") "(lang dune 3.0)\n";
    let found_proj = Client.find_workspace_root sub_p in
    printfn "found project root: %b" (Path.External.equal found_proj root_p);
    write_file (Filename.concat (Filename.concat root_s "a") "dune-workspace") "";
    let found_ws = Client.find_workspace_root sub_p in
    printfn
      "dune-workspace wins over outer dune-project: %b"
      (Path.External.equal found_ws (Path.External.relative root_p "a"));
    let ws = Path.External.of_string "/ws" in
    let fallback = Path.External.of_string "/ws/_build" in
    let where_unix = `Unix "/ws/custom_build/.rpc/dune" in
    printfn
      "actual from reported abs: %s"
      (Client.resolve_actual_build_dir
         ~where:where_unix
         ~workspace_root:ws
         ~fallback
         (Some "/abs/build")
       |> Path.External.to_string);
    printfn
      "actual from unix socket suffix: %s"
      (Client.resolve_actual_build_dir
         ~where:where_unix
         ~workspace_root:ws
         ~fallback
         (Some "_build")
       |> Path.External.to_string);
    printfn
      "actual from ip + relative: %s"
      (Client.resolve_actual_build_dir
         ~where:(`Ip (`Host "127.0.0.1", `Port 1234))
         ~workspace_root:ws
         ~fallback
         (Some "_build_alt")
       |> Path.External.to_string);
    printfn
      "actual fallback when none: %s"
      (Client.resolve_actual_build_dir ~where:where_unix ~workspace_root:ws ~fallback None
       |> Path.External.to_string));
  [%expect
    {|
    found project root: true
    dune-workspace wins over outer dune-project: true
    actual from reported abs: /abs/build
    actual from unix socket suffix: /ws/custom_build
    actual from ip + relative: /ws/_build_alt
    actual fallback when none: /ws/_build |}]
;;

let%expect_test "workspace registry discovers alive instances" =
  let module Workspace_registry = Dune_monitor.Workspace_registry in
  with_temp_dir ~prefix:"dm-reg" (fun runtime_dir ->
    let env = function
      | "XDG_RUNTIME_DIR" -> Some runtime_dir
      | _ -> None
    in
    printfn "empty count: %d" (List.length (Workspace_registry.discover ~env));
    let rpc_dir = Filename.concat (Filename.concat runtime_dir "dune") "rpc" in
    Unix.mkdir (Filename.concat runtime_dir "dune") 0o755;
    Unix.mkdir rpc_dir 0o755;
    let my_pid = Pid.me () in
    let my_pid_int = Pid.to_int my_pid in
    let sock_path = Filename.concat runtime_dir "a.sock" in
    with_unix_socket sock_path (fun () ->
      write_registry_entry
        rpc_dir
        "b.csexp"
        ~where:(`Ip (`Host "127.0.0.1", `Port 9999))
        ~root:"/ws/proj-b"
        ~pid:my_pid_int;
      write_registry_entry
        rpc_dir
        "a.csexp"
        ~where:(`Unix sock_path)
        ~root:"/ws/proj-a"
        ~pid:my_pid_int;
      Result.ok_exn
        (Io.String_path.write_file (Filename.concat rpc_dir "corrupt.csexp") "(broken");
      let discovered = Workspace_registry.discover ~env in
      printfn "count: %d" (List.length discovered);
      List.iter discovered ~f:(fun (inst : Workspace_registry.Instance.t) ->
        let where_s =
          match inst.where with
          | `Unix p when String.equal p sock_path -> "<SOCK>"
          | `Unix p -> p
          | `Ip (`Host host, `Port port) -> Printf.sprintf "%s:%d" host port
        in
        printfn
          "entry: pid_ok=%b root=%s where=%s"
          (Pid.equal inst.pid my_pid)
          (Path.External.to_string inst.root)
          where_s)));
  [%expect
    {|
    empty count: 0
    count: 2
    entry: pid_ok=true root=/ws/proj-a where=<SOCK>
    entry: pid_ok=true root=/ws/proj-b where=127.0.0.1:9999 |}]
;;

let%expect_test "workspace registry handles pid <= 0 and non-regular entries" =
  let module Workspace_registry = Dune_monitor.Workspace_registry in
  with_temp_dir ~prefix:"dm-reg-bad" (fun runtime_dir ->
    let env = function
      | "XDG_RUNTIME_DIR" -> Some runtime_dir
      | _ -> None
    in
    let rpc_dir = Filename.concat (Filename.concat runtime_dir "dune") "rpc" in
    Unix.mkdir (Filename.concat runtime_dir "dune") 0o755;
    Unix.mkdir rpc_dir 0o755;
    Unix.mkdir (Filename.concat rpc_dir "subdir") 0o755;
    if not Sys.win32 then Unix.mkfifo (Filename.concat rpc_dir "pipe.csexp") 0o600;
    let good_sock = Filename.concat runtime_dir "good.sock" in
    with_unix_socket good_sock (fun () ->
      write_registry_entry
        rpc_dir
        "good.csexp"
        ~where:(`Unix good_sock)
        ~root:"/ws/good"
        ~pid:(Pid.to_int (Pid.me ()));
      write_registry_entry
        rpc_dir
        "zero.csexp"
        ~where:(`Unix good_sock)
        ~root:"/ws/zero"
        ~pid:0;
      match Workspace_registry.discover ~env with
      | instances ->
        printfn
          "ok count=%d roots=%s"
          (List.length instances)
          (List.map instances ~f:(fun (i : Workspace_registry.Instance.t) ->
             Path.External.to_string i.root)
           |> String.concat ~sep:",")
      | exception Assert_failure _ -> printfn "raised Assert_failure"));
  [%expect {| ok count=1 roots=/ws/good |}]
;;

let%expect_test "workspace registry verifies Unix socket kind when PID is alive" =
  let module Workspace_registry = Dune_monitor.Workspace_registry in
  with_temp_dir ~prefix:"dm-reg-sock" (fun runtime_dir ->
    let env = function
      | "XDG_RUNTIME_DIR" -> Some runtime_dir
      | _ -> None
    in
    let rpc_dir = Filename.concat (Filename.concat runtime_dir "dune") "rpc" in
    Unix.mkdir (Filename.concat runtime_dir "dune") 0o755;
    Unix.mkdir rpc_dir 0o755;
    let alive_pid = Unix.getpid () in
    let missing_sock = Filename.concat runtime_dir "missing.sock" in
    let regular_file = Filename.concat runtime_dir "regular.sock" in
    let live_sock = Filename.concat runtime_dir "live.sock" in
    Result.ok_exn (Io.String_path.write_file regular_file "not a socket");
    with_unix_socket live_sock (fun () ->
      write_registry_entry
        rpc_dir
        "missing.csexp"
        ~where:(`Unix missing_sock)
        ~root:"/ws/missing"
        ~pid:alive_pid;
      write_registry_entry
        rpc_dir
        "regular.csexp"
        ~where:(`Unix regular_file)
        ~root:"/ws/regular"
        ~pid:alive_pid;
      write_registry_entry
        rpc_dir
        "live.csexp"
        ~where:(`Unix live_sock)
        ~root:"/ws/live"
        ~pid:alive_pid;
      write_registry_entry
        rpc_dir
        "ip.csexp"
        ~where:(`Ip (`Host "127.0.0.1", `Port 12345))
        ~root:"/ws/ip"
        ~pid:alive_pid;
      let discovered = Workspace_registry.discover ~env in
      printfn
        "roots: %s"
        (List.map discovered ~f:(fun (i : Workspace_registry.Instance.t) ->
           Path.External.to_string i.root)
         |> String.concat ~sep:", ")));
  [%expect {| roots: /ws/ip, /ws/live |}]
;;

let%expect_test "workspace registry discovers watch and batch builds with liveness checks"
  =
  let module Workspace_registry = Dune_monitor.Workspace_registry in
  with_temp_dir ~prefix:"dm-reg-batch" (fun runtime_dir ->
    let env = function
      | "XDG_RUNTIME_DIR" -> Some runtime_dir
      | _ -> None
    in
    let dune_dir = Filename.concat runtime_dir "dune" in
    let watch_dir = Filename.concat dune_dir "rpc" in
    let batch_dir = Filename.concat dune_dir "rpc-batch" in
    Unix.mkdir dune_dir 0o755;
    Unix.mkdir watch_dir 0o755;
    Unix.mkdir batch_dir 0o755;
    let my_pid = Pid.to_int (Pid.me ()) in
    let watch_sock = Filename.concat runtime_dir "watch.sock" in
    let batch_sock = Filename.concat runtime_dir "batch.sock" in
    let missing_sock = Filename.concat runtime_dir "missing.sock" in
    let regular_file = Filename.concat runtime_dir "regular.sock" in
    Result.ok_exn (Io.String_path.write_file regular_file "not a socket");
    with_unix_socket watch_sock (fun () ->
      with_unix_socket batch_sock (fun () ->
        write_registry_entry
          watch_dir
          "watch.csexp"
          ~where:(`Unix watch_sock)
          ~root:"/ws/watch"
          ~pid:my_pid;
        write_registry_entry
          batch_dir
          "batch.csexp"
          ~where:(`Unix batch_sock)
          ~root:"/ws/batch"
          ~pid:my_pid;
        write_registry_entry
          batch_dir
          "missing.csexp"
          ~where:(`Unix missing_sock)
          ~root:"/ws/missing-batch"
          ~pid:my_pid;
        write_registry_entry
          batch_dir
          "regular.csexp"
          ~where:(`Unix regular_file)
          ~root:"/ws/regular-batch"
          ~pid:my_pid;
        write_registry_entry
          batch_dir
          "dead.csexp"
          ~where:(`Unix batch_sock)
          ~root:"/ws/dead-batch"
          ~pid:0;
        let discovered = Workspace_registry.discover ~env in
        List.iter discovered ~f:(fun (inst : Workspace_registry.Instance.t) ->
          let where_s =
            match inst.where with
            | `Unix p when String.equal p watch_sock -> "<WATCH_SOCK>"
            | `Unix p when String.equal p batch_sock -> "<BATCH_SOCK>"
            | `Unix p -> p
            | `Ip (`Host host, `Port port) -> Printf.sprintf "%s:%d" host port
          in
          printfn
            "pid_ok=%b mode=%s root=%s where=%s"
            (Pid.to_int inst.pid = my_pid)
            (Workspace_registry.Instance.Mode.to_string inst.mode)
            (Path.External.to_string inst.root)
            where_s))));
  [%expect
    {|
    pid_ok=true mode=batch root=/ws/batch where=<BATCH_SOCK>
    pid_ok=true mode=watch root=/ws/watch where=<WATCH_SOCK> |}]
;;

let%expect_test "workspace registry resolves relative root from .rpc Unix socket" =
  let module Workspace_registry = Dune_monitor.Workspace_registry in
  with_temp_dir ~prefix:"dm-reg-rel" (fun tmp_dir ->
    let runtime_dir = Filename.concat tmp_dir "runtime" in
    let dune_dir = Filename.concat runtime_dir "dune" in
    let batch_dir = Filename.concat dune_dir "rpc-batch" in
    let ws_dir = Filename.concat tmp_dir "ws" in
    let build_dir = Filename.concat ws_dir "_build" in
    let rpc_sock_dir = Filename.concat build_dir ".rpc" in
    List.iter
      [ runtime_dir; dune_dir; batch_dir; ws_dir; build_dir; rpc_sock_dir ]
      ~f:(fun d -> Unix.mkdir d 0o755);
    let env = function
      | "XDG_RUNTIME_DIR" -> Some runtime_dir
      | _ -> None
    in
    let my_pid = Pid.to_int (Pid.me ()) in
    let rpc_sock = Filename.concat rpc_sock_dir "dune" in
    let other_sock = Filename.concat tmp_dir "other.sock" in
    with_unix_socket rpc_sock (fun () ->
      with_unix_socket other_sock (fun () ->
        write_registry_entry
          batch_dir
          "dot.csexp"
          ~where:(`Unix rpc_sock)
          ~root:"."
          ~pid:my_pid;
        write_registry_entry
          batch_dir
          "other.csexp"
          ~where:(`Unix other_sock)
          ~root:"."
          ~pid:my_pid;
        write_registry_entry
          batch_dir
          "ip.csexp"
          ~where:(`Ip (`Host "127.0.0.1", `Port 9999))
          ~root:"."
          ~pid:my_pid;
        let discovered = Workspace_registry.discover ~env in
        printfn "count=%d" (List.length discovered);
        List.iter discovered ~f:(fun (inst : Workspace_registry.Instance.t) ->
          printfn
            "matches_ws=%b batch=%b"
            (String.equal (Path.External.to_string inst.root) ws_dir)
            (match inst.mode with
             | Batch -> true
             | Watch -> false)))));
  [%expect
    {|
    count=1
    matches_ws=true batch=true |}]
;;
