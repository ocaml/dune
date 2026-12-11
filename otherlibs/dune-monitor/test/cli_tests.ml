open Stdune
module Cli = Dune_monitor.Cli
module Client = Dune_monitor.Client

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

let%expect_test "ASCII decorations are opt-in and do not select the output mode" =
  List.iter
    [ []; [ "--ascii" ]; [ "--ascii"; "--plain" ]; [ "--plain"; "--ascii" ] ]
    ~f:(fun args ->
      let parsed =
        Cli.parse_argv (Array.of_list ("dune-monitor" :: args))
        |> Result.map_error ~f:(function `Bad msg | `Help msg -> Failure msg)
        |> Result.ok_exn
      in
      printfn "ascii=%b plain=%b" parsed.ascii parsed.plain;
      List.iter [ false; true ] ~f:(fun is_tty ->
        let mode = Cli.resolve_mode ~plain:parsed.plain ~is_tty ~inside_emacs:false in
        assert (Poly.equal mode (if is_tty && not parsed.plain then Client.Tui else Plain))));
  (match Cli.parse_argv [| "dune-monitor"; "--help" |] with
   | Error (`Help help) ->
     printfn
       "help documents decorations: %b"
       (Base.String.is_substring help ~substring:"--ascii"
        && Base.String.is_substring help ~substring:"Paths and messages are unchanged")
   | _ -> failwith "expected help");
  [%expect
    {|
    ascii=false plain=false
    ascii=true plain=false
    ascii=true plain=true
    ascii=true plain=true
    help documents decorations: true |}]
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
  let root = Temp.create Dir ~prefix:"dune-monitor-ws" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir root)
    (fun () ->
       let root_s = Path.to_absolute_filename root in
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
         (Client.resolve_actual_build_dir
            ~where:where_unix
            ~workspace_root:ws
            ~fallback
            None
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

let%expect_test "workspace registry discovers alive instances and formats output" =
  let module Workspace_registry = Dune_monitor.Workspace_registry in
  let dir = Temp.create Dir ~prefix:"dune-monitor-reg" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let runtime_dir = Path.to_absolute_filename dir in
       let env = function
         | "XDG_RUNTIME_DIR" -> Some runtime_dir
         | _ -> None
       in
       printfn
         "empty: %s"
         (String.trim (Workspace_registry.format_list (Workspace_registry.discover ~env)));
       let rpc_dir = Filename.concat (Filename.concat runtime_dir "dune") "rpc" in
       Unix.mkdir (Filename.concat runtime_dir "dune") 0o755;
       Unix.mkdir rpc_dir 0o755;
       let write_entry name ~where ~root ~pid =
         let sexp =
           Csexp.List
             [ List [ Atom "where"; Conv.to_sexp Dune_rpc.Private.Where.sexp where ]
             ; List [ Atom "root"; Atom root ]
             ; List [ Atom "pid"; Atom (Int.to_string (Pid.to_int pid)) ]
             ]
         in
         Result.ok_exn
           (Io.String_path.write_file
              (Filename.concat rpc_dir name)
              (Csexp.to_string sexp))
       in
       let my_pid = Pid.me () in
       write_entry
         "b.csexp"
         ~where:(`Ip (`Host "127.0.0.1", `Port 9999))
         ~root:"/ws/proj-b"
         ~pid:my_pid;
       write_entry
         "a.csexp"
         ~where:(`Unix "/ws/proj-a/_build/.rpc/dune")
         ~root:"/ws/proj-a"
         ~pid:my_pid;
       Result.ok_exn
         (Io.String_path.write_file (Filename.concat rpc_dir "corrupt.csexp") "(broken");
       let discovered = Workspace_registry.discover ~env in
       printfn "count: %d" (List.length discovered);
       List.iter discovered ~f:(fun (inst : Workspace_registry.Instance.t) ->
         let formatted = Workspace_registry.Instance.format inst in
         let prefix = "pid=" ^ Int.to_string (Pid.to_int my_pid) in
         let rest = String.drop_prefix formatted ~prefix |> Option.value_exn in
         printfn "entry: pid=<PID>%s" rest));
  [%expect
    {|
    empty: No running Dune RPC instances found.
    count: 2
    entry: pid=<PID> root=/ws/proj-a  where=/ws/proj-a/_build/.rpc/dune
    entry: pid=<PID> root=/ws/proj-b  where=127.0.0.1:9999 |}]
;;

let%expect_test "workspace registry handles pid <= 0 and non-regular entries" =
  let module Workspace_registry = Dune_monitor.Workspace_registry in
  let dir = Temp.create Dir ~prefix:"dune-monitor-reg-bad" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () ->
       let runtime_dir = Path.to_absolute_filename dir in
       let env = function
         | "XDG_RUNTIME_DIR" -> Some runtime_dir
         | _ -> None
       in
       let rpc_dir = Filename.concat (Filename.concat runtime_dir "dune") "rpc" in
       Unix.mkdir (Filename.concat runtime_dir "dune") 0o755;
       Unix.mkdir rpc_dir 0o755;
       Unix.mkdir (Filename.concat rpc_dir "subdir") 0o755;
       if not Sys.win32 then Unix.mkfifo (Filename.concat rpc_dir "pipe.csexp") 0o600;
       let write_raw name contents =
         Result.ok_exn (Io.String_path.write_file (Filename.concat rpc_dir name) contents)
       in
       let my_pid = Pid.me () in
       let good_sexp =
         Csexp.List
           [ List
               [ Atom "where"
               ; Conv.to_sexp
                   Dune_rpc.Private.Where.sexp
                   (`Unix "/ws/good/_build/.rpc/dune")
               ]
           ; List [ Atom "root"; Atom "/ws/good" ]
           ; List [ Atom "pid"; Atom (Int.to_string (Pid.to_int my_pid)) ]
           ]
       in
       write_raw "good.csexp" (Csexp.to_string good_sexp);
       let zero_pid_sexp =
         Csexp.List
           [ List
               [ Atom "where"
               ; Conv.to_sexp
                   Dune_rpc.Private.Where.sexp
                   (`Unix "/ws/zero/_build/.rpc/dune")
               ]
           ; List [ Atom "root"; Atom "/ws/zero" ]
           ; List [ Atom "pid"; Atom "0" ]
           ]
       in
       write_raw "zero.csexp" (Csexp.to_string zero_pid_sexp);
       match Workspace_registry.discover ~env with
       | instances ->
         printfn
           "ok count=%d roots=%s"
           (List.length instances)
           (List.map instances ~f:(fun (i : Workspace_registry.Instance.t) ->
              Path.External.to_string i.root)
            |> String.concat ~sep:",")
       | exception Assert_failure _ -> printfn "raised Assert_failure");
  [%expect {| ok count=1 roots=/ws/good |}]
;;
