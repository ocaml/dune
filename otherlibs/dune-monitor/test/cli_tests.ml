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
  show [];
  [%expect
    {|
    ["dune-monitor", "--root", "/tmp/ws", "--build-dir", ""]
    ["dune-monitor", "--trace-file", "a.csexp", "--unknown=1", "--", "--root=/x"]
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
  let root = Temp.create Dir ~prefix:"dune-monitor-ws" ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir root)
    (fun () ->
       let root_s = Path.to_absolute_filename root in
       let sub = Filename.concat root_s "a/b" in
       Unix.mkdir (Filename.concat root_s "a") 0o755;
       Unix.mkdir sub 0o755;
       let write_file path data =
         match Io.String_path.write_file path data with
         | Ok () -> ()
         | Error exn -> raise exn
       in
       write_file (Filename.concat root_s "dune-project") "(lang dune 3.0)\n";
       let found_proj = Client.find_workspace_root sub in
       printfn "found project root: %b" (String.equal found_proj root_s);
       write_file (Filename.concat (Filename.concat root_s "a") "dune-workspace") "";
       let found_ws = Client.find_workspace_root sub in
       printfn
         "dune-workspace wins over outer dune-project: %b"
         (String.equal found_ws (Filename.concat root_s "a"));
       let where_unix = `Unix "/ws/custom_build/.rpc/dune" in
       printfn
         "actual from reported abs: %s"
         (Client.resolve_actual_build_dir
            ~where:where_unix
            ~workspace_root:"/ws"
            ~fallback:"_build"
            (Some "/abs/build"));
       printfn
         "actual from unix socket suffix: %s"
         (Client.resolve_actual_build_dir
            ~where:where_unix
            ~workspace_root:"/ws"
            ~fallback:"_build"
            (Some "_build"));
       printfn
         "actual from ip + relative: %s"
         (Client.resolve_actual_build_dir
            ~where:(`Ip (`Host "127.0.0.1", `Port 1234))
            ~workspace_root:"/ws"
            ~fallback:"_build"
            (Some "_build_alt"));
       printfn
         "actual fallback when none: %s"
         (Client.resolve_actual_build_dir
            ~where:where_unix
            ~workspace_root:"/ws"
            ~fallback:"_build"
            None));
  [%expect
    {|
    found project root: true
    dune-workspace wins over outer dune-project: true
    actual from reported abs: /abs/build
    actual from unix socket suffix: /ws/custom_build
    actual from ip + relative: /ws/_build_alt
    actual fallback when none: _build |}]
;;
