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
  show [ "dune-monitor"; "--display=progress"; "--root=/tmp/ws"; "--build-dir=" ];
  show [ "dune-monitor"; "--trace-file=a.csexp"; "--unknown=1"; "--"; "--display=tui" ];
  show [];
  [%expect
    {|
    ["dune-monitor", "--display", "progress", "--root", "/tmp/ws", "--build-dir", ""]
    ["dune-monitor", "--trace-file", "a.csexp", "--unknown=1", "--", "--display=tui"]
    [] |}]
;;

let%expect_test "resolve_mode precedence across plain, display, and interactive" =
  let show_mode = function
    | Ok Client.Tui -> "Tui"
    | Ok (Client.Plain { quiet = true }) -> "Plain(quiet)"
    | Ok (Client.Plain { quiet = false }) -> "Plain"
    | Error msg -> "Error(" ^ msg ^ ")"
  in
  let cases =
    [ false, None, true
    ; false, None, false
    ; true, None, true
    ; false, Some "tui", false
    ; true, Some "tui", true
    ; false, Some "progress", true
    ; false, Some "short", true
    ; false, Some "verbose", true
    ; false, Some "quiet", true
    ; true, Some "quiet", true
    ; false, Some "bogus", true
    ]
  in
  List.iter cases ~f:(fun (plain, display, interactive) ->
    printfn
      "plain=%b display=%s interactive=%b -> %s"
      plain
      (Option.value display ~default:"none")
      interactive
      (show_mode (Cli.resolve_mode ~plain ~display ~interactive)));
  [%expect
    {|
    plain=false display=none interactive=true -> Tui
    plain=false display=none interactive=false -> Plain
    plain=true display=none interactive=true -> Plain
    plain=false display=tui interactive=false -> Tui
    plain=true display=tui interactive=true -> Plain
    plain=false display=progress interactive=true -> Plain
    plain=false display=short interactive=true -> Plain
    plain=false display=verbose interactive=true -> Plain
    plain=false display=quiet interactive=true -> Plain(quiet)
    plain=true display=quiet interactive=true -> Plain(quiet)
    plain=false display=bogus interactive=true -> Error(invalid --display mode "bogus") |}]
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
