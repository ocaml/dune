let inside_emacs () = Option.is_some (Sys.getenv_opt "INSIDE_EMACS")
let is_tty () = Unix.isatty Unix.stdin && Unix.isatty Unix.stdout

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let parsed =
    match Dune_monitor.Cli.parse_argv Sys.argv with
    | Ok parsed -> parsed
    | Error (`Help msg) ->
      print_string msg;
      exit 0
    | Error (`Bad msg) ->
      prerr_string msg;
      exit 2
  in
  if parsed.list_instances
  then (
    let instances = Dune_monitor.Workspace_registry.discover ~env:Sys.getenv_opt in
    print_string (Dune_monitor.Workspace_registry.format_list instances);
    exit 0);
  let mode =
    Dune_monitor.Cli.resolve_mode
      ~plain:parsed.plain
      ~is_tty:(is_tty ())
      ~inside_emacs:(inside_emacs ())
  in
  let config : Dune_monitor.Client.config =
    { mode
    ; ascii = parsed.ascii
    ; quit_on_disconnect = parsed.quit_on_disconnect
    ; root = parsed.root
    ; build_dir = parsed.build_dir
    ; trace_file = parsed.trace_file
    }
  in
  let exit_code = Lwt_main.run (Dune_monitor.Client.run config) in
  exit exit_code
;;
