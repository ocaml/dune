let inside_emacs () =
  match Sys.getenv_opt "INSIDE_EMACS" with
  | Some _ -> true
  | None -> false
;;

let is_interactive_tty () =
  Unix.isatty Unix.stdin && Unix.isatty Unix.stdout && not (inside_emacs ())
;;

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let quit_on_disconnect = ref false in
  let plain = ref false in
  let display = ref None in
  let root = ref None in
  let build_dir = ref None in
  let trace_file = ref None in
  let specs =
    [ ( "--quit-on-disconnect"
      , Arg.Set quit_on_disconnect
      , " Quit if the connection to the server is lost." )
    ; ( "--plain"
      , Arg.Set plain
      , " Disable the interactive TUI and print plain status/diagnostics output." )
    ; ( "--display"
      , Arg.String (fun s -> display := Some s)
      , "MODE Display mode (progress, short, verbose, quiet force plain mode)." )
    ; ( "--root"
      , Arg.String (fun s -> root := Some s)
      , "DIR Use this directory as workspace root." )
    ; ( "--build-dir"
      , Arg.String (fun s -> build_dir := Some s)
      , "DIR Specified build directory (default: _build)." )
    ; ( "--trace-file"
      , Arg.String (fun s -> trace_file := Some s)
      , "FILE Observe this Dune trace file instead of <build-dir>/trace.csexp." )
    ]
  in
  let usage =
    "Usage: dune-monitor [OPTIONS]\n\n\
     Connect to a running Dune RPC server and monitor build progress, diagnostics,\n\
     running jobs, and trace events.\n"
  in
  let argv = Dune_monitor.Cli.split_eq_options Sys.argv in
  (try
     Arg.parse_argv
       argv
       specs
       (fun arg -> raise (Arg.Bad ("Unexpected argument: " ^ arg)))
       usage
   with
   | Arg.Help msg ->
     print_string msg;
     exit 0
   | Arg.Bad msg ->
     prerr_string msg;
     exit 2);
  let mode =
    match
      Dune_monitor.Cli.resolve_mode
        ~plain:!plain
        ~display:!display
        ~interactive:(is_interactive_tty ())
    with
    | Ok mode -> mode
    | Error msg ->
      Printf.eprintf "Error: %s\n%!" msg;
      exit 1
  in
  let config : Dune_monitor.Client.config =
    { mode
    ; quit_on_disconnect = !quit_on_disconnect
    ; root = !root
    ; build_dir = !build_dir
    ; trace_file = !trace_file
    }
  in
  let exit_code = Lwt_main.run (Dune_monitor.Client.run config) in
  exit exit_code
;;
