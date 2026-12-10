let inside_emacs () =
  match Sys.getenv_opt "INSIDE_EMACS" with
  | Some _ -> true
  | None -> false
;;

let is_interactive_tty () =
  Unix.isatty Unix.stdin && Unix.isatty Unix.stdout && not (inside_emacs ())
;;

let split_eq_options argv =
  let option_prefixes = [ "--display="; "--root="; "--build-dir="; "--trace-file=" ] in
  let rec loop acc after_dd = function
    | [] -> List.rev acc
    | "--" :: rest when not after_dd -> loop ("--" :: acc) true rest
    | arg :: rest when after_dd -> loop (arg :: acc) true rest
    | arg :: rest ->
      let split =
        List.find_map
          (fun prefix ->
             let plen = String.length prefix in
             if String.length arg >= plen && String.sub arg 0 plen = prefix
             then (
               let flag = String.sub prefix 0 (plen - 1) in
               let value = String.sub arg plen (String.length arg - plen) in
               Some (flag, value))
             else None)
          option_prefixes
      in
      (match split with
       | Some (flag, value) -> loop (value :: flag :: acc) false rest
       | None -> loop (arg :: acc) false rest)
  in
  match Array.to_list argv with
  | [] -> argv
  | prog :: args -> Array.of_list (prog :: loop [] false args)
;;

let () =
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
  let argv = split_eq_options Sys.argv in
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
  let requested_display =
    match !display with
    | None -> None
    | Some ("progress" | "short" | "verbose") -> Some `Plain
    | Some "quiet" -> Some `Quiet
    | Some "tui" -> Some `Tui
    | Some other ->
      Printf.eprintf "Error: invalid --display mode %S\n%!" other;
      exit 1
  in
  let mode : Dune_monitor.Client.mode =
    match !plain, requested_display with
    | _, Some `Quiet -> Plain { quiet = true }
    | true, _ -> Plain { quiet = false }
    | false, Some `Plain -> Plain { quiet = false }
    | false, Some `Tui -> Tui
    | false, None -> if is_interactive_tty () then Tui else Plain { quiet = false }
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
