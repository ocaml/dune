open Import

type parsed =
  { quit_on_disconnect : bool
  ; plain : bool
  ; root : string option
  ; build_dir : string option
  ; trace_file : string option
  }

let usage =
  "Usage: dune-monitor [OPTIONS]\n\n\
   Connect to a running Dune RPC server and monitor build progress, diagnostics,\n\
   running jobs, and trace events.\n"
;;

let value_flags = [ "--root"; "--build-dir"; "--trace-file" ]

let split_eq_options argv =
  let rec loop acc = function
    | [] -> List.rev acc
    | "--" :: rest -> List.rev_append acc ("--" :: rest)
    | flag :: value :: rest when List.mem value_flags flag ~equal:String.equal ->
      loop (value :: flag :: acc) rest
    | arg :: rest ->
      (match String.lsplit2 arg ~on:'=' with
       | Some (flag, value) when List.mem value_flags flag ~equal:String.equal ->
         loop (value :: flag :: acc) rest
       | _ -> loop (arg :: acc) rest)
  in
  match Array.to_list argv with
  | [] -> argv
  | prog :: args -> Array.of_list (prog :: loop [] args)
;;

let version () =
  let module B = Build_info.V1 in
  let to_string = function
    | None -> "n/a"
    | Some version -> B.Version.to_string version
  in
  let dune_rpc =
    B.Statically_linked_libraries.to_list ()
    |> List.find ~f:(fun lib ->
      String.equal (B.Statically_linked_library.name lib) "dune-rpc")
    |> Option.bind ~f:B.Statically_linked_library.version
  in
  Printf.sprintf "%s (dune-rpc %s)" (to_string (B.version ())) (to_string dune_rpc)
;;

let parse_argv argv =
  let quit_on_disconnect = ref false in
  let plain = ref false in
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
    ; ( "--root"
      , Arg.String (fun s -> root := Some s)
      , "DIR Use this directory as workspace root." )
    ; ( "--build-dir"
      , Arg.String (fun s -> build_dir := Some s)
      , "DIR Specified build directory (default: _build)." )
    ; ( "--trace-file"
      , Arg.String (fun s -> trace_file := Some s)
      , "FILE Observe this Dune trace file instead of <build-dir>/trace.csexp." )
    ; ( "--version"
      , Arg.Unit (fun () -> raise (Arg.Help (version () ^ "\n")))
      , " Show version information." )
    ]
  in
  let argv = split_eq_options argv in
  try
    Arg.parse_argv
      ~current:(ref 0)
      argv
      specs
      (fun arg -> raise (Arg.Bad ("Unexpected argument: " ^ arg)))
      usage;
    Ok
      { quit_on_disconnect = !quit_on_disconnect
      ; plain = !plain
      ; root = !root
      ; build_dir = !build_dir
      ; trace_file = !trace_file
      }
  with
  | Arg.Help msg -> Error (`Help msg)
  | Arg.Bad msg -> Error (`Bad msg)
;;

let resolve_mode ~plain ~is_tty ~inside_emacs =
  if (not plain) && is_tty && not inside_emacs then Client.Tui else Client.Plain
;;
