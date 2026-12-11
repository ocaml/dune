open Import

type parsed =
  { quit_on_disconnect : bool
  ; plain : bool
  ; ascii : bool
  ; list_instances : bool
  ; root : string option
  ; build_dir : string option
  ; trace_file : string option
  }

let usage =
  "Usage: dune-monitor [OPTIONS]\n\n\
   Connect to a running Dune RPC server and monitor build progress, diagnostics,\n\
   running jobs, and trace events.\n"
;;

let make_specs
      ~quit_on_disconnect
      ~plain
      ~ascii
      ~list_instances
      ~root
      ~build_dir
      ~trace_file
  =
  [ ( "--quit-on-disconnect"
    , Arg.Set quit_on_disconnect
    , " Quit if the connection to the server is lost." )
  ; ( "--plain"
    , Arg.Set plain
    , " Disable the interactive TUI and print plain status/diagnostics output." )
  ; ( "--ascii"
    , Arg.Set ascii
    , " Use ASCII decorations in the interactive TUI (default: Unicode). Paths and \
       messages are unchanged; no effect with --plain." )
  ; ( "--list"
    , Arg.Set list_instances
    , " List running Dune RPC instances discovered in the registry and exit." )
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
;;

let eq_option_flags specs =
  List.filter_map specs ~f:(fun (flag, spec, _) ->
    match spec with
    | Arg.String _ -> Some (flag, flag ^ "=")
    | _ -> None)
;;

let split_eq_options_with ~flags argv =
  let rec loop acc ~after_dd ~expect_value = function
    | [] -> List.rev acc
    | arg :: rest when after_dd ->
      loop (arg :: acc) ~after_dd:true ~expect_value:false rest
    | arg :: rest when expect_value ->
      loop (arg :: acc) ~after_dd:false ~expect_value:false rest
    | "--" :: rest -> loop ("--" :: acc) ~after_dd:true ~expect_value:false rest
    | arg :: rest when List.exists flags ~f:(fun (flag, _) -> String.equal flag arg) ->
      loop (arg :: acc) ~after_dd:false ~expect_value:true rest
    | arg :: rest ->
      let split =
        List.find_map flags ~f:(fun (flag, prefix) ->
          Option.map (String.drop_prefix arg ~prefix) ~f:(fun value -> flag, value))
      in
      (match split with
       | Some (flag, value) ->
         loop (value :: flag :: acc) ~after_dd:false ~expect_value:false rest
       | None -> loop (arg :: acc) ~after_dd:false ~expect_value:false rest)
  in
  match Array.to_list argv with
  | [] -> argv
  | prog :: args ->
    Array.of_list (prog :: loop [] ~after_dd:false ~expect_value:false args)
;;

let default_eq_flags =
  make_specs
    ~quit_on_disconnect:(ref false)
    ~plain:(ref false)
    ~ascii:(ref false)
    ~list_instances:(ref false)
    ~root:(ref None)
    ~build_dir:(ref None)
    ~trace_file:(ref None)
  |> eq_option_flags
;;

let split_eq_options argv = split_eq_options_with ~flags:default_eq_flags argv

let parse_argv argv =
  let quit_on_disconnect = ref false in
  let plain = ref false in
  let ascii = ref false in
  let list_instances = ref false in
  let root = ref None in
  let build_dir = ref None in
  let trace_file = ref None in
  let specs =
    make_specs
      ~quit_on_disconnect
      ~plain
      ~ascii
      ~list_instances
      ~root
      ~build_dir
      ~trace_file
  in
  let argv = split_eq_options_with ~flags:(eq_option_flags specs) argv in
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
      ; ascii = !ascii
      ; list_instances = !list_instances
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
