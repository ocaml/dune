open Import

let binary_name = "dune-monitor"

let find_binary () =
  let dir_of prog =
    if Stdlib.Filename.is_implicit prog
    then None
    else Some (Filename.dirname prog |> Path.of_filename_relative_to_initial_cwd)
  in
  let argv0_dir = if Array.length Sys.argv >= 1 then dir_of Sys.argv.(0) else None in
  let exe_dir = dir_of Sys.executable_name in
  let path = List.filter_opt [ argv0_dir; exe_dir ] @ Env_path.path Env.initial in
  Bin.which ~path binary_name
;;

let exec args =
  match find_binary () with
  | None ->
    User_error.raise
      [ Pp.textf "The `%s` executable could not be found." binary_name ]
      ~hints:
        [ Pp.textf
            "Install the `%s` package (for example with `opam install %s`) or ensure \
             `%s` is on your PATH."
            binary_name
            binary_name
            binary_name
        ]
  | Some prog -> Proc.restore_cwd_and_execve (Path.to_string prog) args ~env:Env.initial
;;

let is_help_or_version arg =
  String.equal arg "--help"
  || String.starts_with ~prefix:"--help=" arg
  || String.equal arg "--version"
;;

let is_monitor_prefix arg =
  (not (String.is_empty arg)) && String.starts_with ~prefix:arg "monitor"
;;

let maybe_exec () =
  if Array.length Sys.argv >= 2 && is_monitor_prefix Sys.argv.(1)
  then (
    let args =
      Array.sub Sys.argv ~pos:2 ~len:(Array.length Sys.argv - 2) |> Array.to_list
    in
    match args with
    | [ arg ] when is_help_or_version arg -> ()
    | "--" :: rest -> exec rest
    | _ -> exec args)
;;

let man =
  [ `S "DESCRIPTION"
  ; `P
      "$(b,dune monitor) launches the external $(b,dune-monitor) binary to connect to a \
       running Dune RPC server and monitor build progress, diagnostics, running jobs, \
       and trace events. All arguments are forwarded to $(b,dune-monitor); run $(b,dune \
       monitor -- --help) to see its options."
  ; `P
      "Use $(b,--ascii) for ASCII decorations in the interactive monitor instead of the \
       default Unicode decorations. Paths and messages are unchanged. This has no effect \
       on $(b,--plain) output."
  ; `P
      "Install the $(b,dune-monitor) package (for example via $(b,opam install \
       dune-monitor)) if it is not already available on your $(b,PATH)."
  ]
;;

let command =
  let info =
    let doc = "Connect to a Dune RPC server and monitor it via dune-monitor." in
    Cmd.info "monitor" ~doc ~man
  and term =
    let+ args = Arg.(value & pos_all string [] (info [] ~docv:"ARGS" ~doc:None)) in
    exec args
  in
  Cmd.v info term
;;
