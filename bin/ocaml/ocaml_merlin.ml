open Import

module Selected_context = struct
  let arg =
    Arg.(
      value
      & opt (some context_name) None
      & info
          [ "context" ]
          ~docv:"CONTEXT"
          ~doc:
            (Some "Select the Dune build context that will be used to return information"))
  ;;
end

module Output_format = struct
  type t =
    [ `Text
    | `Json
    ]

  let all = [ "text", `Text; "json", `Json ]
end

module Server : sig
  val dump
    :  selected_context:Context_name.t option
    -> format:Output_format.t
    -> string
    -> unit Fiber.t

  val dump_dot_merlin : selected_context:Context_name.t option -> string -> unit Fiber.t

  (** Once started the server will wait for commands on stdin, read the
      requested merlin dot file and return its content on stdout. The server
      will halt when receiving EOF of a bad csexp. *)
  val start : selected_context:Context_name.t option -> unit -> unit Fiber.t
end = struct
  open Fiber.O

  module Merlin_conf = struct
    type t = Sexp.t

    let make_error msg = Sexp.(List [ List [ Atom "ERROR"; Atom msg ] ])

    let to_stdout (t : t) =
      Csexp.to_channel stdout t;
      flush stdout
    ;;
  end

  module Commands = struct
    type t =
      | File of string
      | Halt
      | Unknown of string

    let read_input in_channel =
      match Csexp.input_opt in_channel with
      | Ok None -> Halt
      | Ok (Some sexp) ->
        let open Sexp in
        (match sexp with
         | Atom "Halt" -> Halt
         | List [ Atom "File"; Atom path ] -> File path
         | sexp ->
           let msg = Printf.sprintf "Bad input: %s" (Sexp.to_string sexp) in
           Unknown msg)
      | Error err ->
        Format.eprintf "Bad input: %s@." err;
        Halt
    ;;
  end

  let make_relative_to_root p =
    let p = Path.to_absolute_filename p in
    let prefix = Path.(to_absolute_filename root) in
    let drop_prefix =
      if Sys.win32 || Sys.cygwin then String.Caseless.drop_prefix else String.drop_prefix
    in
    match drop_prefix ~prefix p with
    | None -> None
    | Some "" -> Some ""
    | Some rest when Path.is_dir_sep rest.[0] -> Some (String.drop rest 1)
    | Some rest ->
      (* A filesystem root already ends with a separator. *)
      Option.some_if (Path.is_dir_sep prefix.[String.length prefix - 1]) rest
  ;;

  (* Given a path [p] relative to the workspace root, [get_merlin_files_paths p]
     navigates to the [_build] directory and reaches this path from the correct
     context. Then it returns the list of available Merlin configurations for
     this directory. *)
  let get_merlin_files_paths dir =
    let merlin_path =
      Path.Build.relative_fname dir Dune_rules.Merlin_ident.merlin_folder_name
    in
    Path.build merlin_path
    |> Path.readdir_unsorted
    |> Result.value ~default:[]
    |> List.sort ~compare:Filename.compare
    |> List.map ~f:(fun f -> Path.Build.relative_fname merlin_path f |> Path.build)
  ;;

  module Merlin = Dune_rules.Merlin

  let load_merlin_file file =
    let lookup = Merlin.Processed.file file in
    let first_error = ref None in
    (* Another stanza may own the source even if its copy sorts first. *)
    let copy = ref None in
    let fallback = ref None in
    let load ~prefer_source path =
      match Merlin.Processed.load_file path with
      | Ok config ->
        (match Merlin.Processed.get config ~file:lookup with
         | Some (Copy, config) when prefer_source ->
           copy := Option.first_some !copy (Some config);
           None
         | Some (Without_extension, config) ->
           fallback := Option.first_some !fallback (Some config);
           None
         | Some ((Source | Copy), config) -> Some config
         | None -> None)
      | Error msg ->
        first_error := Option.first_some !first_error (Some msg);
        None
    in
    let seen = ref Path.Build.Set.empty in
    let rec search ~prefer_source path =
      match Path.Build.parent path with
      | None -> !copy
      | Some dir when Path.Build.Set.mem !seen dir -> !copy
      | Some dir ->
        seen := Path.Build.Set.add !seen dir;
        (match List.find_map (get_merlin_files_paths dir) ~f:(load ~prefer_source) with
         | Some _ as config -> config
         | None -> search ~prefer_source dir)
    in
    (* After exhausting the source's ancestors, the first copy is definitive. *)
    let result =
      match search ~prefer_source:true file with
      | Some _ as config -> config
      | None ->
        List.find_map
          (Merlin.Processed.copy_destinations lookup)
          ~f:(search ~prefer_source:false)
    in
    match Option.first_some result !fallback, !first_error with
    | Some config, _ -> config
    | None, Some msg -> Merlin_conf.make_error msg
    | None, None ->
      Path.Build.drop_build_context_exn file
      |> Path.Source.to_string_maybe_quoted
      |> Printf.sprintf "No config found for file %s. Try calling 'dune build'."
      |> Merlin_conf.make_error
  ;;

  (* [to_local p] makes path [p] relative to the project's root. [p] can be: -
     An absolute path - A path relative to [Path.initial_cwd] *)
  let to_local file_path =
    let error msg = Error msg in
    (* This ensure the path is absolute. If not it is prefixed with
       [Path.initial_cwd] *)
    let abs_file_path = Path.of_filename_relative_to_initial_cwd file_path in
    (* Then we make the path relative to [Path.root] (and not
       [Path.initial_cwd]) *)
    match make_relative_to_root abs_file_path with
    | Some path ->
      (try
         let path = Path.of_string path in
         (* If dune ocaml-merlin is called from within the build dir we must
            remove the build context *)
         Ok (Path.drop_optional_build_context path |> Path.local_part)
       with
       | User_error.E mess -> User_message.to_string mess |> error)
    | None ->
      Printf.sprintf
        "Path %s is not in dune workspace (%s)."
        (String.maybe_quoted file_path)
        (String.maybe_quoted @@ Path.(to_absolute_filename Path.root))
      |> error
  ;;

  let to_local ~selected_context file =
    match to_local file with
    | Error s -> Fiber.return (Error s)
    | Ok file ->
      let+ context =
        match selected_context with
        | Some _ -> Fiber.return selected_context
        | None ->
          let+ workspace = Memo.run (Workspace.workspace ()) in
          workspace.merlin_context
      in
      (match context with
       | None -> Error "no merlin context configured"
       | Some context ->
         Ok (Path.Build.append_local (Context_name.build_dir context) file))
  ;;

  let print_merlin_conf ~selected_context file =
    to_local ~selected_context file
    >>| (function
     | Error s -> Merlin_conf.make_error s
     | Ok file -> load_merlin_file file)
    >>| Merlin_conf.to_stdout
  ;;

  let dump ~selected_context ~format s =
    to_local ~selected_context s
    >>| function
    | Error mess -> Printf.eprintf "%s\n%!" mess
    | Ok path -> get_merlin_files_paths path |> Merlin.Processed.print_files format
  ;;

  let dump_dot_merlin ~selected_context s =
    to_local ~selected_context s
    >>| function
    | Error mess -> Printf.eprintf "%s\n%!" mess
    | Ok path ->
      let files = get_merlin_files_paths path in
      Merlin.Processed.print_generic_dot_merlin files
  ;;

  let start ~selected_context () =
    let open Fiber.O in
    let rec main () =
      match Commands.read_input stdin with
      | Halt -> Fiber.return ()
      | File path ->
        let* () = print_merlin_conf ~selected_context path in
        main ()
      | Unknown msg ->
        Merlin_conf.to_stdout (Merlin_conf.make_error msg);
        main ()
    in
    main ()
  ;;
end

let scheduler_config builder =
  builder
  |> Common.Builder.forbid_builds
  |> Common.Builder.disable_log_file
  |> Common.init
;;

module Dump_config = struct
  let info =
    Cmd.info
      ~doc:
        "Print the entire content of the merlin configuration for the given folder in a \
         user friendly form. This is for testing and debugging purposes only and should \
         not be considered as a stable output."
      "dump-config"
  ;;

  let term =
    let+ builder = Common.Builder.term
    (* CR-someday Alizter: document this option *)
    and+ dir = Arg.(value & pos 0 dir "" & info [] ~docv:"PATH" ~doc:None)
    and+ format =
      Arg.(
        value
        & opt (enum Output_format.all) `Text
        & info [ "format" ] ~docv:"FORMAT" ~doc:(Some "Output format (text or json)."))
    and+ selected_context = Selected_context.arg in
    let _common, config = scheduler_config builder in
    (* CR-soon rgrinberg: remove pointless args *)
    Scheduler_setup.no_build_no_rpc ~config (fun () ->
      Server.dump ~selected_context ~format dir)
  ;;

  let command = Cmd.v info term
end

let doc = "Start a merlin configuration server."

let man =
  [ `S "DESCRIPTION"
  ; `P
      {|$(b,dune ocaml-merlin) starts a server that can be queried to get
      .merlin information. It is meant to be used by Merlin itself and does not
      provide a user-friendly output.|}
  ; `Blocks Common.help_secs
  ; Common.footer
  ]
;;

let start_session_info name = Cmd.info name ~doc ~man

let start_session_term =
  let+ builder = Common.Builder.term
  and+ selected_context = Selected_context.arg in
  let _common, config = scheduler_config builder in
  (* CR-soon rgrinberg: remove pointless args *)
  Scheduler_setup.no_build_no_rpc ~config (Server.start ~selected_context)
;;

let command = Cmd.v (start_session_info "ocaml-merlin") start_session_term

module Dump_dot_merlin = struct
  let doc = "Print Merlin configuration"

  let man =
    [ `S "DESCRIPTION"
    ; `P
        {|$(b,dune ocaml dump-dot-merlin) will attempt to read previously
        generated configuration in a source folder, merge them and print
        it to the standard output in Merlin configuration syntax. The
        output of this command should always be checked and adapted to
        the project needs afterward.|}
    ; Common.footer
    ]
  ;;

  let info = Cmd.info "dump-dot-merlin" ~doc ~man

  let term =
    let+ builder = Common.Builder.term
    and+ path =
      Arg.(
        value
        & pos 0 (some string) None
        & info
            []
            ~docv:"PATH"
            ~doc:
              (Some
                 "The path to the folder of which the configuration should be printed. \
                  Defaults to the current directory."))
    and+ selected_context = Selected_context.arg in
    let _common, config = scheduler_config builder in
    (* CR-soon rgrinberg: stop taking pointless args *)
    Scheduler_setup.no_build_no_rpc ~config (fun () ->
      match path with
      | Some s -> Server.dump_dot_merlin ~selected_context s
      | None -> Server.dump_dot_merlin ~selected_context ".")
  ;;

  let command = Cmd.v info term
end

let group =
  Cmdliner.Cmd.group
    (Cmd.info "merlin" ~doc:"Command group related to merlin")
    [ Dump_config.command; Cmd.v (start_session_info "start-session") start_session_term ]
;;
