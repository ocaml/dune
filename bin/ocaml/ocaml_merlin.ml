open Import

module Selected_context = struct
  let arg =
    let ctx_name_conv =
      let parse ctx_name =
        match Context_name.of_string_opt ctx_name with
        | None -> Error (`Msg (Printf.sprintf "Invalid context name %S" ctx_name))
        | Some ctx_name -> Ok ctx_name
      in
      let print ppf t = Stdlib.Format.fprintf ppf "%s" (Context_name.to_string t) in
      Arg.conv ~docv:"context" (parse, print)
    in
    Arg.(
      value
      & opt ctx_name_conv Context_name.default
      & info
          [ "context" ]
          ~docv:"CONTEXT"
          ~doc:
            (Some "Select the Dune build context that will be used to return information"))
  ;;
end

module Merlin = Dune_rules.Merlin

module Output_format = struct
  type t =
    [ `Text
    | `Json
    ]

  let all = [ "text", `Text; "json", `Json ]
end

module Server : sig
  val dump
    :  selected_context:Context_name.t
    -> format:Output_format.t
    -> string
    -> unit Fiber.t

  val dump_dot_merlin : selected_context:Context_name.t -> string -> unit Fiber.t

  (** Once started the server will wait for commands on stdin, read the
      requested merlin dot file and return its content on stdout. The server
      will halt when receiving EOF of a bad csexp. *)
  val start : selected_context:Context_name.t -> unit -> unit Fiber.t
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

  (* [make_relative_to_root p] will check that [Path.root] is a prefix of the
     absolute path [p] and remove it if that is the case. Under Windows and
     Cygwin environment both paths are lowarcased before the comparison *)
  let make_relative_to_root p =
    let p = Path.to_absolute_filename p in
    let prefix = Path.(to_absolute_filename root) in
    (if Sys.win32 || Sys.cygwin then String.Caseless.drop_prefix else String.drop_prefix)
      ~prefix
      p
    (* After dropping the prefix we need to remove the leading path separator *)
    |> Option.map ~f:(fun s -> String.drop s 1)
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
  module Merlin_db = Dune_rules.Merlin_db

  module Db_reader = struct
    type state =
      { dev : int
      ; ino : int
      ; ro : Merlin_db.ro
      ; mutable cached_txnid : int
      ; dir_cache : (Merlin.Processed.t list, string) result String.Table.t
      }

    let current : state option ref = ref None

    let close () =
      match !current with
      | None -> ()
      | Some { ro; _ } ->
        current := None;
        Merlin_db.close_ro ro
    ;;

    let exists () =
      let data_file = Path.relative (Merlin_db.default_dir ()) "data.mdb" in
      Fpath.exists (Path.to_string data_file)
    ;;

    let get () =
      let dir = Merlin_db.default_dir () in
      let data_file = Path.relative dir "data.mdb" in
      match Unix.stat (Path.to_string data_file) with
      | exception Unix.Unix_error _ ->
        close ();
        Ok None
      | { Unix.st_dev = dev; st_ino = ino; _ } ->
        (match !current with
         | Some ({ dev = d; ino = i; _ } as st) when Int.equal dev d && Int.equal ino i ->
           Ok (Some st)
         | Some _ | None ->
           close ();
           (match Merlin_db.open_ro ~dir with
            | Ok (Some ro) ->
              let st =
                { dev; ino; ro; cached_txnid = -1; dir_cache = String.Table.create 32 }
              in
              current := Some st;
              Ok (Some st)
            | Ok None -> Ok None
            | Error _ as err -> err))
    ;;

    let read_dir st ~ctx ~dir =
      let txnid = Merlin_db.last_txnid st.ro in
      if not (Int.equal txnid st.cached_txnid)
      then (
        st.cached_txnid <- txnid;
        String.Table.clear st.dir_cache);
      let cache_key = Context_name.to_string ctx ^ "\000" ^ Path.Source.to_string dir in
      String.Table.find_or_add st.dir_cache cache_key ~f:(fun _ ->
        match Merlin_db.read_dir st.ro ~ctx ~dir with
        | Error _ as err -> err
        | Ok entries ->
          Ok
            (List.map entries ~f:(fun (_, resolved) ->
               Merlin.Processed.of_db_entry resolved)))
    ;;
  end

  let uses_merlin_db_cache : bool String.Table.t = String.Table.create 32

  let uses_merlin_db src_dir =
    if not (Db_reader.exists ())
    then (
      Db_reader.close ();
      Fiber.return false)
    else (
      let key = Path.Source.to_string src_dir in
      match String.Table.find uses_merlin_db_cache key with
      | Some b -> Fiber.return b
      | None ->
        let+ b =
          Memo.run
            (let open Memo.O in
             let+ dir = Source_tree.nearest_dir src_dir in
             Source_tree.Dir.project dir |> Dune_project.merlin_db)
        in
        String.Table.set uses_merlin_db_cache key b;
        b)
  ;;

  let no_config_error file =
    Path.Build.drop_build_context_exn file
    |> Path.Source.to_string_maybe_quoted
    |> Printf.sprintf "No config found for file %s. Try calling 'dune build'."
    |> Merlin_conf.make_error
  ;;

  let load_merlin_file file =
    (* We search for an appropriate merlin configuration in the current
       directory and its parents *)
    let rec find_closest path first_error = function
      | [] ->
        (match Path.Build.parent path with
         | Some parent -> find_closest parent first_error (get_merlin_files_paths parent)
         | None -> Error first_error)
      | file_path :: files ->
        (* FIXME we are racing against the build system writing these
           files here *)
        (match Merlin.Processed.load_file file_path with
         | Error msg -> find_closest path (Option.first_some first_error (Some msg)) files
         | Ok config ->
           (match Merlin.Processed.get config ~file with
            | Some config -> Ok config
            | None -> find_closest path first_error files))
    in
    let path = Path.Build.parent_exn file in
    match find_closest path None (get_merlin_files_paths path) with
    | Ok config -> config
    | Error (Some msg) -> Merlin_conf.make_error msg
    | Error None -> no_config_error file
  ;;

  let load_merlin_from_db ~ctx file =
    match Db_reader.get () with
    | Error msg -> Merlin_conf.make_error msg
    | Ok None -> no_config_error file
    | Ok (Some st) ->
      let rec find_closest dir first_error =
        match Db_reader.read_dir st ~ctx ~dir with
        | Error msg ->
          let first_error = Option.first_some first_error (Some msg) in
          (match Path.Source.parent dir with
           | Some parent -> find_closest parent first_error
           | None -> Error first_error)
        | Ok configs ->
          let rec check_entries = function
            | [] ->
              (match Path.Source.parent dir with
               | Some parent -> find_closest parent first_error
               | None -> Error first_error)
            | config :: rest ->
              (match Merlin.Processed.get config ~file with
               | Some sexp -> Ok sexp
               | None -> check_entries rest)
          in
          check_entries configs
      in
      let start_dir = Path.Build.parent_exn file |> Path.Build.drop_build_context_exn in
      (match find_closest start_dir None with
       | Ok config -> config
       | Error (Some msg) -> Merlin_conf.make_error msg
       | Error None -> no_config_error file)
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
      let src_path = Path.Source.of_local file in
      (match Dune_engine.Context_name.is_default selected_context with
       | false ->
         Fiber.return
           (Ok
              ( selected_context
              , src_path
              , Path.Build.append_local (Context_name.build_dir selected_context) file ))
       | true ->
         let+ workspace = Memo.run (Workspace.workspace ()) in
         (match workspace.merlin_context with
          | None -> Error "no merlin context configured"
          | Some context ->
            Ok
              ( context
              , src_path
              , Path.Build.append_local (Context_name.build_dir context) file )))
  ;;

  let print_merlin_conf ~selected_context file =
    let* res = to_local ~selected_context file in
    let* conf =
      match res with
      | Error s -> Fiber.return (Merlin_conf.make_error s)
      | Ok (ctx, src_path, file) ->
        let src_dir =
          Path.Source.parent src_path |> Option.value ~default:Path.Source.root
        in
        let+ use_db = uses_merlin_db src_dir in
        if use_db then load_merlin_from_db ~ctx file else load_merlin_file file
    in
    Merlin_conf.to_stdout conf;
    Fiber.return ()
  ;;

  let dump_from_db ~ctx ~dir ~print =
    Fun.protect ~finally:Db_reader.close (fun () ->
      match Db_reader.get () with
      | Error msg -> Printf.eprintf "%s\n" msg
      | Ok None -> print []
      | Ok (Some st) ->
        (match Db_reader.read_dir st ~ctx ~dir with
         | Error msg -> Printf.eprintf "%s\n" msg
         | Ok configs -> List.map configs ~f:(fun c -> Ok c) |> print))
  ;;

  let dump ~selected_context ~format s =
    let* res = to_local ~selected_context s in
    match res with
    | Error mess ->
      Printf.eprintf "%s\n%!" mess;
      Fiber.return ()
    | Ok (ctx, src_dir, path) ->
      let+ use_db = uses_merlin_db src_dir in
      if use_db
      then dump_from_db ~ctx ~dir:src_dir ~print:(Merlin.Processed.print_configs format)
      else get_merlin_files_paths path |> Merlin.Processed.print_files format
  ;;

  let dump_dot_merlin ~selected_context s =
    let* res = to_local ~selected_context s in
    match res with
    | Error mess ->
      Printf.eprintf "%s\n%!" mess;
      Fiber.return ()
    | Ok (ctx, src_dir, path) ->
      let+ use_db = uses_merlin_db src_dir in
      if use_db
      then
        dump_from_db
          ~ctx
          ~dir:src_dir
          ~print:Merlin.Processed.print_generic_dot_merlin_configs
      else (
        let files = get_merlin_files_paths path in
        Merlin.Processed.print_generic_dot_merlin files)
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
    Fiber.finalize main ~finally:(fun () ->
      Db_reader.close ();
      Fiber.return ())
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
