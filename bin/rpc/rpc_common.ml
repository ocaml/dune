open Import
module Client = Root.Rpc.Client
module Rpc_error = Dune_rpc.Response.Error

let no_running_server_error (lock_held_by : Global_lock.Lock_held_by.t) =
  match lock_held_by with
  | Global_lock.Lock_held_by.Unknown ->
    User_error.make [ Pp.paragraph "RPC server not running." ]
  | Pid_from_lockfile _ ->
    User_error.make
      [ Pp.paragraph "Another Dune instance is currently running. Aborting..." ]
;;

let active_server ?(lock_held_by = Global_lock.Lock_held_by.Unknown) () =
  match Dune_rpc_impl.Where.get () with
  | Some p -> Ok p
  | None -> Error (no_running_server_error lock_held_by)
;;

let active_server_exn () = active_server () |> User_error.ok_exn

(* cwong: Should we put this into [dune-rpc]? *)
let interpret_kind = function
  | Rpc_error.Invalid_request -> "Invalid_request"
  | Code_error -> "Code_error"
  | Connection_dead -> "Connection_dead"
;;

let raise_rpc_error (e : Rpc_error.t) =
  let payload =
    match e.payload with
    | None -> []
    | Some payload -> [ Pp.paragraphf "Payload: %s" (Sexp.to_string payload) ]
  in
  User_error.raise
    ([ Pp.paragraph "Server returned error: "
     ; Pp.paragraphf "%s (error kind: %s)" e.message (interpret_kind e.kind)
     ]
     @ payload)
;;

let request_exn client request arg =
  let open Fiber.O in
  let* decl =
    Client.Versioned.prepare_request client (Dune_rpc.Decl.Request.witness request)
  in
  match decl with
  | Ok decl ->
    Client.request client decl arg
    >>| (function
     | Ok response -> response
     | Error e -> raise_rpc_error e)
  | Error e -> raise (Dune_rpc.Version_error.E e)
;;

let notify_exn client notification arg =
  let open Fiber.O in
  let* res =
    Client.Versioned.prepare_notification
      client
      (Dune_rpc.Decl.Notification.witness notification)
  in
  match res with
  | Ok decl -> Client.notification client decl arg
  | Error e -> raise (Dune_rpc.Version_error.E e)
;;

let client_term builder f =
  let builder = Common.Builder.forbid_builds builder in
  let builder = Common.Builder.disable_log_file builder in
  let _common, config = Common.init builder in
  Scheduler_setup.no_build_no_rpc ~config f
;;

let wait_term =
  let doc = "Poll until server starts listening and then establish connection." in
  Arg.(value & flag & info [ "wait" ] ~doc:(Some doc))
;;

let establish_connection ?(lock_held_by = Global_lock.Lock_held_by.Unknown) () =
  match active_server ~lock_held_by () with
  | Error e -> Fiber.return (Error e)
  | Ok where -> Client.Connection.connect where
;;

let establish_connection_with_retry () =
  let open Fiber.O in
  let pause_between_retries_s = Time.Span.of_secs 0.2 in
  let rec loop () =
    establish_connection ()
    >>= function
    | Ok x -> Fiber.return x
    | Error _ ->
      let* () = Scheduler.sleep pause_between_retries_s in
      loop ()
  in
  loop ()
;;

let establish_client_session ~wait ~lock_held_by =
  let open Fiber.O in
  if wait
  then establish_connection_with_retry ()
  else establish_connection ~lock_held_by () >>| User_error.ok_exn
;;

let prepare_targets targets =
  List.map targets ~f:(fun target ->
    let sexp = Dune_lang.Dep_conf.encode target in
    Dune_lang.to_string sexp)
;;

let pform_expands_to_path (pform : Dune_lang.Pform.t) =
  match pform with
  | Var
      ( Project_root
      | Workspace_root
      | Make
      | Ocaml
      | Ocamlc
      | Ocamlopt
      | Ocaml_bin_dir
      | Ocaml_stdlib_dir
      | Dev_null ) -> true
  | Var
      ( User_var _
      | Nothing
      | First_dep
      | Deps
      | Targets
      | Target
      | Cc
      | Cxx
      | Ccomp_type
      | Cpp
      | Pa_cpp
      | Ocaml_version
      | Ext_obj
      | Ext_asm
      | Ext_lib
      | Ext_dll
      | Ext_exe
      | Ext_plugin
      | Profile
      | Context_name
      | Os_type
      | Os _
      | Architecture
      | Arch_sixtyfour
      | System
      | Model
      | Ignoring_promoted_rules
      | Input_file
      | Library_name
      | Partition
      | Impl_files
      | Intf_files
      | Test
      | Corrected_suffix
      | Inline_tests
      | Toolchain
      | Pkg _
      | Oxcaml_supported
      | Dune_warnings
      | Git_sha ) -> false
  | Macro { macro = Exe | Dep | Bin | Lib _ | Artifact _ | Melange_emit | Pkg | Ppx; _ }
    -> true
  | Macro
      { macro =
          ( Lib_available
          | Bin_available
          | File_available
          | Version
          | Read
          | Read_strings
          | Read_lines
          | Path_no_dep
          | Ocaml_config
          | Rocq_config
          | Env
          | Pkg_self )
      ; _
      } -> false
;;

let rebase_pform ~prefix (pform : Dune_lang.Pform.t) =
  match pform with
  | Macro
      ({ macro =
           ( Exe
           | Dep
           | Artifact _
           | Melange_emit
           | Read
           | Read_lines
           | Read_strings
           | File_available )
       ; payload
       } as macro_invocation) ->
    let s = Dune_lang.Pform.Payload.Args.whole payload in
    if Filename.is_relative s
    then (
      let payload = Dune_lang.Pform.Payload.of_string (prefix ^ s) in
      Dune_lang.Pform.Macro { macro_invocation with payload }, true)
    else pform, false
  | Macro
      { macro =
          ( Bin
          | Lib _
          | Lib_available
          | Bin_available
          | Version
          | Path_no_dep
          | Ocaml_config
          | Rocq_config
          | Env
          | Pkg
          | Pkg_self
          | Ppx )
      ; _
      }
  | Var _ -> pform, false
;;

let rebase_pforms ~prefix loc path =
  let parts = Dune_lang.String_with_vars.parts path in
  let changed, parts =
    List.fold_left_map parts ~init:false ~f:(fun changed -> function
      | `Text _ as part -> changed, part
      | `Pform pform ->
        let pform, pform_changed = rebase_pform ~prefix pform in
        changed || pform_changed, `Pform pform)
  in
  let path = if changed then Dune_lang.String_with_vars.make loc parts else path in
  path, parts
;;

let prepare_targets_relative_to_root (root : Workspace_root.t) targets =
  let prefix = root.reach_from_root_prefix in
  let prefix_path path =
    let loc = Dune_lang.String_with_vars.loc path in
    match Dune_lang.String_with_vars.known_prefix path with
    | Full path ->
      let path = if Filename.is_relative path then prefix ^ path else path in
      Path.relative Path.root path
      |> Path.to_string
      |> Dune_lang.String_with_vars.make_text loc
    | Partial { prefix = path_prefix; source_pform = _ } ->
      if String.is_empty prefix
      then path
      else (
        let path, parts = rebase_pforms ~prefix loc path in
        let needs_prefix =
          if not (String.is_empty path_prefix)
          then Filename.is_relative path_prefix
          else (
            match
              List.find parts ~f:(function
                | `Text "" -> false
                | `Text _ | `Pform _ -> true)
            with
            | Some (`Pform pform) -> not (pform_expands_to_path pform)
            | Some (`Text _) | None -> true)
        in
        if needs_prefix then Dune_lang.String_with_vars.add_prefix path prefix else path)
  in
  List.map targets ~f:(function
    | Dune_lang.Dep_conf.File path -> Dune_lang.Dep_conf.File (prefix_path path)
    | Alias path -> Dune_lang.Dep_conf.Alias (prefix_path path)
    | Alias_rec path -> Dune_lang.Dep_conf.Alias_rec (prefix_path path)
    | target -> target)
  |> prepare_targets
;;

let warn_ignore_arguments lock_held_by =
  User_warning.emit
    [ Pp.paragraphf
        "Your build request is being forwarded to a running Dune instance%s. Note that \
         certain command line arguments may be ignored."
        (match lock_held_by with
         | Global_lock.Lock_held_by.Unknown -> ""
         | Pid_from_lockfile pid -> sprintf " (pid: %d)" pid)
    ]
;;

let should_warn ~warn_forwarding builder =
  (not Execution_env.inside_dune)
  && warn_forwarding
  && Common.Builder.has_used_args builder
;;

let with_rpc_connected_status_line f =
  let section =
    Console.Status_line.add_section
      (Live (fun () -> Pp.verbatim "Connected to RPC server"))
  in
  Fiber.finalize_now f ~finally:(fun () -> Console.Status_line.remove_section section)
;;

let send_request ~f connection name =
  Dune_rpc_impl.Client.client
    connection
    (Dune_rpc.Initialize.Request.create ~id:(Dune_rpc.Id.make (Sexp.Atom name)))
    ~f:(fun client -> with_rpc_connected_status_line (fun () -> f client))
;;

let fire ~name ~wait ~warn_forwarding ~lock_held_by builder f =
  let open Fiber.O in
  let* connection = establish_client_session ~wait ~lock_held_by in
  if should_warn ~warn_forwarding builder then warn_ignore_arguments lock_held_by;
  send_request connection name ~f
;;

let fire_request
      ~name
      ~wait
      ?(warn_forwarding = false)
      ?(lock_held_by = Global_lock.Lock_held_by.Unknown)
      builder
      request
      arg
  =
  fire ~name ~wait ~warn_forwarding ~lock_held_by builder (fun client ->
    request_exn client request arg)
;;

let pp_progress_status : Dune_rpc.Progress.t -> _ Pp.t = function
  | Failed | Success | Waiting -> Pp.nop
  | In_progress
      { complete
      ; remaining
      ; failed
      ; running_jobs
      ; goals
      ; run
      ; started_at
      ; action_duration
      } ->
    let timing =
      match started_at with
      | None -> []
      | Some started_at ->
        [ Dune_engine.Build_loop.build_timing_status
            (match run with
             | Some run -> Dune_engine.Run_id.Watch run
             | None -> Dune_engine.Run_id.Batch)
            ~goals
            ~build_duration:
              (* The build start time loses some precision when transmitted over
               the wire, so we may end up with a build duration very slightly
               negative. Clamp it to zero. *)
              (Time.Span.max
                 Time.Span.zero
                 (Time.diff (Time.now ()) (Time.of_epoch_secs started_at)))
            ~action_duration:(Time.Span.of_secs action_duration)
        ]
    in
    Pp.concat
      ~sep:(Pp.verbatim " | ")
      (Pp.verbatim (Util.progress_status ~complete ~remaining ~failed ~running_jobs)
       :: timing)
  | Interrupted -> Pp.verbatim "Restarting current build..."
;;

let request_with_progress_exn client request arg =
  let open Fiber.O in
  Client.poll client Dune_rpc.Public.Sub.progress
  >>= function
  | Error _ -> request_exn client request arg
  | Ok poller ->
    let finished = ref false
    and progress = ref Dune_rpc.Progress.Waiting in
    let rec cancel () =
      finished := true;
      (* The connection may already be dead and the poll canceled, ignore
         errors. *)
      let+ (_ : (unit, _) result) =
        Fiber.collect_errors (fun () -> Client.Stream.cancel poller)
      in
      ()
    and update () =
      if !finished
      then Fiber.return ()
      else
        Client.Stream.next poller
        >>= function
        | None -> Fiber.return ()
        | Some p ->
          progress := p;
          Console.Status_line.refresh ();
          update ()
    in
    let section =
      Console.Status_line.add_section (Live (fun () -> pp_progress_status !progress))
    in
    Fiber.finalize_now
      (fun () ->
         Fiber.fork_and_join
           (fun () ->
              Fiber.finalize (fun () -> request_exn client request arg) ~finally:cancel)
           update
         >>| fst)
      ~finally:(fun () -> Console.Status_line.remove_section section)
;;

let fire_request_with_progress
      ~name
      ~wait
      ?(warn_forwarding = false)
      ?(lock_held_by = Global_lock.Lock_held_by.Unknown)
      ~(config : Dune_config.t)
      builder
      request
      arg
  =
  let status_line_enabled = config.display.status_line in
  fire ~name ~wait ~warn_forwarding ~lock_held_by builder (fun client ->
    if status_line_enabled
    then request_with_progress_exn client request arg
    else request_exn client request arg)
;;

let fire_notification
      ~name
      ~wait
      ?(warn_forwarding = false)
      ?(lock_held_by = Global_lock.Lock_held_by.Unknown)
      builder
      notification
      arg
  =
  fire ~name ~wait ~warn_forwarding ~lock_held_by builder (fun client ->
    notify_exn client notification arg)
;;

let print_err_warn (num_errors, num_warnings) =
  let enumeration =
    let report_one what count =
      if count = 0
      then []
      else (
        let plural = if count = 1 then "" else "s" in
        [ sprintf "%d %s%s" count what plural ])
    in
    [ report_one "error" num_errors; report_one "warning" num_warnings ]
    |> List.concat
    |> String.enumerate_and
  in
  if num_errors >= 1
  then User_error.raise [ Pp.textf "Build failed with %s." enumeration ]
  else User_warning.emit [ Pp.textf "Build completed with %s." enumeration ]
;;

let wrap_build_outcome_exn ~print_on_success build_outcome =
  match build_outcome with
  | Dune_rpc.Build_outcome_with_diagnostics.Success ->
    if print_on_success
    then Console.print [ Pp.text "Success" |> Pp.tag User_message.Style.Success ]
  | Failure errors ->
    let counts =
      List.fold_left
        errors
        ~init:(0, 0)
        ~f:(fun (errors, warnings) { Dune_rpc.Compound_user_error.main; severity; _ } ->
          match severity with
          | Error ->
            Console.print_user_message main;
            errors + 1, warnings
          | Warning ->
            User_warning.emit_message main;
            errors, warnings + 1)
    in
    (match counts with
     | 0, 0 -> raise Dune_util.Report_error.Already_reported
     | _ -> print_err_warn counts)
;;

let build_files ~config ~lock_held_by builder paths =
  let targets =
    List.map paths ~f:(fun path ->
      Dune_lang.Dep_conf.File
        (Dune_lang.String_with_vars.make_text Loc.none (Path.to_string path)))
  in
  let open Fiber.O in
  fire_request_with_progress
    ~name:"build"
    ~wait:false
    ~warn_forwarding:true
    ~lock_held_by
    ~config
    builder
    Dune_rpc.Procedures.Public.build
    (prepare_targets targets)
  >>| wrap_build_outcome_exn ~print_on_success:false
;;
