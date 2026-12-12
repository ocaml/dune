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

module Output_format = struct
  type t =
    | Text
    | Json

  let all = [ "text", Text; "json", Json ]

  let term =
    let doc = Printf.sprintf "$(docv) must be %s." (Arg.doc_alts_enum all) in
    Arg.(value & opt (enum all) Text & info [ "format" ] ~docv:"FORMAT" ~doc:(Some doc))
  ;;
end

let pp_to_plain_string pp =
  let buf = Buffer.create 64 in
  let fmt = Format.formatter_of_buffer buf in
  Pp.to_fmt fmt (Pp.map_tags pp ~f:(fun _ -> ()));
  Format.pp_print_flush fmt ();
  Buffer.contents buf
;;

let json_of_option f = function
  | None -> `Null
  | Some x -> f x
;;

let json_of_pos { Lexing.pos_lnum; pos_bol; pos_cnum; pos_fname = _ } =
  Json.assoc [ "line", Json.int pos_lnum; "column", Json.int (pos_cnum - pos_bol) ]
;;

let json_of_lexbuf_loc { Dune_rpc.Loc.start; stop } =
  Json.assoc
    [ "file", Json.string start.pos_fname
    ; "start", json_of_pos start
    ; "stop", json_of_pos stop
    ]
;;

let json_of_lexbuf_loc_opt = function
  | None -> `Null
  | Some loc when Loc.is_none (Loc.of_lexbuf_loc loc) -> `Null
  | Some loc -> json_of_lexbuf_loc loc
;;

let json_of_loc_opt loc = json_of_lexbuf_loc_opt (Option.map loc ~f:Loc.to_lexbuf_loc)

let json_of_severity : Dune_rpc.Diagnostic.severity -> Json.t = function
  | Error -> Json.string "error"
  | Warning -> Json.string "warning"
;;

let json_of_diagnostic (t : Dune_rpc.Diagnostic.t) =
  let { Dune_rpc.Diagnostic.severity
      ; loc
      ; message
      ; related
      ; promotion
      ; directory
      ; id = _
      ; targets = _
      }
    =
    t
  in
  let related =
    List.map related ~f:(fun { Dune_rpc.Diagnostic.Related.loc; message } ->
      Json.assoc
        [ "loc", json_of_lexbuf_loc loc
        ; "message", Json.string (pp_to_plain_string message)
        ])
  in
  let promotion =
    List.map promotion ~f:(fun { Dune_rpc.Diagnostic.Promotion.in_build; in_source } ->
      Json.assoc [ "in_build", Json.string in_build; "in_source", Json.string in_source ])
  in
  Json.assoc
    [ "severity", json_of_option json_of_severity severity
    ; "loc", json_of_lexbuf_loc_opt loc
    ; "message", Json.string (pp_to_plain_string message)
    ; "related", Json.list related
    ; "promotion", Json.list promotion
    ; "directory", json_of_option Json.string directory
    ]
;;

let user_message_body (msg : User_message.t) =
  let { User_message.paragraphs; hints; _ } = msg in
  let paragraphs =
    match hints with
    | [] -> paragraphs
    | _ ->
      let open Pp.O in
      List.append
        paragraphs
        (List.map hints ~f:(fun hint ->
           Pp.tag User_message.Style.Hint (Pp.verbatim "Hint:") ++ Pp.space ++ hint))
  in
  List.map paragraphs ~f:Pp.box |> Pp.concat ~sep:Pp.cut |> Pp.vbox |> pp_to_plain_string
;;

let json_of_compound_user_error { Dune_rpc.Compound_user_error.main; related; severity } =
  let { User_message.loc; dir; promotion; _ } = main in
  let related =
    List.map related ~f:(fun ({ User_message.loc; _ } as rel) ->
      Json.assoc
        [ "loc", json_of_loc_opt loc; "message", Json.string (user_message_body rel) ])
  in
  let promotion =
    match promotion with
    | None -> []
    | Some { User_message.Diff_annot.in_build; in_source } ->
      [ Json.assoc
          [ "in_build", Json.string (Path.Build.to_string in_build)
          ; "in_source", Json.string (Path.Source.to_string in_source)
          ]
      ]
  in
  Json.assoc
    [ "severity", json_of_severity severity
    ; "loc", json_of_loc_opt loc
    ; "message", Json.string (user_message_body main)
    ; "related", Json.list related
    ; "promotion", Json.list promotion
    ; "directory", json_of_option Json.string dir
    ]
;;

let json_of_build_outcome = function
  | Dune_rpc.Build_outcome_with_diagnostics.Success ->
    Json.assoc [ "outcome", Json.string "success"; "diagnostics", Json.list [] ]
  | Failure errors ->
    Json.assoc
      [ "outcome", Json.string "failure"
      ; "diagnostics", Json.list (List.map errors ~f:json_of_compound_user_error)
      ]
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
    | Partial { prefix = ""; source_pform = _ } ->
      Dune_lang.String_with_vars.add_prefix path prefix
    | Partial { prefix = path_prefix; source_pform = _ } ->
      if Filename.is_relative path_prefix
      then Dune_lang.String_with_vars.add_prefix path prefix
      else path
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
      ?(warn_forwarding = true)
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
      ?(warn_forwarding = true)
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
      ?(warn_forwarding = true)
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
    ~lock_held_by
    ~config
    builder
    Dune_rpc.Procedures.Public.build
    (prepare_targets targets)
  >>| wrap_build_outcome_exn ~print_on_success:false
;;
