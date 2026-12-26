open Import
open Fiber.O
open Stdune.Action_types
module Remote = Dune_rpc.Remote_action

type stamp_file =
  [ `None
  | `Empty of Path.Build.t
  | `Capture_stdout of Path.Build.t
  ]

type output_target =
  | Capture
  | Ignore
  | File of
      { path : Path.Build.t
      ; executable : bool
      }

type stderr_target =
  | Same_as_stdout
  | Output of output_target

type t =
  { working_dir : Path.Build.t
  ; head_target : Path.Build.t
  ; run_id : Run_id.t
  ; job_slots : int
  ; request : Remote.Request.Exec_rule.t
  ; exit_codes : int Predicate.t
  ; stamp_file : stamp_file
  }

let bash_opt = lazy (Bin.which ~path:(Env_path.path Env.initial) "bash")

let sh_opt =
  lazy
    (match Env_path.system_shell_exn ~needed_to:"interpret (system ...) actions" with
     | prog, arg -> Some (prog, arg)
     | exception User_error.E _ -> None)
;;

let sandbox_allowed ~sandbox_config =
  List.exists [ Sandbox_mode.Symlink; Hardlink; Copy ] ~f:(fun mode ->
    Sandbox_mode.Set.mem sandbox_config (Some mode))
;;

let build_path_rel (p : Path.Build.t) =
  if Path.Build.is_root p then "" else Path.Local.to_string (Path.Build.local p)
;;

let host_ephemeral_vars =
  [ "DUNE_ACTION_TRACE_DIR"; "DUNE_PROJECT_ROOT"; "TMPDIR" ]
  |> List.map ~f:Env.Var.of_string
;;

let rec is_covered paths path =
  Path.Set.mem paths path
  ||
  match Path.parent path with
  | None -> false
  | Some parent -> is_covered paths parent
;;

let collect_staged_input_files
      ({ Dep.Facts.For_sandboxing.staged; dirs = _; unstaged = _ } :
        Dep.Facts.For_sandboxing.t)
  =
  let rec loop acc = function
    | [] -> Some (List.rev acc)
    | path :: rest ->
      (match Path.as_in_build_dir path with
       | None -> if Path.is_in_source_tree path then None else loop acc rest
       | Some p ->
         (match Path.parent path with
          | Some parent when is_covered staged parent -> loop acc rest
          | None | Some _ -> loop (build_path_rel p :: acc) rest))
  in
  loop [] (Path.Set.to_list staged)
;;

let try_extract
      ~env
      ~rule_digest
      ~run_id
      ~always_rerun
      ~(targets : Targets.Validated.t)
      ~skip_targets
      ~stamp_file
      ~job_slots
      ~inputs
      ~action
  =
  let open Option.O in
  let { Targets.Validated.root = targets_root; files; dirs } = targets in
  let env =
    List.fold_left host_ephemeral_vars ~init:env ~f:(fun env var -> Env.remove env ~var)
    |> Env.add ~var:(Env.Var.of_string "DUNE_JOB_SLOTS") ~value:(Int.to_string job_slots)
  in
  let rec extract
            ~extra_dirs
            ~written_inlines
            ~copied_sources
            ~working_dir
            ~env
            ~stdout_to
            ~stderr_to
            ~exit_codes
            (action : Action.t)
    =
    match action with
    | Chdir (dir, t) ->
      let extra_dirs = Path.Build.Set.add extra_dirs dir in
      extract
        ~extra_dirs
        ~written_inlines
        ~copied_sources
        ~working_dir:(Some dir)
        ~env
        ~stdout_to
        ~stderr_to
        ~exit_codes
        t
    | Setenv (var, value, t) ->
      let env = Env.add env ~var ~value in
      extract
        ~extra_dirs
        ~written_inlines
        ~copied_sources
        ~working_dir
        ~env
        ~stdout_to
        ~stderr_to
        ~exit_codes
        t
    | With_accepted_exit_codes (pred, t) ->
      let exit_codes =
        Predicate.create
          (Predicate_lang.test pred ~test:Int.equal ~standard:(Predicate_lang.element 0))
      in
      extract
        ~extra_dirs
        ~written_inlines
        ~copied_sources
        ~working_dir
        ~env
        ~stdout_to
        ~stderr_to
        ~exit_codes
        t
    | Ignore (outputs, t) ->
      (* Do not overwrite an outer Redirect_out (File/Same_as_stdout), since
         locally Redirect_out still creates/truncates the file and routes the
         other stream when Redirect_out (Outputs, ...) is used. *)
      let* stdout_to, stderr_to =
        match outputs with
        | Stdout ->
          (match stdout_to, stderr_to with
           | (Capture | Ignore), Output _ -> Some (Ignore, stderr_to)
           | _ -> None)
        | Stderr ->
          (match stderr_to with
           | Output (Capture | Ignore) -> Some (stdout_to, Output Ignore)
           | Output (File _) | Same_as_stdout -> None)
        | Outputs ->
          (match stdout_to, stderr_to with
           | (Capture | Ignore), Output (Capture | Ignore) -> Some (Ignore, Output Ignore)
           | _ -> None)
      in
      extract
        ~extra_dirs
        ~written_inlines
        ~copied_sources
        ~working_dir
        ~env
        ~stdout_to
        ~stderr_to
        ~exit_codes
        t
    | Redirect_out (outputs, fn, perm, t) ->
      let executable =
        match perm with
        | File_perm.Normal -> false
        | Executable -> true
      in
      let file = File { path = fn; executable } in
      let* stdout_to, stderr_to =
        match outputs with
        | Stdout ->
          (match stdout_to, stderr_to with
           | Capture, Output (File { path; _ }) when Path.Build.equal path fn -> None
           | Capture, _ -> Some (file, stderr_to)
           | Ignore, _ | File _, _ -> None)
        | Stderr ->
          (match stdout_to, stderr_to with
           | File { path; _ }, Output Capture when Path.Build.equal path fn -> None
           | _, Output Capture -> Some (stdout_to, Output file)
           | _, (Output (Ignore | File _) | Same_as_stdout) -> None)
        | Outputs ->
          (match stdout_to, stderr_to with
           | Capture, Output Capture -> Some (file, Same_as_stdout)
           | _ -> None)
      in
      extract
        ~extra_dirs
        ~written_inlines
        ~copied_sources
        ~working_dir
        ~env
        ~stdout_to
        ~stderr_to
        ~exit_codes
        t
    | Progn ts ->
      let rec split ~extra_dirs ~written_inlines ~copied_sources = function
        | [] -> None
        | [ last ] ->
          extract
            ~extra_dirs
            ~written_inlines
            ~copied_sources
            ~working_dir
            ~env
            ~stdout_to
            ~stderr_to
            ~exit_codes
            last
        | Action.Mkdir dir :: xs ->
          let extra_dirs = Path.Build.Set.add extra_dirs dir in
          split ~extra_dirs ~written_inlines ~copied_sources xs
        | Action.Write_file (dst, perm, content) :: xs ->
          let executable =
            match perm with
            | File_perm.Normal -> false
            | Executable -> true
          in
          let written_inlines =
            Path.Build.Map.set written_inlines dst (content, executable)
          in
          let copied_sources = Path.Build.Map.remove copied_sources dst in
          split ~extra_dirs ~written_inlines ~copied_sources xs
        | Action.Copy (src, dst) :: xs ->
          let src_build = Path.as_in_build_dir src in
          let written_inlines, copied_sources =
            match Option.bind src_build ~f:(Path.Build.Map.find written_inlines) with
            | Some (content, executable) ->
              ( Path.Build.Map.set written_inlines dst (content, executable)
              , Path.Build.Map.remove copied_sources dst )
            | None ->
              let source =
                match Option.bind src_build ~f:(Path.Build.Map.find copied_sources) with
                | Some host_src -> host_src
                | None -> Path.to_absolute_filename src
              in
              ( Path.Build.Map.remove written_inlines dst
              , Path.Build.Map.set copied_sources dst source )
          in
          split ~extra_dirs ~written_inlines ~copied_sources xs
        | _ -> None
      in
      split ~extra_dirs ~written_inlines ~copied_sources ts
    (* [can_run_in_action_runner = false] marks trusted toolchain actions
       (such as ocamlc/ocamlopt/ocamldep) that bypass local bwrap isolation,
       not rules incompatible with remote execution. *)
    | Run { prog = Ok prog; args; can_run_in_action_runner = _ } ->
      Some
        ( extra_dirs
        , written_inlines
        , copied_sources
        , working_dir
        , env
        , stdout_to
        , stderr_to
        , exit_codes
        , prog
        , Appendable_list.to_list args )
    | Bash { script; can_run_in_action_runner = _ } ->
      let* bash = Lazy.force bash_opt in
      Some
        ( extra_dirs
        , written_inlines
        , copied_sources
        , working_dir
        , env
        , stdout_to
        , stderr_to
        , exit_codes
        , bash
        , [ "-e"; "-u"; "-o"; "pipefail"; "-c"; script ] )
    | System command ->
      let* sh, arg = Lazy.force sh_opt in
      Some
        ( extra_dirs
        , written_inlines
        , copied_sources
        , working_dir
        , env
        , stdout_to
        , stderr_to
        , exit_codes
        , sh
        , [ arg; command ] )
    | Run { prog = Error _; _ }
    | Redirect_out_atomic _
    | Setenv_path _
    | Redirect_in _
    | If_file_exists _
    | Concurrent _
    | Echo _
    | Cat _
    | Copy _
    | Symlink _
    | Hardlink _
    | Write_file _
    | Rename _
    | Remove_tree _
    | Mkdir _
    | Pipe _
    | Diff _
    | Extension _ -> None
  in
  let* ( extra_dirs
       , written_inlines
       , copied_sources
       , working_dir
       , env
       , stdout_to
       , stderr_to
       , exit_codes
       , prog
       , args )
    =
    extract
      ~extra_dirs:Path.Build.Set.empty
      ~written_inlines:Path.Build.Map.empty
      ~copied_sources:Path.Build.Map.empty
      ~working_dir:None
      ~env
      ~stdout_to:Capture
      ~stderr_to:(Output Capture)
      ~exit_codes:(Predicate.create (Int.equal 0))
      action
  in
  (* Locally, an action with no [Chdir] runs in the workspace root (outside
     _build), which has no equivalent in the virtual input root. Fall back to
     local. *)
  let* working_dir = working_dir in
  let stdout_file =
    match stdout_to with
    | File { path; _ } -> Some path
    | Capture | Ignore -> None
  in
  let stderr_file =
    match stderr_to with
    | Output (File { path; _ }) -> Some path
    | Output (Capture | Ignore) | Same_as_stdout -> None
  in
  let redirect_files = List.filter_opt [ stdout_file; stderr_file ] in
  (* Fall back to local if any redirected file is not a declared file target
     (including files inside a declared directory target), so remote execution
     never writes undeclared files into _build or collides with directory
     target downloads. *)
  let is_declared_file_target fn =
    match Path.Build.parent fn with
    | Some parent when Path.Build.equal parent targets_root ->
      Filename.Set.mem files (Path.Build.basename fn)
    | _ -> false
  in
  if not (List.for_all redirect_files ~f:is_declared_file_target)
  then None
  else
    let* input_files = collect_staged_input_files inputs in
    let input_dirs =
      Path.Build.Set.union inputs.dirs extra_dirs
      |> fun s ->
      Path.Build.Set.add s targets_root
      |> fun s ->
      Path.Build.Set.add s working_dir
      |> Path.Build.Set.fold ~init:[] ~f:(fun dir acc -> build_path_rel dir :: acc)
      |> List.rev
    in
    let input_copies =
      Path.Build.Map.foldi copied_sources ~init:[] ~f:(fun dst source acc ->
        (build_path_rel dst, source) :: acc)
      |> List.rev
    in
    let input_inlines =
      Path.Build.Map.foldi
        written_inlines
        ~init:[]
        ~f:(fun dst (content, executable) acc ->
          { Remote.Inline_file.path = build_path_rel dst; content; executable } :: acc)
      |> List.rev
    in
    let working_dir_rel = build_path_rel working_dir in
    let prog_str =
      match Path.as_in_build_dir prog with
      | Some p -> build_path_rel p
      | None -> Path.to_absolute_filename prog
    in
    let is_redirected target =
      Option.equal Path.Build.equal stdout_file (Some target)
      || Option.equal Path.Build.equal stderr_file (Some target)
    in
    let root_in_working_dir = Path.Build.is_descendant targets_root ~of_:working_dir in
    let collect_targets set =
      let rec loop acc = function
        | [] -> Some (List.rev acc)
        | name :: rest ->
          let target = Path.Build.relative targets_root (Filename.to_string name) in
          if Path.Build.Set.mem skip_targets target || is_redirected target
          then loop acc rest
          else if root_in_working_dir || Path.Build.is_descendant target ~of_:working_dir
          then loop (build_path_rel target :: acc) rest
          else None
      in
      loop [] (Filename.Set.to_list set)
    in
    let* output_files = collect_targets files in
    let* output_directories = collect_targets dirs in
    let convert_output = function
      | Capture -> Remote.Output_target.Capture
      | Ignore -> Ignore
      | File { path; executable } -> File { path = build_path_rel path; executable }
    in
    let stdout_to = convert_output stdout_to in
    let stderr_to =
      match stderr_to with
      | Same_as_stdout -> Remote.Stderr_target.Same_as_stdout
      | Output o -> Output (convert_output o)
    in
    let env_list =
      Env.to_list env
      |> List.rev_map ~f:(fun (var, value) -> Env.Var.to_string var, value)
      |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    in
    let request =
      { Remote.Request.Exec_rule.run_id = Run_id.to_int run_id
      ; rule_digest = Digest.to_string rule_digest
      ; output_root = Path.to_absolute_filename (Path.build Path.Build.root)
      ; working_dir = working_dir_rel
      ; prog = prog_str
      ; args
      ; env = env_list
      ; input_files
      ; input_dirs
      ; input_copies
      ; input_inlines
      ; stdout_to
      ; stderr_to
      ; output_files
      ; output_directories
      ; do_not_cache = always_rerun
      ; skip_cache_lookup = always_rerun
      }
    in
    Some
      { working_dir
      ; head_target = Targets.Validated.head targets
      ; run_id
      ; job_slots
      ; request
      ; exit_codes
      ; stamp_file
      }
;;

let parse_ansi_pp s =
  Pp.map_tags (Ansi_color.parse s) ~f:(fun styles ->
    User_message.Style.Ansi_styles styles)
;;

let check_must_be_empty ~loc ~policy ~limit ~stream_name content =
  match (policy : Action_output_on_success.t) with
  | Must_be_empty when not (String.is_empty content) ->
    User_error.raise
      ~loc
      [ Pp.textf "Action produced unexpected output on %s." stream_name
      ; parse_ansi_pp (Process.truncate_output (`String content) ~n:limit)
      ]
  | Must_be_empty | Swallow | Print -> ()
;;

let print_stream ~policy ~limit content =
  match (policy : Action_output_on_success.t) with
  | Print when not (String.is_empty content) ->
    Console.print [ parse_ansi_pp (Process.truncate_output (`String content) ~n:limit) ]
  | Print | Swallow | Must_be_empty -> ()
;;

let exec action_runner t ~cancellation ~loc ~execution_parameters =
  let { working_dir; head_target; run_id; job_slots; request; exit_codes; stamp_file } =
    t
  in
  let working_dir_path = Path.build working_dir in
  let { Remote.Request.Exec_rule.rule_digest; prog; args; stdout_to; stderr_to; _ } =
    request
  in
  let has_stdout_redirect =
    match stdout_to with
    | Remote.Output_target.File _ | Ignore -> true
    | Capture -> false
  in
  let has_stderr_redirect =
    match stderr_to with
    | Remote.Stderr_target.Output (File _ | Ignore) | Same_as_stdout -> true
    | Output Capture -> false
  in
  let runner_name = Action_runner.name action_runner in
  Scheduler.with_job_slot ~cancellation ~job_slots (fun () ->
    let start = Time.now () in
    let job_id = Running_jobs.Id.gen () in
    let description = Path.Build.to_string_maybe_quoted head_target |> Pp.verbatim in
    let* () =
      Running_jobs.start
        job_id
        (Action_runner.pid action_runner)
        ~description
        ~started_at:start
        ~stdout_file:None
        ~stderr_file:None
    in
    let+ outcome =
      Fiber.finalize
        ~finally:(fun () -> Running_jobs.stop job_id)
        (fun () -> Action_runner.exec_rule action_runner ~run_id ~cancellation request)
    in
    let dur = Time.diff (Time.now ()) start in
    let emit_trace ~exit_code ~cached ~extra_args =
      Dune_trace.emit ~buffered:true Action (fun () ->
        Dune_trace.Event.Action.Runner.remote_rule
          ~name:runner_name
          ~prog
          ~args
          ~exit_code
          ~cached
          ~start
          ~dur
          ~extra_args:(("digest", rule_digest) :: extra_args))
    in
    let stdout_limit = Execution_parameters.action_stdout_limit execution_parameters in
    let stderr_limit = Execution_parameters.action_stderr_limit execution_parameters in
    match outcome with
    | Failed msg ->
      emit_trace ~exit_code:None ~cached:false ~extra_args:[ "outcome", "failed" ];
      User_error.raise
        ~loc
        [ Pp.text "Remote action runner failed to execute action."; Pp.text msg ]
    | Timed_out { stdout; stderr } ->
      Metrics.Build.add_process_times
        ~elapsed_time:dur
        ~user_cpu_time:None
        ~system_cpu_time:None;
      emit_trace ~exit_code:None ~cached:false ~extra_args:[ "outcome", "timed_out" ];
      let stdout = Process.truncate_output (`String stdout) ~n:stdout_limit in
      let stderr = Process.truncate_output (`String stderr) ~n:stderr_limit in
      let details =
        (if String.is_empty stdout then [] else [ parse_ansi_pp stdout ])
        @ if String.is_empty stderr then [] else [ parse_ansi_pp stderr ]
      in
      User_error.raise ~loc (Pp.text "Remote action timed out." :: details)
    | Completed { exit_code; stdout; stderr; cached; trace_args } ->
      Metrics.Build.add_process_times
        ~elapsed_time:dur
        ~user_cpu_time:None
        ~system_cpu_time:None;
      emit_trace ~exit_code:(Some exit_code) ~cached ~extra_args:trace_args;
      if Predicate.test exit_codes exit_code
      then (
        let stdout_policy =
          Execution_parameters.action_stdout_on_success execution_parameters
        in
        let stderr_policy =
          Execution_parameters.action_stderr_on_success execution_parameters
        in
        let check_stdout =
          (not has_stdout_redirect)
          &&
          match stamp_file with
          | `Capture_stdout _ -> false
          | `None | `Empty _ -> true
        in
        (* Validate Must_be_empty policies before writing any stamp file, then
           print stdout before stderr to match local execution. *)
        if check_stdout
        then
          check_must_be_empty
            ~loc
            ~policy:stdout_policy
            ~limit:stdout_limit
            ~stream_name:"stdout"
            stdout;
        if not has_stderr_redirect
        then
          check_must_be_empty
            ~loc
            ~policy:stderr_policy
            ~limit:stderr_limit
            ~stream_name:"stderr"
            stderr;
        if check_stdout then print_stream ~policy:stdout_policy ~limit:stdout_limit stdout;
        if not has_stderr_redirect
        then print_stream ~policy:stderr_policy ~limit:stderr_limit stderr;
        match stamp_file with
        | `Capture_stdout stamp_file ->
          let captured = if has_stdout_redirect then "" else stdout in
          Io.write_file_exn (Path.build stamp_file) captured
        | `Empty stamp_file -> Io.write_file_exn (Path.build stamp_file) ""
        | `None -> ())
      else (
        let cmdline = String.quote_list_for_shell (prog :: args) in
        let stdout = Process.truncate_output (`String stdout) ~n:stdout_limit in
        let stderr = Process.truncate_output (`String stderr) ~n:stderr_limit in
        let combined_raw = stdout ^ stderr in
        let without_color = Ansi_color.strip combined_raw in
        let has_embedded_location = String.starts_with ~prefix:"File " without_color in
        let compound =
          if has_embedded_location
          then Compound_user_error.parse_output ~dir:working_dir_path without_color
          else []
        in
        let output_lines =
          (if String.is_empty stdout then [] else [ parse_ansi_pp stdout ])
          @ if String.is_empty stderr then [] else [ parse_ansi_pp stderr ]
        in
        if has_embedded_location
        then
          raise
            (User_error.E
               (User_message.make
                  ~dir:(Path.to_string working_dir_path)
                  ~compound
                  ~has_embedded_location
                  output_lines))
        else (
          let paragraphs =
            [ Pp.textf "Command exited with code %d." exit_code
            ; Pp.verbatim (Printf.sprintf "Command: %s" cmdline)
            ]
            @ output_lines
          in
          User_error.raise ~loc paragraphs)))
;;
