open Import
open Memo.O
module Error = Build_system_error

module Progress = struct
  type t =
    { number_of_rules_discovered : int
    ; number_of_rules_validated : int
    ; number_of_rules_failed : int
    }

  let repr =
    Repr.record
      "Progress"
      [ Repr.field "number_of_rules_discovered" Repr.int ~get:(fun t ->
          t.number_of_rules_discovered)
      ; Repr.field "number_of_rules_validated" Repr.int ~get:(fun t ->
          t.number_of_rules_validated)
      ; Repr.field "number_of_rules_failed" Repr.int ~get:(fun t ->
          t.number_of_rules_failed)
      ]
  ;;

  include Repr.Poly (struct
      type nonrec t = t

      let repr = repr
    end)

  let init =
    { number_of_rules_discovered = 0
    ; number_of_rules_validated = 0
    ; number_of_rules_failed = 0
    }
  ;;

  (* Rules that have become live but whose value has not yet been validated this run. *)
  let number_of_rules_in_progress t =
    t.number_of_rules_discovered - t.number_of_rules_validated
  ;;
end

module State = struct
  module Svar = Fiber.Svar

  type t =
    | Initializing
    | Building of Progress.t
    | Restarting_current_build
    | Build_succeeded__now_waiting_for_changes
    | Build_failed__now_waiting_for_changes

  let repr =
    Repr.variant
      "State"
      [ Repr.case0 "Initializing" ~test:(function
          | Initializing -> true
          | Building _
          | Restarting_current_build
          | Build_succeeded__now_waiting_for_changes
          | Build_failed__now_waiting_for_changes -> false)
      ; Repr.case "Building" Progress.repr ~proj:(function
          | Building progress -> Some progress
          | Initializing
          | Restarting_current_build
          | Build_succeeded__now_waiting_for_changes
          | Build_failed__now_waiting_for_changes -> None)
      ; Repr.case0 "Restarting_current_build" ~test:(function
          | Restarting_current_build -> true
          | Initializing
          | Building _
          | Build_succeeded__now_waiting_for_changes
          | Build_failed__now_waiting_for_changes -> false)
      ; Repr.case0 "Build_succeeded__now_waiting_for_changes" ~test:(function
          | Build_succeeded__now_waiting_for_changes -> true
          | Initializing
          | Building _
          | Restarting_current_build
          | Build_failed__now_waiting_for_changes -> false)
      ; Repr.case0 "Build_failed__now_waiting_for_changes" ~test:(function
          | Build_failed__now_waiting_for_changes -> true
          | Initializing
          | Building _
          | Restarting_current_build
          | Build_succeeded__now_waiting_for_changes -> false)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  include Repr.Poly (struct
      type nonrec t = t

      let repr = repr
    end)

  (* The build progress lives in a plain [ref], not a [Fiber.Svar.t], so that [on_rule_event]
     (a synchronous Memo callback) can update it. Observers (the status line, the RPC server)
     read it directly or poll it; see [Rpc.Long_poll.Source.Computed]. *)
  let t = ref Initializing

  (* This mutable table is safe: it maps paths to lazily created locks. We use a
     size-1 throttle so waiting on a lock can be cancelled promptly. *)
  let locks : (Path.t, Fiber.Throttle.t) Table.t = Table.create (module Path) 32

  (* This mutex ensures that at most one [run] is running in parallel. *)
  let build_mutex = Fiber.Mutex.create ()

  let reset_progress () =
    Metrics.Build.reset ();
    t := Building Progress.init
  ;;

  let set what = t := what

  let update_build_progress_exn ~f =
    match !t with
    | Building current -> t := Building (f current)
    | other ->
      Code_error.raise
        "Unexpected build progress state (expected [Building _])"
        [ "current", to_dyn other ]
  ;;

  (* Like [update_build_progress_exn] but a no-op outside of a running build. Used by
     [on_rule_event], which can fire from tests that drive the build engine directly. *)
  let update_build_progress ~f =
    match !t with
    | Building progress -> t := Building (f progress)
    | Initializing
    | Restarting_current_build
    | Build_succeeded__now_waiting_for_changes
    | Build_failed__now_waiting_for_changes -> ()
  ;;

  (* Fired by Memo for rule and anonymous-action nodes. [Live] fires when a node becomes
     live in the current run, so [number_of_rules_discovered] counts every live rule,
     including ones restored from the cache - the true total. [Validated] fires when a
     node's value is established for the run, advancing [number_of_rules_validated]. *)
  let on_rule_event _input (event : Memo.Event.t) =
    update_build_progress ~f:(fun p ->
      match event with
      | Live -> { p with number_of_rules_discovered = p.number_of_rules_discovered + 1 }
      | Validated ->
        { p with number_of_rules_validated = p.number_of_rules_validated + 1 })
  ;;

  let errors = Svar.create Error.Set.empty
  let reset_errors () = Svar.write errors Error.Set.empty

  let add_errors error_list =
    match error_list with
    | [] -> Fiber.return ()
    | _ :: _ ->
      update_build_progress_exn ~f:(fun p ->
        { p with number_of_rules_failed = p.number_of_rules_failed + 1 });
      List.fold_left error_list ~init:(Svar.read errors) ~f:Error.Set.add
      |> Svar.write errors
  ;;
end

let with_locks ~cancellation ~f locks =
  let rec loop = function
    | [] -> f ()
    | lock :: locks ->
      let throttle =
        Table.find_or_add State.locks lock ~f:(fun _ -> Fiber.Throttle.create 1)
      in
      Scheduler.with_throttle ?cancellation throttle ~size:1 ~f:(fun () -> loop locks)
  in
  Path.Set.to_list locks |> loop
;;

type rule_execution_result =
  { facts : Dep.Fact.t Dep.Map.t
  ; targets : Digest.t Targets.Produced.t
  }

let remove_target_file path =
  match Fpath.unlink ~chmod:true (Path.Build.to_string path) with
  | Success | Does_not_exist -> Ok ()
  | Is_a_directory ->
    (* The target may have changed from a directory to a file. *)
    Rule_cache.delete_subtree path;
    Ok ()
  | Error exn -> Error exn
;;

module Source_file_copy = struct
  module Digest_result = Dune_digest.Digest_result

  let raise_unavailable src (error : Digest_result.Error.t) =
    let src_path = Path.source src in
    let details =
      if Digest_result.Error.no_such_file error
      then []
      else [ Digest_result.Error.pp error src_path ]
    in
    User_error.raise
      ~loc:(Loc.in_file src_path)
      (Pp.textf "File unavailable: %s" (Path.Source.to_string_maybe_quoted src) :: details)
  ;;

  let stat_source src =
    match
      Digest_result.catch_fs_errors (fun () -> Digest_result.stat (Path.source src))
    with
    | Ok ({ Stat.kind = S_REG; _ } as stats) -> stats
    | Ok { Stat.kind; _ } -> raise_unavailable src (Unexpected_kind kind)
    | Error error -> raise_unavailable src error
  ;;

  let copy_and_digest ~src ~dst ~src_stats =
    let src_path = Path.source src in
    let dst_path = Path.build dst in
    Rule_cache.remove_target dst;
    (match remove_target_file dst with
     | Ok () -> ()
     | Error exn -> Exn.reraise exn);
    let run () =
      Path.mkdir_p (Path.build (Path.Build.parent_exn dst));
      (match
         Io.copy_file
           ~overwrite:false
           ~chmod:(Permissions.remove Permissions.write)
           ~src:src_path
           ~dst:dst_path
           ()
       with
       | Ok () -> ()
       | Error `Src_missing -> raise_unavailable src No_such_file
       | Error `Src_is_a_dir -> raise_unavailable src (Unexpected_kind S_DIR)
       | Error (`Src_error exn) -> raise_unavailable src (Digest_result.Error.of_exn exn)
       | Error `Dst_is_a_dir ->
         User_error.raise
           [ Pp.textf
               "Failed to copy source file %s to %s: target is a directory"
               (Path.Source.to_string_maybe_quoted src)
               (Path.Build.to_string_maybe_quoted dst)
           ]
       | Error (`Other exn) -> raise exn);
      let dst_stats =
        match Stat.stat (Path.to_string dst_path) with
        | stats -> stats
        | exception Unix.Unix_error (e, _, _) ->
          User_error.raise
            [ Pp.textf
                "Failed to copy source file %s to %s: %s"
                (Path.Source.to_string_maybe_quoted src)
                (Path.Build.to_string_maybe_quoted dst)
                (Unix.error_message e)
            ]
      in
      let dst_digest =
        match
          Digest.Stats_for_digest.of_time_stat dst_stats
          |> Digest.path_with_stats ~allow_dirs:false dst_path
        with
        | Ok digest -> digest
        | Error (Unix_error error) -> Unix_error.Detailed.raise error
        | Error Unexpected_kind ->
          let { Stat.kind; _ } = dst_stats in
          User_error.raise
            [ Pp.textf
                "Expected source copy target %s to be a file, but got %s"
                (Path.to_string_maybe_quoted dst_path)
                (File_kind.to_string_hum kind)
            ]
      in
      dst_stats, dst_digest
    in
    let open Fiber.O in
    let+ dst_stats, dst_digest =
      match Config.(get background_digests) with
      | `Disabled -> Fiber.return (run ())
      | `Enabled -> Scheduler.async_exn run
    in
    Fs_memo.Source_file_copy_cache.store ~src ~dst ~src_stats ~dst_stats ~dst_digest;
    dst_digest
  ;;

  let build ~src ~dst =
    let* () = Fs_memo.track_source_file_copy ~src ~dst in
    Memo.of_reproducible_fiber
    @@
    let src_stats = stat_source src in
    match Dune_trace.enabled Source_copy with
    | false ->
      (match Fs_memo.Source_file_copy_cache.find ~src ~dst ~src_stats with
       | Some digest -> Fiber.return digest
       | None -> copy_and_digest ~src ~dst ~src_stats)
    | true ->
      let start = Time.now () in
      let emit result =
        let stop = Time.now () in
        Dune_trace.emit Source_copy (fun () ->
          Dune_trace.Event.source_copy ~src ~dst ~start ~stop ~result)
      in
      (match Fs_memo.Source_file_copy_cache.find ~src ~dst ~src_stats with
       | Some digest ->
         emit `Cached;
         Fiber.return digest
       | None ->
         let open Fiber.O in
         let+ digest = copy_and_digest ~src ~dst ~src_stats in
         emit `Copied;
         digest)
  ;;
end

let file_selector_stack_frame_description file_selector =
  Pp.concat [ Pp.text (File_selector.to_dyn file_selector |> Dyn.to_string) ]
;;

let select_sandbox_mode (config : Sandbox_config.t) ~loc ~sandboxing_preference =
  (* Rules with (mode patch-back-source-tree) are special and are not affected
     by sandboxing preferences. *)
  match Sandbox_mode.Set.is_patch_back_source_tree_only config with
  | true -> Some Sandbox_mode.Patch_back_source_tree
  | false ->
    let evaluate_sandboxing_preference preference =
      match Sandbox_mode.Set.mem config preference with
      | false -> None
      | true ->
        if Sys.win32 && preference = Some Sandbox_mode.Symlink
        then
          User_error.raise
            ~loc
            [ Pp.text
                "Sandboxing mode symlink is not supported on Windows. Use copy or \
                 hardlink instead."
            ]
        else Some preference
    in
    (match List.find_map sandboxing_preference ~f:evaluate_sandboxing_preference with
     | Some choice -> choice
     | None ->
       (* This is not trivial to reach because the user rules are checked at
          parse time and [sandboxing_preference] always includes all possible
          modes. However, it can still be reached if multiple sandbox config
          specs are combined into an unsatisfiable one. *)
       User_error.raise
         ~loc
         [ Pp.text
             "This rule forbids all sandboxing modes (but it also requires sandboxing)"
         ])
;;

let digest_target_paths d (targets : Targets.Validated.t) =
  let root = Path.Build.to_string targets.root in
  let digest_target_path =
    if Path.Build.equal targets.root Path.Build.root
    then fun name -> Digest.Manual.string d (Filename.to_string name)
    else
      fun name ->
        Digest.Manual.string_with_separator
          d
          root
          ~separator:"/"
          (Filename.to_string name)
  in
  Digest.Manual.int d (Filename.Set.cardinal targets.files);
  Filename.Set.iter targets.files ~f:digest_target_path;
  Digest.Manual.int d (Filename.Set.cardinal targets.dirs);
  Filename.Set.iter targets.dirs ~f:digest_target_path
;;

let digest_locks d locks =
  Digest.Manual.int d (Path.Set.cardinal locks);
  Path.Set.iter locks ~f:(fun path -> Digest.Manual.string d (Path.to_string path))
;;

let digest_sandbox_config d sandbox =
  let flags =
    (if Sandbox_config.mem sandbox None then 1 lsl 0 else 0)
    lor (if Sandbox_config.mem sandbox (Some Sandbox_mode.Symlink) then 1 lsl 1 else 0)
    lor (if Sandbox_config.mem sandbox (Some Sandbox_mode.Copy) then 1 lsl 2 else 0)
    lor (if Sandbox_config.mem sandbox (Some Sandbox_mode.Hardlink) then 1 lsl 3 else 0)
    lor
    if Sandbox_config.mem sandbox (Some Sandbox_mode.Patch_back_source_tree)
    then 1 lsl 4
    else 0
  in
  Digest.Manual.int d flags
;;

let digest_env_subset d deps env =
  let count =
    Dep.Set.fold deps ~init:0 ~f:(fun dep acc ->
      match dep with
      | Env _ -> acc + 1
      | _ -> acc)
  in
  Digest.Manual.int d count;
  Dep.Set.iter deps ~f:(function
    | Env var ->
      Digest.Manual.string d (Env.Var.to_string var);
      Digest.Manual.option d ~f:Digest.Manual.string (Env.get env var)
    | _ -> ())
;;

(* The current version of the rule digest scheme. We should increment it when
   making any changes to the scheme, to avoid collisions. *)
let rule_digest_version = 42

let compute_rule_digest ~targets ~facts ~action ~sandbox_mode ~execution_parameters =
  let { Action.Full.action; props } = action in
  let { Action.Full.Props.env
      ; locks
      ; can_go_in_shared_cache
      ; can_use_sandbox_policy
      ; sandbox = _ (* already taken into account in [sandbox_mode] *)
      ; corrections
      ; job_slots = _ (* the number of job slots does not change the result *)
      }
    =
    props
  in
  let execution_parameters =
    if Action.runs_process action
    then execution_parameters
    else
      execution_parameters
      |> Execution_parameters.set_sandbox_actions false
      |> Execution_parameters.set_use_sandbox_policy false
  in
  let d = Digest.Manual.create () in
  try
    Digest.Manual.int d rule_digest_version;
    (* Update when changing the rule digest scheme. *)
    Digest.Manual.repr d Sandbox_mode.repr sandbox_mode;
    Dep.Facts.digest facts d ~env;
    digest_target_paths d targets;
    Action.digest d action;
    Digest.Manual.bool d can_go_in_shared_cache;
    Digest.Manual.bool d can_use_sandbox_policy;
    digest_locks d locks;
    Digest.Manual.repr d Repr.(option Corrections.repr) corrections;
    Digest.Manual.digest d (Execution_parameters.digest execution_parameters);
    Digest.Manual.get d
  with
  | exn ->
    let exn = Exn_with_backtrace.capture exn in
    Digest.Manual.reset d;
    Exn_with_backtrace.reraise exn
;;

let report_evaluated_rule_exn () =
  Dune_trace.emit Debug (fun () ->
    let rule_total =
      match !State.t with
      | Building progress -> progress.number_of_rules_discovered
      | _ -> assert false
    in
    Dune_trace.Event.evalauted_rules ~rule_total)
;;

module Exec_result = struct
  type t =
    { produced_targets : unit Targets.Produced.t
    ; dynamic_deps_stages : (Dep.Set.t * Digest.t) list
    }
end

module Anonymous_action = struct
  type kind =
    | Alias
    | Capture_stdout

  type t =
    { action : Action.Full.t
    ; dir : Path.Build.t
    ; loc : Loc.t
    ; deps : Dep.Set.t
    ; kind : kind
    ; digest : Digest.t
    }

  let equal a b = Digest.equal a.digest b.digest
  let hash t = Digest.hash t.digest

  let repr =
    Repr.record
      "anonymous-action"
      [ Repr.field "digest" (Repr.abstract Digest.to_dyn) ~get:(fun t -> t.digest)
      ; Repr.field "loc" (Repr.abstract Loc.to_dyn) ~get:(fun t -> t.loc)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr
end

type rule_kind =
  | Normal_rule
  | Anonymous_action of
      { stamp_file : Path.Build.t
      ; kind : Anonymous_action.kind
      }

(* CR-soon amokhov: Instead of wrapping the result into a variant, [build_file_impl]
   could always return [targets : Digest.t Targets.Produced.t], and the latter could
   provide a way to conveniently check if a specific [path] is a file or a directory,
   as well as extract its digest when needed. *)
type target_kind =
  | File_target
  | Dir_target of
      { targets :
          (* All targets of the rule which produced the directory target in question. *)
          Digest.t Targets.Produced.t
      ; contents : Digest.t Targets.Produced.dir_contents
      }

let target_kind_equal a b =
  match a, b with
  | File_target, File_target -> true
  | Dir_target { targets = a; contents = _ }, Dir_target { targets = b; contents = _ } ->
    Targets.Produced.equal a b ~equal:Digest.equal
  | File_target, Dir_target _ | Dir_target _, File_target -> false
;;

let process_sandbox_base =
  lazy (Process.Sandbox.create_base ~action_trace_root:(Action_trace.root ()))
;;

let execution_parameters ~dir =
  match Dpath.Target_dir.of_target dir with
  | Regular (With_context _) | Anonymous_action (With_context _) ->
    (Build_config.get ()).execution_parameters ~dir
  | Anonymous_action Root | Regular Root | Invalid _ ->
    Code_error.raise "invalid dir for rule execution" [ "dir", Path.Build.to_dyn dir ]
;;

let load_external_dir =
  let memo =
    Memo.create
      "load-external-dir"
      ~input:(module Path.External)
      ~cutoff:Filename.Array.Set.equal
      (fun dir_ext ->
         Dune_trace.emit Debug (fun () ->
           Dune_trace.Event.load_dir (Path.external_ dir_ext));
         Fs_memo.dir_contents (External dir_ext)
         >>| function
         | Error (Unix.ENOENT, _, _) -> Filename.Array.Set.empty
         | Error unix_error ->
           User_warning.emit
             [ Pp.textf
                 "Unable to read %s"
                 (Path.to_string_maybe_quoted (Path.external_ dir_ext))
             ; Unix_error.Detailed.pp_reason unix_error
             ];
           Filename.Array.Set.empty
         | Ok filenames ->
           Fs_memo.Dir_contents.to_list filenames
           |> List.filter_map ~f:(fun (filename, kind) ->
             match kind with
             | Unix.S_DIR -> None
             | _ -> Some filename)
           |> Filename.Array.Set.of_list)
  in
  Memo.exec memo
;;

let filenames_outside_build_dir (dir : Path.Outside_build_dir.t) =
  match dir with
  | In_source_dir dir ->
    let module Source_tree = (val (Build_config.get ()).source_tree) in
    Source_tree.find_dir dir
    >>| (function
     | None -> Filename.Array.Set.empty
     | Some dir -> Source_tree.Dir.filenames dir)
  | External dir -> load_external_dir dir
;;

let rec build_alias alias = Memo.exec (Lazy.force build_alias_memo) alias

and build_file_digest path =
  match Path.destruct_build_dir path with
  | `Outside (In_source_dir source) ->
    Code_error.raise
      "Rule dependencies must be build or external paths"
      [ "path", Path.Source.to_dyn source ]
  | `Outside (External path) -> Fs_memo.file_digest_exn ~loc:current_rule_loc path
  | `Inside path -> Memo.exec (Lazy.force build_file_memo) path >>| fst

and build_dir_target path =
  let+ (_ : Digest.t), kind = Memo.exec (Lazy.force build_file_memo) path in
  match kind with
  | Dir_target { targets; contents } -> targets, contents
  | File_target ->
    User_error.raise
      ~needs_stack_trace:true
      [ Pp.textf
          "%S is not a directory."
          (Path.to_string (Path.drop_optional_build_context (Path.build path)))
      ]

and build_directory_targets path = build_dir_target path >>| fst
and eval_pred file_selector = Memo.exec (Lazy.force eval_pred_memo) file_selector
and execute_rule rule = Memo.exec (Lazy.force execute_rule_memo) rule

and build_file_selector (file_selector : File_selector.t) : Dep.Fact.t Memo.t =
  Memo.exec (Lazy.force build_file_selector_memo) file_selector

and build_file_selector_impl file_selector =
  let* filenames = eval_pred file_selector in
  let files = Filename_set.to_list filenames in
  let+ digests = Memo.parallel_map files ~f:build_file_digest in
  let fact = Dep.Fact.Files.create ~dir:(Filename_set.dir filenames) ~files ~digests in
  (* Fact: [file_selector] expands to the set of [files] whose digests are captured
     via [build_file_digest]; also, [File_selector.dir] exists (though it may be empty) *)
  Dep.Fact.file_selector file_selector fact

(* [build_dep] turns a [Dep.t] which is a description of a dependency into a
   fact about the world. To do that, it needs to do some building. *)
and build_dep : Dep.t -> Dep.Fact.t Memo.t = function
  | Alias a ->
    let+ digests = build_alias a in
    (* Fact: alias [a] expands to the set of file-digest pairs [digests] *)
    Dep.Fact.alias a digests
  | File f | Unstaged_file f ->
    (* Not necessarily a file, can also be a directory. *)
    let+ digest = build_file_digest f in
    (* Fact: file [f] has digest [digest] *)
    Dep.Fact.file f digest
  | File_selector file_selector -> build_file_selector file_selector
  | Universe | Env _ ->
    (* Facts about these dependencies are constructed in
       [Dep.Facts.digest]. *)
    Memo.return Dep.Fact.nothing

and build_deps deps = Dep.Map.parallel_map deps ~f:(fun dep () -> build_dep dep)

and execute_action_for_rule
      ~rule_kind
      ~rule_digest
      ~always_rerun
      ~action
      ~facts
      ~loc
      ~execution_parameters
      ~sandbox_mode
      ~job_slots
      ~(targets : Targets.Validated.t)
  : Exec_result.t Fiber.t
  =
  let open Fiber.O in
  let { Action.Full.action; props } = action in
  let { Action.Full.Props.env
      ; locks
      ; can_go_in_shared_cache = _
      ; can_use_sandbox_policy
      ; sandbox = sandbox_config
      ; corrections
      ; job_slots = _
      }
    =
    props
  in
  let build = Process.Build.get () in
  let cancellation = Option.map build ~f:Process.Build.cancellation in
  let remote_runner =
    match build with
    | None -> None
    | Some build ->
      (match Process.Build.action_runner build with
       | Some runner when Action_runner.is_remote runner -> Some (build, runner)
       | Some _ | None -> None)
  in
  let skip_files =
    match rule_kind with
    | Normal_rule -> Path.Build.Set.empty
    | Anonymous_action { stamp_file; kind = _ } -> Path.Build.Set.singleton stamp_file
  in
  let stamp_file =
    match rule_kind with
    | Normal_rule -> `None
    | Anonymous_action { stamp_file; kind = Capture_stdout } -> `Capture_stdout stamp_file
    | Anonymous_action { stamp_file; kind = Alias } -> `Empty stamp_file
  in
  let remote_action =
    match remote_runner, sandbox_mode, corrections with
    | ( Some (build, runner)
      , (None | Some (Sandbox_mode.Symlink | Copy | Hardlink))
      , (None | Some Ignore) )
      when Action_remote.sandbox_allowed ~sandbox_config ->
      let expand_aliases =
        Execution_parameters.expand_aliases_in_sandbox execution_parameters
      in
      let for_sandboxing = Dep.Facts.for_sandboxing facts ~expand_aliases in
      if Path.Set.is_empty for_sandboxing.unstaged
      then
        Action_remote.try_extract
          ~env
          ~rule_digest
          ~run_id:(Process.Build.run_id build)
          ~always_rerun
          ~targets
          ~skip_targets:skip_files
          ~stamp_file
          ~job_slots
          ~inputs:for_sandboxing
          ~action
        |> Option.map ~f:(fun extracted -> build, runner, extracted)
      else None
    | _ -> None
  in
  match remote_action with
  | Some (build, runner, extracted) ->
    with_locks ~cancellation locks ~f:(fun () ->
      Sandbox.with_
        ~mode:None
        ~cancellation
        Ignore
        ~rule_loc:loc
        ~dirs:Path.Build.Set.empty
        ~deps:Path.Set.empty
        ~unstaged_deps:Path.Set.empty
        ~rule_dir:targets.root
        ~rule_digest
        ~f:(fun _sandbox ->
          let+ () =
            Action_remote.exec
              runner
              extracted
              ~cancellation:(Process.Build.cancellation build)
              ~loc
              ~execution_parameters
          in
          match Targets.Produced.of_validated targets with
          | Ok produced_targets ->
            { Exec_result.produced_targets; dynamic_deps_stages = [] }
          | Error error -> User_error.raise ~loc (Targets.Produced.Error.message error)))
  | None ->
    let { Dep.Facts.For_sandboxing.staged = deps
        ; unstaged = unstaged_deps
        ; dirs = sandbox_dirs
        }
      =
      match sandbox_mode with
      | None -> Dep.Facts.For_sandboxing.empty
      | Some _ ->
        Dep.Facts.for_sandboxing
          facts
          ~expand_aliases:
            (Execution_parameters.expand_aliases_in_sandbox execution_parameters)
    in
    let execute_action sandbox =
      let runs_process = Action.runs_process action in
      let action_trace =
        if runs_process then Some (Action_trace.create rule_digest) else None
      in
      let sandbox_root = Sandbox.root sandbox in
      let is_sandboxed = Option.is_some sandbox_root in
      let process_sandbox =
        match sandbox_root with
        | None -> None
        | Some root ->
          if
            can_use_sandbox_policy
            && runs_process
            && Execution_parameters.use_sandbox_policy execution_parameters
          then Some (Process.Sandbox.for_action (Lazy.force process_sandbox_base) ~root)
          else None
      in
      let action = if is_sandboxed then Action.sandbox action sandbox else action in
      let action =
        (* We must add the creation of the stamp file after sandboxing it, as
           otherwise the stamp file would end up inside the sandbox. This is
           especially a problem for the [Patch_back_source_tree] sandboxing
           mode. *)
        match rule_kind with
        | Normal_rule -> action
        | Anonymous_action { stamp_file; kind = Capture_stdout } ->
          Action.with_stdout_to stamp_file action
        | Anonymous_action { stamp_file; kind = Alias } ->
          Action.progn [ action; Action.write_file stamp_file "" ]
      in
      let context = Build_context.of_build_path targets.root in
      let root =
        match context with
        | None -> Path.Build.root
        | Some context -> context.build_dir
      in
      let root = Path.build (Sandbox.map_path sandbox root) in
      let execute () =
        let dynamic_deps_stages = ref [] in
        let* () =
          let input =
            let env =
              match action_trace with
              | None -> env
              | Some action_trace -> Action_trace.add_to_env action_trace env
            in
            { Action_exec.root
            ; env
            ; targets
            ; rule_loc = loc
            ; execution_parameters
            ; sandbox = process_sandbox
            ; action
            ; job_slots
            }
          in
          let build_deps deps =
            let* facts = Memo.run (build_deps deps) in
            let+ () =
              Sandbox.add_deps
                sandbox
                facts
                ~expand_aliases:
                  (Execution_parameters.expand_aliases_in_sandbox execution_parameters)
            in
            let digest =
              let d = Digest.Manual.create () in
              Dep.Facts.digest facts d ~env;
              Digest.Manual.get d
            in
            dynamic_deps_stages := (deps, digest) :: !dynamic_deps_stages
          in
          match action_trace with
          | None -> Action_exec.exec input ~build_deps
          | Some action_trace ->
            Fiber.finalize
              (fun () -> Action_exec.exec input ~build_deps)
              ~finally:(fun () -> Action_trace.collect action_trace)
        in
        let+ () =
          (* The stamp file for anonymous actions is always created outside
             the sandbox, so we can't move it. *)
          Sandbox.move_targets_to_build_dir sandbox ~skip_files ~targets
        in
        match Targets.Produced.of_validated targets with
        | Ok produced_targets ->
          { Exec_result.produced_targets
          ; dynamic_deps_stages = List.rev !dynamic_deps_stages
          }
        | Error error -> User_error.raise ~loc (Targets.Produced.Error.message error)
      in
      match process_sandbox with
      | None -> execute ()
      | Some process_sandbox ->
        Fiber.finalize_now execute ~finally:(fun () ->
          Process.Sandbox.destroy process_sandbox)
    in
    with_locks ~cancellation locks ~f:(fun () ->
      Sandbox.with_
        ~mode:sandbox_mode
        ~cancellation
        (Option.value ~default:Ignore corrections)
        ~rule_loc:loc
        ~dirs:sandbox_dirs
        ~deps
        ~unstaged_deps
        ~rule_dir:targets.root
        ~rule_digest
        ~f:execute_action)

and execute_rule_impl rule =
  let { Rule.id = _; targets; mode; action; info = _ } = rule in
  let* execution_parameters = execution_parameters ~dir:targets.root in
  (* Note: we do not run the below in parallel with the above: if we fail to
     compute action execution parameters, we have no use for the action and
     might as well fail early, skipping unnecessary dependencies. The
     function [(Build_config.get ()).execution_parameters] is likely
     memoized, and the result is not expected to change often, so we do not
     sacrifice too much performance here by executing it sequentially. *)
  let* action, facts = Action_builder.evaluate_and_collect_facts action in
  execute_rule_action
    ~rule_kind:Normal_rule
    ~targets
    ~mode
    ~loc:(Rule.loc rule)
    ~action
    ~facts
    ~execution_parameters

and execute_rule_action
      ~rule_kind
      ~(targets : Targets.Validated.t)
      ~mode
      ~loc
      ~action
      ~facts
      ~execution_parameters
  =
  let { Action.Full.action = action_ast; props } = action in
  let wrap_fiber f =
    Memo.of_reproducible_fiber
      (Fiber.with_error_handler f ~on_error:(fun exn ->
         let exn =
           match exn.exn with
           | Unix.Unix_error (error, syscall, arg) ->
             { exn with
               exn =
                 User_error.E
                   (User_error.make
                      ~loc
                      [ Unix_error.Detailed.pp
                          (Unix_error.Detailed.create error ~syscall ~arg)
                      ])
             }
           | Sys_error msg ->
             { exn with exn = User_error.E (User_error.make ~loc [ Pp.text msg ]) }
           | User_error.E msg
             when (not (Loc.is_none loc)) && not (User_message.has_location msg) ->
             { exn with exn = User_error.E { msg with loc = Some loc } }
           | _ -> exn
         in
         Exn_with_backtrace.reraise exn))
  in
  let config = Build_config.get () in
  let sandbox_mode =
    select_sandbox_mode
      ~loc
      props.sandbox
      ~sandboxing_preference:config.sandboxing_preference
  in
  let* () =
    match sandbox_mode with
    | Some _ -> Memo.return ()
    | None ->
      Action.optional_diff_targets action_ast
      |> Memo.parallel_iter ~f:(fun target ->
        Load_rules.get_target target
        >>| function
        | None -> ()
        | Some file_target ->
          let what, path =
            match file_target with
            | Source_file_copy src ->
              "a source file", Path.Source.to_string_maybe_quoted src
            | Rule _ -> "a build target", Path.Build.to_string_maybe_quoted target
          in
          User_error.raise
            ~loc
            [ Pp.textf
                "Optional diff action cannot consume %s in an unsandboxed rule because \
                 it is %s."
                path
                what
            ]
            ~hints:
              [ Pp.text "Use (diff ...) instead of (diff? ...), or enable sandboxing." ])
  in
  wrap_fiber (fun () ->
    let open Fiber.O in
    report_evaluated_rule_exn ();
    (* CR-someday amokhov: Move [always_rerun] and [can_go_in_shared_cache]
       to [Rule_cache] too. *)
    let always_rerun =
      let is_test =
        (* jeremiedimino: what about:

           {v (rule (alias runtest) (targets x) (action ...)) v}

           These will be treated as [Normal_rule], and the below match means
           that [--force] will have no effect on them. Is that what we want?

           The doc says:

           -f, --force Force actions associated to aliases to be re-executed
           even if their dependencies haven't changed.

           So it seems to me that such rules should be re-executed. TBC *)
        match rule_kind with
        | Normal_rule | Anonymous_action { kind = Capture_stdout; stamp_file = _ } ->
          false
        | Anonymous_action { kind = Alias; stamp_file = _ } -> true
      in
      let force_rerun = !Clflags.force && is_test in
      force_rerun || Dep.Map.mem facts Dep.universe
    in
    let rule_digest =
      compute_rule_digest ~targets ~facts ~action ~sandbox_mode ~execution_parameters
    in
    let* (produced_targets : Digest.t Targets.Produced.t) =
      (* Step I. Check if the workspace-local cache is up to date. *)
      Rule_cache.lookup ~always_rerun ~rule_digest ~targets ~env:props.env ~build_deps
      >>= function
      | Some produced_targets -> Fiber.return produced_targets
      | None ->
        let can_go_in_shared_cache =
          props.can_go_in_shared_cache
          && (not always_rerun)
          && (match sandbox_mode with
              | Some Patch_back_source_tree ->
                (* Action in this mode cannot go in the shared cache *)
                false
              | _ -> true)
          && (not (Action.is_dynamic action_ast))
          && Action.is_useful_to_memoize action_ast
        in
        Path.mkdir_p (Path.build targets.root);
        (* Step II. Remove stale targets both from the digest table and from
           the build directory. *)
        Rule_cache.remove targets;
        let () =
          let remove_file path =
            match remove_target_file path with
            | Ok () -> ()
            | Error exn ->
              Log.warn
                "Error while removing target"
                [ "path", Dyn.string (Path.Build.to_string path)
                ; "error", Dyn.string (Printexc.to_string exn)
                ]
          in
          Targets.Validated.iter targets ~file:remove_file ~dir:Rule_cache.delete_subtree
        in
        let* produced_targets, dynamic_deps_stages =
          (* Step III. Try to restore artifacts from the shared cache. *)
          Dune_cache.Shared.lookup ~can_go_in_shared_cache ~rule_digest ~targets
          >>= function
          | Some produced_targets ->
            (* Rules with dynamic deps can't be stored to the shared cache
               (see the [Action.is_dynamic] check above), so we know this is
               not a dynamic action, so returning an empty list is correct.
               The lack of information to fill in [dynamic_deps_stages] here
               is precisely the reason why we don't store dynamic actions in
               the shared cache. *)
            let dynamic_deps_stages = [] in
            Fiber.return (produced_targets, dynamic_deps_stages)
          | None ->
            (* Step IV. Execute the build action. *)
            let* job_slots =
              match props.job_slots with
              | None -> Fiber.return 1
              | Some job_slots -> Memo.run job_slots
            in
            Fiber.collect_errors (fun () ->
              let* exec_result =
                execute_action_for_rule
                  ~rule_kind
                  ~rule_digest
                  ~always_rerun
                  ~action
                  ~facts
                  ~loc
                  ~execution_parameters
                  ~sandbox_mode
                  ~job_slots
                  ~targets
              in
              (* Step V. Examine produced targets and store them to the shared
                 cache if needed. *)
              let* produced_targets =
                Dune_cache.Shared.examine_targets_and_store
                  ~can_go_in_shared_cache
                  ~loc
                  ~rule_digest
                  ~produced_targets:exec_result.produced_targets
              in
              Fiber.return (produced_targets, exec_result.dynamic_deps_stages))
            >>= (function
             | Ok res -> Fiber.return res
             | Error errors ->
               let cleanup =
                 Exn_with_backtrace.try_with (fun () ->
                   Targets.Validated.iter
                     targets
                     ~file:(fun path -> Path.Build.to_string path |> Fpath.unlink_no_err)
                     ~dir:(fun path -> Path.rm_rf ~chmod:true (Path.build path)))
               in
               Fiber.reraise_all
                 (match cleanup with
                  | Ok () -> errors
                  | Error cleanup_error -> errors @ [ cleanup_error ]))
        in
        (* For file-only rules the target names are already in [rule_digest].
           Paths inside directory targets are only known after execution. *)
        Rule_cache.store
          ~targets:produced_targets
          ~head_target:(Targets.Validated.head targets)
          ~rule_digest
          ~dynamic_deps_stages
          ~targets_digest:(Targets.Produced.digest produced_targets);
        Fiber.return produced_targets
    in
    let+ () =
      match mode, !Clflags.promote with
      | (Rule.Mode.Standard | Fallback | Ignore_source_files), _ | Promote _, Some Never
        -> Fiber.return ()
      | Promote promote, (Some Automatically | None) ->
        Target_promotion.promote
          ~targets:produced_targets
          ~promote
          ~promote_source:config.promote_source
    in
    produced_targets)
  (* jeremidimino: We need to include the dependencies discovered while
     running the action here. Otherwise, package dependencies are broken in
     the presence of dynamic actions. *)
  >>| fun produced_targets -> { facts; targets = produced_targets }

(* Returns the action's stdout or the empty string for alias actions. *)
and execute_anonymous_action_impl
      { Anonymous_action.action; dir; loc; deps; kind; digest }
  =
  let target =
    let dir =
      Path.Build.append_local Dpath.Build.anonymous_actions_dir (Path.Build.local dir)
    in
    Path.Build.relative dir (Digest.to_string digest)
  in
  let targets = Targets.Validated.file target in
  let loc = if Loc.is_none loc then Rule.Info.loc Internal ~dir:targets.root else loc in
  let* execution_parameters = execution_parameters ~dir:targets.root in
  let* facts = build_deps deps in
  let+ { facts = _; targets = _ } =
    execute_rule_action
      ~rule_kind:(Anonymous_action { kind; stamp_file = target })
      ~targets
      ~mode:Standard
      ~loc
      ~action
      ~facts
      ~execution_parameters
  in
  match kind with
  | Capture_stdout -> Io.read_file_exn (Path.build target)
  | Alias -> ""

and execute_anonymous_action
      { Rule.Anonymous_action.action; dir; loc }
      ~(kind : Anonymous_action.kind)
  =
  let* action, deps =
    let+ action, facts = Action_builder.evaluate_and_collect_facts action in
    (* Forget the observed facts so that the memo input does not retain the
       history of dependency contents. Rebuild them inside the memo node. *)
    action, Dep.Map.map facts ~f:ignore
  in
  let { Action.Full.action = action_ast; props } = action in
  let digest =
    let { Action.Full.Props.env
        ; locks
        ; can_go_in_shared_cache
        ; can_use_sandbox_policy
        ; sandbox
        ; corrections
        ; job_slots = _ (* the number of job slots does not change the result *)
        }
      =
      props
    in
    let digest =
      let d = Digest.Manual.create () in
      Digest.Manual.int d rule_digest_version;
      (* Here we restrict the environment to only the variables we depend on,
         so that we don't re-execute all actions when some irrelevant
         environment variable changes.

         Ideally, we would pass this restricted environment to the external
         command, however that might be tedious to do in practice. See this
         ticket for a longer discussion about the management of the
         environment: https://github.com/ocaml/dune/issues/4382 *)
      digest_env_subset d deps env;
      Dep.Set.digest deps d;
      Action.digest d action_ast;
      digest_locks d locks;
      Digest.Manual.string d (Path.Build.to_string dir);
      Digest.Manual.int
        d
        (match kind with
         | Alias -> 0
         | Capture_stdout -> 1);
      Digest.Manual.bool d can_go_in_shared_cache;
      Digest.Manual.bool d can_use_sandbox_policy;
      digest_sandbox_config d sandbox;
      Digest.Manual.repr d Repr.(option Corrections.repr) corrections;
      Digest.Manual.get d
    in
    digest
  in
  (* It might seem superfluous to memoize the execution here, given that a
     given anonymous action will typically only appear once during a given
     build. However, it is possible that two code paths try to execute the
     exact same anonymous action, and so would end up trying to create the
     same file. Using [Memo.create] serves as a synchronisation point to share
     the execution and avoid such a race condition. *)
  Memo.exec
    (Lazy.force execute_anonymous_action_memo)
    { Anonymous_action.action; dir; loc; deps; kind; digest }

(* A rule can have multiple targets but calls to [execute_rule] are memoized,
   so the rule will be executed only once. *)
and build_file_impl path =
  Load_rules.get_target_exn path
  >>= function
  | Source_file_copy src ->
    let+ digest = Source_file_copy.build ~src ~dst:path in
    digest, File_target
  | Rule rule ->
    let* { facts = _; targets } =
      Memo.push_stack_frame
        (fun () -> execute_rule rule)
        ~human_readable_description:(fun () ->
          Pp.text (Path.to_string_maybe_quoted (Path.build path)))
    in
    (match Targets.Produced.find_any targets path with
     | Some (Left digest) -> Memo.return (digest, File_target)
     | Some (Right contents) ->
       let digest = Targets.Produced.digest_dir_contents contents in
       Memo.return (digest, Dir_target { targets; contents })
     | None ->
       (* CR-someday amokhov: The most important reason we end up here is
          [No_such_file]. I think some of the outcomes above are impossible
          but some others will benefit from a better error. To be refined. *)
       let target =
         Path.Build.drop_build_context_exn path |> Path.Source.to_string_maybe_quoted
       in
       let matching_target =
         match
           let open Option.O in
           let* dir, _ =
             Path.Build.local path
             |> Path.Local.descendant ~of_:(Path.Build.local rule.targets.root)
             |> Option.bind ~f:Path.Local.split_first_component
           in
           Option.some_if
             (Filename.Set.mem rule.targets.dirs dir)
             (Path.Build.relative_fname rule.targets.root dir)
         with
         | Some dir ->
           Path.Build.drop_build_context_exn dir |> Path.Source.to_string_maybe_quoted
         | None ->
           Code_error.raise
             "No matching directory target"
             [ "path", Path.Build.to_dyn path
             ; "targets", Targets.Validated.to_dyn rule.targets
             ]
       in
       User_error.raise
         ~loc:(Rule.loc rule)
         ~needs_stack_trace:true
         [ Pp.textf
             "This rule defines a directory target %S that matches the requested path %S \
              but the rule's action didn't produce it"
             matching_target
             target
         ])

and current_rule_loc () =
  Memo.get_call_stack ()
  >>| List.find_map ~f:(fun frame ->
    match
      Memo.Stack_frame.as_instance_of
        frame
        ~of_:(Memo.Table.spec (Lazy.force execute_rule_memo))
    with
    | Some r -> Some (Rule.loc r)
    | None ->
      Memo.Stack_frame.as_instance_of
        frame
        ~of_:(Memo.Table.spec (Lazy.force execute_anonymous_action_memo))
      |> Option.bind ~f:(fun (x : Anonymous_action.t) ->
        Option.some_if (not @@ Loc.is_none x.loc) x.loc))

and dep_on_anonymous_action anon =
  Action_builder.record_success
    (Memo.of_thunk (fun () ->
       let+ (_ : string) = execute_anonymous_action anon ~kind:Alias in
       ()))

and dep_on_alias_definition (definition : Rules.Dir_rules.Alias_spec.item) =
  match definition with
  | Deps x -> x
  | Action x -> dep_on_anonymous_action x

and build_alias_impl alias =
  let+ l =
    Load_rules.get_alias_definition alias
    >>= Memo.parallel_map ~f:(fun (loc, definition) ->
      Memo.push_stack_frame
        (fun () ->
           Action_builder.evaluate_and_collect_facts (dep_on_alias_definition definition)
           >>| snd)
        ~human_readable_description:(fun () -> Alias.describe alias ~loc))
  in
  Dep.Facts.group_paths_as_fact_files l

and eval_pred_impl g =
  let dir = File_selector.dir g in
  match Path.destruct_build_dir dir with
  | `Outside outside_dir ->
    let+ filenames = filenames_outside_build_dir outside_dir in
    Filename_set.create ~dir ~filter:(File_selector.test_basename g) filenames
  | `Inside build_dir ->
    Load_rules.load_build_dir ~dir:build_dir
    >>= (function
     | Build { rules_here; _ } ->
       let only_generated_files = File_selector.only_generated_files g in
       (* We look only at [by_file_targets] because [File_selector] does not
          match directories. *)
       Filename.Map.foldi
         ~init:[]
         rules_here.by_file_targets
         ~f:(fun basename (target : Load_rules.Loaded.File_target.t) acc ->
           match target with
           | Source_file_copy _ when only_generated_files -> acc
           | Rule _ | Source_file_copy _ ->
             if File_selector.test_basename g ~basename then basename :: acc else acc)
       |> List.rev
       |> Filename.Array.Set.of_sorted_list
       |> Filename_set.create ~dir
       |> Memo.return
     | Under_directory_target { directory_target_ancestor = _ } ->
       (* To evaluate a glob in a generated directory, we have no choice but to build the
          whole directory and examine its contents. *)
       let+ path_map = build_directory_targets build_dir in
       (match Targets.Produced.find_dir path_map build_dir with
        | Some files_and_digests ->
          Filename_set.create
            ~dir
            ~filter:(File_selector.test_basename g)
            (Filename.Array.Map.keys files_and_digests)
        | None ->
          (* CR-soon amokhov: I think this case should be an error. If the directory target
             doesn't contain the requested dir, we will currently create an empty directory
             in the sandbox, as if it actually existed. *)
          Filename_set.empty ~dir))

and build_file_selector_memo =
  lazy
    (Memo.create
       "build_file_selector"
       ~input:(module File_selector)
       ~cutoff:Dep.Fact.equal
         (* CR-someday amokhov: Pass [file_selector_stack_frame_description] here to
            include globs into stack traces. *)
       ?human_readable_description:None
       build_file_selector_impl)

and execute_anonymous_action_memo =
  lazy
    (Memo.create
       "execute-action"
       ~input:(module Anonymous_action)
       ~initial_store_size:2048
       ~cutoff:String.equal
       ~on_event:State.on_rule_event
       execute_anonymous_action_impl)

and eval_pred_memo =
  lazy
    (Memo.create
       "eval-pred"
       ~human_readable_description:(fun fs ->
         Some (file_selector_stack_frame_description fs))
       ~input:(module File_selector)
       ~cutoff:Filename_set.equal
       eval_pred_impl)

and build_file_memo =
  lazy
    (Memo.create
       "build-file"
       ~input:(module Path.Build)
       ~cutoff:(Tuple.T2.equal Digest.equal target_kind_equal)
       build_file_impl)

and build_alias_memo =
  lazy
    (Memo.create
       "build-alias"
       ~input:(module Alias)
       ~cutoff:Dep.Fact.Files.equal
       build_alias_impl)

and execute_rule_memo =
  lazy
    (Memo.create
       "execute-rule"
       ~input:(module Rule)
       ~initial_store_size:4096
       ~on_event:State.on_rule_event
       execute_rule_impl)
;;

let execute_action_stdout anon = execute_anonymous_action anon ~kind:Capture_stdout
let () = Load_rules.set_current_rule_loc current_rule_loc

(* Here we are doing a O(log |S|) lookup in a set S of files in the build
   directory [dir]. We could memoize these lookups, but it doesn't seem to be
   worth it, since we're unlikely to perform exactly the same lookup many times.
   As far as I can tell, each lookup will be done twice: when computing static
   dependencies of a [Action_builder.t] with [Action_builder.static_deps] and
   when executing the very same [Action_builder.t] with [Action_builder.exec] --
   the results of both [Action_builder.static_deps] and [Action_builder.exec]
   are cached. *)
let file_exists fn =
  match Path.parent fn with
  | None -> Memo.return false
  | Some parent ->
    (match Path.destruct_build_dir parent with
     | `Outside dir ->
       let+ filenames = filenames_outside_build_dir dir in
       Filename.Array.Set.mem filenames (Path.basename fn)
     | `Inside dir ->
       if Path.Build.is_root dir
       then Memo.return false
       else
         Load_rules.load_build_dir ~dir
         >>= (function
          | Build { rules_here; _ } ->
            Memo.return (Filename.Map.mem rules_here.by_file_targets (Path.basename fn))
          | Under_directory_target { directory_target_ancestor } ->
            let+ path_map = build_directory_targets directory_target_ancestor in
            (* Note that in the case of directory targets, we also check if directories exist. *)
            Targets.Produced.mem_any path_map (Path.as_in_build_dir_exn fn)))
;;

let files_of ~dir =
  match Path.destruct_build_dir dir with
  | `Outside outside_dir ->
    let+ filenames = filenames_outside_build_dir outside_dir in
    Filename_set.create ~dir filenames
  | `Inside build_dir ->
    Load_rules.load_build_dir ~dir:build_dir
    >>= (function
     | Build { rules_here; _ } ->
       Filename.Map.keys rules_here.by_file_targets
       |> Filename.Array.Set.of_sorted_list
       |> Filename_set.create ~dir
       |> Memo.return
     | Under_directory_target { directory_target_ancestor } ->
       let+ path_map = build_directory_targets directory_target_ancestor in
       let filenames =
         match Targets.Produced.find_dir path_map build_dir with
         | Some files -> Filename.Array.Map.keys files
         | None -> Filename.Array.Set.empty
       in
       Filename_set.create ~dir filenames)
;;

let directory_target_subdirs dir =
  Load_rules.is_under_directory_target dir
  >>= function
  | false -> Memo.return None
  | true ->
    let+ _, contents = build_dir_target dir in
    Some (Targets.Produced.dir_contents_dirs_seq contents |> List.of_seq)
;;

let caused_by_cancellation (exn : Exn_with_backtrace.t) =
  match exn.exn with
  | Scheduler.Run.Build_cancelled -> true
  | Memo.Error.E err ->
    (match Memo.Error.get err with
     | Scheduler.Run.Build_cancelled -> true
     | _ -> false)
  | _ -> false
;;

let report_early_exn exn =
  match caused_by_cancellation exn with
  | true -> Fiber.return ()
  | false ->
    let open Fiber.O in
    let errors = Error.of_exn exn in
    let+ () = State.add_errors errors
    and+ () =
      match !Clflags.stop_on_first_error with
      | true -> Process.Build.cancel_current ()
      | false -> Fiber.return ()
    in
    (match !Clflags.report_errors_config with
     | Early | Twice -> Dune_util.Report_error.report exn
     | Deterministic -> ())
;;

let handle_final_exns exns =
  match !Clflags.report_errors_config with
  | Early -> ()
  | Deterministic ->
    List.iter exns ~f:(fun exn ->
      if not (caused_by_cancellation exn) then Dune_util.Report_error.report exn)
  | Twice ->
    (match List.filter exns ~f:(fun exn -> not (caused_by_cancellation exn)) with
     | [] -> ()
     | exns ->
       Console.print [ Pp.verbatim "==== Error Summary ====" ];
       List.iter exns ~f:Dune_util.Report_error.report)
;;

let complete_build build =
  Fiber.finalize
    ~finally:(fun () -> Process.Build.complete_rule_plugins build)
    (fun () ->
       match Process.Build.action_runner build with
       | None -> Fiber.return ()
       | Some action_runner ->
         Action_runner.complete_build
           action_runner
           ~run_id:(Process.Build.run_id build)
           ~cancellation:(Process.Build.cancellation build))
;;

let run_with_error_collection ?restart_started_at ~build_started_at ~build collect_errors =
  let build =
    match build with
    | Some build -> build
    | None ->
      (match Process.Build.get () with
       | Some build -> build
       | None ->
         Process.Build.create
           ~action_runner:None
           ~run_id:Batch
           ~cancellation:(Fiber.Cancel.create ()))
  in
  let run_id = Process.Build.run_id build in
  let open Fiber.O in
  let f () =
    Dune_trace.emit ~buffered:false Build (fun () ->
      Dune_trace.Event.watch_build_start
        ~run_id:(Run_id.to_int run_id)
        ~restart:(Option.is_some restart_started_at)
        ~start:build_started_at);
    Memo.Metrics.reset ();
    Dune_trace.reset_alloc_profile ();
    (* CR-someday amokhov: Currently we invalidate cached timestamps on every
       incremental rebuild. This conservative approach helps us to work around
       some [mtime] resolution problems (e.g. on Mac OS). It would be nice to
       find a way to avoid doing this. In fact, this may be unnecessary even
       for the initial build if we assume that the user does not modify files
       in the [_build] directory. For now, it's unclear if optimising this is
       worth the effort. *)
    Fs_memo.invalidate_cached_timestamps ();
    State.reset_progress ();
    let timing_section =
      match run_id with
      | Batch ->
        Some
          (Console.Status_line.add_section
             (Live (fun () -> Pp.text (Build_timing.format_now build_started_at))))
      | Watch _ -> None
    in
    Fiber.finalize_now
      (fun () ->
         let* () = State.reset_errors () in
         let* outcome = collect_errors () in
         let progress =
           match !State.t with
           | Building progress -> progress
           | state ->
             Code_error.raise
               "Build progress is unavailable at the end of a build"
               [ "state", State.to_dyn state ]
         in
         Dtemp.clear ();
         Target_promotion.save ();
         let outcome, final_status =
           let finalize_diff_promotion () =
             protect ~f:Diff_promotion.finalize ~finally:Diff_promotion.clear_cache
           in
           match outcome with
           | Ok res ->
             finalize_diff_promotion ();
             Ok res, State.Build_succeeded__now_waiting_for_changes
           | Error exns ->
             handle_final_exns exns;
             finalize_diff_promotion ();
             let final_status =
               if List.for_all exns ~f:caused_by_cancellation
               then State.Restarting_current_build
               else Build_failed__now_waiting_for_changes
             in
             Error `Already_reported, final_status
         in
         Metrics.reset ();
         let+ () = Scheduler.flush_file_watcher () in
         State.set final_status;
         Dune_trace.emit Build (fun () ->
           let stop = Time.now () in
           let restart_duration =
             Option.map restart_started_at ~f:(fun restart_started_at ->
               Time.diff stop restart_started_at)
           in
           let { Progress.number_of_rules_discovered = discovered
               ; number_of_rules_validated = validated
               ; number_of_rules_failed = failed
               }
             =
             progress
           in
           let rules : Dune_trace.Event.build_rules =
             { Dune_trace.Event.discovered; validated; failed }
           in
           let memo : Dune_trace.Event.memo_metrics =
             { Dune_trace.Event.restore_nodes = Counter.read Memo.Metrics.Restore.nodes
             ; restore_edges = Counter.read Memo.Metrics.Restore.edges
             ; restore_blocked = Counter.read Memo.Metrics.Restore.blocked
             ; compute_nodes = Counter.read Memo.Metrics.Compute.nodes
             ; compute_edges = Counter.read Memo.Metrics.Compute.edges
             ; compute_blocked = Counter.read Memo.Metrics.Compute.blocked
             ; cycle_detection_nodes = Counter.read Memo.Metrics.Cycle_detection.nodes
             ; cycle_detection_edges = Counter.read Memo.Metrics.Cycle_detection.edges
             }
           in
           Dune_trace.Event.watch_build_finish
             ~run_id:(Run_id.to_int run_id)
             ~outcome:
               (match outcome with
                | Ok _ -> `Success
                | Error `Already_reported -> `Failure)
             ~start:build_started_at
             ~stop
             ~restart_duration
             ~rules
             ~memo);
         Dune_trace.capture_alloc_profile (`Build (Run_id.to_int run_id))
         |> Option.iter ~f:Dune_trace.always_emit;
         outcome)
      ~finally:(fun () ->
        Option.iter timing_section ~f:Console.Status_line.remove_section)
  in
  Fiber.finalize
    ~finally:(fun () -> complete_build build)
    (fun () ->
       Fiber.Mutex.with_lock State.build_mutex ~f:(fun () -> Process.Build.with_ build f))
;;

module Request = struct
  module Goal = struct
    type t =
      { build : unit Action_builder.t
      ; outcome : Build_outcome.t Fiber.Ivar.t
      }

    let create build = { build; outcome = Fiber.Ivar.create () }
    let await t = Fiber.Ivar.read t.outcome
    let is_finished t = Option.is_some (Fiber.Ivar.peek t.outcome)
    let complete t outcome = Fiber.Ivar.maybe_fill t.outcome outcome
    let build t = t.build
  end

  type completion =
    | Complete_goals
    | Do_not_complete_goals

  type t =
    { goals : Goal.t list
    ; mutable completion : completion
    }

  let create goals = { goals; completion = Complete_goals }
  let cancel_completion t = t.completion <- Do_not_complete_goals
  let goals t = t.goals
  let number_of_goals t = List.length t.goals
end

let run_build_requests ?restart_started_at ~build_started_at ~build (request : Request.t) =
  let open Fiber.O in
  let finish_request goal outcome =
    let* pending =
      let pending = Diff_promotion.has_pending () in
      let+ () =
        (* Process source invalidations before completing the request; an
           invalidation may cancel completion so the request waits for the
           restarted build instead of receiving a stale result. *)
        Scheduler.flush_file_watcher ()
      in
      pending
    in
    match request.completion, !Clflags.promote with
    | Do_not_complete_goals, _ -> Fiber.return ()
    | Complete_goals, Some Automatically when pending -> Fiber.return ()
    | Complete_goals, _ -> Request.Goal.complete goal outcome
  in
  let run_request goal =
    Memo.run_and_collect_errors (fun () ->
      Request.Goal.build goal
      |> Action_builder.evaluate_and_collect_facts
      |> Memo.map ~f:fst)
    >>= function
    | Ok () ->
      let+ () = finish_request goal Success in
      Ok ()
    | Error exns when Memo.Exn_set.for_all exns ~f:caused_by_cancellation ->
      Fiber.return (Error exns)
    | Error exns ->
      let errors =
        Memo.Exn_set.to_list exns
        |> List.concat_map ~f:(fun exn ->
          if caused_by_cancellation exn then [] else Error.of_exn exn)
      in
      let+ () = finish_request goal (Failure errors) in
      Error exns
  in
  run_with_error_collection
    ?restart_started_at
    ~build_started_at
    ~build:(Some build)
    (fun () ->
       Memo.with_error_handler ~handle_error_no_raise:report_early_exn (fun () ->
         Request.goals request |> Fiber.parallel_map ~f:run_request)
       >>| List.filter_map ~f:(function
         | Ok () -> None
         | Error exns -> Some exns)
       >>| fun exns ->
       match Memo.Exn_set.(to_list (union_all exns)) with
       | [] -> Ok ()
       | exns -> Error exns)
;;

let run_exn f =
  let open Fiber.O in
  run_with_error_collection ~build_started_at:(Time.now ()) ~build:None (fun () ->
    Fiber.collect_errors (fun () ->
      Memo.run_with_error_handler ~handle_error_no_raise:report_early_exn f))
  >>| function
  | Ok res -> res
  | Error `Already_reported -> raise Dune_util.Report_error.Already_reported
;;

let build_file p =
  let+ (_ : Digest.t) = build_file_digest p in
  ()
;;

let build_dir p =
  match Path.destruct_build_dir p with
  | `Outside _ ->
    let+ (_ : Digest.t) = build_file_digest p in
    User_error.raise
      ~needs_stack_trace:true
      [ Pp.textf "%S is not a directory." (Path.to_string p) ]
  | `Inside path ->
    let+ (_ : Digest.t Targets.Produced.t) = build_directory_targets path in
    ()
;;

(* CR-someday amokhov: Try running [Io.read_file] in a separate thread. *)
let read_file =
  Memo.exec
    (Memo.create_with_store
       "Build_system.read_file"
       ~store:(module Path.Table)
       ~input:(module Path)
       ~cutoff:String.equal
       (fun path ->
          let+ () = build_file path in
          Io.read_file_exn path))
;;

let state = State.t
let errors = State.errors

let record_deps (deps : Dep.Set.t) =
  Action_builder.record () deps ~facts:(Memo.of_thunk (fun () -> build_deps deps))
;;
