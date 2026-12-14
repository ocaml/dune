open Import
open Pkg_common
module Package_version = Dune_pkg.Package_version
module Opam_repo = Dune_pkg.Opam_repo
module Lock_dir = Dune_pkg.Lock_dir
module Pin_stanza = Dune_lang.Pin_stanza
module Pin = Dune_pkg.Pin
module Solver_env = Dune_pkg.Solver_env

module Progress_indicator = struct
  module Per_lockdir = struct
    module State = struct
      module Repository = Dune_pkg.Pkg_workspace.Repository

      type t =
        | Updating_repos of Repository.Name.t list
        | Solving

      let pp = function
        | Updating_repos repo_names ->
          Pp.textf
            "Updating package repos %s..."
            (List.map repo_names ~f:(fun repo_name ->
               Repository.Name.to_string repo_name |> String.quoted)
             |> String.enumerate_and)
        | Solving -> Pp.text "Solving..."
      ;;
    end

    type t =
      { lockdir_path : Path.t
      ; state : State.t option ref
      }

    let create lockdir_path = { lockdir_path; state = ref None }
  end

  (* The progress indicator for the entire lock operation, which may
     involve generating multiple lockdirs *)
  type t = Per_lockdir.t list

  let pp (t : t) =
    (* Only display the first non-done lockdir state, since the status
       line can only consist of a single line. *)
    List.find_map t ~f:(fun { Per_lockdir.lockdir_path; state } ->
      Option.map !state ~f:(fun state ->
        Pp.concat
          [ Pp.textf "Locking %s: " (Path.to_string_maybe_quoted lockdir_path)
          ; Per_lockdir.State.pp state
          ]))
    |> Option.value ~default:Pp.nop
  ;;

  let add_overlay (t : t) = Console.Status_line.add_overlay (Live (fun () -> pp t))
end

let user_lock_dir_path path =
  match (path : Path.t) with
  | In_source_tree _ -> path
  | In_build_dir _ -> path
  | External e -> Dune_pkg.Pkg_workspace.dev_tool_path_to_source_dir e |> Path.source
;;

module Platforms_map = Map.Make (Solver_env.Variables.Set)

let summary_message
      ~portable_lock_dir
      ~lock_dir_path
      ~(lock_dir : Lock_dir.t)
      ~maybe_perf_stats
  =
  if portable_lock_dir
  then (
    let pkgs_by_platforms =
      Lock_dir.Packages.to_pkg_list lock_dir.packages
      |> List.map ~f:(fun (pkg : Lock_dir.Pkg.t) ->
        Solver_env.Variables.Set.of_list pkg.enabled_on_platforms, pkg)
      |> Platforms_map.of_list_multi
    in
    let all_platforms =
      let _, solved_for_platforms = lock_dir.solved_for_platforms in
      Solver_env.Variables.Set.of_list solved_for_platforms
    in
    let common_packages =
      match Platforms_map.find pkgs_by_platforms all_platforms with
      | None | Some [] -> Pp.tag User_message.Style.Warning @@ Pp.text "(none)"
      | Some pkgs -> Pkg_common.pp_packages pkgs
    in
    let maybe_uncommon_packages =
      match
        Platforms_map.remove pkgs_by_platforms all_platforms |> Platforms_map.to_list
      with
      | [] -> []
      | uncommon_packages ->
        Pp.nop
        :: Pp.text "Additionally, some packages will only be built on specific platforms."
        :: List.concat_map uncommon_packages ~f:(fun (platforms, pkgs) ->
          [ Pp.nop
          ; Pp.concat
              [ Solver_env.Variables.Set.to_list platforms
                |> Pp.concat_map ~sep:Pp.newline ~f:Solver_env.Variables.pp_oneline
              ; Pp.text ":"
              ]
          ; Pkg_common.pp_packages pkgs
          ])
    in
    Pp.tag
      User_message.Style.Success
      (Pp.textf
         "Solution for %s"
         (Path.to_string_maybe_quoted (user_lock_dir_path lock_dir_path)))
    :: Pp.nop
    :: Pp.text "Dependencies common to all supported platforms:"
    :: common_packages
    :: (maybe_uncommon_packages @ maybe_perf_stats))
  else
    Pp.tag
      User_message.Style.Success
      (Pp.textf
         "Solution for %s:"
         (Path.to_string_maybe_quoted (user_lock_dir_path lock_dir_path)))
    :: (match Lock_dir.Packages.to_pkg_list lock_dir.packages with
        | [] -> Pp.tag User_message.Style.Warning @@ Pp.text "(no dependencies to lock)"
        | packages -> pp_packages packages)
    :: maybe_perf_stats
;;

(* A failed joint solve does not prove that every requested platform fails on
   its own: the solver reports the first conflict it finds for the requested
   platform set. *)
let pp_solve_error (message, platforms) =
  Pp.concat
    ~sep:Pp.cut
    [ Pp.nop
    ; Pp.box
      @@ Pp.text
           "The dependency solver failed to find a solution for the requested platforms:"
    ; Pp.enumerate platforms ~f:Solver_env.Variables.pp_oneline
    ; Pp.box @@ Pp.text "...with this error:"
    ; message
    ]
  |> Pp.vbox
;;

let warn_if_platform_changed ~lock_dir_path ~previous ~platform =
  let dropped =
    List.filter previous ~f:(fun old ->
      not (Solver_env.Variables.is_subset platform ~of_:old))
  in
  if not (List.is_empty dropped)
  then (
    let platforms =
      let open Dune_sexp in
      List
        (Atom (Atom.of_string "solve_for_platforms")
         :: List.map (platform :: dropped) ~f:Solver_env.Variables.encode)
    in
    let command =
      if Path.equal lock_dir_path (Path.source Dune_rules.Lock_dir.default_source_path)
      then "dune pkg lock"
      else "dune pkg lock " ^ String.quote_for_shell (Path.to_string lock_dir_path)
    in
    let hint =
      if
        Solver_env.Variables.equal
          platform
          (Solver_env.Variables.default_platform platform)
      then Pp.text "To keep all platforms, add this to lock_dir in dune-workspace:"
      else
        Pp.text
          "To keep all platforms, move platform settings from solver_env into this field \
           of lock_dir in dune-workspace:"
    in
    User_warning.emit
      [ Pp.concat
          [ Pp.textf
              "Default platform for %s changed to "
              (Path.to_string_maybe_quoted lock_dir_path)
          ; Solver_env.Variables.pp_oneline platform
          ; Pp.text "."
          ]
      ]
      ~hints:
        [ hint
        ; Dune_sexp.pp platforms
        ; Pp.concat [ Pp.text "Then rerun "; User_message.command command; Pp.text "." ]
        ])
;;

let solve_lock_dir
      workspace
      ~dune_version
      ~local_packages
      ~project_pins
      ~print_perf_stats
      ~portable_lock_dir
      version_preference
      solver_env_from_current_system
      lock_dir_path
      progress_state
  =
  let open Fiber.O in
  let lock_dir = Workspace.find_lock_dir workspace lock_dir_path in
  let project_pins, requested_platforms =
    match lock_dir with
    | None -> project_pins, None
    | Some lock_dir ->
      let workspace =
        Pin.DB.Workspace.of_stanza workspace.pins
        |> Pin.DB.Workspace.extract ~names:lock_dir.pins
      in
      Pin.DB.combine_exn workspace project_pins, lock_dir.solve_for_platforms
  in
  let solver_env =
    Workspace.Lock_dir.combined_solver_env
      lock_dir
      ~dune_version
      ~current_system:(Some solver_env_from_current_system)
  in
  let solve_for_platforms =
    let solver_env_from_context =
      Option.bind lock_dir ~f:(fun lock_dir -> lock_dir.solver_env)
    in
    match portable_lock_dir with
    | true ->
      let solve_for_platforms =
        match requested_platforms with
        | Some platforms -> platforms
        | None -> [ Dune_pkg.Sys_poll.host_platform_exn solver_env_from_current_system ]
      in
      (match solver_env_from_context with
       | Some solver_env_from_context ->
         List.map solve_for_platforms ~f:(fun platform_env ->
           Solver_env.Variables.extend solver_env_from_context platform_env)
       | None -> solve_for_platforms)
    | false -> []
  in
  let time_start = Time.now () in
  let* repos =
    let repo_map = repositories_of_workspace workspace in
    let repo_names =
      Dune_pkg.Pkg_workspace.Repository.Name.Map.keys repo_map
      |> List.sort ~compare:Dune_pkg.Pkg_workspace.Repository.Name.compare
    in
    progress_state
    := Some (Progress_indicator.Per_lockdir.State.Updating_repos repo_names);
    Dune_pkg.Opam_repo.resolve_repositories
      ~available_repos:repo_map
      ~repositories:(repositories_of_lock_dir workspace ~lock_dir_path)
  in
  let* pins = Pin.Project.resolve project_pins in
  let time_solve_start = Time.now () in
  progress_state := Some Progress_indicator.Per_lockdir.State.Solving;
  let solver_env, platform_overlays =
    Dune_pkg.Opam_solver.base_solver_env_and_platforms
      solver_env
      ~solve_for_platforms
      ~portable_lock_dir
  in
  let* result =
    Dune_pkg.Opam_solver.solve_lock_dir
      solver_env
      ~platform_overlays
      (Pkg_common.Version_preference.choose
         ~from_arg:version_preference
         ~from_context:
           (Option.bind lock_dir ~f:(fun lock_dir -> lock_dir.version_preference)))
      repos
      ~pins
      ~local_packages:
        (Package_name.Map.map local_packages ~f:Dune_pkg.Local_package.for_solver)
      ~constraints:(constraints_of_workspace workspace ~lock_dir_path)
      ~selected_depopts:(depopts_of_workspace workspace ~lock_dir_path)
      ~portable_lock_dir
  in
  match result with
  | Error message ->
    let platforms =
      List.map
        platform_overlays
        ~f:Solver_env.Variables.remove_all_except_platform_specific
    in
    Fiber.return (Error (lock_dir_path, (message, platforms)))
  | Ok solver_result ->
    let { Dune_pkg.Opam_solver.Solver_result.lock_dir
        ; files
        ; pinned_packages
        ; num_expanded_packages
        }
      =
      solver_result
    in
    let time_end = Time.now () in
    let maybe_perf_stats =
      if print_perf_stats
      then
        [ Pp.nop
        ; Pp.textf "Expanded packages: %d" num_expanded_packages
        ; Pp.textf
            "Updated repos in: %.2fs"
            (Time.Span.to_secs (Time.diff time_solve_start time_start))
        ; Pp.textf
            "Solved dependencies in: %.2fs"
            (Time.Span.to_secs (Time.diff time_end time_solve_start))
        ]
      else []
    in
    let summary_message =
      User_message.make
        (summary_message ~portable_lock_dir ~lock_dir_path ~lock_dir ~maybe_perf_stats)
    in
    progress_state := None;
    let+ lock_dir = Lock_dir.compute_missing_checksums ~pinned_packages lock_dir in
    let write =
      Lock_dir.Write_disk.prepare ~portable_lock_dir ~lock_dir_path ~files lock_dir
    in
    let commit () =
      Lock_dir.Write_disk.commit write;
      match portable_lock_dir, requested_platforms, snd lock_dir.solved_for_platforms with
      | true, None, [ platform ] ->
        warn_if_platform_changed
          ~lock_dir_path
          ~previous:(Lock_dir.Write_disk.previous_platforms write)
          ~platform
      | _ -> ()
    in
    Ok (commit, summary_message)
;;

let solve
      workspace
      ~dune_version
      ~local_packages
      ~project_pins
      ~solver_env_from_current_system
      ~version_preference
      ~lock_dirs
      ~print_perf_stats
      ~portable_lock_dir
  =
  let open Fiber.O in
  (* a list of thunks that will perform all the file IO side
     effects after performing validation so that if materializing any
     lockdir would fail then no side effect takes place. *)
  (let+ errors, solutions =
     let progress_indicator =
       List.map lock_dirs ~f:Progress_indicator.Per_lockdir.create
     in
     let overlay = Progress_indicator.add_overlay progress_indicator in
     let+ result =
       Fiber.finalize_now
         ~finally:(fun () -> Console.Status_line.remove_overlay overlay)
         (fun () ->
            Fiber.parallel_map progress_indicator ~f:(fun { lockdir_path; state } ->
              solve_lock_dir
                workspace
                ~dune_version
                ~local_packages
                ~project_pins
                ~print_perf_stats
                ~portable_lock_dir
                version_preference
                solver_env_from_current_system
                lockdir_path
                state))
     in
     List.partition_map result ~f:Result.to_either
   in
   match errors with
   | [] -> Ok solutions
   | _ -> Error errors)
  >>| function
  | Error errors ->
    let solver_errors =
      List.concat_map errors ~f:(fun (path, (error, platforms)) ->
        match error with
        | `Manifest_error message -> raise (User_error.E message)
        | `Solve_error error ->
          if portable_lock_dir
          then
            [ Pp.box
              @@ Pp.textf
                   "Unable to solve dependencies while generating lock directory: %s"
                   (Path.to_string_maybe_quoted path)
            ; Pp.vbox (pp_solve_error (error, platforms))
            ]
          else
            [ Pp.textf
                "Lock directory %s:"
                (Path.to_string_maybe_quoted (user_lock_dir_path path))
            ; Pp.vbox error
            ])
    in
    User_error.raise
      (if portable_lock_dir
       then solver_errors
       else
         Pp.text "Unable to solve dependencies for the following lock directories:"
         :: solver_errors)
  | Ok write_disks_with_summaries ->
    let write_disk_list, summary_messages = List.split write_disks_with_summaries in
    List.iter summary_messages ~f:Console.print_user_message;
    (* All the file IO side effects happen here: *)
    List.iter write_disk_list ~f:(fun commit -> commit ())
;;

let project_pins =
  let open Memo.O in
  Dune_rules.Dune_load.projects () >>| Pin.Project.collect_all
;;

let lock ~version_preference ~lock_dirs_arg ~print_perf_stats ~portable_lock_dir =
  let open Fiber.O in
  let* solver_env_from_current_system = poll_solver_env_from_current_system ()
  and* workspace, dune_version, local_packages, project_pins =
    Memo.run
    @@
    let open Memo.O in
    let+ workspace = Workspace.workspace ()
    and+ dune_version = Source_tree.root_dune_version ()
    and+ local_packages = find_local_packages
    and+ project_pins = project_pins in
    workspace, dune_version, local_packages, project_pins
  in
  let lock_dirs =
    Pkg_common.Lock_dirs_arg.lock_dirs_of_workspace lock_dirs_arg workspace
    |> List.map ~f:Path.source
  in
  solve
    workspace
    ~dune_version
    ~local_packages
    ~project_pins
    ~solver_env_from_current_system
    ~version_preference
    ~lock_dirs
    ~print_perf_stats
    ~portable_lock_dir
;;

let term =
  let+ builder = Common.Builder.term
  and+ version_preference = Version_preference.term
  and+ lock_dirs_arg = Pkg_common.Lock_dirs_arg.term
  (* CR-someday Alizter: document this option *)
  and+ print_perf_stats = Arg.(value & flag & info [ "print-perf-stats" ] ~doc:None) in
  let builder = Common.Builder.forbid_builds builder in
  let common, config = Common.init builder in
  Scheduler_setup.go_with_rpc_server ~common ~config (fun () ->
    let open Fiber.O in
    Pkg_common.error_if_pkg_management_disabled ()
    >>>
    let portable_lock_dir =
      match Config.get Dune_rules.Compile_time.portable_lock_dir with
      | `Enabled -> true
      | `Disabled -> false
    in
    lock ~version_preference ~lock_dirs_arg ~print_perf_stats ~portable_lock_dir)
;;

let info =
  let doc = "Create a lockfile" in
  Cmd.info "lock" ~doc
;;

let command = Cmd.v info term
