open Import
open Memo.O
module Gen_rules = Build_config.Gen_rules

include struct
  open Dune_pkg
  module Solver_env = Solver_env
  module Package_name = Package_name
  module Opam_repo = Opam_repo
  module Local_package = Local_package
  module Resolved_package = Resolved_package
  module Version_preference = Version_preference
  module Package_universe = Package_universe
  module Package_dependency = Package_dependency
  module Opam_solver = Opam_solver
  module Pin = Pin
  module Pkg_workspace = Pkg_workspace
  module OpamUrl = OpamUrl
  module Dev_tool = Dev_tool
end

module Spec = struct
  type (_, 'target) t =
    { target : 'target
    ; packages : Local_package.t Package.Name.Map.t
    ; repos : Opam_repo.t list
    ; solver_env : Solver_env.t
    ; platform_overlays : Solver_env.Variables.t list
    ; portable_lock_dir : bool
    ; constraints : Package_dependency.t list
    ; selected_depopts : Package.Name.t list
    ; pins : Resolved_package.t Package.Name.Map.t
    ; version_preference : Version_preference.t
    }

  let name = "lock"
  let version = 2
  let runs_process = false
  let can_run_in_action_runner = false
  let bimap t _ g = { t with target = g t.target }
  let is_useful_to_memoize = true

  let encode
        { target
        ; packages
        ; repos
        ; solver_env
        ; platform_overlays
        ; portable_lock_dir
        ; constraints
        ; selected_depopts
        ; pins
        ; version_preference
        }
        _
        encode_target
    =
    Sexp.record
      [ "target", encode_target target
      ; ( "packages"
        , match Package_universe.dependency_digest packages with
          | None -> Atom "no packages"
          | Some hash ->
            List [ Atom "hash"; Atom (Local_package.Dependency_hash.to_string hash) ] )
      ; ( "repos"
        , List
            (List.map repos ~f:(fun repo ->
               Sexp.Atom (Opam_repo.content_digest repo |> Dune_digest.to_string))) )
      ; ( "solver_env"
        , Dune_lang.to_sexp
            (Solver_env.Variables.encode (Solver_env.variables solver_env)) )
      ; ( "qualifiers"
        , Dune_lang.to_sexp
            (Dune_lang.List
               (Solver_env.Qualifiers.encode (Solver_env.qualifiers solver_env))) )
      ; ( "platform_overlays"
        , Dune_lang.to_sexp
            (Dune_lang.Encoder.list Solver_env.Variables.encode platform_overlays) )
      ; "portable_lock_dir", Atom (Bool.to_string portable_lock_dir)
      ; ( "constraints"
        , List
            (List.sort constraints ~compare:(fun a b ->
               Dune_lang.Package_name.compare
                 a.Package_dependency.name
                 b.Package_dependency.name)
             |> List.map ~f:(fun { Package_dependency.name; constraint_ } ->
               let name = Dune_lang.Package_name.to_string name in
               let constraint_ =
                 match constraint_ with
                 | None -> "no constraints"
                 | Some c -> Package_dependency.Constraint.to_dyn c |> Dyn.to_string
               in
               Sexp.List [ Sexp.Atom name; Sexp.Atom constraint_ ])) )
      ; ( "selected_depopts"
        , List
            (List.sort selected_depopts ~compare:Dune_lang.Package_name.compare
             |> List.map ~f:(fun pkg_name ->
               Sexp.Atom (Dune_lang.Package_name.to_string pkg_name))) )
      ; ( "pins"
        , List
            (Dune_lang.Package_name.Map.to_list_map pins ~f:(fun pkg_name resolved_pkg ->
               let name = Dune_lang.Package_name.to_string pkg_name in
               let digest =
                 Resolved_package.digest resolved_pkg |> Dune_digest.to_string
               in
               Sexp.List [ Sexp.Atom name; Sexp.Atom digest ])) )
      ; ( "version_preference"
        , Atom
            (match version_preference with
             | Oldest -> "oldest"
             | Newest -> "newest") )
      ]
  ;;

  let action
        { target
        ; packages
        ; repos
        ; solver_env
        ; platform_overlays
        ; portable_lock_dir
        ; constraints
        ; selected_depopts
        ; pins
        ; version_preference
        }
        ~ectx:_
        ~eenv:_
    =
    let open Fiber.O in
    let* () = Fiber.return () in
    let* solver_result =
      Opam_solver.solve_lock_dir
        solver_env
        ~platform_overlays
        version_preference
        repos
        ~pins
        ~local_packages:packages
        ~constraints
        ~selected_depopts
        ~portable_lock_dir
    in
    match solver_result with
    | Error (`Manifest_error diagnostic) -> raise (User_error.E diagnostic)
    | Error (`Solve_error diagnostic) ->
      let context =
        (* The target may be in a sandbox: only look at the end of its path. *)
        match Path.Build.parent target |> Option.map ~f:Path.Build.basename with
        | Some dir when Filename.equal dir Filename.dev_tool_locks_dir_basename ->
          [ Pp.textf
              "Unable to lock the tool %S:"
              (Path.Build.basename target |> Filename.to_string)
          ]
        | Some _ | None -> []
      in
      User_error.raise (context @ [ diagnostic ])
    | Ok { pinned_packages; files; lock_dir; _ } ->
      let lock_dir_path = Path.build target in
      let+ lock_dir =
        Dune_pkg.Lock_dir.compute_missing_checksums ~pinned_packages lock_dir
      in
      Dune_pkg.Lock_dir.Write_disk.prepare
        ~portable_lock_dir
        ~lock_dir_path
        ~files
        lock_dir
      |> Dune_pkg.Lock_dir.Write_disk.commit
  ;;
end

module A = Action_ext.Make (Spec)

let lock_action
      ~target
      ~packages
      ~repos
      ~solver_env
      ~platform_overlays
      ~portable_lock_dir
      ~constraints
      ~selected_depopts
      ~pins
      ~version_preference
  =
  A.action
    { Spec.target
    ; packages
    ; repos
    ; solver_env
    ; platform_overlays
    ; portable_lock_dir
    ; constraints
    ; selected_depopts
    ; pins
    ; version_preference
    }
;;

let setup_solve_rule
      ~available_repos
      ~info
      ~target
      ~(lock_dir : Workspace.Lock_dir.t option)
      ~packages
      ~pins
      ~portable_lock_dir
  =
  let constraints, selected_depopts, version_preference =
    match lock_dir with
    | None -> [], [], None
    | Some { constraints; depopts; version_preference; _ } ->
      constraints, List.map depopts ~f:snd, version_preference
  in
  let version_preference =
    Option.value version_preference ~default:Version_preference.default
  in
  let { Action_builder.With_targets.build; targets } =
    (let open Action_builder.O in
     let+ packages = Action_builder.of_memo packages
     and+ repos =
       Action_builder.of_memo
         (Memo.of_thunk (fun () ->
            let open Memo.O in
            let* available_repos = available_repos in
            let repositories =
              match lock_dir with
              | Some lock_dir -> Workspace.Lock_dir.repositories lock_dir
              | None ->
                List.map Workspace.default_repositories ~f:(fun repo ->
                  Loc.none, Pkg_workspace.Repository.name repo)
            in
            let available_repos =
              Pkg_workspace.Repository.Name.Map.of_list_map_exn
                available_repos
                ~f:(fun repo -> Pkg_workspace.Repository.name repo, repo)
            in
            Opam_repo.resolve_repositories ~available_repos ~repositories
            |> Memo.of_non_reproducible_fiber))
     and+ solver_env_from_current_system =
       Action_builder.of_memo Lock_dir.Sys_vars.solver_env
     and+ dune_version = Action_builder.of_memo (Source_tree.root_dune_version ())
     and+ pins = Action_builder.of_memo pins in
     let solver_env =
       Workspace.Lock_dir.combined_solver_env
         lock_dir
         ~dune_version
         ~current_system:(Some solver_env_from_current_system)
     in
     let solve_for_platforms =
       match portable_lock_dir with
       | true -> [ Dune_pkg.Sys_poll.host_platform_exn solver_env_from_current_system ]
       | false -> []
     in
     let solver_env, platform_overlays =
       Opam_solver.base_solver_env_and_platforms
         solver_env
         ~solve_for_platforms
         ~portable_lock_dir
     in
     lock_action
       ~target
       ~packages
       ~repos
       ~solver_env
       ~platform_overlays
       ~portable_lock_dir
       ~constraints
       ~selected_depopts
       ~pins
       ~version_preference
     |> Action.Full.make
          ~can_go_in_shared_cache:false (* TODO: probably ok this allow this? *)
          ~sandbox:Sandbox_config.needs_sandboxing)
    |> Action_builder.with_no_targets
    |> Action_builder.With_targets.add_directories ~directory_targets:[ target ]
  in
  Rule.make ~info ~targets build
;;

(* CR-soon Alizter: This pin logic (extracting workspace pins, combining with
   project pins) is duplicated in bin/pkg/lock.ml. The pattern of
   Pin.DB.Workspace.extract and Pin.DB.combine_exn could be factored into a
   shared helper. *)
let resolve_pins (workspace : Workspace.t) ~names project_pins =
  let workspace_pins =
    Pin.DB.Workspace.of_stanza workspace.pins |> Pin.DB.Workspace.extract ~names
  in
  Memo.of_thunk (fun () ->
    Pin.DB.combine_exn workspace_pins project_pins
    |> Pin.Project.resolve
    |> Memo.of_reproducible_fiber)
;;

let project_pins () = Dune_load.projects () >>| Pin.Project.collect_all

let setup_lock_rules ~dir ~lock_dir : Gen_rules.t =
  let target = Path.Build.append_local dir lock_dir in
  let rules =
    let+ workspace = Workspace.workspace () in
    let lock_dir_path = Path.Source.of_local lock_dir in
    let packages =
      Dune_load.packages () >>| Dune_lang.Package.Name.Map.map ~f:Local_package.of_package
    in
    let pins =
      let* project_pins = project_pins () in
      let names =
        Dune_lang.Pin_stanza.Workspace.map workspace.pins
        |> String.Map.foldi ~init:[] ~f:(fun _repo_name pkg_map acc ->
          Dune_lang.Package_name.Map.foldi
            pkg_map
            ~init:acc
            ~f:(fun pkg_name ((loc, _url), _pkg) acc ->
              (loc, Dune_lang.Package_name.to_string pkg_name) :: acc))
      in
      resolve_pins workspace ~names project_pins
    in
    let portable_lock_dir =
      match Config.get Compile_time.portable_lock_dir with
      | `Enabled -> true
      | `Disabled -> false
    in
    Rules.of_rules
      [ setup_solve_rule
          ~available_repos:(Memo.return workspace.repos)
          ~info:Rule.Info.Internal
          ~target
          ~lock_dir:(Workspace.find_lock_dir workspace lock_dir_path)
          ~packages
          ~pins
          ~portable_lock_dir
      ]
  in
  let directory_targets = Path.Build.Map.singleton target Loc.none in
  Gen_rules.make ~directory_targets rules
;;

let setup_tool_lock_rule (workspace : Workspace.t) (group : Workspace.Tool_group.t) =
  let context =
    match group.lock_dir with
    | Lock_dir _ -> Context_name.default
    | Inherit { context = _, context; shared_packages = _ } -> context
  in
  let+ project_lock_dir =
    let+ path = Lock_dir.get_path context in
    Option.value path ~default:Lock_dir.default_source_path
    |> Workspace.lock_dir workspace
  in
  let lock_dir, project_pins =
    match group.lock_dir with
    | Lock_dir lock_dir ->
      ( { lock_dir with
          repositories =
            Option.first_some lock_dir.repositories project_lock_dir.repositories
        }
      , Memo.return Pin.DB.empty )
    | Inherit _ -> project_lock_dir, Memo.of_thunk project_pins
  in
  let packages =
    let+ package = Lock_dir.tool_group_package group in
    Package_name.Map.singleton package.name package
  in
  let pins = project_pins >>= resolve_pins workspace ~names:lock_dir.pins in
  let available_repos =
    let+ locked = Lock_dir.locked_repositories context in
    List.map workspace.repos ~f:(Opam_repo.at_locked_revision ~locked)
  in
  setup_solve_rule
    ~available_repos
    ~info:(Rule.Info.From_dune_file group.loc)
    ~target:(Lock_dir.tool_lock_dir (Workspace.Tool_group.name group))
    ~lock_dir:(Some lock_dir)
    ~packages
    ~pins
    ~portable_lock_dir:false
;;

let setup_tool_lock_rules () =
  let+ groups = Lock_dir.tool_groups () in
  let directory_targets =
    Path.Build.Map.of_list_map_exn groups ~f:(fun group ->
      Lock_dir.tool_lock_dir (Workspace.Tool_group.name group), group.loc)
  in
  let rules =
    let* workspace = Workspace.workspace () in
    Memo.parallel_map groups ~f:(setup_tool_lock_rule workspace) >>| Rules.of_rules
  in
  Gen_rules.make ~directory_targets rules
;;

let setup_lock_rules_with_source (workspace : Workspace.t) ~dir ~lock_dir =
  let lock_dir_src = Path.Source.append_local workspace.dir lock_dir in
  Fs_memo.dir_exists (Path.Outside_build_dir.In_source_dir lock_dir_src)
  >>| function
  | true -> Gen_rules.no_rules
  | false -> setup_lock_rules ~dir ~lock_dir
;;

let setup_rules ~components ~dir =
  let empty = Gen_rules.no_rules in
  match components with
  | [ ".lock" ] ->
    let* workspace = Workspace.workspace () in
    Lock_dir.lock_dirs_of_workspace workspace
    >>| Path.Source.Set.to_list
    >>= Memo.List.fold_left ~init:empty ~f:(fun rules lock_dir_path ->
      let lock_dir = Path.Source.to_local lock_dir_path in
      let+ lock_rule = setup_lock_rules_with_source workspace ~dir ~lock_dir in
      Gen_rules.combine rules lock_rule)
  | [ ".dev-tool-locks" ] when Path.Build.equal dir Lock_dir.tool_lock_dirs_root ->
    setup_tool_lock_rules ()
  | (".lock" | ".dev-tool-locks") :: _ :: _ ->
    Memo.return (Gen_rules.Redirect_to_parent Gen_rules.Rules.empty)
  | [] ->
    let sub_dirs = [ Filename.lock_dir_basename; Filename.dev_tool_locks_dir_basename ] in
    let build_dir_only_sub_dirs =
      Gen_rules.Build_only_sub_dirs.singleton ~dir @@ Subdir_set.of_list sub_dirs
    in
    Memo.return @@ Gen_rules.make ~build_dir_only_sub_dirs (Memo.return Rules.empty)
  | _ -> Memo.return empty
;;
