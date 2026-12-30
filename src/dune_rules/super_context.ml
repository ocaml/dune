open Import
open Memo.O

module Action_env = struct
  (* [with_local_bin_dirs] is [env] with [local_bin_dirs] added to [PATH],
     shared by the actions whose environment adds nothing to [PATH]. [env] and
     [local_bin_dirs] are kept for the others, whose entries go between the
     two. *)
  type t =
    { env : Env.t
    ; local_bin_dirs : Path.t list
    ; with_local_bin_dirs : Env.t
    }

  (* [with_local_bin_dirs] is determined by the other two fields, so it is
     deliberately not compared. The converse does not hold. *)
  let equal t { env; local_bin_dirs; with_local_bin_dirs = _ } =
    Env.equal t.env env && List.equal Path.equal t.local_bin_dirs local_bin_dirs
  ;;
end

type t =
  { context : Context.t
  ; host : t option
  ; artifacts : Artifacts.t Memo.t
  ; get_node : Path.Build.t -> Env_node.t Memo.t
  ; get_expander : Path.Build.t -> Expander.t Memo.t
  ; get_action_env : Path.Build.t -> Action_env.t Memo.t
  }

let hash t = Context.hash t.context
let equal : t -> t -> bool = phys_equal
let to_dyn_concise t = Context.to_dyn_concise t.context
let to_dyn t = Context.to_dyn t.context

let set_context context path =
  let path = Path.Build.drop_build_context_exn path in
  Path.Build.append_source (Context.build_dir context) path
;;

let artifacts_host_of ~host ~get_node ~dir =
  match host with
  | None -> get_node dir >>= Env_node.artifacts
  | Some host -> host.get_node (set_context host.context dir) >>= Env_node.artifacts
;;

let artifacts_host t ~dir = artifacts_host_of ~host:t.host ~get_node:t.get_node ~dir

let scope_host ~scope (context : Context.t) =
  match Context.for_host context with
  | None -> scope
  | Some host ->
    let* dir =
      let* scope = scope in
      let+ host = host in
      set_context host (Scope.root scope)
    in
    Scope.DB.find_by_dir dir
;;

let expander_for_artifacts ~context ~root_expander ~get_node ~dir =
  let external_env = get_node dir >>= Env_node.external_env in
  let scope = Scope.DB.find_by_dir dir in
  let scope_host = scope_host ~scope context in
  let+ project = Dune_file.find_project ~dir in
  Expander.extend_env root_expander ~env:external_env
  |> Expander.set_scope ~dir ~project ~scope ~scope_host
;;

let expander t ~dir = t.get_expander dir

let get_impl ~context ~context_env ~default_env ~root_expander ~artifacts ~get_node dir =
  let inherit_from =
    Memo.lazy_ ~name:"inherited-environment-node" (fun () ->
      Env_stanza_db.parent_or_project_root ~dir
      >>= function
      | `Project_root -> Memo.Lazy.force default_env
      | `Parent parent -> get_node parent)
  in
  let+ config_stanza =
    Env_stanza_db.in_dir ~dir >>| Option.value ~default:Dune_env.empty
  in
  let expander =
    Memo.lazy_ ~name:"expander-for-artifacts" (fun () ->
      expander_for_artifacts ~context ~root_expander ~get_node ~dir)
    |> Memo.Lazy.force
  in
  let profile = Context.profile context in
  let visible_packages = expander >>= Expander.visible_packages in
  let lockdir_bin_paths =
    let* packages = visible_packages in
    let* context = Context.host context in
    Pkg_rules.bin_paths_for_packages ~packages (Context.name context)
  in
  Env_node.make
    ~dir
    ~config_stanza
    ~inherit_from:(Some inherit_from)
    ~profile
    ~expander
    ~default_env:context_env
    ~default_artifacts:artifacts
    ~visible_packages
    ~lockdir_bin_paths
;;

let create ~context ~host_env_tree ~default_env ~root_expander ~artifacts ~context_env =
  let get_node =
    Memo.create_rec
      "env-nodes-memo"
      ~input:(module Path.Build)
      (fun get_node dir ->
         get_impl
           ~context
           ~context_env
           ~default_env
           ~root_expander
           ~artifacts
           ~get_node
           dir)
    |> Memo.exec
  in
  let get_expander =
    Memo.create
      "super-context-expanders"
      ~input:(module Path.Build)
      (fun dir ->
         let+ expander_for_artifacts =
           expander_for_artifacts ~context ~root_expander ~get_node ~dir
         in
         let artifacts_host = artifacts_host_of ~host:host_env_tree ~get_node ~dir in
         Expander.set_artifacts expander_for_artifacts ~artifacts_host)
    |> Memo.exec
  in
  let compiler_bin_paths =
    Memo.lazy_ ~name:"compiler-bin-paths" ~cutoff:(List.equal Path.equal) (fun () ->
      Context.host context >>| Context.name >>= Pkg_rules.compiler_bin_paths)
  in
  let get_action_env =
    Memo.create
      "super-context-action-env"
      ~input:(module Path.Build)
      ~cutoff:Action_env.equal
      (fun dir ->
         let* node = get_node dir in
         let+ env = Env_node.base_env node
         and+ local_bin_dirs = Env_node.local_bin_dirs node
         and+ compiler_bin_paths = Memo.Lazy.force compiler_bin_paths in
         (* The lock directory compiler, which [Context] adds to [PATH], is
            the one exception to the removal of build directory entries. *)
         let env =
           Global.remove_build_dir_from_env env
           |> Env_path.cons_multi ~dirs:compiler_bin_paths
         in
         { Action_env.env
         ; local_bin_dirs
         ; with_local_bin_dirs = Env_path.cons_multi env ~dirs:local_bin_dirs
         })
    |> Memo.exec
  in
  { context; host = host_env_tree; artifacts; get_node; get_expander; get_action_env }
;;

let extend_action_env t ~dir action =
  let open Action_builder.O in
  let+ (action : Action.Full.t) = action
  and+ { Action_env.env; local_bin_dirs; with_local_bin_dirs } =
    Action_builder.of_memo (t.get_action_env dir)
  in
  (* Cons path-like vars from the action's environment (bin-layout PATH,
     package-layout OCAMLPATH/etc.) onto the directory env so that both layout
     and system entries remain visible. Other vars from the action's environment
     overwrite dir env. *)
  let env =
    if Env.mem action.props.env ~var:Env_path.var
    then
      (* [(env (binaries ...))] is the most specific contributor to [PATH], so
         it is added last: a binary staged by [(deps (package ...))] must not
         shadow one the user bound explicitly. *)
      Install.Roots.extend_env_concat_path_vars env action.props.env
      |> Env_path.cons_multi ~dirs:local_bin_dirs
    else
      (* The action's environment adds nothing to [PATH], so every such action
         in the directory gets the same one: share it instead of building a
         copy each time. *)
      Install.Roots.extend_env_concat_path_vars with_local_bin_dirs action.props.env
  in
  Action.Full.add_env env action
;;

let execute_action_stdout t ~loc ~dir action =
  let action = extend_action_env t ~dir action in
  Rule.Anonymous_action.make ~loc ~dir action |> Build_system.execute_action_stdout
;;

let extend_action t ~dir action =
  extend_action_env t ~dir action
  |> Action_builder.map ~f:(fun action ->
    Action.Full.map action ~f:(function
      | Chdir _ as a -> a
      | a -> Chdir (Context.build_dir t.context, a)))
;;

let make_rule t ?mode ?loc ~dir { Action_builder.With_targets.build; targets } =
  let build = extend_action t build ~dir in
  let mode =
    (* Nothing in a locked package is promoted. *)
    match mode, Pkg_rules.package_of_artifact_path dir with
    | Some (Rule.Mode.Promote _), Some _ -> Some Rule.Mode.Ignore_source_files
    | mode, _ -> mode
  in
  Rule.make ?mode ~info:(Rule.Info.of_loc_opt loc) ~targets build
;;

let add_rule t ?mode ?loc ~dir build =
  let rule = make_rule t ?mode ?loc ~dir build in
  Rules.Produce.rule rule
;;

let add_rule_get_targets t ?mode ?loc ~dir build =
  let rule = make_rule t ?mode ?loc ~dir build in
  let+ () = Rules.Produce.rule rule in
  rule.targets
;;

let add_rules t ?loc ~dir builds = Memo.parallel_iter builds ~f:(add_rule ?loc t ~dir)

let add_alias_action t aliases ~dir ~loc action =
  let build = extend_action t action ~dir in
  Rules.Produce.Alias.add_action aliases ~loc build
;;

let resolve_program_memo t ~dir ?where ?hint ~loc bin =
  let* artifacts = artifacts_host t ~dir in
  Artifacts.binary ?hint ?where ~dir ~loc artifacts bin
;;

let resolve_program t ~dir ?where ?hint ~loc bin =
  Action_builder.of_memo @@ resolve_program_memo t ~dir ?where ?hint ~loc bin
;;

let fire_hooks env ~profile =
  let current_config = Dune_env.find env ~profile in
  let message_contents (msg : User_message.t) = msg.loc, msg.paragraphs in
  Option.iter current_config.error_on_use ~f:(fun msg ->
    let loc, paragraphs = message_contents msg in
    User_error.raise ?loc paragraphs);
  List.iter env.rules ~f:(fun (_, (config : Dune_env.config)) ->
    Option.iter config.warn_on_load ~f:(fun msg ->
      let loc, paragraphs = message_contents msg in
      User_warning.emit ?loc paragraphs))
;;

let make_default_env_node
      (context : Build_context.t)
      profile
      (env_nodes : Context.Env_nodes.t)
      ~root_env
      ~artifacts
  =
  let make ~inherit_from ~config_stanza =
    let config_stanza = Option.value config_stanza ~default:Dune_env.empty in
    let dir = context.build_dir in
    let expander =
      let* () = Memo.return () in
      Code_error.raise "[expander_for_artifacts] in [default_env] is undefined" []
    in
    let lockdir_bin_paths =
      let* () = Memo.return () in
      Code_error.raise "[lockdir_bin_paths] in [default_env] is undefined" []
    in
    fire_hooks config_stanza ~profile;
    Env_node.make
      ~dir
      ~inherit_from
      ~config_stanza
      ~profile
      ~expander
      ~default_env:root_env
      ~default_artifacts:artifacts
      ~visible_packages:(Memo.return Package.Name.Selection.All)
      ~lockdir_bin_paths
  in
  make
    ~config_stanza:env_nodes.context
    ~inherit_from:
      (Some
         (Memo.lazy_ ~name:"workspace-environment-node" (fun () ->
            make ~inherit_from:None ~config_stanza:env_nodes.workspace |> Memo.return)))
;;

let create ~(context : Context.t) ~(host : t option) ~packages =
  let context_name = Context.name context in
  let build_dir = Context.build_dir context in
  let env =
    Memo.lazy_ ~name:"super-context-environment" (fun () ->
      let* base =
        let* base = Context.base_env context in
        match host with
        | None -> Memo.return base
        | Some { context; _ } ->
          let+ env = Context.base_env context in
          (match Env.get env Env_path.var with
           | None -> Env.remove base ~var:Env_path.var
           | Some value -> Env.add base ~var:Env_path.var ~value)
      in
      let* stanzas = Dune_file.dune_files ~root:(Context_name.build_dir context_name) in
      Site_env.add_packages_env context_name ~base stanzas packages)
    |> Memo.Lazy.force
  in
  let artifacts = Artifacts_db.get context in
  let+ root_expander =
    let artifacts_host, host_build_dir =
      match Context.for_host context with
      | None -> artifacts, Memo.return build_dir
      | Some host -> host >>= Artifacts_db.get, host >>| Context.build_dir
    in
    let scope = Scope.DB.find_by_dir build_dir in
    let scope_host = host_build_dir >>= Scope.DB.find_by_dir in
    let+ project = Dune_file.find_project ~dir:build_dir in
    Expander.make_root ~project ~scope ~scope_host ~context ~env ~artifacts_host
  in
  (* Env node that represents the environment configured for the workspace. It
     is used as default at the root of every project in the workspace. *)
  let default_env =
    Memo.lazy_ ~name:"default_env" (fun () ->
      make_default_env_node
        (Context.build_context context)
        (Context.profile context)
        (Context.env_nodes context)
        ~root_env:env
        ~artifacts
      |> Memo.return)
  in
  create
    ~context
    ~default_env
    ~host_env_tree:host
    ~root_expander
    ~artifacts
    ~context_env:env
;;

let all =
  Memo.lazy_ ~name:"Super_context.all" (fun () ->
    let* packages = Dune_load.packages ()
    and* contexts = Context.DB.all () in
    let rec sctxs =
      lazy
        (Context_name.Map.of_list_map_exn contexts ~f:(fun (c : Context.t) ->
           Context.name c, Memo.Lazy.create ~name:"make_sctx" (fun () -> make_sctx c)))
    and make_sctx (context : Context.t) =
      let* host =
        match Context.for_host context with
        | None -> Memo.return None
        | Some h ->
          let+ sctx =
            h
            >>| Context.name
            >>| Context_name.Map.find_exn (Lazy.force sctxs)
            >>= Memo.Lazy.force
          in
          Some sctx
      in
      create ~host ~context ~packages
    in
    let module Context_map = Memo.Map (Context_name.Map) in
    Context_map.parallel_map (Lazy.force sctxs) ~f:(fun _ sctx -> Memo.Lazy.force sctx))
;;

let find name =
  let+ all = Memo.Lazy.force all in
  Context_name.Map.find all name
;;

let find_exn name =
  let+ all = Memo.Lazy.force all in
  Context_name.Map.find_exn all name
;;

let all_init_deferred () =
  Memo.Lazy.force all
  >>| Context_name.Map.values
  >>= Memo.parallel_iter ~f:(fun t -> t.artifacts >>= Artifacts.force)
;;

module As_memo_key = struct
  type nonrec t = t

  let equal = equal
  let hash = hash
  let to_dyn = to_dyn_concise

  module And_package_name = struct
    type nonrec t = t * Package.Name.t

    let hash = Tuple.T2.hash hash Package.Name.hash
    let equal (x1, y1) (x2, y2) = equal x1 x2 && Package.Name.equal y1 y2
    let to_dyn (s, p) = Dyn.Tuple [ to_dyn s; Package.Name.to_dyn p ]
  end
end

let () =
  Expander0.set_db (fun ~dir ->
    Context.DB.by_dir dir
    >>| Context.name
    >>= find_exn
    >>= expander ~dir
    >>| Expander.to_expander0)
;;

let context t = t.context
let env_node t ~dir = t.get_node dir

let program_env_by_dir t ~dir ~package_bin_dirs =
  let* node = env_node t ~dir in
  let* env = Env_node.base_env node in
  let* local_bin_dirs = Env_node.local_bin_dirs node in
  let+ lockdir_bin_paths =
    let* packages = expander t ~dir >>= Expander.visible_packages in
    let* context = Context.host t.context in
    Pkg_rules.bin_paths_for_packages ~packages (Context.name context)
  in
  Env_path.cons_multi env ~dirs:lockdir_bin_paths
  |> Env_path.cons_multi ~dirs:package_bin_dirs
  |> Env_path.cons_multi ~dirs:local_bin_dirs
;;

let context_env_by_dir t ~dir = env_node t ~dir >>= Env_node.context_env
