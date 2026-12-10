open Import

let () = Inline_tests.linkme

type build_system =
  { contexts : Context.t list
  ; scontexts : Super_context.t Context_name.Map.t
  }

let implicit_default_alias dir =
  match Path.Build.drop_build_context dir with
  | None -> Memo.return None
  | Some _ ->
    let open Memo.O in
    Pkg_rules.source_tree_dir ~dir
    >>| (function
     | None -> None
     | Some src_dir ->
       let default_alias =
         let dune_version =
           Source_tree.Dir.project src_dir |> Dune_project.dune_version
         in
         if dune_version >= (2, 0) then Alias0.all else Alias0.install
       in
       Some (Action_builder.ignore (Alias_rec.dep_on_alias_rec default_alias dir)))
;;

let execution_parameters ~sandbox_actions =
  let f path =
    let open Memo.O in
    let* ep = Execution_parameters.default in
    let ep =
      if sandbox_actions then Execution_parameters.set_sandbox_actions true ep else ep
    in
    match Dpath.Target_dir.of_target path with
    | Regular (With_context (context, source))
    | Anonymous_action (With_context (context, source)) ->
      if Context_name.equal context Private_context.t.name
      then (
        match Path.Build.explode path |> Filename.L.to_string with
        | _ :: _ :: ".dev-tool" :: _ ->
          Memo.return (Execution_parameters.set_use_sandbox_policy true ep)
        | _ -> Memo.return ep)
      else if
        Context_name.equal context Fetch_rules.context.name
        || Context_name.equal context Lock_dir.context.name
      then Memo.return ep
      else (
        match Install.Context.analyze_path context source with
        | Install _ | Invalid -> Memo.return ep
        | Normal (context, source) ->
          let path = Path.Build.append_source (Context_name.build_dir context) source in
          let* ep, locked =
            match Pkg_rules.package_of_artifact_path path with
            | None -> Memo.return (ep, Pkg_rules.Not_locked)
            | Some name ->
              (* A locked package has no source tree to promote into. *)
              let+ locked = Pkg_rules.find_locked context name in
              Execution_parameters.set_promotion false ep, locked
          in
          (match locked with
           | Opaque _ -> Memo.return (Execution_parameters.set_use_sandbox_policy true ep)
           | Native _ | Not_locked ->
             Per_context.valid context
             >>= (function
              | false -> Memo.return ep
              | true ->
                let+ project = Dune_file.find_project ~dir:path in
                Dune_project.update_execution_parameters project ep)))
    | Regular Root | Anonymous_action Root | Invalid _ -> Memo.return ep
  in
  let memo =
    Memo.create
      "execution-parameters-of-dir"
      ~input:(module Path.Build)
      ~cutoff:Execution_parameters.equal
      f
  in
  fun ~dir -> Memo.exec memo dir
;;

let init ~sandbox_actions ~sandboxing_preference () : unit =
  let promote_source ~chmod ~delete_dst_if_it_is_a_directory ~src ~dst =
    let open Fiber.O in
    let* ctx = Path.Build.parent_exn src |> Context.DB.by_dir |> Memo.run in
    let conf = Artifact_substitution.Conf.of_context ctx in
    let src = Path.build src in
    let dst = Path.source dst in
    Artifact_substitution.copy_file
      ~chmod
      ~delete_dst_if_it_is_a_directory
      ~src
      ~dst
      ~conf
      ()
  in
  let contexts =
    Memo.lazy_ ~name:"build-context-types" (fun () ->
      let open Memo.O in
      let+ contexts = Workspace.workspace () >>| Workspace.build_contexts in
      let open Build_config.Context_type in
      Context_name.Map.of_list_exn
        ((Private_context.t.name, Empty)
         :: (Install.Context.install_context.name, Empty)
         :: (Fetch_rules.context.name, Empty)
         :: (Lock_dir.context.name, With_sources { internal_dirs = Filename.Set.empty })
         :: List.map contexts ~f:(fun { Build_context.name; build_dir = _ } ->
           name, With_sources { internal_dirs = Gen_rules.internal_dirs })))
  in
  Build_config.set
    { Build_config.contexts
    ; sandboxing_preference
    ; promote_source
    ; rule_generator = Gen_rules.gen_rules
    ; implicit_default_alias
    ; execution_parameters = execution_parameters ~sandbox_actions
    ; source_tree =
        (module struct
          module Dir = Source_tree.Dir

          let find_dir = Source_tree.find_build_dir
        end)
    }
;;

let get () =
  let open Memo.O in
  let* contexts = Context.DB.all () in
  let* scontexts = Memo.Lazy.force Super_context.all in
  let* () = Super_context.all_init_deferred () in
  Memo.return { contexts; scontexts }
;;

let find_context_exn t ~name =
  match List.find t.contexts ~f:(fun c -> Context_name.equal (Context.name c) name) with
  | Some ctx -> ctx
  | None ->
    User_error.raise [ Pp.textf "Context %S not found!" (Context_name.to_string name) ]
;;

let find_scontext_exn t ~name =
  match Context_name.Map.find t.scontexts name with
  | Some ctx -> ctx
  | None ->
    User_error.raise [ Pp.textf "Context %S not found!" (Context_name.to_string name) ]
;;
