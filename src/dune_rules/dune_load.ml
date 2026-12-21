open Import
open Memo.O

module Dune_file_db = struct
  type t = Dune_file.t Path.Source.Map.t

  let make all =
    Path.Source.Map.of_list_map_exn all ~f:(fun dune_file ->
      Dune_file.dir dune_file, dune_file)
  ;;

  let per_context dune_files =
    Per_context.create_by_name ~name:"dune-file-db" (fun ctx ->
      Memo.lazy_ ~name:"dune-file-db" (fun () -> dune_files ctx >>| make)
      |> Memo.Lazy.force)
  ;;
end

type t =
  { dune_files : Dune_file.t list Per_context.t
  ; packages : Package.t Package.Name.Map.t
  ; projects : Dune_project.t list
  ; projects_by_root : Dune_project.t Path.Source.Map.t
  ; dune_file_by_dir : Dune_file_db.t Per_context.t
  ; mask : Only_packages.t
  }

type status =
  [ `Vendored
  | `Regular
  ]

module Projects_and_dune_files =
  Monoid.Product
    (Monoid.Appendable_list (struct
      type t = status * Dune_project.t
    end))
    (Monoid.Appendable_list (struct
         type t = Path.Source.t * Dune_project.t * Source.Dune_file.t
       end))

module Source_tree_map_reduce =
  Source_tree.Make_map_reduce_with_progress (Projects_and_dune_files)

module Package_map_traversals = Memo.Map (Package.Name.Map)

let eval_project_packages packages =
  Package_map_traversals.parallel_map packages ~f:(fun _name package ->
    let+ status =
      match Package.enabled_if package with
      | None -> Memo.return `Enabled
      | Some expr ->
        Blang_expand.eval expr ~dir:Path.root ~f:(fun ~source:_ pform ->
          match pform with
          | Var (Os v) -> Lock_dir.Sys_vars.(os_values poll v)
          | Var Architecture ->
            let+ arch = Memo.Lazy.force Lock_dir.Sys_vars.poll.arch in
            [ Value.String (Option.value ~default:"" arch) ]
          | _ ->
            Code_error.raise
              "unexpected pform in package enabled_if"
              [ "pform", Pform.to_dyn pform ])
        >>| (function
         | true -> `Enabled
         | false -> `Disabled)
    in
    package, status)
;;

let load () =
  let status dir =
    match Source_tree.Dir.status dir with
    | Vendored -> `Vendored
    | Normal | Data_only -> `Regular
  in
  let* projects, dune_files =
    let f dir : Projects_and_dune_files.t Memo.t =
      let path = Source_tree.Dir.path dir in
      let project = Source_tree.Dir.project dir in
      let projects =
        if Path.Source.equal path (Dune_project.root project)
        then Appendable_list.singleton (status dir, project)
        else Appendable_list.empty
      in
      let dune_files =
        match Source_tree.Dir.dune_file dir with
        | None -> Appendable_list.empty
        | Some d -> Appendable_list.singleton (path, project, d)
      in
      Memo.return (projects, dune_files)
    in
    Source_tree_map_reduce.map_reduce
      ~traverse:Source_dir_status.Set.all
      ~trace_event_name:"Dune load"
      ~f
  in
  let projects = Appendable_list.to_list_rev projects in
  let+ all_packages, vendored_packages =
    Memo.List.fold_left
      projects
      ~init:(Package.Name.Map.empty, Package.Name.Set.empty)
      ~f:(fun (acc_packages, vendored) (status, (project : Dune_project.t)) ->
        let+ packages =
          Dune_project.including_hidden_packages project |> eval_project_packages
        in
        let vendored =
          match status with
          | `Regular -> vendored
          | `Vendored ->
            Package.Name.Set.of_keys packages |> Package.Name.Set.union vendored
        in
        let acc_packages =
          Package.Name.Map.union acc_packages packages ~f:(fun name (a, _) (b, _) ->
            let loc_a = Package.loc a in
            let loc_b = Package.loc b in
            let compound =
              let msg =
                Pp.textf
                  "The package %S is defined more than once."
                  (Package.Name.to_string name)
              in
              match Loc.is_none loc_a, Loc.is_none loc_b with
              | false, false ->
                Compound_user_error.duplicate ~main_loc:loc_a ~previous_loc:loc_b msg
              | false, true ->
                [ Compound_user_error.make
                    ~main:(User_message.make ~loc:loc_a [ msg ])
                    ~related:[]
                ]
              | true, false ->
                [ Compound_user_error.make
                    ~main:(User_message.make ~loc:loc_b [ msg ])
                    ~related:[]
                ]
              | true, true -> []
            in
            User_error.raise
              ~compound
              [ Pp.textf
                  "The package %S is defined more than once:"
                  (Package.Name.to_string name)
              ; Pp.textf "- %s" (Loc.to_file_colon_line loc_a)
              ; Pp.textf "- %s" (Loc.to_file_colon_line loc_b)
              ])
        in
        acc_packages, vendored)
  in
  let mask = Only_packages.mask all_packages ~vendored:vendored_packages in
  let packages =
    Package.Name.Map.map ~f:fst all_packages |> Only_packages.filter_packages mask
  in
  let projects = List.rev_map projects ~f:snd in
  let dune_files =
    let without_ctx =
      Memo.lazy_ ~name:"dune-files-eval" (fun () ->
        let (_ : Package.Name.t Path.Source.Map.t) =
          match
            Package.Name.Map.values all_packages
            |> List.filter_map ~f:(fun (pkg, _) ->
              match Package.exclusive_dir pkg with
              | None -> None
              | Some d -> Some (d, pkg))
            |> Path.Source.Map.of_list_map ~f:(fun ((_loc, d), pkg) ->
              d, Package.name pkg)
          with
          | Ok s -> s
          | Error (dir, ((loc, _), p1), (_, p2)) ->
            let name p = Package.Name.to_string (Package.name p) in
            User_error.raise
              ~loc
              [ Pp.textf
                  "Directory %s cannot belong to package %s"
                  (Path.Source.to_string_maybe_quoted dir)
                  (name p1)
              ; Pp.textf "It already belongs to package %s" (name p2)
              ]
        in
        Dune_file.eval dune_files mask)
    in
    Per_context.create_by_name ~name:"dune-files" (fun ctx ->
      Memo.Lazy.create ~name:"dune-files-for-context" (fun () ->
        let* f = Memo.Lazy.force without_ctx in
        f ctx)
      |> Memo.Lazy.force)
    |> Staged.unstage
  in
  let dune_file_by_dir = Dune_file_db.per_context dune_files |> Staged.unstage in
  { dune_files
  ; mask
  ; dune_file_by_dir
  ; packages
  ; projects
  ; projects_by_root =
      Path.Source.Map.of_list_map_exn projects ~f:(fun project ->
        Dune_project.root project, project)
  }
;;

let load =
  let memo = Memo.lazy_ ~name:"dune_load" load in
  fun () -> Memo.Lazy.force memo
;;

let find_project ~dir =
  let+ { projects_by_root; _ } = load () in
  Find_closest_source_dir.find_by_dir_exn projects_by_root ~dir
;;

let stanzas_in_dir dir =
  if Path.Build.is_root dir
  then Memo.return None
  else (
    match Install.Context.of_path dir with
    | None -> Memo.return None
    | Some ctx ->
      let dir = Path.Build.drop_build_context_exn dir in
      let* { dune_file_by_dir; _ } = load () in
      let+ map = dune_file_by_dir ctx in
      Path.Source.Map.find map dir)
;;

let mask () =
  let+ { mask; _ } = load () in
  mask
;;

let packages () =
  let+ { packages; _ } = load () in
  packages
;;

let packages_of_project project =
  let+ { mask; _ } = load () in
  Dune_project.including_hidden_packages project |> Only_packages.filter_packages mask
;;

let dune_files context =
  let* t = load () in
  t.dune_files context
;;

let projects_by_root () =
  let+ t = load () in
  t.projects_by_root
;;

let projects () =
  let+ t = load () in
  t.projects
;;

let local_package project pkg =
  let+ template =
    match Dune_pkg.Local_package.template_file pkg with
    | None -> Memo.return None
    | Some file ->
      let path = Path.Outside_build_dir.In_source_dir file in
      Fs_memo.file_exists path
      >>= (function
       | false -> Memo.return None
       | true -> Fs_memo.file_contents path >>| fun contents -> Some (file, contents))
  in
  Dune_pkg.Local_package.of_package project pkg ~template
;;

let local_packages =
  let memo =
    Memo.lazy_ ~name:"local-packages" (fun () ->
      let* { projects; mask; _ } = load () in
      Memo.parallel_map projects ~f:(fun project ->
        Dune_project.including_hidden_packages project
        |> Only_packages.filter_packages mask
        |> Package_map_traversals.parallel_map ~f:(fun _name pkg ->
          local_package project pkg))
      >>| List.fold_left ~init:Package.Name.Map.empty ~f:Package.Name.Map.superpose)
  in
  fun () -> Memo.Lazy.force memo
;;

let project_pins =
  let memo =
    Memo.lazy_ ~name:"project-pins" (fun () ->
      let* { projects; _ } = load () in
      Memo.parallel_map projects ~f:(fun project ->
        let+ packages =
          Dune_project.including_hidden_packages project
          |> Package_map_traversals.parallel_map ~f:(fun _name pkg ->
            local_package project pkg)
        in
        project, packages)
      >>| Dune_pkg.Pin.Project.collect_all)
  in
  fun () -> Memo.Lazy.force memo
;;
