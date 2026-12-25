open Import
open Memo.O

type t =
  { dune_file_dirs : Path.Local.t list
  ; packages : Package.t Package.Name.Map.t
  ; projects : Dune_project.t list
  ; mask : Only_packages.t
  }

type status =
  [ `Vendored
  | `Regular
  ]

let split_dir_in_context dir =
  match Path.Local.explode dir with
  | root :: name :: rest when Filename.equal root Filename.pkg_dir_basename ->
    Package.Name.of_string_opt (Filename.to_string name)
    |> Option.map ~f:(fun package -> package, rest)
  | _ -> None
;;

let package_of_dir_in_context dir = Option.map (split_dir_in_context dir) ~f:fst
let project_owner project = package_of_dir_in_context (Dune_project.root project)

let owning_package project ~dir =
  match project_owner project with
  | Some _ as owner -> owner
  | None -> Dune_project.exclusive_package project ~dir |> Option.map ~f:Package.Id.name
;;

let duplicate_package name a b =
  let loc_a = Package.loc a in
  let loc_b = Package.loc b in
  let compound =
    let msg =
      Pp.textf "The package %S is defined more than once." (Package.Name.to_string name)
    in
    match Loc.is_none loc_a, Loc.is_none loc_b with
    | false, false ->
      Compound_user_error.duplicate ~main_loc:loc_a ~previous_loc:loc_b msg
    | false, true ->
      [ Compound_user_error.make ~main:(User_message.make ~loc:loc_a [ msg ]) ~related:[]
      ]
    | true, false ->
      [ Compound_user_error.make ~main:(User_message.make ~loc:loc_b [ msg ]) ~related:[]
      ]
    | true, true -> []
  in
  User_error.raise
    ~compound
    [ Pp.textf "The package %S is defined more than once:" (Package.Name.to_string name)
    ; Pp.textf "- %s" (Loc.to_file_colon_line loc_a)
    ; Pp.textf "- %s" (Loc.to_file_colon_line loc_b)
    ]
;;

module Projects_and_dune_files =
  Monoid.Product
    (Monoid.Appendable_list (struct
      type t = status * Dune_project.t
    end))
    (Monoid.Appendable_list (struct
         type t = Path.Local.t
       end))

module Source_tree_map_reduce =
  Source_tree.Make_map_reduce_with_progress (Projects_and_dune_files)

module Mount_map_reduce = Source_tree.Dir.Make_map_reduce (Memo) (Projects_and_dune_files)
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
              "Dune_load.package_enabled: variable not allowed"
              [ "variable", Pform.to_dyn pform ])
        >>| (function
         | true -> `Enabled
         | false -> `Disabled)
    in
    package, status)
;;

let scan_dir dir : Projects_and_dune_files.t Memo.t =
  let path = Source_tree.Dir.source_path dir in
  let project = Source_tree.Dir.project dir in
  let projects =
    if Path.Local.equal path (Dune_project.root project)
    then (
      let status =
        match Source_tree.Dir.status dir with
        | Vendored -> `Vendored
        | Normal | Data_only -> `Regular
      in
      Appendable_list.singleton (status, project))
    else Appendable_list.empty
  in
  let dune_files =
    match Source_tree.Dir.dune_file dir with
    | None -> Appendable_list.empty
    | Some _ -> Appendable_list.singleton path
  in
  Memo.return (projects, dune_files)
;;

let scan_mount root =
  let+ projects, dune_file_dirs =
    Mount_map_reduce.map_reduce
      root
      ~traverse:Source_dir_status.Set.all
      ~trace_event_name:"Dune files"
      ~f:scan_dir
  in
  let projects = Appendable_list.to_list_rev projects in
  let (_ : Package.t Package.Name.Map.t) =
    List.fold_left projects ~init:Package.Name.Map.empty ~f:(fun acc (_, project) ->
      Dune_project.including_hidden_packages project
      |> Package.Name.Map.union acc ~f:duplicate_package)
  in
  List.rev_map projects ~f:snd, Appendable_list.to_list_rev dune_file_dirs
;;

let load () =
  let* projects, dune_file_dirs =
    Source_tree_map_reduce.map_reduce
      ~traverse:Source_dir_status.Set.all
      ~trace_event_name:"Dune load"
      ~f:(fun dir ->
        let path = Source_tree.Dir.path dir in
        match Path.Source.split_first_component path with
        | Some (name, _) when Filename.equal name Filename.pkg_dir_basename ->
          User_error.raise
            ~loc:(Loc.in_dir (Path.source path))
            [ Pp.textf
                "The directory %s is reserved for locked packages and cannot be part of \
                 the workspace."
                (Filename.to_string Filename.pkg_dir_basename)
            ]
        | Some _ | None -> scan_dir dir)
  in
  let projects = Appendable_list.to_list_rev projects
  and dune_file_dirs = Appendable_list.to_list_rev dune_file_dirs in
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
            duplicate_package name a b)
        in
        acc_packages, vendored)
  in
  let mask = Only_packages.mask all_packages ~vendored:vendored_packages in
  let packages =
    Package.Name.Map.map ~f:fst all_packages |> Only_packages.filter_packages mask
  in
  let projects = List.rev_map projects ~f:snd in
  let (_ : Package.Name.t Path.Local.Map.t) =
    match
      Package.Name.Map.values all_packages
      |> List.filter_map ~f:(fun (pkg, _) ->
        match Package.exclusive_dir pkg with
        | None -> None
        | Some d -> Some (d, pkg))
      |> Path.Local.Map.of_list_map ~f:(fun ((_loc, d), pkg) -> d, Package.name pkg)
    with
    | Ok s -> s
    | Error (dir, ((loc, _), p1), (_, p2)) ->
      let name p = Package.Name.to_string (Package.name p) in
      User_error.raise
        ~loc
        [ Pp.textf
            "Directory %s cannot belong to package %s"
            (Path.Local.to_string_maybe_quoted dir)
            (name p1)
        ; Pp.textf "It already belongs to package %s" (name p2)
        ]
  in
  { dune_file_dirs; mask; packages; projects }
;;

let load =
  let memo = Memo.lazy_ ~name:"dune_load" load in
  fun () -> Memo.Lazy.force memo
;;

let workspace () =
  let+ { projects; dune_file_dirs; _ } = load () in
  projects, dune_file_dirs
;;

let mask () =
  let+ { mask; _ } = load () in
  mask
;;

let packages () =
  let+ { packages; _ } = load () in
  packages
;;

let projects () =
  let+ t = load () in
  t.projects
;;

(* The packages whose stanzas a project keeps: those selected on the command
   line in the workspace, and only its owner, when enabled, in a mount. *)
let stanza_mask =
  Memo.create
    "project-stanza-mask"
    ~input:(module Dune_project)
    (fun project ->
       match project_owner project with
       | None -> mask ()
       | Some owner ->
         let packages = Dune_project.including_hidden_packages project in
         let selected =
           match Package.Name.Map.find packages owner with
           | None -> Package.Name.Map.empty
           | Some package -> Package.Name.Map.singleton owner package
         in
         let+ packages = eval_project_packages selected in
         Package.Name.Map.filter_map packages ~f:(function
           | package, `Enabled -> Some package
           | _, `Disabled -> None)
         |> Only_packages.of_packages)
  |> Memo.exec
;;

let packages_of_project project =
  let+ mask = stanza_mask project in
  Dune_project.including_hidden_packages project |> Only_packages.filter_packages mask
;;

let project_vendored_warnings project =
  match project_owner project with
  | Some (_ : Package.Name.t) -> Memo.return true
  | None -> Dune_project.root project |> Path.Source.of_local |> Source_tree.is_vendored
;;
