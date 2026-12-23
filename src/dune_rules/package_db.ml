open Import
open Memo.O

type any_package =
  | Local of Package.t
  | Installed of Dune_package.t
  | Build of unit Action_builder.t

let find_package ctx pkg =
  let* packages = Dune_load.packages () in
  match Package.Name.Map.find packages pkg with
  | Some p -> Memo.return (Some (Local p))
  | None ->
    Pkg_rules.lock_dir_active ctx
    >>= (function
     | true ->
       Pkg_rules.find_package ctx pkg
       >>| (function
        | None -> None
        | Some b -> Some (Build b))
     | false ->
       let* findlib = Findlib.create ctx in
       Findlib.find_root_package findlib pkg
       >>= (function
        | Ok p -> Memo.return @@ Some (Installed p)
        | Error (Invalid_dune_package user_message) ->
          User_error.raise [ User_message.pp user_message ]
        | Error Not_found -> Memo.return None))
;;

let expand_package_set ~with_pps context package_names =
  Memo.map_reduce_seq
    (Package.Name.Set.to_seq package_names)
    ~empty:package_names
    ~combine:Package.Name.Set.union
    ~f:(fun package_name ->
      (* Find all the libraries present in a given package. *)
      let+ libs =
        find_package context package_name
        >>= function
        | None -> Memo.return []
        | Some (Installed { entries; _ }) ->
          let* lib_db = Scope.DB.public_libs context in
          Lib_name.Map.keys entries |> Memo.List.filter_map ~f:(Lib.DB.find lib_db)
        | Some (Local pkg) ->
          let* { Scope.DB.Lib_entry.Set.libraries; deprecated_library_names } =
            Scope.DB.lib_entries_of_package context (Package.name pkg)
          in
          let+ redirected =
            let* lib_db = Scope.DB.public_libs context in
            Memo.List.filter_map deprecated_library_names ~f:(fun redirect ->
              Lib.DB.find lib_db (Deprecated_library_name.old_public_name redirect))
          in
          List.map libraries ~f:Lib.Local.to_lib @ redirected
        | Some (Build _) ->
          (* We cannot know the libraries of a given dune pkg package so
             easily, however the dependency on that package already expands
             correctly to include the closure we are after. *)
          Memo.return []
      in
      Lib.descriptive_closure libs ~with_pps ~for_:Compilation_mode.Ocaml
      |> List.filter_map ~f:(fun lib -> Lib_info.package (Lib.info lib))
      |> Package.Name.Set.of_list)
;;

let section_of_any_package_site any_package pkg_name loc site =
  let sites =
    match any_package with
    | Build _ ->
      (* TODO We should be able to extract this information after the package
         is built *)
      Site.Map.empty
    | Local p -> Package.sites p
    | Installed p -> p.sites
  in
  match Site.Map.find sites site with
  | Some section -> section
  | None ->
    User_error.raise
      ~loc
      [ Pp.textf
          "Package %s doesn't define a site %s"
          (Package.Name.to_string pkg_name)
          (Site.to_string site)
      ]
;;

let section_of_site t ~loc ~pkg:pkg_name ~site =
  find_package t pkg_name
  >>| function
  | None ->
    User_error.raise
      ~loc
      [ Pp.textf "The package %s is not found" (Package.Name.to_string pkg_name) ]
  | Some pkg -> section_of_any_package_site pkg pkg_name loc site
;;
