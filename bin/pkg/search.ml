open Import
module OpamFile = Dune_pkg.OpamFile
module OpamPackage = Dune_pkg.OpamPackage

let get_default_lock_dir_path () = Dune_rules.Lock_dir.default_source_path |> Path.source

let packages_in_repo ~query repo =
  let package_names = Opam_repo.packages_in_repo repo in
  let filtered_packages =
    match query with
    | None -> package_names
    | Some re ->
      List.filter package_names ~f:(fun name -> Re.execp re (Package_name.to_string name))
  in
  filtered_packages
  |> Fiber.parallel_map ~f:(fun name ->
    let open Fiber.O in
    let versions =
      Opam_repo.all_packages_versions_map [ repo ] name
      |> OpamPackage.Version.Map.bindings
      |> List.rev
    in
    let rec find_newest = function
      | [] -> Fiber.return None
      | (version, key) :: rest ->
        Opam_repo.load_version key
        >>= (function
         | None -> find_newest rest
         | Some resolved_pkg ->
           let opam_file = Resolved_package.opam_file resolved_pkg in
           let avoid =
             List.exists opam_file.flags ~f:(function
               | OpamFile.Pkgflag_AvoidVersion -> true
               | _ -> false)
           in
           if avoid then find_newest rest else Fiber.return (Some (version, resolved_pkg)))
    in
    let+ newest = find_newest versions in
    name, newest)
;;

let search_packages ~query () =
  let open Fiber.O in
  let* workspace = Memo.run (Workspace.workspace ()) in
  Pkg_common.error_if_pkg_management_disabled workspace;
  let* lock_dir_path = Dune_rules.Lock_dir.get_path Context_name.default |> Memo.run in
  let lock_dir_path =
    match lock_dir_path with
    | Some p -> p
    | None -> get_default_lock_dir_path ()
  in
  let* repos =
    Dune_pkg.Opam_repo.resolve_repositories
      ~available_repos:(Pkg_common.repositories_of_workspace workspace)
      ~repositories:(Pkg_common.repositories_of_lock_dir workspace ~lock_dir_path)
  in
  let* filtered =
    let re = Option.map ~f:(fun q -> Re.str q |> Re.no_case |> Re.compile) query in
    Fiber.parallel_map ~f:(packages_in_repo ~query:re) repos
  in
  let results =
    filtered
    |> List.concat
    |> List.filter_map ~f:(fun (name, version_pkg) ->
      Option.map ~f:(fun data -> name, data) version_pkg)
    |> List.fold_left
         ~init:Package_name.Map.empty
         ~f:(fun acc (name, ((v2, _pkg) as data)) ->
           match Package_name.Map.find acc name with
           | Some (v1, _) ->
             (* Replace with next repository's package only if it's a newer
             version, to respect the repository order. *)
             if OpamPackage.Version.compare v1 v2 < 0
             then Package_name.Map.set acc name data
             else acc
           | None -> Package_name.Map.set acc name data)
  in
  if Package_name.Map.is_empty results
  then (
    let msg =
      match query with
      | Some q -> Pp.textf "No packages found matching %S." q
      | None -> Pp.text "No packages found."
    in
    User_error.raise [ msg ])
  else (
    let results =
      let compare_opam_order (a, _) (b, _) =
        let a = Package_name.to_string a in
        let b = Package_name.to_string b in
        match String.compare (String.lowercase_ascii a) (String.lowercase_ascii b) with
        | Eq -> String.compare a b
        | c -> c
      in
      let bindings =
        Package_name.Map.to_list results |> List.sort ~compare:compare_opam_order
      in
      match query with
      | None -> bindings
      | Some query ->
        let exact, others =
          List.partition bindings ~f:(fun (name, _) ->
            String.equal (Package_name.to_string name) query)
        in
        exact @ others
    in
    [ Pp.enumerate results ~f:(fun (name, (version, resolved_pkg)) ->
        let synopsis =
          resolved_pkg |> Resolved_package.opam_file |> OpamFile.OPAM.synopsis
        in
        Pp.concat
          ~sep:Pp.space
          [ Pp.tag User_message.Style.Kwd (Pp.verbatim (Package_name.to_string name))
          ; Pp.verbatim (OpamPackage.Version.to_string version)
            |> Pp.tag User_message.Style.Hint
          ; Option.value ~default:"(no synopsis)" synopsis
            |> Pp.text
            |> Pp.tag User_message.Style.Details
          ])
    ]
    |> Console.print
    |> Fiber.return)
;;

let term =
  let+ builder = Common.Builder.term
  (* CR-someday Alizter: document this option *)
  and+ query = Arg.(value & pos 0 (some string) None & info [] ~docv:"QUERY" ~doc:None) in
  let builder = Common.Builder.forbid_builds builder in
  let _common, config = Common.init builder in
  Scheduler_setup.no_build_no_rpc ~config (search_packages ~query)
;;

let info =
  let doc = "Search for packages through repositories in workspace." in
  let man =
    [ `S "DESCRIPTION"
    ; `P
        "Searches through all the repositories configured in the default context's \
         workdir and prints the names of packages that match the given QUERY. QUERY can \
         also be a glob pattern as documented and used in the dependency specifications."
    ; `S "EXAMPLES"
    ; `Pre "  dune pkg search dune"
    ]
  in
  Cmd.info "search" ~doc ~man
;;

let command = Cmd.v info term
