open Import
open Fiber.O

module Paths = struct
  let packages = Path.Local.of_string "packages"

  let package_root package_name =
    Package_name.to_string package_name |> Path.Local.relative packages
  ;;

  let package_dir package =
    Path.Local.relative
      (package_root (OpamPackage.name package))
      (OpamPackage.to_string package)
  ;;

  let files_dir package = Path.Local.relative (package_dir package) "files"
  let opam_file package = Path.Local.relative (package_dir package) "opam"
end

module Serializable = struct
  type t = string

  let equal = String.equal

  let to_dyn source =
    let open Dyn in
    variant "opam_repo_serializable" [ string source ]
  ;;

  let encode source =
    let open Encoder in
    record_fields [ field "source" string source ]
  ;;

  let decode =
    let open Decoder in
    fields
      (let+ source = field "source" string in
       source)
  ;;
end

type t =
  { source : Mount.backend
  ; loc : Loc.t
  ; serializable : Serializable.t option
  }

let to_dyn { source; loc; serializable } =
  Dyn.record
    [ "source", Mount.backend_to_dyn source
    ; "loc", Loc.to_dyn loc
    ; "serializable", Dyn.option Serializable.to_dyn serializable
    ]
;;

let equal { source; serializable; loc } t =
  Mount.equal_backend source t.source
  && Option.equal Serializable.equal serializable t.serializable
  && Loc.equal loc t.loc
;;

let serializable { serializable; _ } = serializable

let of_opam_repo_dir_path loc opam_repo_dir_path =
  (match Path.stat opam_repo_dir_path with
   | Error (Unix.ENOENT, _, _) ->
     User_error.raise
       ~loc
       [ Pp.textf "%s does not exist" (Path.to_string_maybe_quoted opam_repo_dir_path) ]
   | Error _ ->
     User_error.raise
       ~loc
       [ Pp.textf "could not read %s" (Path.to_string_maybe_quoted opam_repo_dir_path) ]
   | Ok { Unix.st_kind = S_DIR; _ } -> ()
   | Ok _ ->
     User_error.raise
       ~loc
       [ Pp.textf "%s is not a directory" (Path.to_string_maybe_quoted opam_repo_dir_path)
       ]);
  (let packages = Path.append_local opam_repo_dir_path Paths.packages in
   match Path.stat packages with
   | Ok { Unix.st_kind = S_DIR; _ } -> ()
   | Ok _ ->
     User_error.raise
       ~loc
       [ Pp.textf "%s is not a directory" (Path.to_string_maybe_quoted packages) ]
   | Error (Unix.ENOENT, _, _) ->
     User_error.raise
       ~loc
       [ Pp.textf
           "%s doesn't look like a path to an opam repository as it lacks a subdirectory \
            named \"packages\""
           (Path.to_string_maybe_quoted opam_repo_dir_path)
       ]
   | Error _ ->
     User_error.raise
       ~loc
       [ Pp.textf "could not read %s" (Path.to_string_maybe_quoted opam_repo_dir_path) ]);
  { source = Path opam_repo_dir_path; serializable = None; loc }
;;

let of_git_repo loc url =
  let+ at_rev =
    let* rev_store = Rev_store.get in
    OpamUrl.resolve_and_fetch_revision url ~loc rev_store >>| User_error.ok_exn
  in
  let serializable =
    Some
      (sprintf
         "%s#%s"
         (OpamUrl.base_url url)
         (Rev_store.Object.to_hex (Rev_store.At_rev.rev at_rev))
       |> OpamUrl.of_string
       |> OpamUrl.to_string)
  in
  { source = Git at_rev; serializable; loc }
;;

let at_locked_revision ~locked repo =
  let _, url = Workspace.Repository.opam_url repo in
  let revision url = Option.bind (OpamUrl.rev url) ~f:Rev_store.Object.of_sha1 in
  match
    List.filter_map locked ~f:(fun source ->
      match OpamUrl.of_string source with
      | exception Dune_lang.Url.Parse_error _ -> None
      | source ->
        if String.equal (OpamUrl.base_url source) (OpamUrl.base_url url)
        then revision source
        else None)
    |> List.sort_uniq ~compare:(fun a b ->
      String.compare (Rev_store.Object.to_hex a) (Rev_store.Object.to_hex b))
  with
  | [ locked ] when Option.is_none (revision url) ->
    Workspace.Repository.set_opam_url repo (OpamUrl.set_rev url locked)
  | _ -> repo
;;

let resolve_repositories ~available_repos ~repositories =
  repositories
  |> Fiber.parallel_map ~f:(fun (loc, name) ->
    match Workspace.Repository.Name.Map.find available_repos name with
    | None ->
      User_error.raise
        ~loc
        [ Pp.textf
            "Repository '%s' is not a known repository"
            (Workspace.Repository.Name.to_string name)
        ]
    | Some repo ->
      let loc, opam_url = Workspace.Repository.opam_url repo in
      (match OpamUrl.classify opam_url loc with
       | `Git -> of_git_repo loc opam_url
       | `Path path -> Fiber.return @@ of_opam_repo_dir_path loc path
       | `Archive ->
         User_error.raise
           ~loc
           [ Pp.textf
               "Repositories stored in archives (%s) are currently unsupported"
               (OpamUrl.to_string opam_url)
           ]))
;;

let content_digest t =
  match t.source with
  | Git repo -> Rev_store.At_rev.rev repo |> Rev_store.Object.to_hex |> Dune_digest.string
  | Path path -> Path_digest.digest_with_lstat path
;;

let load_opam_package_from_dir ~(dir : Path.t) package =
  let opam_file_path = Path.append_local dir (Paths.opam_file package) in
  match Fpath.exists (Path.to_string opam_file_path) with
  | false -> None
  | true ->
    let files_dir = Some (Paths.files_dir package) in
    let opam_file =
      let loc = Loc.in_file opam_file_path in
      loc, Opam_file.opam_file_of_path opam_file_path
    in
    Some (Resolved_package.local_fs package opam_file ~dir ~files_dir ~url:None)
;;

let load_packages_from_git rev_store opam_packages =
  let+ contents =
    List.map opam_packages ~f:(fun (file, _, _, _) -> file)
    |> Rev_store.content_of_files rev_store
  in
  List.map2
    opam_packages
    contents
    ~f:(fun (opam_file, package, rev, files_dir) contents ->
      let opam_file =
        let path = opam_file |> Rev_store.File.path |> Path.of_local in
        let loc = Loc.in_file path in
        loc, Opam_file.opam_file_of_string_exn ~contents path
      in
      Resolved_package.git_repo
        package
        opam_file
        rev
        ~files_dir:(Some files_dir)
        ~url:None)
;;

let all_packages_in_dir_at_path ~dir ~path loc =
  let dir = Path.append_local dir path in
  match Path.readdir_unsorted dir with
  | Ok version_dirs -> version_dirs
  | Error (Unix.ENOENT, _, _) -> []
  | Error e ->
    let err =
      if Path.Local.(path <> Paths.packages) then "package versions" else "packages"
    in
    User_error.raise
      ~loc
      [ Pp.textf
          "Unable to read %s from %s: %s"
          err
          (Path.to_string_maybe_quoted dir)
          (Unix_error.Detailed.to_string_hum e)
      ]
;;

let all_packages_versions_in_dir loc ~dir opam_package_name =
  let path = Paths.package_root opam_package_name in
  all_packages_in_dir_at_path ~dir ~path loc
  |> List.filter_map ~f:(fun name ->
    let pkg = OpamPackage.of_string (Filename.to_string name) in
    let opam_file_path = Path.append_local dir (Paths.opam_file pkg) in
    if Fpath.exists (Path.to_string opam_file_path) then Some pkg else None)
;;

let all_packages_versions_at_rev_at_path ~path rev =
  Rev_store.At_rev.directory_entries rev ~recursive:true path
  |> Rev_store.File.Set.to_list_filter_map ~f:(fun file ->
    let path = Rev_store.File.path file in
    let open Option.O in
    Path.Local.basename_opt path
    >>= fun basename ->
    match Filename.to_string basename with
    | "opam" ->
      let+ package =
        Path.Local.parent path
        >>| Path.Local.basename
        >>| Filename.to_string
        >>| OpamPackage.of_string
      in
      file, package
    | _ -> None)
;;

let all_packages_versions_at_rev rev opam_package_name =
  let path = Paths.package_root opam_package_name in
  all_packages_versions_at_rev_at_path ~path rev
;;

module Key = struct
  type t =
    | Directory of Path.t * OpamPackage.t
    | Git of Rev_store.File.t * OpamPackage.t * Rev_store.At_rev.t * Path.Local.t

  let opam_package = function
    | Directory (_, p) | Git (_, p, _, _) -> p
  ;;
end

let all_package_versions t opam_package_name : Key.t list =
  if not (Package_name.is_opam_compatible opam_package_name)
  then []
  else (
    match t.source with
    | Path dir ->
      all_packages_versions_in_dir t.loc ~dir opam_package_name
      |> List.map ~f:(fun pkg -> Key.Directory (dir, pkg))
    | Git rev ->
      all_packages_versions_at_rev rev opam_package_name
      |> List.map ~f:(fun (file, pkg) ->
        let files_dir = Paths.files_dir pkg in
        Key.Git (file, pkg, rev, files_dir)))
;;

let all_packages_versions_map ts opam_package_name =
  List.concat_map ts ~f:(fun t -> List.rev (all_package_versions t opam_package_name))
  |> List.fold_left ~init:OpamPackage.Version.Map.empty ~f:(fun acc key ->
    let version = OpamPackage.version (Key.opam_package key) in
    if OpamPackage.Version.Map.mem acc version
    then acc
    else OpamPackage.Version.Map.set acc version key)
;;

let load_keys keys =
  let from_git, from_dirs =
    List.partition_map keys ~f:(function
      | Key.Git (file, pkg, rev, files_dir) -> Left (file, pkg, rev, files_dir)
      | Key.Directory (dir, pkg) -> Right (dir, pkg))
  in
  let from_dirs =
    List.filter_map from_dirs ~f:(fun (dir, pkg) ->
      load_opam_package_from_dir ~dir pkg
      |> Option.map ~f:(fun resolved_package -> pkg, resolved_package))
  in
  let+ from_git =
    match from_git with
    | [] -> Fiber.return []
    | packages ->
      let* rev_store = Rev_store.get in
      let+ resolved_packages = load_packages_from_git rev_store packages in
      List.map2 resolved_packages packages ~f:(fun resolved_package (_, pkg, _, _) ->
        pkg, resolved_package)
  in
  from_dirs @ from_git
;;

let load_all_versions_by_keys ts =
  let+ resolved = OpamPackage.Version.Map.values ts |> load_keys in
  List.rev_map resolved ~f:(fun (opam_package, resolved_package) ->
    OpamPackage.version opam_package, resolved_package)
  |> OpamPackage.Version.Map.of_list_exn
;;

let load_all_versions ts opam_package_name =
  all_packages_versions_map ts opam_package_name |> load_all_versions_by_keys
;;

let load_version key =
  let+ resolved = load_keys [ key ] in
  match resolved with
  | [] -> None
  | [ (_, resolved) ] -> Some resolved
  | _ :: _ :: _ ->
    Code_error.raise "Opam_repo.load_version: one key gave several packages" []
;;

let packages_in_repo repo =
  let path = Paths.packages in
  match repo.source with
  | Git rev ->
    all_packages_versions_at_rev_at_path ~path rev
    |> List.map ~f:(fun (_opam_file, pkg) -> OpamPackage.name pkg)
    |> Package_name.Set.of_list
    |> Package_name.Set.to_list
  | Path dir ->
    all_packages_in_dir_at_path ~path ~dir repo.loc
    |> List.map ~f:(fun name -> OpamPackage.name_of_opam_string (Filename.to_string name))
;;

module Private = struct
  let create ~source:serializable =
    let packages_dir_path = Path.of_string "/" in
    { source = Path packages_dir_path; serializable; loc = Loc.none }
  ;;
end
