open Import
open Memo.O

include struct
  open Dune_pkg
  module Package_variable = Package_variable
  module Substs = Substs
  module Checksum = Checksum
  module Source = Source
  module Build_command = Lock_dir.Build_command
  module Pkg_info = Lock_dir.Pkg_info
  module Depexts = Lock_dir.Depexts
  module Dune_dep = Dune_dep
end

module Variable = struct
  type value = OpamVariable.variable_contents =
    | B of bool
    | S of string
    | L of string list

  type t = Package_variable_name.t * value

  let value_repr =
    Repr.variant
      "package-variable-value"
      [ Repr.case "Bool" Repr.bool ~proj:(function
          | B b -> Some b
          | _ -> None)
      ; Repr.case "String" Repr.string ~proj:(function
          | S s -> Some s
          | _ -> None)
      ; Repr.case "Strings" (Repr.list Repr.string) ~proj:(function
          | L xs -> Some xs
          | _ -> None)
      ]
  ;;

  let repr = Repr.pair Package_variable_name.repr value_repr

  let dune_value : value -> Value.t list = function
    | B b -> [ String (Bool.to_string b) ]
    | S s -> [ String s ]
    | L s -> List.map s ~f:(fun x -> Value.String x)
  ;;
end

module Package_universe = struct
  (* A context or tool owns the targets for every package in its lock. *)
  type t =
    | Dependencies of Context_name.t
    | Tool of Dune_pkg.Tool_name.t

  let equal a b =
    match a, b with
    | Dependencies a, Dependencies b -> Context_name.equal a b
    | Tool a, Tool b -> Dune_pkg.Tool_name.equal a b
    | _ -> false
  ;;

  let hash t =
    match t with
    | Dependencies context_name ->
      Tuple.T2.hash Int.hash Context_name.hash (0, context_name)
    | Tool name -> Tuple.T2.hash Int.hash Dune_pkg.Tool_name.hash (1, name)
  ;;

  let repr =
    Repr.variant
      "package-universe"
      [ Repr.case
          "Dependencies"
          (Repr.view Repr.string ~to_:Context_name.to_string)
          ~proj:(function
          | Dependencies context -> Some context
          | Tool _ -> None)
      ; Repr.case "Tool" (Repr.abstract Dune_pkg.Tool_name.to_dyn) ~proj:(function
          | Tool name -> Some name
          | Dependencies _ -> None)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  let context_name = function
    | Dependencies context_name -> context_name
    | Tool _ ->
      (* Tools can only be built in the default context. *)
      Context_name.default
  ;;

  let lock_dir_with_path = function
    | Dependencies ctx -> Lock_dir.get_with_path ctx
    | Tool name ->
      let+ lock_dir = Lock_dir.of_tool name in
      Path.external_ (Lock_dir.tool_external_lock_dir name), lock_dir
  ;;
end

module Backing = Source_tree_file.Backing

let package_of_artifact_path path =
  match Path.Build.split_first_component path with
  | None -> None
  | Some (_, dir) -> Dune_load.package_of_dir_in_context dir
;;

let install_prefix path =
  let context = Install.Context.of_path path |> Option.value_exn in
  match package_of_artifact_path path with
  | None -> Install.Context.dir ~context
  | Some locked ->
    (* The workspace install directory holds workspace packages only. *)
    Install_layout.root context (Package.Name.Set.singleton locked)
;;

let project_output_root context project =
  Path.Build.append_local (Context_name.build_dir context) (Dune_project.root project)
;;

let pkg_dir context =
  Path.Build.relative_fname (Context_name.build_dir context) Filename.pkg_dir_basename
;;

let tree_root_of_dir context dir =
  match Dune_load.package_of_dir_in_context dir with
  | None -> Context_name.build_dir context
  | Some owner -> Path.Build.relative (pkg_dir context) (Package.Name.to_string owner)
;;

module Context_and_package = struct
  type t = Context_name.t * Package.Name.t

  let to_dyn = Tuple.T2.to_dyn Context_name.to_dyn Package.Name.to_dyn
  let equal = Tuple.T2.equal Context_name.equal Package.Name.equal
  let hash = Tuple.T2.hash Context_name.hash Package.Name.hash
end

module Source_input = struct
  type t =
    { files : Path.Local.t list
    ; directories : Path.Local.t list
    }

  let empty = { files = []; directories = [] }

  let of_dir local files subdirs =
    { files =
        Filename.Array.Set.to_list_map files ~f:(Path.Local.relative_fname local)
        @ List.concat_map subdirs ~f:(fun t -> t.files)
    ; directories = local :: List.concat_map subdirs ~f:(fun t -> t.directories)
    }
  ;;

  let files_at t root =
    List.map t.files ~f:(fun local -> Path.append_local root local, local)
  ;;
end

(* Selected lock packages use the context's [.pkg/<name>] subtree. Source
   snapshots are prepared independently in [_fetch]; opaque recipes install
   under [_install] within the package mount. Dev tools and their unshared
   dependencies retain their private package directories. *)
module Paths = struct
  (* The [paths] of a package are the information about the artifacts
     that we know {e without} executing any commands. *)
  type 'a t =
    { source_dir : 'a
    ; target_dir : 'a
    ; name : Package.Name.t
    ; install_roots : 'a Install.Roots.t Lazy.t
    ; install_paths : 'a Install.Paths.t Lazy.t
    }

  let map_path t ~f =
    { t with
      source_dir = f t.source_dir
    ; target_dir = f t.target_dir
    ; install_roots = Lazy.map ~f:(Install.Roots.map ~f) t.install_roots
    ; install_paths = Lazy.map ~f:(Install.Paths.map ~f) t.install_paths
    }
  ;;

  let install_roots ~target_dir ~relative =
    Install.Roots.opam_from_prefix ~relative target_dir
  ;;

  let install_paths roots package ~relative = Install.Paths.make ~relative ~package ~roots

  let of_dirs name ~source_dir ~target_dir ~relative =
    let install_roots = lazy (install_roots ~target_dir ~relative) in
    let install_paths = lazy (install_paths (Lazy.force install_roots) name ~relative) in
    { source_dir; target_dir; name; install_paths; install_roots }
  ;;

  let with_prefix t target_dir =
    of_dirs t.name ~source_dir:t.source_dir ~target_dir ~relative:Path.relative
  ;;

  let make universe name =
    let universe_root =
      match (universe : Package_universe.t) with
      | Dependencies ctx -> pkg_dir ctx
      | Tool name -> Pkg_dev_tool.universe_install_path name
    in
    let root = Path.Build.relative universe_root (Package.Name.to_string name) in
    let source_dir, target_dir =
      match universe with
      | Dependencies _ -> root, Path.Build.relative root "_install"
      | Tool _ -> Path.Build.relative root "source", Path.Build.relative root "target"
    in
    of_dirs name ~source_dir ~target_dir ~relative:Path.Build.relative
  ;;

  let make_install_cookie target_dir ~relative = relative target_dir "cookie"

  let install_cookie' target_dir =
    make_install_cookie target_dir ~relative:Path.Build.relative
  ;;

  let install_cookie t = make_install_cookie t.target_dir ~relative:Path.relative

  let install_file t =
    Path.Build.relative
      t.source_dir
      (sprintf "%s.install" (Package.Name.to_string t.name))
  ;;

  let config_file t =
    Path.Build.relative t.source_dir (sprintf "%s.config" (Package.Name.to_string t.name))
  ;;

  let install_paths t = Lazy.force t.install_paths
  let install_roots t = Lazy.force t.install_roots
end

module Candidate = struct
  type t =
    { lock_pkg : Dune_pkg.Lock_dir.Pkg.t
    ; universe : Package_universe.t
    ; depends : Dune_pkg.Lock_dir.Dependency.t list
    ; build : Build_command.t option
    ; install : Dune_lang.Action.t option
    ; files_dir : Path.t
    ; paths : Path.Build.t Paths.t
    }

  let name t = t.lock_pkg.info.name

  let source_loc t =
    match t.lock_pkg.info.source with
    | None -> Loc.none
    | Some source -> fst source.url
  ;;

  let source_root t =
    match t.lock_pkg.info.source with
    | None -> Memo.return None
    | Some source ->
      let+ kind = Lock_dir.source_kind source >>| User_error.ok_exn in
      let root =
        match kind with
        | `Local (`Directory, path) -> Backing.Fs path
        | `Local (`File, _) | `Fetch ->
          let dir = Fetch_rules.make_target ~kind:Dir source in
          Backing.Build
            (match source.subpath with
             | None -> dir
             | Some subpath -> Path.Build.append_local dir subpath)
      in
      Some root
  ;;

  (* [source_root], checked: a subpath of a fetched source must be one of its
     directories. Fetches the source. *)
  let fetched_source_root t =
    let* root = source_root t in
    match root, t.lock_pkg.info.source with
    | Some (Backing.Build dir), Some { subpath = Some subpath; url = loc, _; _ } ->
      let error what =
        User_error.raise
          ~loc:(Dune_pkg.Lock_dir.loc_in_source_tree loc)
          [ Pp.textf "subpath %S %s in the source" (Path.Local.to_string subpath) what ]
      in
      Build_system.directory_target_contents_opt ~dir
      >>= (function
       | Some _ -> Memo.return root
       | None ->
         Build_system.file_exists (Path.build dir)
         >>| (function
          | true -> error "is not a directory"
          | false -> error "does not exist"))
    | _ -> Memo.return root
  ;;

  let install_dir t = t.paths.target_dir
  let artifact_root t = Path.Build.parent_exn (install_dir t)

  let dependencies t =
    Package.Name.Set.of_list_map
      t.depends
      ~f:(fun (dep : Dune_pkg.Lock_dir.Dependency.t) -> dep.name)
  ;;
end

type locked =
  | Native of Candidate.t * Source_tree.Dir.t
  | Opaque of Candidate.t
  | Not_locked

let relocate action =
  let string_with_vars =
    String_with_vars.map_loc ~f:Dune_pkg.Lock_dir.loc_in_source_tree
  in
  let slang = Slang.map_loc ~f:Dune_pkg.Lock_dir.loc_in_source_tree in
  let blang = Slang.Blang.map_loc ~f:Dune_pkg.Lock_dir.loc_in_source_tree in
  Dune_lang.Action.map action ~string_with_vars ~slang ~blang
;;

let relocate_build b =
  match (b : Build_command.t) with
  | Dune -> Build_command.Dune
  | Action a -> Build_command.Action (relocate a)
;;

let universe_candidates =
  let memo =
    Memo.create
      "package-candidates"
      ~input:(module Package_universe)
      (fun universe ->
         let+ lock_dir_path, lock_dir = Package_universe.lock_dir_with_path universe
         and+ platform = Lock_dir.Sys_vars.solver_env in
         Dune_pkg.Lock_dir.packages_on_platform lock_dir ~platform
         |> Package.Name.Map.map ~f:(fun (lock_pkg : Dune_pkg.Lock_dir.Pkg.t) ->
           let version =
             Option.some_if
               (Dune_pkg.Lock_dir.uses_versioned_paths lock_dir)
               lock_pkg.info.version
           in
           let files_dir =
             Dune_pkg.Lock_dir.Pkg.files_dir
               lock_pkg.info.name
               version
               ~lock_dir:lock_dir_path
           in
           let choose choice =
             Dune_pkg.Lock_dir.Conditional_choice.choose_for_platform choice ~platform
           in
           { Candidate.lock_pkg
           ; universe
           ; depends = choose lock_pkg.depends |> Option.value ~default:[]
           ; build = choose lock_pkg.build_command |> Option.map ~f:relocate_build
           ; install = choose lock_pkg.install_command |> Option.map ~f:relocate
           ; files_dir
           ; paths = Paths.make universe lock_pkg.info.name
           }))
  in
  Memo.exec memo
;;

let candidates context =
  Lock_dir.lock_dir_active context
  >>= function
  | false -> Memo.return Package.Name.Map.empty
  | true -> universe_candidates (Dependencies context)
;;

let locked_package_names context = candidates context >>| Package.Name.Map.keys

let find_candidate context name =
  let+ candidates = candidates context in
  Package.Name.Map.find candidates name
;;

let listing root =
  let rec loop local =
    let dir = Backing.append_local root local in
    let* contents = Backing.dir_contents dir in
    match contents with
    | Error error -> Memo.return (Error error)
    | Ok None ->
      (match dir with
       | Backing.Build dir ->
         Code_error.raise
           "Package source directory was not produced"
           [ "dir", Path.Build.to_dyn dir ]
       | Fs dir ->
         Memo.return
           (Error (Unix.ENOENT, "readdir", Path.Outside_build_dir.to_string dir)))
    | Ok (Some (files, dirs)) ->
      let+ subdirs =
        Filename.Array.Set.to_list dirs
        |> Memo.List.map ~f:(fun dir -> loop (Path.Local.relative_fname local dir))
      in
      let open Result.O in
      let+ subdirs = Result.List.all subdirs in
      Source_input.of_dir local files subdirs
  in
  loop Path.Local.root
;;

let listing =
  let memo = Memo.create "package-source-listing" ~input:(module Backing) listing in
  fun ~loc root ->
    let+ contents = Memo.exec memo root in
    match contents with
    | Ok contents -> contents
    | Error error -> Backing.unreadable ~loc root error
;;

(* Source-tree overlays are staged through the [_lock] context, as rules may
   only depend on build or external paths. That context copies only what the
   source tree keeps, so the overlay is listed from the source tree too. *)
let rec staged_lock_dir_files local dir =
  let+ subdirs =
    Source_tree.Dir.sub_dirs dir
    |> Filename.Array.Map.to_list
    |> Memo.List.map ~f:(fun (name, sub) ->
      Source_tree.Dir.sub_dir_as_t sub
      >>= staged_lock_dir_files (Path.Local.relative_fname local name))
  in
  Source_input.of_dir local (Source_tree.Dir.filenames dir) subdirs
;;

(* The files of the package in its lock directory; the directory is absent
   when there are none. *)
let lock_dir_files candidate =
  let { Candidate.files_dir; _ } = candidate in
  let backed root =
    let loc = Candidate.source_loc candidate in
    Backing.dir_contents root
    >>= function
    | Ok None -> Memo.return Source_input.empty
    | Error error -> Backing.unreadable ~loc root error
    | Ok (Some _) -> listing ~loc root
  in
  match files_dir with
  | In_build_dir dir -> backed (Build dir)
  | External dir -> backed (Fs (External dir))
  | In_source_tree dir ->
    Source_tree.find_dir dir
    >>= (function
     | None -> Memo.return Source_input.empty
     | Some dir -> staged_lock_dir_files Path.Local.root dir)
;;

let default_package_variable ~present ~recipe name =
  match Package_variable_name.to_string name with
  | "pinned" -> Some Value.false_
  | "enable" -> Some (Value.String (if present then "enable" else "disable"))
  | "installed" -> Some (Value.of_bool present)
  | "build-id" when present || recipe ->
    (* Dune does not cache across Opam switches. This dummy value cannot
       collide with real Opam build IDs. *)
    Some (Value.String "d00ed00ed00ed00ed00ed00ed00ed00e")
  | _ -> None
;;

(* Rules may not depend on source paths. A package source in a workspace
   directory is also mounted as data under [.pkg/.source/<name>], whose source
   copies track the workspace files for the rule preparing that source. *)

(* No package is named [.source]: lock directory package names never contain
   a dot ([Package_filename.to_package_name_and_version] splits on the first). *)
let workspace_source_basename = ".source"

let workspace_source context name =
  Path.Build.L.relative
    (pkg_dir context)
    [ workspace_source_basename; Package.Name.to_string name ]
;;

let workspace_source_root =
  let memo =
    Memo.create
      "package-workspace-source"
      ~input:(module Context_and_package)
      (fun (context, name) ->
         find_candidate context name
         >>= function
         | None -> Memo.return None
         | Some ({ Candidate.lock_pkg = { info; _ }; _ } as candidate) ->
           Candidate.source_root candidate
           >>= (function
            | Some (Fs (In_source_dir _) as backing_root) ->
              Source_tree.load_mounted
                ~loc:(Candidate.source_loc candidate)
                ~logical_root:(workspace_source context name)
                ~backing_root
                ~data_only:true
                ~package:(name, info.version)
              >>| Option.some
            | Some (Fs (External _) | Build _) | None -> Memo.return None))
  in
  fun context name -> Memo.exec memo (context, name)
;;

module Install_cookie = struct
  (* The install cookie represents a serialized representation of all the
     installed artifacts and variables.

     The install cookie of a package is the source of all data we must refer to
     address a package's artifacts.

     It is constructed after we've built and installed the packages. In this
     sense, it is the "installation trace" that we must refer to so that we
     don't have to know anything about the installation procedure.
  *)

  module Gen = struct
    type 'files t =
      { files : 'files
      ; variables : Variable.t list
      }

    let repr files_repr =
      Repr.record
        "install-cookie"
        [ Repr.field "files" files_repr ~get:(fun t -> t.files)
        ; Repr.field "variables" (Repr.list Variable.repr) ~get:(fun t -> t.variables)
        ]
    ;;
  end

  type t = Path.t list Section.Map.t Gen.t

  module Persistent = Persistent.Make (struct
      type nonrec t = (Section.t * Path.t list) list Gen.t

      let sharing = false
      let name = "INSTALL-COOKIE"
      let version = 4
      let repr = Gen.repr (Repr.list (Repr.pair Section.repr (Repr.list Path.repr)))
    end)

  let load_exn f =
    match Persistent.load f with
    | Some f -> { f with files = Section.Map.of_list_exn f.files }
    | None -> User_error.raise ~loc:(Loc.in_file f) [ Pp.text "unable to load" ]
  ;;

  let dump path (t : t) =
    Persistent.dump path { t with files = Section.Map.to_list t.files }
  ;;

  let read (paths : Path.t Paths.t) =
    let open Action_builder.O in
    let path = Paths.install_cookie paths in
    let+ () = path |> Dep.unstaged_file |> Action_builder.dep in
    load_exn path
  ;;
end

module Dependency = struct
  type t =
    { paths : Path.t Paths.t
    ; files : Path.t list Section.Map.t
    ; variables : Variable.value Package_variable_name.Map.t
    ; exported_env : String_with_vars.t Dune_lang.Action.Env_update.t list
    ; export_paths : Path.t Paths.t
    }

  let load paths ~variables ~exported_env =
    let open Action_builder.O in
    let* { Install_cookie.Gen.files; variables = installed_variables } =
      Install_cookie.read paths
    in
    let+ () =
      Section.Map.values files
      |> List.concat
      |> Dep.Set.of_list_map ~f:Dep.unstaged_file
      |> Action_builder.deps
    in
    let variables =
      Package_variable_name.Map.superpose
        (Package_variable_name.Map.of_list_reduce installed_variables ~f:(fun first _ ->
           first))
        variables
    in
    { paths; files; variables; exported_env; export_paths = paths }
  ;;

  let native name ~source_dir ~target_dir ~variables ~exported_env =
    let paths = Paths.of_dirs name ~source_dir ~target_dir ~relative:Path.relative in
    { paths; files = Section.Map.empty; variables; exported_env; export_paths = paths }
  ;;

  let lib_root { paths; _ } = (Paths.install_roots paths).lib_root
  let info { paths; variables; _ } = paths.name, (variables, paths)

  let install_entries { paths; files; _ } =
    Section.Map.to_list files
    |> List.concat_map ~f:(fun (section, files) ->
      let prefix = Install.Paths.get (Paths.install_paths paths) section in
      List.map files ~f:(fun src ->
        let dst = Path.reach src ~from:prefix in
        Install.Entry.Expanded.make section ~dst ~kind:File src))
  ;;

  let binaries { paths; files; _ } =
    let { Install.Roots.bin; _ } = Paths.install_roots paths in
    Section.Map.Multi.find files Bin
    |> List.filter ~f:(fun path -> Path.equal (Path.parent_exn path) bin)
  ;;
end

let binaries_by_name =
  List.fold_left ~init:Filename.Map.empty ~f:(fun acc bin ->
    Filename.Map.set
      acc
      (Filename.of_string_exn (Bin.strip_exe (Path.basename bin |> Filename.to_string)))
      bin)
;;

let native_dependency ~prefix candidate =
  let { Candidate.lock_pkg = { info; exported_env; _ }; paths; _ } = candidate in
  Dependency.native
    info.name
    ~source_dir:(Path.build paths.source_dir)
    ~target_dir:prefix
    ~variables:(Pkg_info.variables info)
    ~exported_env
;;

let workspace_dependency ~prefix package =
  let name = Package.name package in
  let version =
    Package.version package |> Option.value ~default:Dune_pkg.Package_version.dev
  in
  let variables =
    Package_variable_name.Map.of_list_exn
      [ Package_variable_name.name, OpamVariable.S (Package.Name.to_string name)
      ; Package_variable_name.version, S (Dune_pkg.Package_version.to_string version)
      ; Package_variable_name.dev, B true
      ]
  in
  Dependency.native
    name
    ~source_dir:(Path.relative prefix "source")
    ~target_dir:prefix
    ~variables
    ~exported_env:[]
;;

module Value_list_env = struct
  (* A representation of an environment where each variable can hold a
     list of [Value.t]. Each variable will be encoded into a delimited
     string (in the style of the PATH variable). *)
  type t = Value.t list Env.Map.t

  let global : t Lazy.t =
    let parse_strings s = Bin.parse s |> List.map ~f:(fun s -> Value.String s) in
    let of_env env : t = Env.to_map env |> Env.Map.map ~f:parse_strings in
    lazy (of_env (Global.rule_env ()))
  ;;

  (* Concatenate a list of values in the style of lists found in
     environment variables, such as PATH *)
  let string_of_env_values values =
    List.map values ~f:(function
      | Value.String s -> s
      | Jobs jobs -> Int.to_string jobs
      | Dir s | Path s -> Path.to_absolute_filename s)
    |> Bin.encode_strings
  ;;

  let of_env env : t =
    Env.to_map env |> Env.Map.map ~f:(fun value -> [ Value.String value ])
  ;;

  let to_env (t : t) = Env.Map.map t ~f:string_of_env_values |> Env.of_map
  let get_path t = Env.Map.find t Env_path.var

  (* [extend_concat_path a b] adds all variables from [b] to [a]
     overwriting any existing values of those variables in [a] except for PATH
     which is set to the concatenation of the PATH variables from [a] and [b]
     with the PATH entries from [b] preceding the PATH entries from
     [a]. If only one of the arguments contains a PATH variable then
     its value will be the value of PATH in the result, however if
     neither argument contains a PATH variable then PATH will be unset
     in the result. *)
  let extend_concat_path a b =
    let extended = Env.Map.superpose b a in
    let concated_path =
      match get_path a, get_path b with
      | None, None -> None
      | Some x, None | None, Some x -> Some x
      | Some a, Some b -> Some (b @ a)
    in
    match concated_path with
    | None -> extended
    | Some concated_path -> Env.Map.set extended Env_path.var concated_path
  ;;

  (* Adds a path to an env where variables are associated with lists
     of paths. The path is prepended to the list associated with the
     given variable and a new binding is added to the env if the
     variable is not yet part of the env. *)
  let add_path (t : t) var path : t =
    Env.Map.update t var ~f:(fun paths ->
      let paths = Option.value paths ~default:[] in
      Some (Value.Dir path :: paths))
  ;;
end

module Env_update = struct
  include Dune_lang.Action.Env_update

  (* Handle the :=, +=, =:, and =+ opam environment update operators.

     The operators with colon character update a variable, adding a
     leading/trailing separator (e.g. the ':' chars in PATH on unix)
     if the variable was initially unset or empty, while the operators
     with a plus character add no leading/trailing separator in such a
     case.

     Updates where the newly added value is the empty string are
     ignored since opam refuses to add empty strings to list
     variables.*)
  let update kind ~new_v ~old_v ~f =
    if new_v = ""
    then old_v
    else (
      match kind with
      | `Colon ->
        let old_v =
          match old_v with
          | None | Some [] -> [ Value.String "" ]
          | Some v -> v
        in
        Some (f ~old_v ~new_v)
      | `Plus ->
        (match old_v with
         | None | Some [] -> Some [ Value.String new_v ]
         | Some old_v -> Some (f ~old_v ~new_v)))
  ;;

  let append = update ~f:(fun ~old_v ~new_v -> old_v @ [ Value.String new_v ])
  let prepend = update ~f:(fun ~old_v ~new_v -> Value.String new_v :: old_v)

  let set env { op; var = k; value = new_v } =
    Env.Map.update env k ~f:(fun old_v ->
      let append = append ~new_v ~old_v in
      let prepend = prepend ~new_v ~old_v in
      match op with
      | Eq ->
        if new_v = ""
        then if Sys.win32 then None else Some [ String "" ]
        else Some [ Value.String new_v ]
      | PlusEq -> prepend `Plus
      | ColonEq -> prepend `Colon
      | EqPlus -> append `Plus
      | EqColon -> append `Colon
      | EqPlusEq ->
        (* TODO nobody uses this AFAIK *)
        assert false)
  ;;
end

module Layout = struct
  type t =
    { context : Context_name.t
    ; root : Path.Build.t
    ; dependencies : Dependency.t list
    }

  (* Materialize selected providers and register dependencies on installed
     files, without applying exports. Preserve the supplied order for applying
     exports. [packages] are the names of [dependencies] and [root] is their
     installation root. *)
  let materialize context ~packages ~root dependencies =
    let open Action_builder.O in
    let+ files_by_package = Install_layout.deps context packages in
    let prefix = Path.build root in
    let dependencies =
      List.map dependencies ~f:(fun (dependency : Dependency.t) ->
        let files =
          Package.Name.Map.find files_by_package dependency.paths.name
          |> Option.value ~default:Section.Map.empty
        in
        { dependency with paths = Paths.with_prefix dependency.paths prefix; files })
    in
    { context; root; dependencies }
  ;;
end

module Pkg = struct
  module Id = Id.Make ()

  type t =
    { id : Id.t
    ; locked : locked Memo.t
    ; depends : t list
    ; workspace_deps : Package.Name.Set.t
    ; depexts : Depexts.t list
    ; info : Pkg_info.t
    ; paths : Path.t Paths.t
    ; exported_env : string Env_update.t list
    ; installed : Dependency.t Action_builder.t
      (* what the package's recipe installed, loaded once for all its dependents *)
    }

  module Top_closure = Top_closure.Make (Id.Set) (Monad.Id)

  let top_closure depends =
    match
      Top_closure.top_closure depends ~key:(fun t -> t.id) ~deps:(fun t -> t.depends)
    with
    | Ok s -> s
    | Error cycle ->
      User_error.raise
        [ Pp.text "the following packages form a cycle:"
        ; Pp.chain cycle ~f:(fun pkg ->
            Pp.verbatim (Package.Name.to_string pkg.info.name))
        ]
  ;;

  let deps_closure t = top_closure t.depends

  let native_dependencies context candidates =
    match candidates with
    | [] -> Action_builder.return []
    | _ ->
      let names = Package.Name.Set.of_list_map candidates ~f:Candidate.name in
      let prefix = Path.build (Install_layout.root context names) in
      let open Action_builder.O in
      let+ _ = Install_layout.deps context names in
      List.map candidates ~f:(native_dependency ~prefix)
  ;;

  (* The packages built by dune, as candidates, and the others. *)
  let partition packages =
    Memo.parallel_map packages ~f:(fun t ->
      t.locked
      >>| function
      | Native (candidate, _) -> Either.Left candidate
      | Opaque _ -> Either.Right t
      | Not_locked ->
        Code_error.raise
          "mounted package is not locked"
          [ "package", Package.Name.to_dyn t.info.name ])
    >>| List.partition_map ~f:Fun.id
  ;;

  let deps context packages ~stage =
    let open Action_builder.O in
    let* native, opaque = Action_builder.of_memo (partition packages) in
    let* (_ : Dependency.t list) = native_dependencies context native in
    Action_builder.List.iter opaque ~f:(fun t ->
      let path = t.paths.target_dir in
      Action_builder.dep (if stage then Dep.file path else Dep.unstaged_file path))
  ;;

  let installed packages = Action_builder.List.map packages ~f:(fun t -> t.installed)

  let variable_dependencies context packages =
    let open Action_builder.O in
    let* native, opaque = Action_builder.of_memo (partition packages) in
    let* native = native_dependencies context native in
    let+ opaque = installed opaque in
    native @ opaque
  ;;

  let install_roots t =
    let roots = Paths.install_roots t.paths in
    if Dune_pkg.Dev_tool.is_compiler_package t.info.name
    then { roots with lib_root = Path.relative roots.lib_root "ocaml" }
    else roots
  ;;

  (* Given a list of packages, construct an env containing variables
     set by each package. Variables containing delimited lists of
     paths (e.g. PATH) which appear in multiple package's envs are
     concatenated in the reverse order of their associated packages in
     the input list. Environment updates via the `exported_env` field
     (equivalent to opam's `setenv` field) are applied for each
     package in the same order as the argument list. *)
  let build_env_of_deps ts =
    List.fold_left ts ~init:Env.Map.empty ~f:(fun env t ->
      let env =
        let roots = install_roots t in
        let init = Value_list_env.add_path env Env_path.var roots.bin in
        let vars = Install.Roots.to_env_without_path roots ~relative:Path.relative in
        List.fold_left vars ~init ~f:(fun acc (var, path) ->
          Value_list_env.add_path acc var path)
      in
      List.fold_left t.exported_env ~init:env ~f:Env_update.set)
  ;;

  (* [build_env t] returns an env containing paths containing all the
     tools and libraries required to build the package [t] inside the
     faux opam directory contained in the _build dir. *)
  let build_env t = build_env_of_deps @@ deps_closure t

  let base_env (info : Pkg_info.t) ~target_dir =
    Env.Map.of_list_exn
      [ Opam_switch.opam_switch_prefix_var_name, [ Value.Path target_dir ]
      ; Env.Var.of_string "CDPATH", [ Value.String "" ]
      ; Env.Var.of_string "MAKELEVEL", [ Value.String "" ]
      ; ( Env.Var.of_string "OPAM_PACKAGE_NAME"
        , [ Value.String (Package.Name.to_string info.name) ] )
      ; ( Env.Var.of_string "OPAM_PACKAGE_VERSION"
        , [ Value.String (Package_version.to_string info.version) ] )
      ; Env.Var.of_string "OPAMCLI", [ Value.String "2.0" ]
      ; Env.Var.of_string "OPAMSWITCH", [ Value.String "dune" ]
      ]
  ;;

  (* [exported_value_env t] returns the complete env that will be used
     to build the package [t] *)
  let exported_value_env t =
    let package_env =
      build_env t |> Env.Map.superpose (base_env t.info ~target_dir:t.paths.target_dir)
    in
    (* TODO: Run actions in a constrained environment. [Global.env ()] is the
       environment from which dune was executed, and some of the environment
       variables may affect builds in unintended ways and make builds less
       reproducible. However other environment variables must be set in order
       for build actions to run successfully, such as $PATH on systems where the
       shell's default $PATH variable doesn't include the location of standard
       programs or build tools (e.g. NixOS). *)
    Value_list_env.extend_concat_path (Lazy.force Value_list_env.global) package_env
  ;;

  let exported_env t = Value_list_env.to_env @@ exported_value_env t
end

module Action_expander = struct
  module Expander = struct
    include Expander0

    type t =
      { paths : Path.t Paths.t
      ; artifacts : Path.t Filename.Map.t
      ; static_depends :
          (Variable.value Package_variable_name.Map.t * Path.t Paths.t) Package.Name.Map.t
            Memo.t
      ; locked_dep_paths : Path.t Paths.t option Package.Name.Map.t Memo.t
        (* [None] for packages built by dune, whose layout must be built *)
      ; depends :
          (Variable.value Package_variable_name.Map.t * Path.t Paths.t) Package.Name.Map.t
            Memo.t
        (* all dependencies; evaluating it builds the locked ones *)
      ; depexts : Depexts.t list
      ; context : Context_name.t
      ; version : Package_version.t
      }

    let map_exe _ x =
      (* TODO *)
      x
    ;;

    let dune_section_of_pform : Pform.Var.Pkg.Section.t -> Section.t = function
      | Lib -> Lib
      | Libexec -> Libexec
      | Bin -> Bin
      | Sbin -> Sbin
      | Toplevel -> Toplevel
      | Share -> Share
      | Etc -> Etc
      | Doc -> Doc
      | Stublibs -> Stublibs
      | Man -> Man
    ;;

    let section_dir_of_root
          (roots : _ Install.Roots.t)
          (section : Pform.Var.Pkg.Section.t)
      =
      match section with
      | Lib -> roots.lib_root
      | Libexec -> roots.libexec_root
      | Bin -> roots.bin
      | Sbin -> roots.sbin
      | Share -> roots.share_root
      | Etc -> roots.etc_root
      | Doc -> roots.doc_root
      | Man -> roots.man
      | Toplevel -> Path.relative roots.lib_root "toplevel"
      | Stublibs -> Path.relative roots.lib_root "stublibs"
    ;;

    let sys_poll_var accessor =
      accessor Lock_dir.Sys_vars.poll
      |> Memo.Lazy.force
      >>| function
      | Some v -> [ Value.String v ]
      | None ->
        (* TODO: in OPAM an unset variable evaluates to false, but we
           can't represent that in a string so it evaluates to an empty
           string instead *)
        [ Value.String "" ]
    ;;

    let expand_pkg (paths : Path.t Paths.t) (pform : Pform.Var.Pkg.t) =
      match pform with
      | Switch -> Memo.return [ Value.String "dune" ]
      | Os Os -> sys_poll_var (fun { os; _ } -> os)
      | Os Os_version -> sys_poll_var (fun { os_version; _ } -> os_version)
      | Os Os_distribution -> sys_poll_var (fun { os_distribution; _ } -> os_distribution)
      | Os Os_family -> sys_poll_var (fun { os_family; _ } -> os_family)
      | Sys_ocaml_version ->
        sys_poll_var (fun { sys_ocaml_version; _ } -> sys_ocaml_version)
      | Build -> Memo.return [ Value.Dir paths.source_dir ]
      | Prefix -> Memo.return [ Value.Dir paths.target_dir ]
      | User -> Memo.return [ Value.String (Unix.getlogin ()) ]
      | Jobs -> Memo.return [ Value.Jobs !Clflags.concurrency ]
      | Arch -> sys_poll_var (fun { arch; _ } -> arch)
      | Group ->
        let group = Unix.getgid () |> Unix.getgrgid in
        Memo.return [ Value.String group.gr_name ]
      | Section_dir section ->
        let roots = Paths.install_roots paths in
        let dir = section_dir_of_root roots section in
        Memo.return [ Value.Dir dir ]
    ;;

    let expand_pkg_macro
          ~loc
          (paths : _ Paths.t)
          ~static_depends
          ~locked_dep_paths
          ~depends
          macro_invocation
      =
      let { Package_variable.name = variable_name; scope } =
        match Package_variable.of_macro_invocation ~loc macro_invocation with
        | Ok package_variable -> package_variable
        | Error `Unexpected_macro ->
          Code_error.raise
            "Attempted to treat an unexpected macro invocation as a package variable \
             encoding"
            []
      in
      let package_name =
        match scope with
        | Self -> paths.name
        | Package package_name -> package_name
      in
      let section_dir paths =
        Package_variable_name.to_string variable_name
        |> Pform.Var.Pkg.Section.of_string
        |> Option.map ~f:(fun section ->
          let install_paths = Paths.install_paths paths in
          [ Value.Dir (Install.Paths.get install_paths (dune_section_of_pform section)) ])
      in
      let resolve dependency =
        let variables, paths =
          match dependency with
          | None -> Package_variable_name.Map.empty, None
          | Some (variables, paths) -> variables, Some paths
        in
        match Package_variable_name.Map.find variables variable_name with
        | Some v -> Ok (Variable.dune_value v)
        | None ->
          let present = Option.is_some paths in
          (match default_package_variable ~present ~recipe:true variable_name with
           | Some value -> Ok [ value ]
           | None ->
             (match Option.bind paths ~f:section_dir with
              | Some value -> Ok value
              | None -> Error (`Undefined_pkg_var variable_name)))
      in
      let* static = static_depends in
      match Package.Name.Map.find static package_name with
      | Some _ as dependency -> Memo.return (resolve dependency)
      | None ->
        let* locked_dep_paths = locked_dep_paths in
        (match Package.Name.Map.find locked_dep_paths package_name with
         | None -> Memo.return (resolve None)
         | Some paths ->
           (match
              ( default_package_variable ~present:true ~recipe:true variable_name
              , Option.bind paths ~f:section_dir )
            with
            | Some value, _ -> Memo.return (Ok [ value ])
            | None, Some value -> Memo.return (Ok value)
            | None, None ->
              let+ depends = depends in
              resolve (Package.Name.Map.find depends package_name)))
    ;;

    let expand_pform
          { paths
          ; artifacts = _
          ; context
          ; static_depends
          ; locked_dep_paths
          ; depends
          ; version = _
          ; depexts = _
          }
          ~source
          (pform : Pform.t)
      : (Value.t list, [> `Undefined_pkg_var of Package_variable_name.t ]) result Memo.t
      =
      let loc = Dune_sexp.Template.Pform.loc source in
      match pform with
      | Var (Pkg var) -> expand_pkg paths var >>| Result.ok
      | Var Context_name ->
        Memo.return (Ok [ Value.String (Context_name.to_string context) ])
      | Var Make ->
        let+ make =
          let path = Env_path.path (Global.rule_env ()) in
          Make_prog.which loc context ~path
        in
        Ok [ Value.Path make ]
      | Macro ({ macro = Pkg | Pkg_self; _ } as macro_invocation) ->
        expand_pkg_macro
          ~loc
          paths
          ~static_depends
          ~locked_dep_paths
          ~depends
          macro_invocation
      | _ -> Expander0.isn't_allowed_in_this_position ~source
    ;;

    let expand_pform_exn t ~source pform =
      expand_pform t ~source pform
      >>| function
      | Ok x -> x
      | Error (`Undefined_pkg_var variable_name) ->
        User_error.raise
          ~loc:(Dune_sexp.Template.Pform.loc source)
          [ Pp.textf
              "Undefined package variable: %s"
              (Package_variable_name.to_string variable_name)
          ]
    ;;

    let expand_pform_gen t =
      String_expander.Memo.expand ~dir:t.paths.source_dir ~f:(expand_pform_exn t)
    ;;

    let expand_pform_deferred_concat t sw =
      String_expander.Memo.expand_result_deferred_concat
        sw
        ~mode:Single
        ~f:(fun ~source pform -> expand_pform_exn t ~source pform >>| Result.ok)
      >>| Result.ok_exn
    ;;

    let value_to_string ~(paths : Path.t Paths.t) ~dir (value : Value.t) =
      match value with
      | String s -> s
      | Jobs jobs -> Int.to_string jobs
      | Dir p | Path p ->
        if Path.is_descendant p ~of_:(Path.parent_exn paths.source_dir)
        then Value.to_string value ~dir
        else Path.to_absolute_filename p
    ;;

    let expand_pform_str t sw =
      let+ parts = expand_pform_deferred_concat t sw in
      Value.Deferred_concat.parts parts
      |> List.map ~f:(value_to_string ~paths:t.paths ~dir:t.paths.source_dir)
      |> String.concat ~sep:""
    ;;

    let slang_expander t sw =
      String_expander.Memo.expand_result_deferred_concat sw ~mode:Many ~f:(expand_pform t)
    ;;

    let eval_blang t blang =
      Slang_expand.eval_blang blang ~dir:t.paths.source_dir ~f:(slang_expander t)
    ;;

    let eval_slangs_located t slangs =
      Slang_expand.eval_multi_located slangs ~dir:t.paths.source_dir ~f:(slang_expander t)
    ;;

    let filtered_depexts t =
      Memo.List.filter_map t.depexts ~f:(fun (depexts : Depexts.t) ->
        let+ enabled =
          match depexts.enabled_if with
          | `Always -> Memo.return true
          | `Conditional condition -> eval_blang t condition
        in
        if enabled then Some depexts.external_package_names else None)
      >>| List.concat
      >>| List.sort_uniq ~compare:String.compare
    ;;

    let expand_exe_value t value ~loc =
      let+ prog =
        match value with
        | Value.Dir p ->
          User_error.raise
            ~loc
            [ Pp.textf
                "%s is a directory and cannot be used as an executable"
                (Path.to_string_maybe_quoted p)
            ]
        | Path p -> Memo.return @@ Ok p
        | (String _ | Jobs _) as value ->
          let program = Value.to_string value ~dir:t.paths.source_dir in
          (match Filename.analyze_program_name program with
           | Relative_to_current_dir | Absolute ->
             let dir = t.paths.source_dir in
             Memo.return @@ Ok (Path.relative dir program)
           | In_path ->
             (match program with
              | "dune" ->
                let dune = Path.of_string Sys.executable_name in
                Memo.return @@ Ok dune
              | program ->
                let program = Filename.of_string_exn program in
                (match Filename.Map.find t.artifacts program with
                 | Some s -> Memo.return @@ Ok s
                 | None ->
                   (let path = Global.rule_env () |> Env_path.path in
                    Which.which ~path program)
                   >>= (function
                    | Some p -> Memo.return (Ok p)
                    | None ->
                      let+ depexts = filtered_depexts t in
                      let hint =
                        Run_with_path.depexts_hint depexts
                        |> Option.map ~f:(fun pp -> Format.asprintf "%a" Pp.to_fmt pp)
                      in
                      Error
                        (Action.Prog.Not_found.create
                           ?hint
                           ~program
                           ~context:t.context
                           ~loc:(Some loc)
                           ())))))
      in
      Result.map prog ~f:(map_exe t)
    ;;
  end

  module Substitute = struct
    module Spec = struct
      type ('src, 'dst) t =
        { (* XXX it's not good to serialize the substitution map like this. We're
             essentially implementing the same substitution procedure but in two
             different places: action geeneration, and action execution.

             The two implementations are bound to drift. Better would be to
             reconstruct everything that is needed to call our one and only
             substitution function. *)
          expander : Expander.t
        ; depends :
            (Variable.value Package_variable_name.Map.t * Path.t Paths.t)
              Package.Name.Map.t
        ; src : 'src
        ; dst : 'dst
        }

      let name = "substitute"
      let version = 5
      let runs_process = false
      let can_run_in_action_runner = false
      let bimap t f g = { t with src = f t.src; dst = g t.dst }
      let is_useful_to_memoize = true

      let variable_map_repr =
        Repr.view
          Repr.(list (pair Package_variable_name.repr Variable.value_repr))
          ~to_:Package_variable_name.Map.to_list
      ;;

      let paths_repr = Repr.T3.repr Path.repr Path.repr Package.Name.repr

      let hash_input_repr =
        Repr.T4.repr
          paths_repr
          Repr.(list (pair Filename.repr Path.repr))
          Repr.(list (pair variable_map_repr paths_repr))
          Package_version.repr
      ;;

      let encode { expander; depends; src; dst } input output : Sexp.t =
        let e =
          let paths (p : Path.t Paths.t) = p.source_dir, p.target_dir, p.name in
          Digest.repr
            hash_input_repr
            ( paths expander.paths
            , Filename.Map.to_list expander.artifacts
            , Package.Name.Map.to_list_map depends ~f:(fun _ (m, p) -> m, paths p)
            , expander.version )
          |> Digest.to_string_raw
        in
        List [ Atom e; input src; output dst ]
      ;;

      let action { expander; depends = _; src; dst } ~ectx:_ ~eenv:_ =
        let open Fiber.O in
        let* () = Fiber.return () in
        let env (var : Substs.Variable.t) =
          let open Memo.O in
          ((* TODO loc *)
           let loc = Loc.none in
           let source =
             (* TODO it's rather ugly that we're going through the pform machinery
                to do this *)
             { Dune_sexp.Template.Pform.loc; name = ""; payload = None }
           in
           match
             match var with
             | Package var -> Some (Package_variable.to_pform var)
             | Global n ->
               Package_variable_name.to_string n
               |> Pform.Var.of_opam_global_variable_name
               |> Option.map ~f:(fun v -> Pform.Var v)
           with
           | None -> Memo.return @@ Variable.S ""
           | Some pform ->
             Expander.expand_pform expander ~source pform
             >>| (function
              | Error (`Undefined_pkg_var _) ->
                (* these are opam's semantics as far as I understand. *)
                Variable.S ""
              | Ok v ->
                let dir = Path.parent_exn src |> Path.drop_optional_sandbox_root in
                (match
                   List.map v ~f:(Expander.value_to_string ~paths:expander.paths ~dir)
                 with
                 | [ x ] -> Variable.S x
                 | xs -> Variable.L xs)))
          >>| Option.some
        in
        Substs.subst env expander.paths.name ~src ~dst |> Memo.run
      ;;
    end

    module A = Action_ext.Make (Spec)

    let action (expander : Expander.t) ~src ~dst =
      let+ depends = expander.depends in
      A.action { Spec.expander; depends; src; dst }
    ;;
  end

  let run_with_path_arg arg =
    Value.Deferred_concat.parts arg
    |> Array.Immutable.of_list_map ~f:(fun (arg : Value.t) ->
      match arg with
      | String s -> Run_with_path.Spec.String s
      | Path p | Dir p -> Path p
      | Jobs jobs -> Jobs jobs)
  ;;

  let rec expand (action : Dune_lang.Action.t) ~(expander : Expander.t) ~env =
    let dir = expander.paths.source_dir in
    match action with
    | Run args ->
      Expander.eval_slangs_located expander args
      >>= (function
       | [] ->
         let loc =
           let loc = function
             | Slang.Nil -> None
             | Slang.Undefined -> None
             | Literal sw -> Some (String_with_vars.loc sw)
             | Form (loc, _) -> Some loc
           in
           let start = List.find_map args ~f:loc in
           let stop =
             List.fold_left args ~init:None ~f:(fun last a ->
               match loc a with
               | None -> last
               | Some _ as s -> s)
           in
           Option.both start stop
           |> Option.map ~f:(fun (start, stop) -> Loc.span start stop)
         in
         User_error.raise
           ?loc
           [ Pp.text "\"run\" action must have at least one argument" ]
       | (prog_loc, prog) :: args ->
         let+ exe =
           let prog = Value.Deferred_concat.force prog ~dir in
           Expander.expand_exe_value expander prog ~loc:prog_loc
         and+ depexts = Expander.filtered_depexts expander in
         let args =
           Array.Immutable.of_list_map args ~f:(fun (_loc, arg) -> run_with_path_arg arg)
         in
         let ocamlfind_destdir = (Lazy.force expander.paths.install_roots).lib_root in
         Run_with_path.action
           ~depexts
           ~pkg:(expander.paths.name, prog_loc)
           exe
           args
           ~ocamlfind_destdir)
    | Progn t ->
      let+ args = Memo.parallel_map t ~f:(expand ~expander ~env) in
      Action.Progn args
    | System arg_sw ->
      let+ arg = Expander.expand_pform_deferred_concat expander arg_sw
      and+ depexts = Expander.filtered_depexts expander in
      let prog, shell_arg =
        Env_path.system_shell_exn ~needed_to:"interpret (system ...) actions"
      in
      let args =
        Array.Immutable.of_list
          [ Array.Immutable.of_list [ Run_with_path.Spec.String shell_arg ]
          ; run_with_path_arg arg
          ]
      in
      let ocamlfind_destdir = (Lazy.force expander.paths.install_roots).lib_root in
      Run_with_path.action
        ~depexts
        ~pkg:(expander.paths.name, String_with_vars.loc arg_sw)
        (Ok prog)
        args
        ~ocamlfind_destdir
    | Patch p ->
      let+ patch =
        Expander.expand_pform_gen ~mode:Single expander p >>| Value.to_path ~dir
      in
      Dune_patch.action ~patch
    | Substitute (src, dst) ->
      let* src =
        Expander.expand_pform_gen ~mode:Single expander src >>| Value.to_path ~dir
      and* dst =
        Expander.expand_pform_gen ~mode:Single expander dst
        >>| Value.to_path ~dir
        >>| Expander0.as_in_build_dir ~what:"substitute" ~loc:(String_with_vars.loc dst)
      in
      Substitute.action expander ~src ~dst
    | Withenv (updates, action) -> expand_withenv expander ~env updates action
    | When (condition, action) ->
      Expander.eval_blang expander condition
      >>= (function
       | true -> expand action ~expander ~env
       | false -> Memo.return (Action.progn []))
    | Write_file (path_sw, perm, contents_sw) ->
      let+ path =
        Expander.expand_pform_gen ~mode:Single expander path_sw
        >>| Value.to_path ~dir
        >>| Expander0.as_in_build_dir
              ~what:"write-file"
              ~loc:(String_with_vars.loc path_sw)
      and+ contents = Expander.expand_pform_str expander contents_sw in
      Action.Write_file (path, perm, contents)
    | _ ->
      Code_error.raise
        "Pkg_rules.action_expander.expand: unsupported action"
        [ "action", Dune_lang.Action.to_dyn action ]

  and expand_withenv (expander : Expander.t) ~env updates action =
    let* env, updates =
      Memo.List.fold_left
        ~init:(env, [])
        updates
        ~f:(fun (env, updates) ({ Env_update.op = _; var; value } as update) ->
          let+ value = Expander.expand_pform_str expander value in
          let env = Env_update.set env { update with value } in
          let update =
            let value =
              match Env.Map.find env var with
              | Some v -> Value_list_env.string_of_env_values v
              | None ->
                (* TODO *)
                ""
            in
            var, value
          in
          env, update :: updates)
    in
    let+ action = expand action ~expander ~env in
    List.fold_left updates ~init:action ~f:(fun action (k, v) ->
      Action.Setenv (k, v, action))
  ;;

  let dependency_variables dependencies (info : Pkg_info.t) paths =
    List.map dependencies ~f:Dependency.info
    |> Package.Name.Map.of_list_exn
    |> fun deps -> Package.Name.Map.add_exn deps info.name (Pkg_info.variables info, paths)
  ;;

  let for_recipe
        { Candidate.lock_pkg = { info; depexts; _ }; universe; paths; _ }
        ~dependencies
    =
    let paths = Paths.map_path paths ~f:Path.build in
    let { Pkg_info.version; _ } = info in
    let artifacts =
      List.concat_map dependencies ~f:Dependency.binaries |> binaries_by_name
    in
    let depends = Memo.return (dependency_variables dependencies info paths) in
    { Expander.paths
    ; static_depends = depends
    ; locked_dep_paths = Memo.return Package.Name.Map.empty
    ; depends
    ; artifacts
    ; depexts
    ; context = Package_universe.context_name universe
    ; version
    }
  ;;

  let expand_workspace_deps ~platform ws_pkgs initial =
    let rec loop seen queue =
      match queue with
      | [] -> seen
      | name :: rest ->
        if Package.Name.Set.mem seen name
        then loop seen rest
        else (
          let seen = Package.Name.Set.add seen name in
          match Package.Name.Map.find ws_pkgs name with
          | None -> loop seen rest
          | Some pkg ->
            let next =
              Dune_pkg.Local_package.of_package pkg
              |> Dune_pkg.Local_package.build_dependencies ~platform
              |> List.filter ~f:(Package.Name.Map.mem ws_pkgs)
            in
            loop seen (next @ rest))
    in
    loop Package.Name.Set.empty (Package.Name.Set.to_list initial)
  ;;

  let workspace_dep_info context packages =
    let names =
      List.fold_left packages ~init:Package.Name.Set.empty ~f:(fun acc (p : Pkg.t) ->
        Package.Name.Set.union acc p.workspace_deps)
    in
    if Package.Name.Set.is_empty names
    then Memo.return []
    else
      let+ workspace = Dune_load.packages ()
      and+ platform = Lock_dir.Sys_vars.solver_env in
      let names = expand_workspace_deps ~platform workspace names in
      let prefix = Path.build (Install_layout.root context names) in
      Package.Name.Set.to_list names
      |> List.map ~f:(fun name ->
        workspace_dependency ~prefix (Package.Name.Map.find_exn workspace name))
  ;;

  let expander context (pkg : Pkg.t) =
    let closure = Pkg.deps_closure pkg in
    let workspace =
      Memo.lazy_ ~name:"package-workspace-dependency-info" (fun () ->
        workspace_dep_info context (pkg :: closure))
      |> Memo.Lazy.force
    in
    let depends =
      Memo.lazy_
        ~name:"package-dependency-closure"
        ~human_readable_description:(fun () ->
          Pp.textf
            "Computing closure for package %S"
            (Package.Name.to_string pkg.info.name))
        (fun () ->
           let+ dependencies, _ =
             Action_builder.evaluate_and_collect_facts
               (Pkg.variable_dependencies context closure)
           and+ workspace = workspace in
           dependency_variables (dependencies @ workspace) pkg.info pkg.paths)
      |> Memo.Lazy.force
    in
    let locked_dep_paths =
      Memo.parallel_map closure ~f:(fun (p : Pkg.t) ->
        let+ locked = p.locked in
        ( p.info.name
        , match locked with
          | Opaque _ -> Some p.paths
          | Native _ | Not_locked -> None ))
      >>| Package.Name.Map.of_list_exn
    in
    (* Only package variables are expanded: no program is looked up. *)
    { Expander.paths = pkg.paths
    ; artifacts = Filename.Map.empty
    ; context
    ; static_depends =
        (let+ workspace = workspace in
         dependency_variables workspace pkg.info pkg.paths)
    ; locked_dep_paths
    ; depends
    ; depexts = pkg.depexts
    ; version = pkg.info.version
    }
  ;;

  let expand (expander : Expander.t) ~env action =
    let+ action =
      let dir = Path.as_in_build_dir_exn expander.paths.source_dir in
      expand action ~expander ~env:(Value_list_env.of_env env) >>| Action.chdir dir
    in
    Action.Full.make action |> Action_builder.return |> Action_builder.with_no_targets
  ;;

  let exported_env (expander : Expander.t) (env : _ Env_update.t) =
    let+ value = Expander.expand_pform_str expander env.value in
    { env with value }
  ;;
end

let layout_env { Layout.context; root; dependencies } =
  let open Action_builder.O in
  let roots = Install.Roots.opam_from_prefix root ~relative:Path.Build.relative in
  let init = Install.Roots.add_to_env roots Env.empty |> Value_list_env.of_env in
  let apply_export env (update : _ Env_update.t) =
    match update.op, Env.Map.find init update.var with
    | Eq, Some paths ->
      (* A reset replaces earlier exports, not the shared installation paths. *)
      let env = Env.Map.set env update.var paths in
      Env_update.set env { update with op = EqPlus }
    | _ -> Env_update.set env update
  in
  let depends =
    List.map dependencies ~f:Dependency.info |> Package.Name.Map.of_list_exn
  in
  Action_builder.List.fold_left dependencies ~init ~f:(fun env (dep : Dependency.t) ->
    let expander =
      let paths =
        Paths.map_path dep.export_paths ~f:(fun path ->
          Path.of_string (Path.to_absolute_filename path))
      in
      let depends = Package.Name.Map.set depends paths.name (dep.variables, paths) in
      { Action_expander.Expander.paths
      ; artifacts = Filename.Map.empty
      ; static_depends = Memo.return depends
      ; locked_dep_paths = Memo.return Package.Name.Map.empty
      ; depends = Memo.return depends
      ; depexts = []
      ; context
      ; version = Dune_pkg.Package_version.dev
      }
    in
    let+ updates =
      Action_builder.of_memo
        (Memo.List.map dep.exported_env ~f:(Action_expander.exported_env expander))
    in
    List.fold_left updates ~init:env ~f:apply_export)
  >>| Value_list_env.to_env
;;

module Package_action = Dune_lang.Action

let resolve_package_variable candidates candidate { Package_variable.scope; name } =
  let default ~present =
    match default_package_variable ~present ~recipe:false name with
    | Some value -> Ok [ value ]
    | None -> Error (if present then `Unavailable else `Undefined_pkg_var name)
  in
  let self = Candidate.name candidate in
  let package =
    match scope with
    | Self -> self
    | Package package -> package
  in
  match Package.Name.Map.find candidates package with
  | None ->
    let+ packages = Dune_load.packages () in
    if Package.Name.Map.mem packages package
    then Error `Unavailable
    else default ~present:false
  | Some { Candidate.lock_pkg = { info; _ }; _ }
    when Package.Name.equal package self
         || Package.Name.Set.mem (Candidate.dependencies candidate) package ->
    let variables = Pkg_info.variables info in
    Memo.return
      (match Package_variable_name.Map.find variables name with
       | Some value -> Ok (Variable.dune_value value)
       | None -> default ~present:true)
  | Some _ -> Memo.return (Error `Unavailable)
;;

let rec action_contains_source_transformation = function
  | Package_action.Patch _ | Substitute _ -> true
  | Progn actions | Concurrent actions | Pipe (_, actions) ->
    List.exists actions ~f:action_contains_source_transformation
  | With_accepted_exit_codes (_, action)
  | Chdir (_, action)
  | Setenv (_, _, action)
  | Redirect_out (_, _, _, action)
  | Redirect_in (_, _, action)
  | Ignore (_, action)
  | No_infer action
  | Withenv (_, action)
  | When (_, action) -> action_contains_source_transformation action
  | _ -> false
;;

(* Each action is paired with the environment updates in its scope, innermost
   first, so that it can be run outside of its [progn]. *)
let rec flatten_progn envs = function
  | Package_action.Progn actions -> List.concat_map actions ~f:(flatten_progn envs)
  | Withenv (env, action) -> flatten_progn (env :: envs) action
  | action -> [ envs, action ]
;;

let in_scope (envs, action) =
  List.fold_left envs ~init:action ~f:(fun action env ->
    Package_action.Withenv (env, action))
;;

let expand_condition_pform candidates (candidate : Candidate.t) ~source = function
  | Pform.Var (Pkg ((Switch | User | Group | Os _ | Arch | Sys_ocaml_version) as var)) ->
    let paths = Paths.map_path candidate.paths ~f:Path.build in
    Action_expander.Expander.expand_pkg paths var >>| Result.ok
  | Var (Pkg Jobs) ->
    Memo.return (Ok [ Value.String (Int.to_string !Clflags.concurrency) ])
  | Macro invocation ->
    let loc = Dune_sexp.Template.Pform.loc source in
    (match Package_variable.of_macro_invocation ~loc invocation with
     | Ok variable -> resolve_package_variable candidates candidate variable
     | Error `Unexpected_macro -> Memo.return (Error `Unavailable))
  | _ -> Memo.return (Error `Unavailable)
;;

let eval_source_condition candidates candidate condition =
  Slang_expand.eval_blang_if_available
    condition
    ~dir:(Path.build (Candidate.artifact_root candidate))
    ~f:(fun sw ->
      String_expander.Memo.expand_result_deferred_concat
        sw
        ~mode:Many
        ~f:(expand_condition_pform candidates candidate))
;;

(* The patches a recipe applies before doing anything else, and the recipe
   left to run after them. Substitutions read package variables while they run,
   so a recipe containing one is left to its opaque build. *)
let leading_patches candidates candidate = function
  | (None | Some Build_command.Dune) as build -> Memo.return ([], build, true)
  | Some (Action action) ->
    let rec loop patches actions =
      let stop () =
        let actions = List.map actions ~f:in_scope in
        Memo.return
          ( List.rev patches
          , Some (Build_command.Action (Progn actions))
          , not (List.exists actions ~f:action_contains_source_transformation) )
      in
      match actions with
      | (_, Package_action.Patch path) :: rest ->
        (match String_with_vars.text_only path with
         | Some patch ->
           let loc = String_with_vars.loc path in
           loop ((loc, Path.Local.parse_string_exn ~loc patch) :: patches) rest
         | None -> stop ())
      | (envs, Package_action.When (condition, action)) :: rest
        when action_contains_source_transformation action ->
        let condition = Slang.Blang.remove_locs condition |> Slang.simplify_blang in
        eval_source_condition candidates candidate condition
        >>= (function
         | None -> stop ()
         | Some true -> loop patches (flatten_progn envs action @ rest)
         | Some false -> loop patches rest)
      | _ -> stop ()
    in
    loop [] (flatten_progn [] action)
;;

let prepared_source context name =
  Path.Build.L.relative
    Private_context.t.build_dir
    [ Context_name.to_string context
    ; ".dune-source"
    ; Package.Name.to_string name
    ; "source"
    ]
;;

let exec_dir context dir =
  match Dune_load.split_dir_in_context dir with
  | None -> Memo.return (Path.source (Path.Source.of_local dir))
  | Some (package, rest) ->
    let root = prepared_source context package in
    let+ () = Build_system.build_dir (Path.build root) in
    Path.Build.L.relative root (Filename.L.to_string rest) |> Path.build
;;

(* How a package's source reaches its mount. *)
module Preparation = struct
  type t =
    { backing : Backing.t
    ; patches : (Loc.t * Path.Local.t) list
    ; build : Build_command.t option (** Recipe after applying [patches]. *)
    ; native : bool (** False if [build] still transforms the source. *)
    }
end

let preparation =
  let memo =
    Memo.create
      "package-source-preparation"
      ~input:(module Context_and_package)
      (fun (context, name) ->
         let* candidates = candidates context in
         match Package.Name.Map.find candidates name with
         | None -> Memo.return None
         | Some candidate ->
           let { Candidate.lock_pkg; build; _ } = candidate in
           let* patches, rest, native = leading_patches candidates candidate build in
           let* { Source_input.files; directories } = lock_dir_files candidate in
           if
             List.is_non_empty files
             || List.length directories > 1
             || List.is_non_empty lock_pkg.info.extra_sources
             || List.is_non_empty patches
           then (
             let backing = Backing.Build (prepared_source context name) in
             Memo.return (Some { Preparation.backing; patches; build = rest; native }))
           else
             let* root = Candidate.fetched_source_root candidate in
             (match root with
              | None -> Memo.return None
              | Some dir ->
                let+ input = listing ~loc:(Candidate.source_loc candidate) dir in
                if List.is_empty input.files
                then None
                else Some { Preparation.backing = dir; patches; build; native }))
  in
  fun context name -> Memo.exec memo (context, name)
;;

let load_mounted candidate ~backing_root ~data_only =
  let { Candidate.lock_pkg = { info; _ }; _ } = candidate in
  Source_tree.load_mounted
    ~loc:(Candidate.source_loc candidate)
    ~logical_root:(Candidate.artifact_root candidate)
    ~backing_root
    ~data_only
    ~package:(info.name, info.version)
;;

(* Native iff the root project declares it, unless it is the lock's compiler. *)
let prepare context candidate =
  let name = Candidate.name candidate in
  let* preparation = preparation context name in
  let* { Dune_pkg.Lock_dir.ocaml; _ } = Lock_dir.get context in
  let compiler =
    match ocaml with
    | Some (_, ocaml) -> Package.Name.equal ocaml name
    | None -> false
  in
  match preparation with
  | None | Some { native = false; _ } -> Memo.return (Opaque candidate)
  | Some _ when compiler -> Memo.return (Opaque candidate)
  | Some { backing = backing_root; _ } ->
    let* tree = load_mounted candidate ~backing_root ~data_only:false in
    let+ mask = Dune_load.stanza_mask (Source_tree.Dir.project tree) in
    if Only_packages.mem mask name then Native (candidate, tree) else Opaque candidate
;;

let find_locked =
  let memo =
    Memo.create
      "locked-package"
      ~input:(module Context_and_package)
      (fun (context, name) ->
         find_candidate context name
         >>= function
         | None -> Memo.return Not_locked
         | Some candidate -> prepare context candidate)
  in
  fun context name -> Memo.exec memo (context, name)
;;

let native_root context package =
  find_locked context package
  >>| function
  | Native (candidate, _) -> Some (Candidate.artifact_root candidate)
  | Opaque _ | Not_locked -> None
;;

let root_of_dir dir =
  let context = Install.Context.of_path dir |> Option.value_exn in
  match package_of_artifact_path dir with
  | None -> Memo.return (Context_name.build_dir context)
  | Some package ->
    native_root context package >>| Option.value ~default:(Context_name.build_dir context)
;;

let root_of_package context package =
  let* packages = Dune_load.packages () in
  if Package.Name.Map.mem packages package
  then Memo.return (Some (Context_name.build_dir context))
  else native_root context package
;;

(* A package built by its recipe is mounted as data: its dune files are not
   read, and its recipe sees every file of its source. *)
let mount_root =
  let memo =
    Memo.create
      "package-mount-root"
      ~input:(module Context_and_package)
      (fun (context, name) ->
         find_locked context name
         >>= function
         | Not_locked -> Memo.return None
         | Native (_, tree) -> Memo.return (Some tree)
         | Opaque candidate ->
           preparation context name
           >>= (function
            | None -> Memo.return None
            | Some { backing = backing_root; _ } ->
              load_mounted candidate ~backing_root ~data_only:true >>| Option.some))
  in
  fun context name -> Memo.exec memo (context, name)
;;

let find_build_dir dir =
  match Dpath.Target_dir.of_target dir with
  | Regular Root | Anonymous_action _ | Invalid _ -> Memo.return None
  | Regular (With_context (context, path)) ->
    (match Path.Source.split_first_component path with
     | Some (pkg, rest) when Filename.equal pkg Filename.pkg_dir_basename ->
       let* root =
         let* valid = Per_context.valid context in
         if not valid
         then Memo.return None
         else (
           match Path.Local.explode rest |> Filename.L.to_string with
           | [] -> Memo.return None
           | source :: name :: _ when String.equal source workspace_source_basename ->
             workspace_source_root context (Package.Name.of_string name)
           | name :: _ -> mount_root context (Package.Name.of_string name))
       in
       (match root with
        | None -> Memo.return None
        | Some root -> Source_tree.Dir.find_dir root (Path.Source.to_local path))
     | _ -> Source_tree.find_dir path)
;;

module rec Resolve : sig
  val resolve : Loc.t -> Package.Name.t -> Package_universe.t -> Pkg.t Memo.t
end = struct
  open Resolve

  module Input = struct
    type t = Package_universe.t * Package.Name.t

    let equal = Tuple.T2.equal Package_universe.equal Package.Name.equal
    let hash = Tuple.T2.hash Package_universe.hash Package.Name.hash
    let to_dyn = Tuple.T2.to_dyn Package_universe.to_dyn Package.Name.to_dyn
  end

  let resolve_impl (package_universe, package) =
    let* candidates = universe_candidates package_universe in
    match Package.Name.Map.find candidates package with
    | None -> Memo.return None
    | Some candidate ->
      let { Candidate.lock_pkg = { info; exported_env; depexts; _ }; depends; paths; _ } =
        candidate
      in
      let locked, workspace =
        List.partition depends ~f:(fun (dep : Dune_pkg.Lock_dir.Dependency.t) ->
          Package.Name.Map.mem candidates dep.name)
      in
      let* depends =
        Memo.parallel_map locked ~f:(fun { Dune_pkg.Lock_dir.Dependency.name; loc } ->
          resolve loc name package_universe)
      in
      let workspace_deps =
        Package.Name.Set.of_list_map
          workspace
          ~f:(fun (dep : Dune_pkg.Lock_dir.Dependency.t) -> dep.name)
        |> fun names -> Package.Name.Set.remove names Dune_pkg.Dune_dep.name
      in
      let id = Pkg.Id.gen () in
      let paths = Paths.map_path paths ~f:Path.build in
      let t =
        { Pkg.id
        ; locked =
            (match package_universe with
             | Tool _ -> Memo.return (Opaque candidate)
             | Dependencies context -> find_locked context package)
        ; depends
        ; workspace_deps
        ; depexts
        ; paths
        ; info
        ; exported_env = []
        ; installed =
            Dependency.load paths ~variables:(Pkg_info.variables info) ~exported_env
            |> Action_builder.memoize "pkg-installed"
        }
      in
      let+ exported_env =
        let expander =
          Action_expander.expander (Package_universe.context_name package_universe) t
        in
        Memo.parallel_map exported_env ~f:(Action_expander.exported_env expander)
      in
      Some { t with exported_env }
  ;;

  let resolve =
    let memo =
      Memo.create
        "pkg-resolve"
        ~input:(module Input)
        ~human_readable_description:(fun (_, package) ->
          Pp.textf "- package %s" (Package.Name.to_string package) |> Option.some)
        resolve_impl
    in
    fun loc package package_universe ->
      Memo.exec memo (package_universe, package)
      >>| function
      | Some s -> s
      | None ->
        User_error.raise
          ~loc
          [ Pp.textf "Unknown package %S" (Package.Name.to_string package) ]
  ;;
end

module Install_action = struct
  (* The install action does the following:

     1. Runs the install action in the lock file (if it exists)
     2. Reads the .install file produced by the build command
     3. Discovers all the files produced by 1.
     4. Combines the set of files in 2. and 3. to produce a "cookie" file
  *)

  let installable_sections =
    Section.(Set.diff all (Set.of_list [ Misc; Libexec; Libexec_root ]))
    |> Section.Set.to_list
  ;;

  module Spec = struct
    type ('path, 'target) t =
      { (* location of the install file we must read (if produced) *)
        install_file : 'path
      ; (* location of the variables we must read (if produced) *)
        config_file : 'path
      ; (* where we are supposed to put the installed artifacts *)
        target_dir : 'target
      ; (* does the package have its own install command? *)
        install_action : [ `Has_install_action | `No_install_action ]
      ; package : Package.Name.t
      }

    let name = "install-file-run"
    let version = 2
    let runs_process = false
    let can_run_in_action_runner = false

    let bimap
          ({ install_file; config_file; target_dir; install_action = _; package = _ } as t)
          f
          g
      =
      { t with
        install_file = f install_file
      ; config_file = f config_file
      ; target_dir = g target_dir
      }
    ;;

    let is_useful_to_memoize = true

    let encode
          { install_file; config_file; target_dir; install_action; package }
          path
          target
      : Sexp.t
      =
      List
        [ path install_file
        ; path config_file
        ; target target_dir
        ; Atom (Package.Name.to_string package)
        ; Atom
            (match install_action with
             | `Has_install_action -> "has_install_action"
             | `No_install_action -> "no_install_action")
        ]
    ;;

    let collect_files ~root ~skip_dirs =
      List.iter skip_dirs ~f:(fun s -> assert (Path.equal root (Path.parent_exn s)));
      let path_of ~dir fname = Path.relative_fname (Path.relative root dir) fname in
      Fpath.traverse
        ~dir:(Path.to_string root)
        ~init:[]
        ~on_file:(fun ~dir fname acc -> path_of ~dir fname :: acc)
        ~enter_dir:(fun ~dir fname ->
          let path = path_of ~dir fname in
          not (List.mem skip_dirs path ~equal:Path.equal))
        ~on_error:
          (`Call
              (fun ~dir error acc ->
                if dir = "" then acc else Unix_error.Detailed.raise error))
        ()
    ;;

    let maybe_drop_sandbox_dir path =
      match Path.extract_build_context_dir_maybe_sandboxed path with
      | None -> path
      | Some (sandbox, source) ->
        let ctx =
          let name = Path.basename sandbox in
          Path.relative_fname (Path.build Path.Build.root) name
        in
        Path.append_source ctx source
    ;;

    let section_map_of_dir install_paths =
      (* reverse engineer the installed artifacts from running the install
         action by looking at the file system post running the action and
         taking educated guesses about which section each file belongs to *)
      let get = Install.Paths.get install_paths in
      List.concat_map installable_sections ~f:(fun section ->
        let path = get section in
        let files =
          match section with
          | Lib_root ->
            collect_files ~root:path ~skip_dirs:[ get Toplevel; get Stublibs; get Lib ]
          | Share_root -> collect_files ~root:path ~skip_dirs:[ get Share ]
          | _ -> collect_files ~root:path ~skip_dirs:[]
        in
        files
        |> List.rev_map ~f:(fun file ->
          let section =
            match
              match section with
              | Lib_root -> Some Section.Libexec_root
              | Lib -> Some Libexec
              | _ -> None
            with
            | None -> section
            | Some section' ->
              let perm =
                (Unix.stat (Path.to_string file)).st_perm |> Permissions.Mode.of_int
              in
              if Permissions.(test execute perm) then section' else section
          in
          section, maybe_drop_sandbox_dir file))
      |> Section.Map.of_list_multi
    ;;

    let maybe_set_executable section dst =
      match Section.should_set_executable_bit section with
      | false -> ()
      | true ->
        let dst = Path.to_string dst in
        let permission =
          let perm = (Unix.stat dst).st_perm |> Permissions.Mode.of_int in
          Permissions.(add execute) perm |> Permissions.Mode.to_int
        in
        Unix.chmod dst permission
    ;;

    let read_variables config_file =
      match Fpath.exists (Path.to_string config_file) with
      | false -> []
      | true ->
        let config =
          let filename = Path.to_string config_file in
          match
            Io.read_file_exn config_file
            |> OpamFile.Dot_config.read_from_string
                 ~filename:(OpamFile.make (OpamFilename.of_string filename))
          with
          | s -> s
          | exception OpamPp.Bad_format (pos, message) ->
            let loc =
              Option.map
                pos
                ~f:(fun { OpamParserTypes.FullPos.filename = _; start; stop } ->
                  let file_contents = Io.read_file_exn config_file in
                  let bols = ref [ 0 ] in
                  String.iteri file_contents ~f:(fun i ch ->
                    if ch = '\n' then bols := (i + 1) :: !bols);
                  let bols = Array.of_list (List.rev !bols) in
                  let make_pos (line, column) =
                    let pos_bol = bols.(line - 1) in
                    { Lexing.pos_fname = filename
                    ; pos_lnum = line
                    ; pos_bol
                    ; pos_cnum = pos_bol + column
                    }
                  in
                  let start = make_pos start in
                  let stop = make_pos stop in
                  Loc.create ~start ~stop)
            in
            let message_with_loc =
              (* The location is inlined b/c the original config file is going
                 to be deleted, so we don't be able to fetch the part of the
                 file that's bad *)
              let open Pp.O in
              let error =
                Pp.textf
                  "Error parsing %s"
                  (Path.basename config_file |> Filename.to_string)
              in
              match loc with
              | None -> error
              | Some loc ->
                (Loc.pp loc |> Pp.map_tags ~f:(fun Loc.Loc -> User_message.Style.Loc))
                ++ error
            in
            User_error.raise [ message_with_loc; User_error.reason (Pp.verbatim message) ]
        in
        OpamFile.Dot_config.bindings config
        |> List.map ~f:(fun (name, value) -> Package_variable_name.of_opam name, value)
    ;;

    (* On Windows, .install files may omit .exe for bin/sbin entries.
       Try the .exe variant if the original doesn't exist, mirroring opam. *)
    let maybe_add_exe src (entry : Path.t Install.Entry.Expanded.t) =
      match
        match Sys.win32, entry.section with
        | true, (Bin | Sbin) when not (Fpath.exists (Path.to_string src)) ->
          let src_exe_str = Bin.add_exe (Path.to_string src) in
          if Fpath.exists src_exe_str then Some src_exe_str else None
        | _ -> None
      with
      | None -> src, entry
      | Some src_exe_str ->
        ( Path.of_string src_exe_str
        , Install.Entry.map_dst entry ~f:Install.Entry.Dst.maybe_add_exe )
    ;;

    let install_entry
          ~src
          ~install_file
          ~install_paths
          (entry : Path.t Install.Entry.Expanded.t)
      =
      let src, entry = maybe_add_exe src entry in
      match Fpath.exists (Path.to_string src), entry.optional with
      | false, true -> None
      | false, false ->
        User_error.raise
          (* TODO loc *)
          [ Pp.textf
              "entry %s in %s does not exist"
              (Path.to_string_maybe_quoted src)
              (Path.to_string install_file)
          ]
      | true, _ ->
        let dst = Install.Entry.relative_installed_path entry ~paths:install_paths in
        Path.mkdir_p (Path.parent_exn dst);
        (let src =
           match Path.to_string src |> Unix.readlink with
           | exception Unix.Unix_error (_, _, _) -> src
           | link ->
             Path.external_
               (let base = Path.parent_exn src in
                Filename.concat (Path.to_absolute_filename base) link
                |> Path.External.of_string)
         in
         Io.portable_hardlink ~overwrite:true ~src ~dst);
        maybe_set_executable entry.section dst;
        Some (entry.section, dst)
    ;;

    let resolve_symlinks_in root =
      let on_symlink ~dir fname () =
        let path = Filename.concat root (Filename.append dir fname) in
        match Fpath.follow_symlink path with
        | Error (Unix_error e) -> Unix_error.Detailed.raise e
        | Error Not_a_symlink ->
          Code_error.raise
            "resolve_symlinks_in: not a symlink"
            [ "path", Dyn.string path ]
        | Error Max_depth_exceeded ->
          User_error.raise
            [ Pp.textf
                "Unable to resolve symlink %s: too many levels of symbolic links"
                path
            ]
        | Ok resolved ->
          (match Unix.lstat resolved with
           | { Unix.st_kind = S_REG; _ } ->
             (* CR-someday rgrinberg: pass chmod:true here? *)
             Fpath.unlink_exn path;
             Io.portable_hardlink
               ~overwrite:true
               ~src:(Path.of_string resolved)
               ~dst:(Path.of_string path)
           | _ -> ());
          (), None
      in
      Fpath.traverse
        ~dir:root
        ~init:()
        ~on_other:`Ignore
        ~on_symlink:(`Call on_symlink)
        ()
    ;;

    let action
          { package; install_file; config_file; target_dir; install_action }
          ~ectx:_
          ~eenv:_
      =
      let open Fiber.O in
      let* () = Fiber.return () in
      let install_paths =
        let relative = Path.relative in
        let roots = Install.Roots.opam_from_prefix ~relative (Path.build target_dir) in
        Install.Paths.make ~relative ~package ~roots
      in
      let* files =
        let from_install_action =
          match install_action with
          | `No_install_action -> Section.Map.empty
          | `Has_install_action -> section_map_of_dir install_paths
        in
        let+ from_install_file =
          (* Read all the artifacts from the .install file produced by
             the build command. This is the happy path where we don't guess
             anything. *)
          Async.async (fun () -> Fpath.exists (Path.to_string install_file))
          >>= function
          | false -> Fiber.return Section.Map.empty
          | true ->
            let* map =
              let install_entries =
                let dir = Path.parent_exn install_file in
                Install.Entry.Expanded.load_install_file install_file (fun local ->
                  Path.append_local dir local)
              in
              let+ install_entries =
                Fiber.parallel_map install_entries ~f:(fun (entry : _ Install.Entry.t) ->
                  Async.async (fun () ->
                    install_entry ~src:entry.src ~install_file ~install_paths entry))
                >>| List.filter_opt
              in
              List.rev_map install_entries ~f:(fun (section, file) ->
                let file = maybe_drop_sandbox_dir file in
                section, file)
              |> Section.Map.of_list_multi
            in
            let+ () =
              Async.async (fun () ->
                (* CR-someday rgrinberg: pass chmod:true here? *)
                Fpath.unlink_exn (Path.to_string install_file))
            in
            map
        in
        let declared =
          Section.Map.values from_install_file |> List.concat |> Path.Set.of_list
        in
        let from_install_action =
          Section.Map.map from_install_action ~f:(fun files ->
            List.filter files ~f:(fun file -> not (Path.Set.mem declared file)))
        in
        (* Combine the artifacts declared in the .install, and the ones we discovered
           by runing the install action *)
        (* TODO we should make sure that overwrites aren't allowed *)
        Section.Map.union from_install_action from_install_file ~f:(fun _ x y ->
          Some (x @ y))
        |> Section.Map.map ~f:(List.sort_uniq ~compare:Path.compare)
      in
      let* cookies =
        let+ variables = Async.async (fun () -> read_variables config_file) in
        { Install_cookie.Gen.files; variables }
      in
      Async.async (fun () ->
        (* Resolve symlinks in target_dir so that the cache can store them. The
         dune cache doesn't support symlinks, so we replace them with hardlinks
         to their targets. *)
        if Fpath.exists (Path.Build.to_string target_dir)
        then resolve_symlinks_in (Path.Build.to_string target_dir);
        (* Produce the cookie file in the standard path *)
        let cookie_file = Path.build @@ Paths.install_cookie' target_dir in
        cookie_file |> Path.parent_exn |> Path.mkdir_p;
        Install_cookie.dump cookie_file cookies)
    ;;
  end

  module A = Action_ext.Make (Spec)

  let action (p : Path.Build.t Paths.t) install_action =
    A.action
      { Spec.install_file = Path.build @@ Paths.install_file p
      ; config_file = Path.build @@ Paths.config_file p
      ; target_dir = p.target_dir
      ; install_action
      ; package = p.name
      }
  ;;
end

let rule ~loc { Action_builder.With_targets.build; targets } =
  (* TODO this ignores the workspace file *)
  Rule.make ~info:(Rule.Info.From_dune_file loc) ~targets build |> Rules.Produce.rule
;;

module Copy_source = struct
  module Spec = struct
    type ('path, 'target) t = 'path * 'target

    let name = "copy-package-source"
    let version = 1
    let is_useful_to_memoize = true
    let runs_process = false
    let can_run_in_action_runner = false
    let bimap (src, dst) f g = f src, g dst
    let encode (src, dst) input output = Sexp.List [ input src; output dst ]

    let action (src, dst) ~ectx:_ ~eenv:_ =
      Async.async (fun () ->
        Io.copy_file_exn
          ~overwrite:true
          ~chmod:(Permissions.add Permissions.write)
          ~src
          ~dst:(Path.build dst)
          ())
    ;;
  end

  include Action_ext.Make (Spec)
end

module Prepare_source = struct
  module A = Action_ext.Make (struct
      type ('path, 'target) t = 'path

      let name = "prepare-package-source"
      let version = 1
      let runs_process = false
      let can_run_in_action_runner = false
      let is_useful_to_memoize = false
      let bimap dir f _ = f dir
      let encode dir path _ = path dir

      let action source_dir ~ectx:_ ~eenv:_ =
        Path.mkdir_p source_dir;
        Fiber.Temp.with_temp_dir
          ~parent_dir:(Path.parent_exn source_dir)
          ~prefix:".dune"
          ~suffix:"copy"
          ~f:(fun tmp ->
            let tmp = Result.ok_exn tmp in
            Async.async (fun () ->
              let tmp = Path.relative tmp "source" in
              let make_writable = Permissions.add Permissions.write in
              let copy ~dir file () =
                let path = Path.relative_fname (Path.relative source_dir dir) file in
                Io.copy_file_exn
                  ~overwrite:false
                  ~chmod:make_writable
                  ~src:path
                  ~dst:tmp
                  ();
                Fpath.rename_exn (Path.to_string tmp) (Path.to_string path)
              in
              Fpath.traverse
                ~dir:(Path.to_string source_dir)
                ~init:()
                ~on_file:copy
                ~on_symlink:
                  (`Call
                      (fun ~dir file () ->
                        copy ~dir file ();
                        (), None))
                ()))
      ;;
    end)

  let action dir =
    A.action dir
    |> Action.Full.make ~sandbox:Sandbox_config.needs_sandboxing
    |> Action_builder.With_targets.return
  ;;
end

let dune_dep =
  lazy (Sys.executable_name |> Path.External.of_string |> Path.external_ |> Dep.file)
;;

(* The rule building a package by its recipe. [source] depends on the package's
   source files. [inputs] are the package's dependencies and the environment
   they make. *)
let recipe_rule candidate ~build ~source ~inputs =
  let { Candidate.lock_pkg = { info; _ }; paths = write_paths; install; _ } = candidate in
  let depends = Candidate.dependencies candidate in
  let depends_on_dune = Package.Name.Set.mem depends Dune_pkg.Dune_dep.name in
  let build =
    let open Action_builder.O in
    let* dependencies, env = inputs in
    let expander = Action_expander.for_recipe candidate ~dependencies in
    let commands =
      let open Memo.O in
      let+ build_action =
        match build with
        | None -> Memo.return []
        | Some (Build_command.Action action) ->
          Action_expander.expand expander ~env action >>| List.singleton
        | Some Dune ->
          (* CR-someday rgrinberg: respect [dune subst] settings. *)
          Memo.return
            [ Command.run_dyn_prog
                (Action_builder.return (Ok (Path.of_string Sys.executable_name)))
                ~dir:(Path.build write_paths.source_dir)
                [ A "build"; A "-p"; A (Package.Name.to_string write_paths.name) ]
            ]
      and+ install_action, install_action_kind =
        match install with
        | None -> Memo.return ([], `No_install_action)
        | Some action ->
          let+ install_action = Action_expander.expand expander ~env action in
          let mkdir_install_dirs =
            let install_paths = Paths.install_paths write_paths in
            Install_action.installable_sections
            |> List.map ~f:(fun section ->
              Install.Paths.get install_paths section |> Action.mkdir)
            |> Action.progn
            |> Action.Full.make
            |> Action_builder.With_targets.return
          in
          [ mkdir_install_dirs; install_action ], `Has_install_action
      in
      build_action, install_action, install_action_kind
    in
    let* build_action, install_action, install_action_kind =
      Action_builder.of_memo commands
    in
    let install_file_action =
      Install_action.action write_paths install_action_kind
      |> Action.Full.make
      |> Action_builder.return
      |> Action_builder.with_no_targets
    in
    (* Action to print a "Building" message for the package if its
       target directory is not yet created. *)
    let progress_building =
      Pkg_build_progress.progress_action info.name info.version `Building
      |> Action.Full.make
      |> Action_builder.return
      |> Action_builder.with_no_targets
    in
    let action =
      Action_builder.progn (build_action @ install_action @ [ install_file_action ])
      |> Action_builder.With_targets.map ~f:(fun action ->
        let var = Opam_switch.opam_switch_prefix_var_name in
        let action =
          Action.Full.add_env (Env.remove env ~var) action
          |> Action.Full.map ~f:(fun action ->
            Action.Setenv_path (var, Path.build write_paths.target_dir, action))
        in
        let uses_dune =
          depends_on_dune
          ||
          match build with
          | Some Dune -> true
          | Some (Action _) | None -> false
        in
        let action = Action.Full.add_sandbox Sandbox_config.needs_sandboxing action in
        if uses_dune then Action.Full.disable_sandbox_policy action else action)
    in
    let* () = source in
    let* () =
      if depends_on_dune
      then Action_builder.dep (Lazy.force dune_dep)
      else Action_builder.return ()
    in
    let prepare_source =
      match build, install with
      | Some (Action _), _ | _, Some _ ->
        [ Prepare_source.action (Path.build write_paths.source_dir) ]
      | (None | Some Dune), None -> []
    in
    let { Action_builder.With_targets.build; targets = _ } =
      Action_builder.progn (prepare_source @ [ progress_building; action ])
    in
    build
  in
  Action_builder.with_no_targets build
  |> Action_builder.With_targets.add_directories
       ~directory_targets:[ write_paths.target_dir ]
  |> rule ~loc:Loc.none
;;

(* The fetched source of a package with its lock directory files and extra
   sources laid over it. A source in a workspace directory is read from its
   source copies under [workspace_source]. *)
let candidate_source_input candidate =
  let loc = Candidate.source_loc candidate in
  let* files, directories =
    Candidate.fetched_source_root candidate
    >>= function
    | None -> Memo.return ([], [])
    | Some root ->
      let+ source = listing ~loc root in
      let root =
        match root, candidate.universe with
        | Fs (In_source_dir _), Dependencies context ->
          Path.build (workspace_source context (Candidate.name candidate))
        | Fs (In_source_dir dir), Tool _ ->
          (* Dev tools are built in the private context, which has no source
             copies of workspace files. *)
          User_error.raise
            ~loc
            [ Pp.textf
                "The source of a dev tool package cannot be the workspace directory %s."
                (Path.Source.to_string_maybe_quoted dir)
            ]
            ~hints:[ Pp.text "Use an absolute path to the directory instead." ]
        | (Fs (External _) | Build _), _ -> Backing.path root
      in
      Source_input.files_at source root, source.directories
  in
  let* lock_files = lock_dir_files candidate in
  let lock_root =
    match candidate.files_dir with
    | In_source_tree dir ->
      Path.build (Path.Build.append_source Lock_dir.context.build_dir dir)
    | (In_build_dir _ | External _) as path -> path
  in
  let+ extra_sources =
    Memo.List.map candidate.lock_pkg.info.extra_sources ~f:(fun (local, source) ->
      let+ kind = Lock_dir.source_kind source >>| User_error.ok_exn in
      let path =
        match kind with
        | `Local (_, External path) -> Path.external_ path
        | `Local (_, In_source_dir path) ->
          (* The rule preparing the source has no source copies of
               workspace files outside the package's own source. *)
          User_error.raise
            ~loc:(Dune_pkg.Lock_dir.loc_in_source_tree (fst source.url))
            [ Pp.textf
                "The local extra source %s is in the workspace."
                (Path.Source.to_string_maybe_quoted path)
            ]
            ~hints:[ Pp.text "Use an absolute path to the extra source." ]
        | `Fetch -> Fetch_rules.make_target ~kind:File source |> Path.build
      in
      path, local)
  in
  files @ Source_input.files_at lock_files lock_root @ extra_sources, directories
;;

let prepared_source_rule input ~target ~patches =
  let build =
    let open Action_builder.O in
    let* files, directories = Action_builder.of_memo input in
    let+ () = Action_builder.paths (List.map files ~f:fst) in
    let copies =
      Action.progn
        (List.map (Path.Local.root :: directories) ~f:(fun local ->
           Action.mkdir (Path.Build.append_local target local))
         @ List.map files ~f:(fun (src, local) ->
           let dst = Path.Build.append_local target local in
           Action.progn
             [ Action.mkdir (Path.Build.parent_exn dst)
             ; Action.remove_tree dst
             ; Copy_source.action (src, dst)
             ]))
    in
    let patches =
      List.map patches ~f:(fun (_loc, patch) ->
        Dune_patch.action ~patch:(Path.build (Path.Build.append_local target patch))
        |> Action.chdir target)
    in
    Action.progn (copies :: patches)
    |> Action.Full.make ~sandbox:Sandbox_config.needs_sandboxing
  in
  Action_builder.with_no_targets build
  |> Action_builder.With_targets.add_directories ~directory_targets:[ target ]
  |> rule
       ~loc:
         (match patches with
          | (loc, _) :: _ -> loc
          | [] -> Loc.none)
;;

module Gen_rules = Build_config.Gen_rules

let pkg_alias_disabled =
  Action_builder.fail
    { fail =
        (fun () ->
          let error =
            [ Pp.text "The @pkg-install alias cannot be used without a lock dir" ]
          in
          let hints =
            [ Pp.concat
                ~sep:Pp.space
                [ Pp.text "You might want to create the lock dir with"
                ; User_message.command "dune pkg lock"
                ]
            ]
          in
          User_error.raise ~hints error)
    }
;;

let all_deps universe =
  let* candidates = universe_candidates universe in
  Package.Name.Map.keys candidates
  |> Memo.parallel_map ~f:(fun package -> Resolve.resolve Loc.none package universe)
  >>| Pkg.top_closure
;;

let setup_pkg_install_alias =
  let build_packages_of_context ctx_name =
    (* Fetching the package target implies that we will also fetch the extra
       sources. *)
    let open Action_builder.O in
    let* packages = Action_builder.of_memo (all_deps (Dependencies ctx_name)) in
    Pkg.deps ctx_name packages ~stage:false
  in
  fun ~dir ctx_name ->
    (* We only need to build when the build_dir is the root of the context *)
    match
      let build_dir = Context_name.build_dir ctx_name in
      Path.Build.equal dir build_dir
    with
    | false -> Gen_rules.no_rules
    | true ->
      let rule =
        let* active = Lock_dir.lock_dir_active ctx_name in
        let alias = Alias.make ~dir Alias0.pkg_install in
        Rules.collect_unit (fun () ->
          let deps =
            match active with
            | true -> build_packages_of_context ctx_name
            | false -> pkg_alias_disabled
          in
          Rules.Produce.Alias.add_deps alias deps)
      in
      Gen_rules.make
        ~build_dir_only_sub_dirs:
          (Gen_rules.Build_only_sub_dirs.singleton ~dir Subdir_set.empty)
        rule
;;

(* A package of a dev tool is built by its recipe, from a private copy of its
   source. *)
let gen_dev_tool_rule tool name =
  let universe = Package_universe.Tool tool in
  let* candidates = universe_candidates universe in
  match Package.Name.Map.find candidates name with
  | None -> Memo.return ()
  | Some candidate ->
    let { Candidate.paths = { source_dir; _ }; build; _ } = candidate in
    let* pkg = Resolve.resolve Loc.none (Candidate.name candidate) universe
    and* ((files, _) as input) = candidate_source_input candidate in
    let* source =
      match files with
      | [] -> Memo.return (Action_builder.return ())
      | _ :: _ ->
        let+ () =
          prepared_source_rule (Memo.return input) ~target:source_dir ~patches:[]
        in
        Action_builder.path (Path.build source_dir)
    in
    let inputs =
      let open Action_builder.O in
      let closure = Pkg.deps_closure pkg in
      let context = Package_universe.context_name universe in
      (* The whole installation of each dependency, not only the files its
         cookie lists. *)
      let* () = Pkg.deps context closure ~stage:false in
      let+ dependencies = Pkg.installed closure in
      dependencies, Pkg.exported_env pkg
    in
    recipe_rule candidate ~build ~source ~inputs
;;

let setup_rules ~components ~dir ctx =
  (* Note that the path components in the following patterns must
     correspond to the paths in [Candidate.t]. The string
     ".dev-tool" is hardcoded into several patterns, and must match
     the value of [Pkg_dev_tool.install_path_base_dir_name]. *)
  assert (String.equal Pkg_dev_tool.install_path_base_dir_name ".dev-tool");
  match Context_name.is_default ctx, components with
  | _, [ ".dune-source"; name ] ->
    let name = Package.Name.of_string name in
    let+ candidate = find_candidate ctx name
    and+ preparation = preparation ctx name in
    (match candidate, preparation with
     | Some candidate, Some { patches; _ } ->
       let target = prepared_source ctx name in
       let input = candidate_source_input candidate in
       Gen_rules.make
         ~directory_targets:(Path.Build.Map.singleton target Loc.none)
         (Rules.collect_unit (fun () -> prepared_source_rule input ~target ~patches))
     | _ -> Gen_rules.no_rules)
  | true, [ ".dev-tool"; name; package ] ->
    let* names = Lock_dir.tool_names () in
    let tool_name =
      match Dune_pkg.Tool_name.of_string_opt name with
      | Some tool_name when Dune_pkg.Tool_name.Set.mem names tool_name -> tool_name
      | _ -> User_error.raise [ Pp.textf "No such dev tool: %s" name ]
    in
    let+ rules =
      Rules.collect_unit (fun () ->
        gen_dev_tool_rule tool_name (Package.Name.of_string package))
    in
    Gen_rules.make ~directory_targets:(Rules.directory_targets rules) (Memo.return rules)
  | _, [ ".dune-source" ] | true, ([ ".dev-tool" ] | [ ".dev-tool"; _ ]) ->
    Gen_rules.make_empty ~dir Subdir_set.all |> Memo.return
  | _, ".dune-source" :: _ :: _ :: _ | true, ".dev-tool" :: _ :: _ :: _ :: _ ->
    Memo.return (Gen_rules.Redirect_to_parent Gen_rules.Rules.empty)
  | is_default, [] ->
    let sub_dirs =
      Filename.of_string_exn ".dune-source"
      :: (if is_default then [ Filename.dev_tool_dir_basename ] else [])
    in
    let build_dir_only_sub_dirs =
      Gen_rules.Build_only_sub_dirs.singleton ~dir @@ Subdir_set.of_list sub_dirs
    in
    Memo.return @@ Gen_rules.make ~build_dir_only_sub_dirs (Memo.return Rules.empty)
  | _ -> Memo.return Gen_rules.no_rules
;;

let resolve_pkg_dep context (loc, package_name) =
  Resolve.resolve loc package_name (Package_universe.Dependencies context)
;;

let dependency context candidate =
  Action_builder.of_memo (resolve_pkg_dep context (Loc.none, Candidate.name candidate))
  |> Action_builder.bind ~f:(fun { Pkg.installed; _ } -> installed)
;;

let find_opaque context name =
  find_locked context name
  >>| function
  | Native _ | Not_locked -> None
  | Opaque candidate ->
    Some (Candidate.install_dir candidate, dependency context candidate)
;;

let ocaml_toolchain context =
  Memo.push_stack_frame ~human_readable_description:(fun () ->
    Pp.textf
      "Loading OCaml toolchain from Lock directory for context %S"
      (Context_name.to_string context))
  @@ fun () ->
  let* lock_dir = Lock_dir.get context in
  match lock_dir.ocaml with
  | None -> Memo.return None
  | Some ocaml ->
    let+ pkg = resolve_pkg_dep context ocaml in
    let toolchain =
      let open Action_builder.O in
      let transitive_deps = pkg :: Pkg.deps_closure pkg in
      let* env, binaries =
        Action_builder.List.fold_left
          ~init:(Global.rule_env (), Path.Set.empty)
          ~f:(fun (env, binaries) pkg ->
            let env = Env.extend_env env (Pkg.exported_env pkg) in
            let+ cookie = Install_cookie.read pkg.paths in
            let binaries =
              Section.Map.find cookie.files Bin
              |> Option.value ~default:[]
              |> Path.Set.of_list
              |> Path.Set.union binaries
            in
            env, binaries)
          transitive_deps
      in
      let path = Env_path.path (Global.rule_env ()) in
      Action_builder.of_memo @@ Ocaml_toolchain.of_binaries ~path context env binaries
    in
    Some (Action_builder.memoize "ocaml_toolchain" toolchain)
;;

let compiler_packages =
  Memo.create
    "compiler-packages"
    ~input:(module Context_name)
    (fun context ->
       Lock_dir.lock_dir_active context
       >>= function
       | false -> Memo.return []
       | true ->
         let* lock_dir = Lock_dir.get context in
         (match lock_dir.ocaml with
          | None -> Memo.return []
          | Some ocaml ->
            let+ pkg = resolve_pkg_dep context ocaml in
            pkg :: Pkg.deps_closure pkg))
;;

let compiler_dep context =
  Action_builder.bind
    (Action_builder.of_memo (Memo.exec compiler_packages context))
    ~f:(Pkg.deps context ~stage:true)
;;

let compiler_tool_dep prog =
  match Path.as_in_build_dir prog with
  | None -> Action_builder.return ()
  | Some prog ->
    (match Install.Context.of_path prog, package_of_artifact_path prog with
     | Some context, Some package ->
       let open Action_builder.O in
       let* compiler = Action_builder.of_memo (Memo.exec compiler_packages context) in
       if
         List.exists compiler ~f:(fun (pkg : Pkg.t) ->
           Package.Name.equal pkg.info.name package)
       then compiler_dep context
       else Action_builder.return ()
     | (Some _ | None), _ -> Action_builder.return ())
;;

let all_project_deps context = all_deps (Dependencies context)

let project_deps ~(packages : Package.Name.Selection.t) context =
  let+ all_project_deps = all_project_deps context in
  match packages with
  | All -> all_project_deps
  | Only packages ->
    List.filter all_project_deps ~f:(fun (pkg : Pkg.t) ->
      Package.Name.Set.mem packages pkg.info.name)
;;

let describe_packages : Package.Name.Selection.t -> string = function
  | All -> "all packages"
  | Only packages ->
    Package.Name.Set.to_list packages
    |> List.map ~f:Package.Name.to_string
    |> String.concat ~sep:", "
;;

module Context_and_packages = struct
  type t = Context_name.t * Package.Name.Selection.t

  let to_dyn = Tuple.T2.to_dyn Context_name.to_dyn Package.Name.Selection.to_dyn
  let equal = Tuple.T2.equal Context_name.equal Package.Name.Selection.equal
  let hash = Tuple.T2.hash Context_name.hash Package.Name.Selection.hash
end

let declared_packages context (packages : Package.Name.Selection.t) =
  match packages with
  | All -> locked_package_names context >>| Package.Name.Set.of_list
  | Only packages ->
    let+ compiler = Memo.exec compiler_packages context in
    Package.Name.Set.union
      packages
      (Package.Name.Set.of_list_map compiler ~f:(fun (pkg : Pkg.t) -> pkg.info.name))
;;

(* The binaries that [packages] install, building them. *)
let installed_binaries packages =
  let+ dependencies, _ =
    Action_builder.evaluate_and_collect_facts (Pkg.installed packages)
  in
  List.concat_map dependencies ~f:(fun (dependency : Dependency.t) ->
    Section.Map.Multi.find dependency.files Bin)
  |> binaries_by_name
;;

let depends_on_workspace (pkg : Pkg.t) =
  List.exists (pkg :: Pkg.deps_closure pkg) ~f:(fun (p : Pkg.t) ->
    not (Package.Name.Set.is_empty p.workspace_deps))
;;

let lock_dir_binaries =
  Memo.create
    "lock-directory-binaries"
    ~input:(module Context_and_packages)
    ~human_readable_description:(fun (context, packages) ->
      Some
        (Pp.textf
           "Loading the binaries of %s in the lock directory for %S"
           (describe_packages packages)
           (Context_name.to_string context)))
    (fun (context, packages) ->
       let* declared = declared_packages context packages in
       let* deps = project_deps ~packages:(Only declared) context in
       let* _, opaque = Pkg.partition deps in
       let opaque =
         match packages with
         | All -> List.filter opaque ~f:(fun pkg -> not (depends_on_workspace pkg))
         | Only _ -> opaque
       in
       installed_binaries opaque)
;;

let which ~packages context program =
  let+ binaries = Memo.exec lock_dir_binaries (context, packages) in
  Filename.Map.find binaries program
;;

let tool_binaries name ~packages =
  let universe = Package_universe.Tool name in
  Memo.parallel_map packages ~f:(fun package -> Resolve.resolve Loc.none package universe)
  >>= installed_binaries
;;

let ocamlpath universe =
  let+ all_project_deps = all_deps universe in
  let env = Pkg.build_env_of_deps all_project_deps in
  Env.Map.find env Dune_findlib.Config.ocamlpath_var
  |> Option.value ~default:[]
  |> List.map ~f:(function
    | Value.Dir p | Path p -> p
    | String s -> Path.of_filename_relative_to_initial_cwd s
    | Jobs jobs -> Path.of_filename_relative_to_initial_cwd (Int.to_string jobs))
;;

let project_ocamlpath context = ocamlpath (Dependencies context)
let dev_tool_ocamlpath dev_tool = ocamlpath (Tool (Dune_pkg.Dev_tool.tool_name dev_tool))
let lock_dir_active = Lock_dir.lock_dir_active
let lock_dir_path = Lock_dir.get_path

let dev_tool_env tool =
  let package_name = Dune_pkg.Dev_tool.package_name tool in
  Memo.push_stack_frame ~human_readable_description:(fun () ->
    Pp.textf
      "lock directory environment for dev tools %S"
      (Package.Name.to_string package_name))
  @@ fun () ->
  let+ pkg =
    Resolve.resolve Loc.none package_name (Tool (Dune_pkg.Dev_tool.tool_name tool))
  in
  Pkg.exported_env pkg
;;

let exported_env context =
  Memo.push_stack_frame ~human_readable_description:(fun () ->
    Pp.textf "lock directory environment for context %S" (Context_name.to_string context))
  @@ fun () ->
  let+ all_project_deps = all_project_deps context in
  Pkg.build_env_of_deps all_project_deps |> Value_list_env.to_env
;;

let lock_dir_package_env =
  Memo.create
    "lock-directory-package-env"
    ~input:(module Context_and_packages)
    ~human_readable_description:(fun (context, packages) ->
      Some
        (Pp.textf
           "lock directory environment of %s for context %S"
           (describe_packages packages)
           (Context_name.to_string context)))
    (fun (context, packages) ->
       lock_dir_active context
       >>= function
       | false -> Memo.return Env.empty
       | true ->
         let+ deps = project_deps ~packages context in
         Pkg.build_env_of_deps deps |> Value_list_env.to_env)
;;

let env_for_packages ~(packages : Package.Name.Selection.t) context =
  Memo.exec lock_dir_package_env (context, packages)
;;

let bin_paths_for_packages ~packages context =
  let+ env = env_for_packages ~packages context in
  Env_path.path env
;;

let compiler_bin_paths context =
  lock_dir_active context
  >>= function
  | false -> Memo.return []
  | true ->
    let* lock_dir = Lock_dir.get context in
    (match lock_dir.ocaml with
     | None -> Memo.return []
     | Some ocaml ->
       let+ pkg = resolve_pkg_dep context ocaml in
       let compiler_deps =
         Pkg.deps_closure pkg
         |> List.filter ~f:(fun (pkg : Pkg.t) ->
           Dune_pkg.Dev_tool.is_compiler_package pkg.info.name)
       in
       Pkg.build_env_of_deps (compiler_deps @ [ pkg ])
       |> Value_list_env.to_env
       |> Env_path.path)
;;

let find_package ctx pkg =
  lock_dir_active ctx
  >>= function
  | false -> Memo.return None
  | true ->
    let+ pkg = resolve_pkg_dep ctx (Loc.none, pkg) in
    Some (Pkg.deps ctx (pkg :: Pkg.deps_closure pkg) ~stage:false)
;;

let package_prefixes ctx =
  lock_dir_active ctx
  >>= function
  | false -> Memo.return []
  | true ->
    all_project_deps ctx
    >>| List.map ~f:(fun { Pkg.info = { name; _ }; paths = { Paths.target_dir; _ }; _ } ->
      Path.as_in_build_dir_exn target_dir, name)
;;

let workspace_dependent_packages ctx =
  lock_dir_active ctx
  >>= function
  | false -> Memo.return Package.Name.Set.empty
  | true ->
    all_project_deps ctx
    >>| List.filter_map ~f:(fun (pkg : Pkg.t) ->
      if depends_on_workspace pkg then Some pkg.info.name else None)
    >>| Package.Name.Set.of_list
;;

let resolve_installed_file ~loc ~context_name ~pkg_name ~section ~file =
  let open Action_builder.O in
  let* { paths; installed; _ } =
    Action_builder.of_memo (resolve_pkg_dep context_name (loc, pkg_name))
  in
  let* { files; _ } = installed in
  let section_dir =
    let install_paths = Lazy.force paths.install_paths in
    Install.Paths.get install_paths section
  in
  let path = Path.append_local section_dir file in
  let installed = Section.Map.find files section |> Option.value ~default:[] in
  match List.exists installed ~f:(Path.equal path) with
  | true ->
    let+ () = Action_builder.path path in
    path
  | false ->
    let file_str = Path.Local.to_string file in
    let candidates =
      List.filter_map installed ~f:(Path.drop_prefix ~prefix:section_dir)
      |> List.map ~f:Path.Local.to_string
    in
    User_error.raise
      ~loc
      ~hints:(User_message.did_you_mean file_str ~candidates)
      [ Pp.textf
          "File %s not found in section %s of package %s"
          file_str
          (Section.to_string section)
          (Package.Name.to_string pkg_name)
      ]
;;

let all_filtered_depexts context =
  let* all_project_deps = all_project_deps context in
  Memo.List.map all_project_deps ~f:(fun (pkg : Pkg.t) ->
    let expander = Action_expander.expander context pkg in
    Action_expander.Expander.filtered_depexts expander)
  >>| List.concat
  >>| List.sort_uniq ~compare:String.compare
;;

(* Install layouts of packages selected per context: workspace, natively
   built and opaque packages alike. *)
let materialize_ordered context names =
  let open Action_builder.O in
  let packages = Package.Name.Set.of_list names in
  let root = Install_layout.root context packages in
  let prefix = Path.build root in
  let* workspace = Action_builder.of_memo (Dune_load.packages ()) in
  let* dependencies =
    Action_builder.List.map names ~f:(fun name ->
      let* locked = Action_builder.of_memo (find_locked context name) in
      match locked with
      | Opaque candidate -> dependency context candidate
      | Native (candidate, _) ->
        Action_builder.return (native_dependency ~prefix candidate)
      | Not_locked ->
        (* Not locked, so a workspace package. *)
        (match Package.Name.Map.find workspace name with
         | None ->
           Code_error.raise
             "materialize_ordered: package neither locked nor in the workspace"
             [ "name", Package.Name.to_dyn name ]
         | Some package -> Action_builder.return (workspace_dependency ~prefix package)))
  in
  Layout.materialize context ~packages ~root dependencies
;;

let materialized_env context packages =
  let open Action_builder.O in
  materialize_ordered context (Package.Name.Set.to_list packages) >>= layout_env
;;

let package_universe =
  Per_context.create_by_name ~name:"package-universe" (fun context ->
    Memo.lazy_ ~name:"package-universe" (fun () ->
      let+ workspace = Dune_load.packages ()
      and+ platform = Lock_dir.Sys_vars.solver_env
      and+ lock_dir = Lock_dir.get context in
      Dune_pkg.Package_universe.create_unvalidated
        ~platform
        (Package.Name.Map.map workspace ~f:Dune_pkg.Local_package.of_package)
        lock_dir)
    |> Memo.Lazy.force)
  |> Staged.unstage
;;

let locked_package_dependencies context name =
  let* candidates = candidates context in
  match Package.Name.Map.find candidates name with
  | None ->
    User_error.raise
      [ Pp.textf "Package %s does not exist" (Package.Name.to_string name) ]
  | Some { Candidate.depends; _ } ->
    let+ workspace = Dune_load.packages ()
    and+ lock_dir = Lock_dir.get context in
    List.filter_map depends ~f:(fun { Dune_pkg.Lock_dir.Dependency.name = dep; loc } ->
      if Package.Name.equal dep Dune_pkg.Dune_dep.name
      then None
      else if Package.Name.Map.mem candidates dep || Package.Name.Map.mem workspace dep
      then Some dep
      else if Dune_pkg.Lock_dir.Packages.mem lock_dir.packages dep
      then
        User_error.raise
          ~loc:(Dune_pkg.Lock_dir.loc_in_source_tree loc)
          [ Pp.textf
              "Package %S depends on %S, which is not enabled on the current platform."
              (Package.Name.to_string name)
              (Package.Name.to_string dep)
          ]
      else
        User_error.raise
          [ Pp.textf
              "Locked package %S depends on workspace package %S, which is disabled or \
               excluded by --only-packages."
              (Package.Name.to_string name)
              (Package.Name.to_string dep)
          ])
;;

let package_dependencies context name =
  let* workspace = Dune_load.packages () in
  match Package.Name.Map.mem workspace name with
  | false -> locked_package_dependencies context name
  | true ->
    Lock_dir.lock_dir_active context
    >>= (function
     | false -> Memo.return []
     | true ->
       let+ universe = package_universe context in
       Dune_pkg.Package_universe.selected_dependencies_of_local_package universe name)
;;

let package_closure =
  let module Closure = Top_closure.Make (Package.Name.Set) (Memo) in
  let memo =
    Memo.create
      "package-closure"
      ~input:(module Context_and_package)
      (fun (context, name) ->
         let* workspace = Dune_load.packages () in
         (* The closure passes through a workspace package on behalf of another
            package, which only needs it installed. Its test, doc and
            dev-setup dependencies are for developing it, and often depend
            back on the package that needs it, so including them would add
            unrelated packages and false cycles. *)
         let deps name =
           match Package.Name.Map.mem workspace name with
           | false -> locked_package_dependencies context name
           | true ->
             let+ universe = package_universe context in
             Dune_pkg.Package_universe.install_dependencies_of_local_package universe name
         in
         let* direct = deps name in
         Closure.top_closure ~key:Fun.id ~deps direct
         >>| function
         | Ok ordered -> ordered
         | Error cycle ->
           User_error.raise
             [ Pp.text "Dependency cycle between packages:"
             ; Pp.chain cycle ~f:(fun name -> Pp.verbatim (Package.Name.to_string name))
             ])
  in
  fun context name -> Memo.exec memo (context, name)
;;

let native_program_bin_dirs program =
  let package =
    let open Option.O in
    let* path = Path.as_in_build_dir program in
    let* context = Install.Context.of_path path in
    let+ package = package_of_artifact_path path in
    context, package
  in
  match package with
  | None -> Action_builder.return []
  | Some (context, package) ->
    let open Action_builder.O in
    Action_builder.of_memo (find_locked context package)
    >>= (function
     | Opaque _ | Not_locked -> Action_builder.return []
     | Native _ ->
       let* closure = Action_builder.of_memo (package_closure context package) in
       let+ bin_dir =
         Install_layout.bin_dir context (Package.Name.Set.of_list (package :: closure))
       in
       [ Path.build bin_dir ])
;;

let reaches_workspace context name ~owner =
  let* candidates = candidates context in
  match Package.Name.Map.mem candidates name with
  | false -> Memo.return false
  | true ->
    let+ closure = package_closure context name
    and+ workspace = Dune_load.packages () in
    List.exists closure ~f:(fun dep ->
      match owner with
      | Some owner -> Package.Name.equal dep owner
      | None -> Package.Name.Map.mem workspace dep)
;;

let gen_mounted_rule context candidate =
  let name = Candidate.name candidate in
  let { Candidate.lock_pkg = { info; _ }
      ; paths = { source_dir; target_dir; _ }
      ; build
      ; _
      }
    =
    candidate
  in
  let* preparation = preparation context name in
  let source, build =
    match preparation with
    | None -> Action_builder.return (), build
    | Some { backing; build; _ } ->
      let source =
        let open Action_builder.O in
        let* { Source_input.files; directories = _ } =
          Action_builder.of_memo (listing ~loc:(Candidate.source_loc candidate) backing)
        in
        List.map files ~f:(fun local ->
          Path.build (Path.Build.append_local source_dir local))
        |> Action_builder.paths
      in
      source, build
  in
  let inputs =
    let open Action_builder.O in
    let* ({ Layout.dependencies; _ } as layout) =
      Action_builder.of_memo (package_closure context name)
      >>= materialize_ordered context
    in
    let+ env =
      match dependencies with
      | [] -> Action_builder.return (Global.env ())
      | _ ->
        (* As [Pkg.exported_value_env]: the packages replace the variables of
           the ambient environment, except PATH which they extend. *)
        let+ env = layout_env layout in
        Env_path.extend_env_concat_path (Global.env ()) env
    in
    let base_env = Pkg.base_env info ~target_dir:(Path.build target_dir) in
    dependencies, Env.extend_env env (Value_list_env.to_env base_env)
  in
  recipe_rule candidate ~build ~source ~inputs
;;

let gen_opam_package_rules context ~dir candidate rest =
  match rest with
  | _ :: _ -> Memo.return Gen_rules.no_rules
  | [] ->
    let target_dir = Candidate.install_dir candidate in
    let rules =
      Rules.collect_unit (fun () ->
        let* () =
          Rules.Produce.Alias.add_deps
            (Alias.make Alias0.all ~dir)
            (Action_builder.path (Path.build target_dir))
        in
        gen_mounted_rule context candidate)
    in
    Memo.return
      (Gen_rules.make
         ~directory_targets:(Path.Build.Map.singleton target_dir Loc.none)
         rules)
;;
