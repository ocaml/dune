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
    | Dependencies ctx -> Lock_dir.get_with_path ctx >>| User_error.ok_exn
    | Tool name ->
      let+ lock_dir = Lock_dir.of_tool name in
      Path.external_ (Lock_dir.tool_external_lock_dir name), lock_dir
  ;;
end

module Paths = struct
  (* The [paths] of a package are the information about the artifacts
     that we know {e without} executing any commands. *)
  type 'a t =
    { source_dir : 'a
    ; target_dir : 'a
    ; extra_sources : 'a
    ; name : Package.Name.t
    ; install_roots : 'a Install.Roots.t Lazy.t
    ; install_paths : 'a Install.Paths.t Lazy.t
    }

  let map_path t ~f =
    { t with
      source_dir = f t.source_dir
    ; target_dir = f t.target_dir
    ; extra_sources = f t.extra_sources
    ; install_roots = Lazy.map ~f:(Install.Roots.map ~f) t.install_roots
    ; install_paths = Lazy.map ~f:(Install.Paths.map ~f) t.install_paths
    }
  ;;

  let install_roots ~target_dir ~relative =
    Install.Roots.opam_from_prefix ~relative target_dir
  ;;

  let install_paths roots package ~relative = Install.Paths.make ~relative ~package ~roots

  let of_root name ~root ~relative =
    let source_dir = relative root "source" in
    let target_dir = relative root "target" in
    let extra_sources = relative root "extra_source" in
    let install_roots = lazy (install_roots ~target_dir ~relative) in
    let install_paths = lazy (install_paths (Lazy.force install_roots) name ~relative) in
    { source_dir; target_dir; extra_sources; name; install_paths; install_roots }
  ;;

  let of_prefix name ~prefix ~relative =
    let install_roots = lazy (install_roots ~target_dir:prefix ~relative) in
    let install_paths = lazy (install_paths (Lazy.force install_roots) name ~relative) in
    { source_dir = prefix
    ; target_dir = prefix
    ; extra_sources = prefix
    ; name
    ; install_paths
    ; install_roots
    }
  ;;

  let extra_source t extra_source = Path.append_local t.extra_sources extra_source

  let extra_source_build t extra_source =
    Path.Build.append_local t.extra_sources extra_source
  ;;

  let make universe name =
    let universe_root =
      match (universe : Package_universe.t) with
      | Dependencies ctx ->
        Path.Build.L.relative
          Private_context.t.build_dir
          [ Context_name.to_string ctx; ".pkg" ]
      | Tool name -> Pkg_dev_tool.universe_install_path name
    in
    let root = Path.Build.relative universe_root (Package.Name.to_string name) in
    of_root name ~root ~relative:Path.Build.relative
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
  let target_dir t = t.target_dir
end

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
    let+ () = path |> Dep.file |> Action_builder.dep in
    load_exn path
  ;;
end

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

  let add_roots (t : t) (roots : Path.t Install.Roots.t) : t =
    let init = add_path t Env_path.var roots.bin in
    let vars = Install.Roots.to_env_without_path roots ~relative:Path.relative in
    List.fold_left vars ~init ~f:(fun acc (var, path) -> add_path acc var path)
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

module Pkg = struct
  module Id = Id.Make ()

  type t =
    { id : Id.t
    ; build_command : Build_command.t option
    ; install_command : Dune_lang.Action.t option
    ; depends : t list
    ; workspace_deps : Package.Name.Set.t
    ; depends_on_dune : bool
      (* whether the package declares a dependency on Dune, even if Dune is stripped from [depends] *)
    ; depexts : Depexts.t list
    ; info : Pkg_info.t
    ; paths : Path.t Paths.t
    ; write_paths : Path.Build.t Paths.t
    ; files_dir : Path.t
    ; exported_env : string Env_update.t list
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
  let dep t = Dep.unstaged_file t.paths.target_dir

  let package_deps t =
    deps_closure t
    |> List.fold_left ~init:Dep.Set.empty ~f:(fun acc t -> dep t |> Dep.Set.add acc)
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
  let build_env_of_deps_with_init ~init ts =
    List.fold_left ts ~init ~f:(fun env t ->
      let env = Value_list_env.add_roots env (install_roots t) in
      List.fold_left t.exported_env ~init:env ~f:Env_update.set)
  ;;

  let build_env_of_deps ts = build_env_of_deps_with_init ~init:Env.Map.empty ts

  let base_env t =
    Env.Map.of_list_exn
      [ Opam_switch.opam_switch_prefix_var_name, [ Value.Path t.paths.target_dir ]
      ; Env.Var.of_string "CDPATH", [ Value.String "" ]
      ; Env.Var.of_string "MAKELEVEL", [ Value.String "" ]
      ; ( Env.Var.of_string "OPAM_PACKAGE_NAME"
        , [ Value.String (Package.Name.to_string t.info.name) ] )
      ; ( Env.Var.of_string "OPAM_PACKAGE_VERSION"
        , [ Value.String (Package_version.to_string t.info.version) ] )
      ; Env.Var.of_string "OPAMCLI", [ Value.String "2.0" ]
      ; Env.Var.of_string "OPAMSWITCH", [ Value.String "dune" ]
      ]
  ;;

  (* [exported_value_env_with_roots t ws_roots] returns the complete env that
     will be used to build the package [t], placing any workspace install
     layout [ws_roots] underneath locked dependencies so downstream locked
     packages take precedence and host path variables are not leaked. *)
  let exported_value_env_with_roots t ws_roots =
    let init =
      match ws_roots with
      | None -> Env.Map.empty
      | Some roots -> Value_list_env.add_roots Env.Map.empty roots
    in
    let package_env =
      build_env_of_deps_with_init ~init (deps_closure t) |> Env.Map.superpose (base_env t)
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

  let exported_value_env t = exported_value_env_with_roots t None
  let exported_env t = Value_list_env.to_env @@ exported_value_env t
end

module Action_expander = struct
  module Expander = struct
    include Expander0

    type t =
      { paths : Path.t Paths.t
      ; artifacts : Path.t Filename.Map.t Memo.t
      ; static_depends :
          (Variable.value Package_variable_name.Map.t * Path.t Paths.t) Package.Name.Map.t
            Memo.t
      ; locked_dep_paths : Path.t Paths.t Package.Name.Map.t
      ; depends :
          (Variable.value Package_variable_name.Map.t * Path.t Paths.t) Package.Name.Map.t
            Memo.t
      ; depexts : Depexts.t list
      ; context : Context_name.t
      ; version : Package_version.t
      ; env : Value.t list Env.Map.t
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
      let built_in ~present =
        match Package_variable_name.to_string variable_name with
        | "pinned" -> Some [ Value.false_ ]
        | "enable" -> Some [ Value.String (if present then "enable" else "disable") ]
        | "installed" -> Some [ Value.String (Bool.to_string present) ]
        | "build-id" ->
          (* build-id is used by some packages (e.g., relocatable-compiler) for
             caching across opam switches. Since dune doesn't do this, we use a
             fixed dummy value that won't collide with real opam build-ids. *)
          Some [ Value.String "d00ed00ed00ed00ed00ed00ed00ed00e" ]
        | _ -> None
      in
      let section_dir pkg_paths =
        match
          Pform.Var.Pkg.Section.of_string (Package_variable_name.to_string variable_name)
        with
        | None -> None
        | Some section ->
          let section = dune_section_of_pform section in
          let install_paths = Paths.install_paths pkg_paths in
          Some [ Value.Dir (Install.Paths.get install_paths section) ]
      in
      let resolve_from_map ~present variables pkg_paths =
        match Package_variable_name.Map.find variables variable_name with
        | Some v -> Ok (Variable.dune_value v)
        | None ->
          (match built_in ~present with
           | Some v -> Ok v
           | None ->
             (match pkg_paths with
              | None -> Error (`Undefined_pkg_var variable_name)
              | Some pkg_paths ->
                (match section_dir pkg_paths with
                 | Some v -> Ok v
                 | None -> Error (`Undefined_pkg_var variable_name))))
      in
      let* static_deps = static_depends in
      match Package.Name.Map.find static_deps package_name with
      | Some (vars, pkg_paths) ->
        Memo.return (resolve_from_map ~present:true vars (Some pkg_paths))
      | None ->
        (match Package.Name.Map.find locked_dep_paths package_name with
         | None ->
           Memo.return
             (resolve_from_map ~present:false Package_variable_name.Map.empty None)
         | Some locked_paths ->
           (match built_in ~present:true with
            | Some v -> Memo.return (Ok v)
            | None ->
              (match section_dir locked_paths with
               | Some v -> Memo.return (Ok v)
               | None ->
                 let+ deps = depends in
                 let variables, pkg_paths =
                   match Package.Name.Map.find deps package_name with
                   | None -> Package_variable_name.Map.empty, None
                   | Some (vars, pkg_paths) -> vars, Some pkg_paths
                 in
                 resolve_from_map ~present:(Option.is_some pkg_paths) variables pkg_paths)))
    ;;

    let expand_pform
          { env = _
          ; paths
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
      : (Value.t list, [ `Undefined_pkg_var of Package_variable_name.t ]) result Memo.t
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
      |> String.concat_map
           ~sep:""
           ~f:(value_to_string ~paths:t.paths ~dir:t.paths.source_dir)
    ;;

    let slang_expander t sw =
      String_expander.Memo.expand_result_deferred_concat sw ~mode:Many ~f:(expand_pform t)
    ;;

    let eval_blang t blang =
      Slang_expand.eval_blang blang ~dir:t.paths.source_dir ~f:(slang_expander t)
    ;;

    let eval_slangs_located t slangs =
      let slangs =
        List.map slangs ~f:(fun slang ->
          Slang.map_loc slang ~f:Dune_pkg.Lock_dir.loc_in_source_tree)
      in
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
                let* artifacts = t.artifacts in
                (match Filename.Map.find artifacts program with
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
        ; artifacts : Path.t Filename.Map.t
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

      let encode { expander; depends; artifacts; src; dst } input output : Sexp.t =
        let e =
          let paths (p : Path.t Paths.t) = p.source_dir, p.target_dir, p.name in
          Digest.repr
            hash_input_repr
            ( paths expander.paths
            , Filename.Map.to_list artifacts
            , Package.Name.Map.to_list_map depends ~f:(fun _ (m, p) -> m, paths p)
            , expander.version )
          |> Digest.to_string_raw
        in
        List [ Atom e; input src; output dst ]
      ;;

      let action { expander; depends = _; artifacts = _; src; dst } ~ectx:_ ~eenv:_ =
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
           let pform =
             match var with
             | Package var -> Package_variable.to_pform var
             | Global n ->
               (match
                  Package_variable_name.to_string n
                  |> Pform.Var.of_opam_global_variable_name
                with
                | Some v -> Pform.Var v
                | None ->
                  Package_variable.to_pform { Package_variable.name = n; scope = Self })
           in
           Expander.expand_pform expander ~source pform
           >>| function
           | Error (`Undefined_pkg_var _) ->
             (* these are opam's semantics as far as I understand. *)
             Variable.S ""
           | Ok v ->
             let dir = Path.parent_exn src |> Path.drop_optional_sandbox_root in
             (match
                List.map v ~f:(Expander.value_to_string ~paths:expander.paths ~dir)
              with
              | [ x ] -> Variable.S x
              | xs -> Variable.L xs))
          >>| Option.some
        in
        Substs.subst env expander.paths.name ~src ~dst |> Memo.run
      ;;
    end

    module A = Action_ext.Make (Spec)

    let action (expander : Expander.t) ~src ~dst =
      let+ depends = expander.depends
      and+ artifacts = expander.artifacts in
      A.action { Spec.expander; depends; artifacts; src; dst }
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

  let rec expand (action : Dune_lang.Action.t) ~(expander : Expander.t) =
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
      let+ args = Memo.parallel_map t ~f:(expand ~expander) in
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
    | Withenv (updates, action) -> expand_withenv expander updates action
    | When (condition, action) ->
      Expander.eval_blang expander condition
      >>= (function
       | true -> expand action ~expander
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

  and expand_withenv (expander : Expander.t) updates action =
    let* env, updates =
      Memo.List.fold_left
        ~init:(expander.env, [])
        updates
        ~f:(fun (env, updates) ({ Env_update.op = _; var; value } as update) ->
          let+ value =
            let expander = { expander with env } in
            Expander.expand_pform_str expander value
          in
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
    let+ action =
      let expander = { expander with env } in
      expand action ~expander
    in
    List.fold_left updates ~init:action ~f:(fun action (k, v) ->
      Action.Setenv (k, v, action))
  ;;

  module Artifacts_and_deps = struct
    type artifacts_and_deps =
      { binaries : Path.t Filename.Map.t
      ; dep_info :
          (OpamVariable.variable_contents Package_variable_name.Map.t * Path.t Paths.t)
            Package.Name.Map.t
      }

    let empty = { binaries = Filename.Map.empty; dep_info = Package.Name.Map.empty }

    let of_closure closure =
      Memo.parallel_map closure ~f:(fun (pkg : Pkg.t) ->
        let cookie = Install_cookie.read pkg.paths in
        Action_builder.evaluate_and_collect_facts cookie
        |> Memo.map ~f:(fun ((cookie : Install_cookie.t), _) -> pkg, cookie))
      |> Memo.map ~f:(fun (cookies : (Pkg.t * Install_cookie.t) list) ->
        List.fold_left
          cookies
          ~init:empty
          ~f:(fun { binaries; dep_info } ((pkg : Pkg.t), (cookie : Install_cookie.t)) ->
            let binaries =
              Section.Map.Multi.find cookie.files Bin
              |> List.fold_left ~init:binaries ~f:(fun acc bin ->
                Filename.Map.set
                  acc
                  (Filename.of_string_exn
                     (Bin.strip_exe (Path.basename bin |> Filename.to_string)))
                  bin)
            in
            let dep_info =
              let variables =
                Package_variable_name.Map.superpose
                  (Package_variable_name.Map.of_list_reduce
                     cookie.variables
                     ~f:(fun first _ -> first))
                  (Pkg_info.variables pkg.info)
              in
              Package.Name.Map.add_exn dep_info pkg.info.name (variables, pkg.paths)
            in
            { binaries; dep_info }))
    ;;

    let workspace_dep_info init ctx workspace_deps =
      if Package.Name.Set.is_empty workspace_deps
      then Memo.return init
      else
        let+ ws_pkgs = Lock_dir.workspace_packages () in
        let layout_root = Path.build (Install_layout.root ctx workspace_deps) in
        Package.Name.Set.fold workspace_deps ~init ~f:(fun name acc ->
          if Package.Name.Map.mem acc name
          then acc
          else (
            match Package.Name.Map.find ws_pkgs name with
            | None -> acc
            | Some p ->
              let version =
                Option.value (Package.version p) ~default:Pkg_info.default_version
              in
              let vars =
                Pkg_info.variables
                  { Pkg_info.name
                  ; version
                  ; dev = true
                  ; avoid = false
                  ; source = None
                  ; extra_sources = []
                  }
              in
              let paths =
                Paths.of_prefix name ~prefix:layout_root ~relative:Path.relative
              in
              Package.Name.Map.add_exn acc name (vars, paths)))
    ;;

    let workspace_binaries init ctx workspace_deps =
      if Package.Name.Set.is_empty workspace_deps
      then Memo.return init
      else (
        let layout_root = Install_layout.root ctx workspace_deps in
        let bin_dir =
          (Install.Roots.opam_from_prefix layout_root ~relative:Path.Build.relative).bin
        in
        let+ bin_files = Build_system.files_of ~dir:(Path.build bin_dir) in
        Filename_set.filenames bin_files
        |> Filename.Array.Set.fold ~init ~f:(fun fn acc ->
          let name = Filename.of_string_exn (Bin.strip_exe (Filename.to_string fn)) in
          if Filename.Map.mem acc name
          then acc
          else
            Filename.Map.set acc name (Path.build (Path.Build.relative_fname bin_dir fn))))
    ;;
  end

  let is_project_pkg context (pkg : Pkg.t) =
    Path.is_descendant
      pkg.paths.target_dir
      ~of_:
        (Path.build
         @@ Path.Build.L.relative
              Private_context.t.build_dir
              [ Context_name.to_string context; ".pkg" ])
  ;;

  let workspace_deps_of_pkg context (pkg : Pkg.t) =
    if not (is_project_pkg context pkg)
    then Package.Name.Set.empty
    else
      List.fold_left
        (pkg :: Pkg.deps_closure pkg)
        ~init:Package.Name.Set.empty
        ~f:(fun acc (p : Pkg.t) -> Package.Name.Set.union acc p.workspace_deps)
  ;;

  let workspace_dep_layouts context (pkg : Pkg.t) =
    if not (is_project_pkg context pkg)
    then []
    else (
      let ws_deps = workspace_deps_of_pkg context pkg in
      if Package.Name.Set.is_empty ws_deps
      then []
      else (
        let dep_layouts =
          Pkg.deps_closure pkg
          |> List.filter_map ~f:(fun (dep : Pkg.t) ->
            if List.is_empty dep.exported_env
            then None
            else Some (workspace_deps_of_pkg context dep))
        in
        ws_deps :: dep_layouts
        |> List.filter ~f:(fun s -> not (Package.Name.Set.is_empty s))
        |> List.sort_uniq ~compare:Package.Name.Set.compare))
  ;;

  let workspace_roots context workspace_deps =
    if Package.Name.Set.is_empty workspace_deps
    then None
    else (
      let layout_root = Path.build (Install_layout.root context workspace_deps) in
      Some (Install.Roots.opam_from_prefix layout_root ~relative:Path.relative))
  ;;

  let expander context (pkg : Pkg.t) =
    let workspace_deps = workspace_deps_of_pkg context pkg in
    let closure =
      Memo.lazy_
        ~name:"package-dependency-closure"
        ~human_readable_description:(fun () ->
          Pp.textf
            "Computing closure for package %S"
            (Package.Name.to_string pkg.info.name))
        (fun () -> Pkg.deps_closure pkg |> Artifacts_and_deps.of_closure)
    in
    let env =
      Pkg.exported_value_env_with_roots pkg (workspace_roots context workspace_deps)
    in
    let locked_dep_paths =
      Pkg.deps_closure pkg
      |> Package.Name.Map.of_list_map_exn ~f:(fun (p : Pkg.t) -> p.info.name, p.paths)
    in
    let static_depends =
      Memo.Lazy.create ~name:"package-static-dependency-info" (fun () ->
        let init =
          Package.Name.Map.singleton pkg.info.name (Pkg_info.variables pkg.info, pkg.paths)
        in
        Artifacts_and_deps.workspace_dep_info init context workspace_deps)
      |> Memo.Lazy.force
    in
    let depends =
      Memo.Lazy.create ~name:"package-dependency-info" (fun () ->
        let* { Artifacts_and_deps.dep_info; _ } = Memo.Lazy.force closure in
        let dep_info =
          Package.Name.Map.add_exn
            dep_info
            pkg.info.name
            (Pkg_info.variables pkg.info, pkg.paths)
        in
        Artifacts_and_deps.workspace_dep_info dep_info context workspace_deps)
      |> Memo.Lazy.force
    in
    let artifacts =
      let* { Artifacts_and_deps.binaries; _ } = Memo.Lazy.force closure in
      Artifacts_and_deps.workspace_binaries binaries context workspace_deps
    in
    { Expander.paths = pkg.paths
    ; artifacts
    ; context
    ; static_depends
    ; locked_dep_paths
    ; depends
    ; depexts = pkg.depexts
    ; version = pkg.info.version
    ; env
    }
  ;;

  let expand context (pkg : Pkg.t) action =
    let+ action =
      let expander = expander context pkg in
      let dir = Path.as_in_build_dir_exn pkg.paths.source_dir in
      expand action ~expander >>| Action.chdir dir
    in
    Action.Full.make action |> Action_builder.return |> Action_builder.with_no_targets
  ;;

  let build_command context (pkg : Pkg.t) =
    Option.map pkg.build_command ~f:(function
      | Action action -> expand context pkg action
      | Dune ->
        (* CR-someday rgrinberg: respect [dune subst] settings. *)
        Command.run_dyn_prog
          (Action_builder.return (Ok (Path.of_string Sys.executable_name)))
          ~dir:pkg.paths.source_dir
          [ A "build"; A "-p"; A (Package.Name.to_string pkg.info.name) ]
        |> Memo.return)
  ;;

  let install_command context (pkg : Pkg.t) =
    Option.map pkg.install_command ~f:(fun action -> expand context pkg action)
  ;;

  let exported_env (expander : Expander.t) (env : _ Env_update.t) =
    let+ value = Expander.expand_pform_str expander env.value in
    { env with value }
  ;;
end

module DB = struct
  let default_system_provided = Package.Name.Set.singleton Dune_pkg.Dune_dep.name

  module Pkg_table = struct
    module Pkg = Lock_dir.Pkg

    type dep =
      { dep_pkg : Pkg.t
      ; dep_loc : Loc.t
      }

    type entry =
      { pkg : Pkg.t
      ; deps : dep list
      ; workspace_deps : Package.Name.Set.t
      ; has_dune_dep : bool
      }

    let expand_workspace_deps ~platform ~ws_pkgs initial =
      let rec loop seen_ws locked_deps queue =
        match queue with
        | [] -> seen_ws, locked_deps
        | name :: rest ->
          if Package.Name.Set.mem seen_ws name
          then loop seen_ws locked_deps rest
          else (
            let seen_ws = Package.Name.Set.add seen_ws name in
            match Package.Name.Map.find ws_pkgs name with
            | None -> loop seen_ws locked_deps rest
            | Some pkg ->
              let ws_next, locked_next =
                Dune_pkg.Local_package.of_package pkg
                |> Dune_pkg.Local_package.build_dependencies ~platform
                |> List.partition ~f:(Package.Name.Map.mem ws_pkgs)
              in
              let locked_deps =
                Package.Name.Set.union locked_deps (Package.Name.Set.of_list locked_next)
              in
              loop seen_ws locked_deps (ws_next @ rest))
      in
      loop
        Package.Name.Set.empty
        Package.Name.Set.empty
        (Package.Name.Set.to_list initial)
    ;;

    let of_lock_dir (lock_dir : Dune_pkg.Lock_dir.t) ~platform ~system_provided ~ws_pkgs =
      let pkgs_by_name = Dune_pkg.Lock_dir.packages_on_platform lock_dir ~platform in
      let cache = Package.Name.Table.create 10 in
      let rec compute_entry (pkg : Pkg.t) ~seen_set ~seen_list =
        if Package.Name.Set.mem seen_set pkg.info.name
        then
          User_error.raise
            [ Pp.textf "Dependency cycle between packages:"
            ; Pp.chain
                (List.rev (pkg :: seen_list))
                ~f:(fun (pkg : Pkg.t) ->
                  Pp.textf
                    "%s.%s"
                    (Package.Name.to_string pkg.info.name)
                    (Package_version.to_string pkg.info.version))
            ];
        Package.Name.Table.find_or_add cache pkg.info.name ~f:(fun name ->
          let seen_set = Package.Name.Set.add seen_set name in
          let seen_list = pkg :: seen_list in
          let has_dune_dep, deps, direct_ws_deps =
            Dune_pkg.Lock_dir.Conditional_choice.choose_for_platform pkg.depends ~platform
            |> Option.value ~default:[]
            |> List.fold_right
                 ~init:(false, [], Package.Name.Set.empty)
                 ~f:
                   (fun
                     { Dune_pkg.Lock_dir.Dependency.name; loc = dep_loc }
                     (has_dune_dep, acc, ws_deps)
                   ->
                   match
                     ( Dune_lang.Package_name.equal name Dune_dep.name
                     , Package.Name.Set.mem system_provided name )
                   with
                   | true, _ -> true, acc, ws_deps
                   | false, true -> has_dune_dep, acc, ws_deps
                   | _, false ->
                     (match Package.Name.Map.find pkgs_by_name name with
                      | Some dep_pkg ->
                        let (_ : entry) = compute_entry dep_pkg ~seen_set ~seen_list in
                        has_dune_dep, { dep_pkg; dep_loc } :: acc, ws_deps
                      | None ->
                        if Dune_pkg.Lock_dir.Packages.mem lock_dir.packages name
                        then
                          User_error.raise
                            ~loc:dep_loc
                            [ Pp.textf
                                "Package %S depends on %S, which is not enabled on the \
                                 current platform."
                                (Package.Name.to_string pkg.info.name)
                                (Package.Name.to_string name)
                            ]
                        else has_dune_dep, acc, Package.Name.Set.add ws_deps name))
          in
          let deps, workspace_deps =
            if Package.Name.Set.is_empty direct_ws_deps
            then deps, direct_ws_deps
            else (
              let workspace_deps, extra_locked =
                expand_workspace_deps ~platform ~ws_pkgs direct_ws_deps
              in
              let direct_dep_names =
                List.map deps ~f:(fun { dep_pkg; _ } -> dep_pkg.info.name)
                |> Package.Name.Set.of_list
              in
              let extra_deps =
                Package.Name.Set.fold extra_locked ~init:[] ~f:(fun dep_name acc ->
                  if
                    Package.Name.Set.mem system_provided dep_name
                    || Package.Name.Set.mem direct_dep_names dep_name
                  then acc
                  else (
                    match Package.Name.Map.find pkgs_by_name dep_name with
                    | None -> acc
                    | Some dep_pkg ->
                      let (_ : entry) = compute_entry dep_pkg ~seen_set ~seen_list in
                      { dep_pkg; dep_loc = Loc.none } :: acc))
              in
              deps @ extra_deps, workspace_deps)
          in
          { pkg; deps; workspace_deps; has_dune_dep })
      in
      Package.Name.Map.map
        pkgs_by_name
        ~f:(compute_entry ~seen_set:Package.Name.Set.empty ~seen_list:[])
    ;;

    type t = entry Package.Name.Map.t
  end

  module Id = Id.Make ()

  type t =
    { id : Id.t
    ; pkg_table : Pkg_table.t
    ; lock_dir_path : Path.t
    ; uses_versioned_paths : bool
    ; platform : Dune_pkg.Solver_env.Variables.t
    }

  let equal x y = Id.equal x.id y.id

  let get =
    let memo =
      Memo.create
        "pkg-db"
        ~input:(module Package_universe)
        (fun universe ->
           let* () =
             match (universe : Package_universe.t) with
             | Tool _ -> Memo.return ()
             | Dependencies ctx ->
               Per_context.valid ctx
               >>= (function
                | true -> Memo.return ()
                | false ->
                  Code_error.raise
                    "invalid context"
                    [ "context", Context_name.to_dyn ctx ])
           in
           let* lock_dir_path, lock_dir = Package_universe.lock_dir_with_path universe
           and* platform = Lock_dir.Sys_vars.solver_env in
           let+ ws_pkgs =
             match (universe : Package_universe.t) with
             | Tool _ -> Memo.return Package.Name.Map.empty
             | Dependencies _ ->
               if Dune_pkg.Lock_dir.self_contained lock_dir
               then Memo.return Package.Name.Map.empty
               else Lock_dir.workspace_packages ()
           in
           let pkg_table =
             Pkg_table.of_lock_dir
               lock_dir
               ~platform
               ~system_provided:default_system_provided
               ~ws_pkgs
           in
           let uses_versioned_paths = Dune_pkg.Lock_dir.uses_versioned_paths lock_dir in
           { id = Id.gen (); pkg_table; lock_dir_path; uses_versioned_paths; platform })
    in
    fun universe -> Memo.exec memo universe
  ;;
end

module rec Resolve : sig
  val resolve : DB.t -> Loc.t -> Package.Name.t -> Package_universe.t -> Pkg.t Memo.t
end = struct
  open Resolve

  module Input = struct
    type t =
      { db : DB.t
      ; package : Package.Name.t
      ; universe : Package_universe.t
      }

    let equal { db; package; universe } t =
      Package.Name.equal package t.package
      && Package_universe.equal universe t.universe
      && DB.equal db t.db
    ;;

    let hash { db = _; package; universe } =
      Tuple.T2.hash Package.Name.hash Package_universe.hash (package, universe)
    ;;

    let to_dyn = Dyn.opaque
  end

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

  let resolve_impl { Input.db; package; universe = package_universe } =
    let { DB.pkg_table; lock_dir_path; uses_versioned_paths; platform; _ } = db in
    match Package.Name.Map.find pkg_table package with
    | None -> Memo.return None
    | Some
        { pkg =
            { Lock_dir.Pkg.build_command
            ; install_command
            ; depends = _
            ; info
            ; exported_env
            ; depexts
            ; enabled_on_platforms = _
            }
        ; deps
        ; workspace_deps
        ; has_dune_dep
        } ->
      let choose_for_current_platform field =
        Dune_pkg.Lock_dir.Conditional_choice.choose_for_platform field ~platform
      in
      let* depends =
        Memo.parallel_map deps ~f:(fun { DB.Pkg_table.dep_pkg; dep_loc } ->
          resolve db dep_loc dep_pkg.info.name package_universe)
      in
      let files_dir =
        let version = Option.some_if uses_versioned_paths info.version in
        Dune_pkg.Lock_dir.Pkg.files_dir info.name version ~lock_dir:lock_dir_path
      in
      let id = Pkg.Id.gen () in
      let write_paths = Paths.make package_universe package in
      let install_command = choose_for_current_platform install_command in
      let install_command = Option.map install_command ~f:relocate in
      let build_command = choose_for_current_platform build_command in
      let build_command = Option.map build_command ~f:relocate_build in
      let paths = Paths.map_path write_paths ~f:Path.build in
      let t =
        { Pkg.id
        ; build_command
        ; install_command
        ; depends
        ; workspace_deps
        ; depends_on_dune = has_dune_dep
        ; depexts
        ; paths
        ; write_paths
        ; info
        ; files_dir
        ; exported_env = []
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
        ~human_readable_description:(fun t ->
          Pp.textf "- package %s" (Package.Name.to_string t.package) |> Option.some)
        resolve_impl
    in
    fun (db : DB.t) loc package package_universe ->
      Memo.exec memo { db; package; universe = package_universe }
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

    let prepare_copy ~install_file ~target_dir entry =
      let dst =
        let paths =
          let package =
            Path.basename install_file
            |> Filename.remove_extension
            |> Filename.to_string
            |> Package.Name.of_string
          in
          let roots =
            Path.build target_dir
            |> Install.Roots.opam_from_prefix ~relative:Path.relative
          in
          Install.Paths.make ~relative:Path.relative ~package ~roots
        in
        Install.Entry.relative_installed_path entry ~paths
      in
      Path.mkdir_p (Path.parent_exn dst);
      dst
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
          ~target_dir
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
        let dst = prepare_copy ~install_file ~target_dir entry in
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
      let* files =
        let from_install_action =
          match install_action with
          | `No_install_action -> Section.Map.empty
          | `Has_install_action ->
            let install_paths =
              Paths.of_root
                package
                ~root:(Path.parent_exn (Path.build target_dir))
                ~relative:Path.relative
              |> Paths.install_paths
            in
            section_map_of_dir install_paths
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
                    install_entry ~src:entry.src ~install_file ~target_dir entry))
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
        (* Combine the artifacts declared in the .install, and the ones we discovered
           by runing the install action *)
        (* TODO we should make sure that overwrites aren't allowed *)
        Section.Map.union from_install_action from_install_file ~f:(fun _ x y ->
          Some (x @ y))
        |> Section.Map.map ~f:(List.sort ~compare:Path.compare)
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

let add_env env action =
  Action_builder.With_targets.map action ~f:(Action.Full.add_env env)
;;

let rule ?loc { Action_builder.With_targets.build; targets } =
  (* TODO this ignores the workspace file *)
  Rule.make ~info:(Rule.Info.of_loc_opt loc) ~targets build |> Rules.Produce.rule
;;

let source_files root ~loc =
  let skip_dir = function
    | ".hg" | ".git" | "_darcs" | "_opam" | "_build" | "_esy" -> true
    | _ -> false
  in
  let skip_file = String.starts_with ~prefix:".#" in
  let rec loop path =
    let full_path = Path.Outside_build_dir.append_local root path in
    Fs_memo.dir_contents full_path
    >>= function
    | Error e ->
      Memo.return
        (Error
           (User_error.make
              ~loc
              [ Pp.textf
                  "Unable to read %s"
                  (Path.Outside_build_dir.to_string_maybe_quoted full_path)
              ; Unix_error.Detailed.pp e
              ]))
    | Ok contents ->
      let files, dirs =
        let contents = Fs_memo.Dir_contents.to_list contents in
        List.rev_filter_partition_map contents ~f:(fun (name, kind) ->
          (* TODO handle links and cycles correctly *)
          let name_s = Filename.to_string name in
          let relative = Path.Local.relative_fname path name in
          match kind with
          | S_DIR -> if skip_dir name_s then Skip else Right relative
          | _ -> if skip_file name_s then Skip else Left relative)
      in
      let+ subdir_files =
        Memo.map_reduce
          dirs
          ~f:loop
          ~empty:(Ok Path.Local.Set.empty)
          ~combine:(fun left right ->
            let open Result.O in
            let* left = left in
            let+ right = right in
            Path.Local.Set.union left right)
      in
      Result.map subdir_files ~f:(Path.Local.Set.union (Path.Local.Set.of_list files))
  in
  loop Path.Local.root
;;

let source_rules (paths : Path.Build.t Paths.t) (info : Pkg_info.t) =
  let+ source_deps, copy_rules =
    match info.source with
    | None -> Memo.return (Ok Dep.Set.empty, [])
    | Some source ->
      let loc = fst source.url in
      Lock_dir.source_kind source
      >>= (function
       | Error error -> Memo.return (Error error, [])
       | Ok (`Local (`File, _) | `Fetch) ->
         let fetch =
           Fetch_rules.fetch ~target:paths.source_dir Dir source
           |> With_targets.map
                ~f:
                  (Action.Full.map ~f:(fun action ->
                     let progress =
                       Pkg_build_progress.progress_action
                         info.name
                         info.version
                         `Downloading
                     in
                     Action.progn [ progress; action ]))
         in
         Memo.return
           (Ok (Dep.Set.of_files [ Path.build paths.source_dir ]), [ loc, fetch ])
       | Ok (`Local (`Directory, source_root)) ->
         source_files source_root ~loc
         >>| (function
          | Error error -> Error error, []
          | Ok files ->
            let source_root = Path.outside_build_dir source_root in
            let source_files, rules =
              Path.Local.Set.fold
                files
                ~init:([], [])
                ~f:(fun file (source_files, rules) ->
                  let src = Path.append_local source_root file in
                  if Path.is_broken_symlink src
                  then
                    (* Don't copy broken symlinks into the build directory. Note
                       that this only works for packages sourced from local
                       directories. Packages whose source is extracted from an
                       archive (possibly fetched over the web) have broken symlinks
                       explicitly deleted immediately after the archive is
                       extracted. This logic is implemented in
                       [Fetch.resolve_directory_symlinks]. *)
                    source_files, rules
                  else (
                    let dst = Path.Build.append_local paths.source_dir file in
                    let copy = loc, Action_builder.copy ~src ~dst in
                    Path.build dst :: source_files, copy :: rules))
            in
            Ok (Dep.Set.of_files source_files), rules))
  in
  let extra_source_deps, extra_copy_rules =
    List.map info.extra_sources ~f:(fun (local, (fetch : Source.t)) ->
      let extra_source = Paths.extra_source_build paths local in
      let loc = fst fetch.url in
      let rule =
        (* We assume that [fetch] is always a file. Would be good
           to give a decent error message if it's not *)
        match Source.kind fetch with
        | `Directory_or_archive src ->
          Action_builder.copy ~src:(Path.external_ src) ~dst:extra_source
        | `Fetch -> Fetch_rules.fetch ~target:extra_source File fetch
      in
      Path.build extra_source, (loc, rule))
    |> List.unzip
  in
  let copy_rules = copy_rules @ extra_copy_rules in
  let source_deps =
    let open Action_builder.O in
    let+ () = Action_builder.return () in
    Dep.Set.union (User_error.ok_exn source_deps) (Dep.Set.of_files extra_source_deps)
  in
  source_deps, Memo.parallel_iter copy_rules ~f:(fun (loc, copy) -> rule ~loc copy)
;;

let rec scan_contents p =
  let module P = Path.Build in
  let dir_contents =
    match Readdir.read_directory_with_kinds (P.to_string p) with
    | Error (Unix.ENOENT, _, _) ->
      (* Directory doesn't exist - package has no extra files *)
      []
    | Ok dir_contents -> dir_contents
    | Error e ->
      Code_error.raise
        "Failure to enumerate files"
        [ "error", Unix_error.Detailed.to_dyn e ]
  in
  List.fold_left
    dir_contents
    ~init:(P.Set.empty, P.Set.empty)
    ~f:(fun (files, empty_directories) (file_name, file_kind) ->
      let p = P.relative_fname p file_name in
      match (file_kind : Unix.file_kind) with
      | S_REG -> P.Set.add files p, empty_directories
      | S_DIR ->
        let recursive_files, recursive_empty_dir = scan_contents p in
        (match P.Set.is_empty recursive_files, P.Set.is_empty recursive_empty_dir with
         | true, true -> files, P.Set.add empty_directories p
         | false, _ | true, false ->
           ( P.Set.union files recursive_files
           , P.Set.union empty_directories recursive_empty_dir ))
      | otherwise ->
        Code_error.raise
          "Unsupported directory content"
          [ "path", P.to_dyn p; "file_kind", File_kind.to_dyn otherwise ])
;;

let rec scan_external dir =
  Fs_memo.dir_contents (Path.Outside_build_dir.External dir)
  >>= function
  | Error (ENOENT, _, _) -> Memo.return Path.Set.empty
  | Error e ->
    Code_error.raise
      "Failure to enumerate files"
      [ "error", Unix_error.Detailed.to_dyn e ]
  | Ok entries ->
    Fs_memo.Dir_contents.to_list entries
    |> Memo.map_reduce
         ~empty:Path.Set.empty
         ~combine:Path.Set.union
         ~f:(fun (fn, (kind : File_kind.t)) ->
           let p = Path.External.relative_fname dir fn in
           match kind with
           | S_REG -> Memo.return (Path.Set.singleton (Path.external_ p))
           | S_DIR -> scan_external p
           | otherwise ->
             Code_error.raise
               "Unsupported directory content"
               [ "path", Path.External.to_dyn p; "file_kind", File_kind.to_dyn otherwise ])
;;

let files (path : Path.t) =
  match path with
  | In_source_tree src_dir ->
    let prefix =
      Path.build (Path.Build.append_source Lock_dir.context.build_dir src_dir)
    in
    let+ _, files = Source_deps.files prefix in
    (prefix, files), Dep.Set.of_files_set files
  | External ext_dir ->
    let+ files = scan_external ext_dir in
    (Path.external_ ext_dir, files), Dep.Set.of_files_set files
  | In_build_dir build_dir ->
    let files, empty_directories = scan_contents build_dir in
    let to_path_set set =
      Path.Build.Set.fold
        set
        ~f:(fun e acc -> Path.Set.add acc (Path.build e))
        ~init:Path.Set.empty
    in
    let files = to_path_set files in
    let empty_directories = to_path_set empty_directories in
    Memo.return
      ((Path.build build_dir, files), Dep.Set.of_source_files ~files ~empty_directories)
;;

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

let build_rule context_name ~source_deps (pkg : Pkg.t) =
  let ws_deps = Action_expander.workspace_deps_of_pkg context_name pkg in
  let* () =
    if Package.Name.Set.is_empty ws_deps
    then Memo.return ()
    else
      let+ visible_pkgs = Lock_dir.visible_workspace_packages () in
      let missing =
        Package.Name.Set.filter ws_deps ~f:(fun name ->
          not (Package.Name.Map.mem visible_pkgs name))
      in
      if not (Package.Name.Set.is_empty missing)
      then (
        let names =
          Package.Name.Set.to_list_map missing ~f:Package.Name.to_string
          |> List.map ~f:(Printf.sprintf "%S")
        in
        let plural = Package.Name.Set.cardinal missing > 1 in
        User_error.raise
          [ Pp.textf
              "Locked package %S depends on workspace %s %s, which %s disabled or \
               excluded by --only-packages."
              (Package.Name.to_string pkg.info.name)
              (if plural then "packages" else "package")
              (String.enumerate_and names)
              (if plural then "are" else "is")
          ])
  in
  let+ build_action =
    let+ copy_action, build_action, install_action, install_action_kind =
      let+ copy_action =
        let+ copy_action =
          let+ () = Memo.return () in
          let open Action_builder.O in
          [ Action_builder.with_no_targets
            @@ (Action_builder.of_memo (Memo.of_thunk (fun () -> files pkg.files_dir))
                |> Action_builder.dyn_deps
                >>= fun (prefix, source_deps) ->
                Path.Set.to_list_map source_deps ~f:(fun src ->
                  let dst =
                    let local_path = Path.drop_prefix_exn src ~prefix in
                    Path.Build.append_local pkg.write_paths.source_dir local_path
                  in
                  Action.progn
                    [ Action.mkdir (Path.Build.parent_exn dst)
                    ; Action.remove_tree dst
                    ; Action.copy src dst
                    ])
                |> Action.concurrent
                |> Action.Full.make
                |> Action_builder.return)
          ]
        in
        copy_action
        @ List.map pkg.info.extra_sources ~f:(fun (local, _) ->
          (* If the package has extra sources, they will be
             initially stored in the extra_sources directory for that
             package. Prior to building, the contents of
             extra_sources must be copied into the package's source
             directory. *)
          let src = Paths.extra_source pkg.paths local in
          let dst = Path.Build.append_local pkg.write_paths.source_dir local in
          Action.progn
            [ (* If the package has no source directory (some
                 low-level packages are exclusively made up of extra
                 sources), the source directory is first created. *)
              Action.mkdir pkg.write_paths.source_dir
            ; (* It's possible for some extra sources to already be at
                 the destination. If these files are write-protected
                 then the copy action will fail if we don't first remove
                 them. *)
              Action.remove_tree dst
            ; Action.copy src dst
            ]
          |> Action.Full.make
          |> Action_builder.With_targets.return)
      and+ build_action =
        match Action_expander.build_command context_name pkg with
        | None -> Memo.return []
        | Some build_command -> build_command >>| List.singleton
      and+ install_action, install_action_kind =
        match Action_expander.install_command context_name pkg with
        | None -> Memo.return ([], `No_install_action)
        | Some install_action ->
          let+ install_action = install_action in
          let mkdir_install_dirs =
            let install_paths = Paths.install_paths pkg.write_paths in
            Install_action.installable_sections
            |> List.rev_map ~f:(fun section ->
              Install.Paths.get install_paths section |> Action.mkdir)
            |> Action.progn
            |> Action.Full.make
            |> Action_builder.With_targets.return
          in
          [ mkdir_install_dirs; install_action ], `Has_install_action
      in
      copy_action, build_action, install_action, install_action_kind
    in
    let install_file_action =
      Install_action.action pkg.write_paths install_action_kind
      |> Action.Full.make
      |> Action_builder.return
      |> Action_builder.with_no_targets
    in
    (* Action to print a "Building" message for the package if its
       target directory is not yet created. *)
    let progress_building =
      Pkg_build_progress.progress_action pkg.info.name pkg.info.version `Building
      |> Action.Full.make
      |> Action_builder.return
      |> Action_builder.with_no_targets
    in
    let prepare_source =
      match pkg.build_command, pkg.install_command with
      | Some (Action _), _ | _, Some _ -> [ Prepare_source.action pkg.paths.source_dir ]
      | (None | Some Dune), None -> []
    in
    [ prepare_source
    ; copy_action
    ; [ progress_building ]
    ; build_action
    ; install_action
    ; [ install_file_action ]
    ]
    |> List.concat
    |> Action_builder.progn
  in
  let ws_layouts = Action_expander.workspace_dep_layouts context_name pkg in
  let open Action_builder.With_targets.O in
  (let deps =
     let open Action_builder.O in
     let+ source_deps = source_deps in
     let deps = Dep.Set.union source_deps (Pkg.package_deps pkg) in
     let deps =
       match pkg.depends_on_dune with
       | false -> deps
       | true -> Dep.Set.add deps (Lazy.force dune_dep)
     in
     (), deps
   in
   Action_builder.with_no_targets (Action_builder.dyn_deps deps))
  (* TODO should we add env deps on these? *)
  >>> (let env =
         Pkg.exported_value_env_with_roots
           pkg
           (Action_expander.workspace_roots context_name ws_deps)
         |> Value_list_env.to_env
         |> Env.remove ~var:Opam_switch.opam_switch_prefix_var_name
       in
       match ws_layouts with
       | [] -> add_env env build_action
       | layouts ->
         let { Action_builder.With_targets.build; targets } = build_action in
         Action_builder.with_targets
           ~targets
           (let open Action_builder.O in
            let+ () =
              Action_builder.all_unit
                (List.map layouts ~f:(fun s ->
                   Install_layout.env context_name s |> Action_builder.ignore))
            and+ action = build in
            Action.Full.add_env env action))
  |> Action_builder.With_targets.map ~f:(fun action ->
    let action =
      Action.Full.map action ~f:(fun action ->
        Action.Setenv_path
          (Opam_switch.opam_switch_prefix_var_name, pkg.paths.target_dir, action))
    in
    let uses_dune =
      pkg.depends_on_dune
      ||
      match pkg.build_command with
      | Some Dune -> true
      | Some (Action _) | None -> false
    in
    let action = Action.Full.add_sandbox Sandbox_config.needs_sandboxing action in
    if uses_dune then Action.Full.disable_sandbox_policy action else action)
;;

let gen_rules ({ DB.pkg_table; _ } as db) ~package_universe package =
  let { DB.Pkg_table.pkg = { info; _ }; _ } =
    Package.Name.Map.find_exn pkg_table package
  in
  let paths = Paths.make package_universe package in
  let* source_deps, copy_rules = source_rules paths info in
  let build =
    let open Action_builder.O in
    let* { With_targets.build; targets = _ } =
      let context_name = Package_universe.context_name package_universe in
      let* pkg =
        Resolve.resolve db Loc.none package package_universe |> Action_builder.of_memo
      in
      build_rule context_name pkg ~source_deps |> Action_builder.of_memo
    in
    build
  in
  let build_rule =
    Action_builder.with_no_targets build
    |> Action_builder.With_targets.add_directories ~directory_targets:[ paths.target_dir ]
  in
  let* () = copy_rules
  and* () = rule ~loc:Loc.none (* TODO *) build_rule in
  Memo.return ()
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

let setup_pkg_install_alias =
  let build_packages_of_context ctx_name =
    (* Fetching the package target implies that we will also fetch the extra
       sources. *)
    let open Action_builder.O in
    let* packages =
      Action_builder.of_memo
        (let open Memo.O in
         let+ db = DB.get (Dependencies ctx_name) in
         Package.Name.Map.keys db.pkg_table)
    in
    List.map packages ~f:(fun package ->
      Paths.make (Dependencies ctx_name) package |> Paths.target_dir |> Path.build)
    |> Action_builder.paths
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

let setup_package_rules db ~package_universe packages : Gen_rules.t Memo.t =
  let+ rules =
    Rules.collect_unit (fun () ->
      Memo.parallel_iter packages ~f:(gen_rules db ~package_universe))
  in
  Gen_rules.make ~directory_targets:(Rules.directory_targets rules) (Memo.return rules)
;;

let setup_rules ~components ~dir ctx =
  (* Note that the path components in the following patterns must
     correspond to the paths returned by [Paths.make]. The string
     ".dev-tool" is hardcoded into several patterns, and must match
     the value of [Pkg_dev_tool.install_path_base_dir_name]. *)
  assert (String.equal Pkg_dev_tool.install_path_base_dir_name ".dev-tool");
  match Context_name.is_default ctx, components with
  | true, [ ".dev-tool"; name ] ->
    let* names = Lock_dir.tool_names () in
    let tool_name =
      match Dune_pkg.Tool_name.of_string_opt name with
      | Some tool_name when Dune_pkg.Tool_name.Set.mem names tool_name -> tool_name
      | _ -> User_error.raise [ Pp.textf "No such dev tool: %s" name ]
    in
    let package_universe = Package_universe.Tool tool_name in
    let* db = DB.get package_universe in
    setup_package_rules db ~package_universe (Package.Name.Map.keys db.pkg_table)
  | true, [ ".dev-tool" ] -> Gen_rules.make_empty ~dir Subdir_set.all |> Memo.return
  | _, [ ".pkg" ] ->
    (* Only generate pkg rules if there is a lock dir for that context *)
    let* lock_dir_active = Lock_dir.lock_dir_active ctx in
    (match lock_dir_active with
     | false -> Memo.return @@ Gen_rules.make (Memo.return Rules.empty)
     | true ->
       let package_universe = Package_universe.Dependencies ctx in
       let* db = DB.get package_universe in
       setup_package_rules db ~package_universe (Package.Name.Map.keys db.pkg_table))
  | _, ".pkg" :: _ :: _ ->
    Memo.return (Gen_rules.Redirect_to_parent Gen_rules.Rules.empty)
  | true, ".dev-tool" :: _ :: _ :: _ ->
    Memo.return (Gen_rules.Redirect_to_parent Gen_rules.Rules.empty)
  | is_default, [] ->
    let sub_dirs =
      Filename.pkg_dir_basename
      :: (if is_default then [ Filename.dev_tool_dir_basename ] else [])
    in
    let build_dir_only_sub_dirs =
      Gen_rules.Build_only_sub_dirs.singleton ~dir @@ Subdir_set.of_list sub_dirs
    in
    Memo.return @@ Gen_rules.make ~build_dir_only_sub_dirs (Memo.return Rules.empty)
  | _ -> Memo.return Gen_rules.no_rules
;;

let resolve_pkg_dep context (loc, package_name) =
  let package_universe = Package_universe.Dependencies context in
  let* db = DB.get package_universe in
  Resolve.resolve db loc package_name package_universe
;;

let ocaml_toolchain context =
  Memo.push_stack_frame ~human_readable_description:(fun () ->
    Pp.textf
      "Loading OCaml toolchain from Lock directory for context %S"
      (Context_name.to_string context))
  @@ fun () ->
  let* lock_dir = Lock_dir.get_exn context in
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

let all_deps universe =
  let* db = DB.get universe in
  Package.Name.Map.keys db.pkg_table
  |> Memo.parallel_map ~f:(fun package -> Resolve.resolve db Loc.none package universe)
  >>| Pkg.top_closure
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
    |> String.concat_map ~sep:", " ~f:Package.Name.to_string
;;

module Context_and_packages = struct
  type t = Context_name.t * Package.Name.Selection.t

  let to_dyn = Tuple.T2.to_dyn Context_name.to_dyn Package.Name.Selection.to_dyn
  let equal = Tuple.T2.equal Context_name.equal Package.Name.Selection.equal
  let hash = Tuple.T2.hash Context_name.hash Package.Name.Selection.hash
end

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
       let* deps = project_deps ~packages context in
       let deps =
         match packages with
         | All -> List.filter deps ~f:(fun pkg -> not (depends_on_workspace pkg))
         | Only selected ->
           List.filter deps ~f:(fun pkg ->
             let ws_deps = Action_expander.workspace_deps_of_pkg context pkg in
             Package.Name.Set.is_empty (Package.Name.Set.inter ws_deps selected))
       in
       let+ { binaries; dep_info = _ } =
         Action_expander.Artifacts_and_deps.of_closure deps
       in
       binaries)
;;

let which ~packages context program =
  let+ binaries = Memo.exec lock_dir_binaries (context, packages) in
  Filename.Map.find binaries program
;;

let tool_binaries name ~packages =
  let universe = Package_universe.Tool name in
  let* db = DB.get universe in
  let+ { binaries; dep_info = _ } =
    Memo.parallel_map packages ~f:(fun package ->
      Resolve.resolve db Loc.none package universe)
    >>= Action_expander.Artifacts_and_deps.of_closure
  in
  binaries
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
  let package_universe = Package_universe.Tool (Dune_pkg.Dev_tool.tool_name tool) in
  let* db = DB.get package_universe in
  let+ pkg = Resolve.resolve db Loc.none package_name package_universe in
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
    let* lock_dir = Lock_dir.get_exn context in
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
    let ws_layouts = Action_expander.workspace_dep_layouts ctx pkg in
    let open Action_builder.O in
    let build =
      let+ () = Action_builder.deps (Dep.Set.add (Pkg.package_deps pkg) (Pkg.dep pkg))
      and+ () =
        Action_builder.all_unit
          (List.map ws_layouts ~f:(fun s ->
             Install_layout.env ctx s |> Action_builder.ignore))
      in
      ()
    in
    Some build
;;

let package_prefixes ctx =
  lock_dir_active ctx
  >>= function
  | false -> Memo.return []
  | true ->
    all_project_deps ctx
    >>| List.map
          ~f:(fun { Pkg.info = { name; _ }; write_paths = { Paths.target_dir; _ }; _ } ->
            target_dir, name)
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
  let* { paths; _ } =
    Action_builder.of_memo (resolve_pkg_dep context_name (loc, pkg_name))
  in
  let* { files; _ } = Install_cookie.read paths in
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
  Memo.List.concat_map all_project_deps ~f:(fun (pkg : Pkg.t) ->
    let expander = Action_expander.expander context pkg in
    Action_expander.Expander.filtered_depexts expander)
  >>| List.sort_uniq ~compare:String.compare
;;

module For_tests = struct
  let scan_contents = scan_contents
end
