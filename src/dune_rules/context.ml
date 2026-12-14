open Import
open Memo.O

module Kind = struct
  type t =
    | Default
    | Opam of Opam_switch.t
    | Lock of { default : bool }

  let to_dyn : t -> Dyn.t = function
    | Default -> Dyn.string "default"
    | Lock { default } ->
      Dyn.variant "lock" [ Dyn.record [ "default", Dyn.bool default ] ]
    | Opam o -> Opam_switch.to_dyn o
  ;;

  let initial_ocamlpath = lazy (Findlib_config.ocamlpath_of_env Env.initial)

  let ocamlpath t ~ocamlpath ~findlib_toolchain =
    match t, findlib_toolchain with
    | Default, None -> Option.value ~default:[] ocamlpath
    | _, _ ->
      let initial_ocamlpath = Lazy.force initial_ocamlpath in
      (* If we are not in the default context, we can only use the OCAMLPATH
         variable if it is specific to this build context *)
      (* CR-someday diml: maybe we should actually clear OCAMLPATH in other
         build contexts *)
      (match ocamlpath, initial_ocamlpath with
       | None, None -> []
       | Some s, None ->
         (* [OCAMLPATH] set for the target context, unset in the
            [initial_env]. This means it's the [OCAMLPATH] specific to this
            build context. *)
         s
       | None, Some _ ->
         (* Clear [OCAMLPATH] for this build context if it's defined
            initially but not for this build context. *)
         []
       | Some env_ocamlpath, Some initial_ocamlpath ->
         (* Clear [OCAMLPATH] for this build context Unless it's different
            from the initial [OCAMLPATH] variable. *)
         (match List.compare ~compare:Path.compare env_ocamlpath initial_ocamlpath with
          | Eq -> []
          | _ -> env_ocamlpath))
  ;;
end

module Env_nodes = struct
  type t =
    { context : Dune_env.t option
    ; workspace : Dune_env.t option
    }

  let empty = { context = None; workspace = None }

  let extra_env { context; workspace } profile =
    let make env =
      Option.value
        ~default:Env.empty
        (let open Option.O in
         let+ (env : Dune_env.config) = env >>= Dune_env.find_opt ~profile in
         env.env_vars)
    in
    Env.extend_env (make workspace) (make context)
  ;;
end

type builder =
  { profile : Profile.t
  ; merlin : bool
  ; instrument_with : Lib_name.t list
  ; dynamically_linked_foreign_archives : bool
  ; env_nodes : Env_nodes.t
  ; name : Context_name.t
  ; env : Env.t Memo.t
  ; implicit : bool
  ; findlib_toolchain : Context_name.t option
  ; target_exec : (string * string list) option
  ; for_host : (Context_name.t * t Memo.t) option
  ; path : Path.t list
  ; cms_cmt_dependency : Workspace.Context.Cms_cmt_dependency.t
  }

and t =
  { kind : Kind.t
  ; build_dir : Path.Build.t
  ; ocaml : Ocaml_toolchain.t Memo.t
  ; findlib_paths : Path.t list Memo.Lazy.t
  ; default_ocamlpath : Path.t list Memo.Lazy.t
  ; installed_env : Env.t Memo.Lazy.t
  ; build_context : Build_context.t
  ; builder : builder
  ; which_narrowed_to_packages :
      packages:Package.Name.Selection.t -> Filename.t -> Path.t option Memo.t
  }

let default_target_exec ~target_exec toolchain =
  match target_exec, !Clflags.target_exec, Context_name.to_string toolchain with
  | _, Some (name, prog, args), toolchain when name = toolchain -> Some (prog, args)
  | Some target_exec, _, _ -> Some target_exec
  | _ -> None
;;

module Builder = struct
  type t = builder

  let empty =
    { profile = Profile.Dev
    ; merlin = false
    ; instrument_with = []
    ; dynamically_linked_foreign_archives = false
    ; env_nodes = Env_nodes.empty
    ; name = Context_name.default
    ; env = Memo.return Env.empty
    ; implicit = false
    ; findlib_toolchain = None
    ; target_exec = None
    ; for_host = None
    ; path = []
    ; cms_cmt_dependency = Workspace.Context.Cms_cmt_dependency.No_dependency
    }
  ;;

  let extend_paths t ~env =
    let t =
      let f (var, t) =
        let var = Env.Var.of_string var in
        let parse ~loc s = Some loc, s in
        let standard =
          Env_path.path env |> List.map ~f:(fun p -> None, Path.to_string p)
        in
        let eq (_, a) (_, b) = String.equal a b in
        let dirs = Ordered_set_lang.eval t ~parse ~standard ~eq in
        (match Env.Var.compare var Env_path.var with
         | Lt | Gt -> ()
         | Eq ->
           List.iter dirs ~f:(function
             | None, _ -> ()
             | Some loc, dir ->
               if Global.is_in_build_dir (Path.of_string dir |> Path.to_absolute_filename)
               then
                 User_error.raise
                   ~loc
                   [ Pp.textf
                       "%S is inside the build directory. Directories of PATH inside the \
                        build directory are not visible to build rules."
                       dir
                   ]));
        var, List.map dirs ~f:snd
      in
      List.map ~f t
    in
    let vars =
      let to_absolute_filename s = Path.of_string s |> Path.to_absolute_filename in
      let sep = String.make 1 Bin.path_sep in
      let env = Env.Map.of_list_exn t in
      let f l = String.concat ~sep (List.map ~f:to_absolute_filename l) in
      Env.Map.map ~f env
    in
    Env.extend ~vars env
  ;;

  let set_workspace_base
        t
        { Workspace.Context.Common.targets = _
        ; name
        ; host_context = _
        ; profile
        ; env = _
        ; toolchain
        ; paths
        ; loc = _
        ; dynamically_linked_foreign_archives
        ; instrument_with
        ; merlin
        ; cms_cmt_dependency
        }
    =
    let env =
      let env = Global.env () in
      extend_paths ~env paths
    in
    { t with
      merlin =
        (match merlin with
         | Selected -> true
         | Rules_only | Not_selected -> false)
    ; profile
    ; dynamically_linked_foreign_archives
    ; instrument_with
    ; name
    ; env = Memo.return env
    ; findlib_toolchain = toolchain
    ; target_exec = None
    ; cms_cmt_dependency
    }
  ;;
end

let ocaml t = t.ocaml
let build_dir t = t.build_dir
let kind t = t.kind
let findlib_paths t = Memo.Lazy.force t.findlib_paths
let for_host t = Option.map t.builder.for_host ~f:snd
let default_ocamlpath t = Memo.Lazy.force t.default_ocamlpath
let implicit t = t.builder.implicit
let findlib_toolchain t = t.builder.findlib_toolchain
let env_nodes t = t.builder.env_nodes

let dynamically_linked_foreign_archives t =
  match t.builder.dynamically_linked_foreign_archives with
  | false -> Memo.return false
  | true ->
    let+ ocaml = ocaml t in
    Ocaml_config.supports_shared_libraries ocaml.ocaml_config
;;

let instrument_with t = t.builder.instrument_with
let merlin t = t.builder.merlin
let profile t = t.builder.profile
let cms_cmt_dependency t = t.builder.cms_cmt_dependency
let equal x y = Context_name.equal x.builder.name y.builder.name
let hash t = Context_name.hash t.builder.name
let build_context t = t.build_context

let which_narrowed_to_packages t ~packages fname =
  t.which_narrowed_to_packages ~packages fname
;;

let which_in_path t fname = Which.which ~path:t.builder.path fname

let which t fname =
  which_narrowed_to_packages t ~packages:Package.Name.Selection.All fname
  >>= function
  | Some p -> Memo.return (Some p)
  | None -> which_in_path t fname
;;

let name t = t.builder.name
let path t = t.builder.path
let base_env t = t.builder.env
let installed_env t = Memo.Lazy.force t.installed_env
let to_dyn_concise t : Dyn.t = Context_name.to_dyn t.builder.name
let compare a b = Context_name.compare a.builder.name b.builder.name

let host t =
  match t.builder.for_host with
  | None -> Memo.return t
  | Some (_, host) -> host
;;

let to_dyn t : Dyn.t =
  let open Dyn in
  record
    [ "name", Context_name.to_dyn t.builder.name
    ; "kind", Kind.to_dyn t.kind
    ; "profile", Profile.to_dyn t.builder.profile
    ; "merlin", Bool t.builder.merlin
    ; "build_dir", Path.Build.to_dyn t.build_dir
    ; "instrument_with", (list Lib_name.to_dyn) t.builder.instrument_with
    ]
;;

(* Wrap calls to the opam binary *)
module Opam : sig
  (* Environment for this opam switch *)
  val env : env:Env.t -> Opam_switch.t -> string Env.Map.t Memo.t
end = struct
  let opam =
    Memo.Lazy.create ~name:"context-opam" (fun () ->
      Which.which ~path:(Env_path.path Env.initial) Filename.opam
      >>= function
      | None -> Utils.program_not_found "opam" ~loc:None
      | Some opam ->
        let+ version =
          Memo.of_reproducible_fiber
            (Process.run_capture_line
               ~display:Quiet
               Strict
               opam
               [ "--version"; "--color=never" ])
        in
        (match Scanf.sscanf version "%d.%d.%d" (fun a b c -> a, b, c) with
         | Ok ((a, b, c) as v) ->
           if v < (2, 0, 0)
           then
             User_error.raise
               [ Pp.textf
                   "The version of opam installed on your system is too old. Dune \
                    requires at least version 2.0.0, however version %d.%d.%d is \
                    installed."
                   a
                   b
                   c
               ];
           opam
         | Error () ->
           User_error.raise
             [ Pp.concat
                 ~sep:Pp.space
                 [ User_message.command
                     (sprintf "%s config --version" (Path.to_string_maybe_quoted opam))
                 ; Pp.text "returned invalid output:"
                 ]
               |> Pp.hovbox
             ; Pp.verbatim version
             ]))
  ;;

  let opam_binary_exn () = Memo.Lazy.force opam

  let env =
    let impl (env, { Opam_switch.root; switch }) =
      let* opam = opam_binary_exn () in
      let args =
        List.concat
          [ [ "config"; "env" ]
          ; (match root with
             | None -> []
             | Some root -> [ "--root"; root ])
          ; [ "--switch"; switch; "--sexp"; "--set-switch" ]
          ]
      in
      let+ s =
        Process.run_capture ~display:Quiet ~env Strict opam args
        |> Memo.of_reproducible_fiber
      in
      Dune_sexp.Parser.parse_string ~fname:"<opam output>" ~mode:Single s
      |> Dune_sexp.Decoder.(parse (enter (repeat (pair string string))) Univ_map.empty)
      |> List.map ~f:(fun (var, value) -> Env.Var.of_string var, value)
      |> Env.Map.of_list_multi
      |> Env.Map.mapi ~f:(fun var values ->
        match List.rev values with
        | [] -> assert false
        | [ x ] -> x
        | x :: _ ->
          User_warning.emit
            [ Pp.textf
                "variable %S present multiple times in the output of:"
                (Env.Var.to_string var)
            ; Pp.tag
                User_message.Style.Details
                (Pp.text (String.quote_list_for_shell (Path.to_string opam :: args)))
            ];
          x)
    in
    let module Input = struct
      type t = Env.t * Opam_switch.t

      let equal (env_a, opam_a) (env_b, opam_b) =
        Env.equal env_a env_b && Opam_switch.equal opam_a opam_b
      ;;

      let hash = Tuple.T2.hash Env.hash Opam_switch.hash
      let to_dyn (env, kind) = Dyn.Tuple [ Env.to_dyn env; Opam_switch.to_dyn kind ]
    end
    in
    let memo =
      Memo.create
        "opam-env"
        impl
        ~cutoff:(Env.Map.equal ~equal:String.equal)
        ~input:(module Input)
    in
    fun ~env opam -> Memo.exec memo (env, opam)
  ;;
end

module Build_environment_kind = struct
  (* Heuristics to detect the current environment *)

  type t =
    | Cross_compilation_using_findlib_toolchain of Context_name.t
    | Hardcoded_path of string list
    | Opam2_environment of string (* opam switch prefix *)
    | Lock
    | Unknown

  let query ~kind ~findlib_toolchain ~env =
    match findlib_toolchain with
    | Some s -> Cross_compilation_using_findlib_toolchain s
    | None ->
      let opam_prefix = Env.get env Opam_switch.opam_switch_prefix_var_name in
      (match kind with
       | `Opam ->
         (match opam_prefix with
          | Some s -> Opam2_environment s
          | None ->
            (* This is unreachable because we check in [create_for_opam] that opam
               sets this variable *)
            assert false)
       | `Lock -> Lock
       | `Default ->
         (match Setup.library_path with
          | _ :: _ as l -> Hardcoded_path l
          | [] ->
            (match opam_prefix with
             | Some s -> Opam2_environment s
             | None -> Unknown)))
  ;;

  let findlib_paths t ~findlib ~ocaml_bin =
    match findlib with
    | Some findlib -> Findlib_config.ocamlpath findlib
    | None ->
      (match t with
       | Cross_compilation_using_findlib_toolchain toolchain ->
         User_error.raise
           [ Pp.textf
               "Could not find `ocamlfind' in PATH or an environment variable \
                `OCAMLFIND_CONF' while cross-compiling with toolchain `%s'"
               (Context_name.to_string toolchain)
           ]
           ~hints:
             [ Pp.enumerate
                 [ "`opam install ocamlfind' and/or:"
                 ; "Point `OCAMLFIND_CONF' to the findlib configuration that defines \
                    this toolchain"
                 ]
                 ~f:Pp.text
             ]
       | Hardcoded_path l -> List.map l ~f:Path.of_filename_relative_to_initial_cwd
       | Opam2_environment opam_prefix ->
         let p = Path.of_filename_relative_to_initial_cwd opam_prefix in
         [ Path.relative p "lib" ]
       | Lock -> []
       | Unknown -> [ Path.relative (Path.parent_exn ocaml_bin) "lib" ])
      |> Memo.return
  ;;
end

let make_installed_env env name findlib env_nodes profile =
  let vars =
    Env.Map.singleton
      Execution_env.Inside_dune.var
      (Execution_env.Inside_dune.value (In_context (Context_name.build_dir name)))
  in
  Env.extend env ~vars
  |> Env.extend_env
       (Option.value ~default:Env.empty (Option.map findlib ~f:Findlib_config.env))
  |> Env.extend_env (Env_nodes.extra_env env_nodes profile)
;;

let create (builder : Builder.t) ~(kind : Kind.t) =
  let builder =
    match kind with
    | Default | Opam _ -> builder
    | Lock _ ->
      let env =
        Memo.lazy_
          ~name:"context-base-env"
          ~human_readable_description:(fun () ->
            Pp.textf
              "base environment for context %S"
              (Context_name.to_string builder.name))
          (fun () ->
             let+ current_env = builder.env
             and+ pkg_env = Pkg_rules.exported_env builder.name
             and+ compiler_bin_paths = Pkg_rules.compiler_bin_paths builder.name in
             (* Actions must declare the executables they use from the lock dir
                so that they are rerun when those change. We make an exception
                for the compiler, as build scripts expect [ocamlc] and friends
                to be the compiler of the build rather than the system
                one. Actions do not depend on the compiler package for that
                matter, so an action running the compiler through [PATH] without
                declaring it is not rerun when the compiler changes. *)
             let pkg_env = Env.remove pkg_env ~var:Env_path.var in
             Env_path.extend_env_concat_path current_env pkg_env
             |> Env_path.cons_multi ~dirs:compiler_bin_paths)
        |> Memo.Lazy.force
      in
      { builder with env }
  in
  let which_outside_lockdir = Which.which ~path:builder.path in
  let which_narrowed_to_packages =
    match kind with
    | Default | Opam _ -> fun ~packages:_ _ -> Memo.return None
    | Lock _ ->
      fun ~packages prog ->
        Memo.push_stack_frame
          ~human_readable_description:(fun () ->
            Pp.textf
              "looking up binary %S in context %S"
              (Filename.to_string prog)
              (Context_name.to_string builder.name))
          (fun () -> Pkg_rules.which ~packages builder.name prog)
  in
  let ocamlpath =
    Memo.lazy_
      ~name:"context-ocamlpath"
      ~human_readable_description:(fun () ->
        Pp.textf "loading OCAMLPATH for context %S" (Context_name.to_string builder.name))
      (fun () ->
         match kind with
         | Lock _ -> Pkg_rules.project_ocamlpath builder.name
         | Default | Opam _ ->
           let+ ocamlpath = builder.env >>| Findlib_config.ocamlpath_of_env in
           Kind.ocamlpath kind ~ocamlpath ~findlib_toolchain:builder.findlib_toolchain)
  in
  let findlib =
    Memo.lazy_
      ~name:"context-findlib"
      ~human_readable_description:(fun () ->
        Pp.textf "loading findlib for context %S" (Context_name.to_string builder.name))
      (fun () ->
         let ocamlpath = Memo.Lazy.force ocamlpath in
         let* env = builder.env in
         let findlib_toolchain =
           Option.map builder.findlib_toolchain ~f:Context_name.to_string
         in
         Findlib_config.discover_from_env
           ~env
             (* [discover_from_env] uses this to locate [ocamlfind] when it has
                to locate [findlib.conf], which it only does when cross
                compiling. Package management has no cross compilation support,
                so we can avoid looking in the lock directory.
              CR-someday punchagan: revisit when the two ever work together. *)
           ~which:which_outside_lockdir
           ~ocamlpath
           ~findlib_toolchain)
  in
  let ocaml_and_build_env_kind =
    Memo.Lazy.create
      ~name:"ocaml_and_build_env_kind"
      ~human_readable_description:(fun () ->
        Pp.textf
          "loading the OCaml compiler for context %S"
          (Context_name.to_string builder.name))
      (fun () ->
         let+ ocaml, env =
           let* findlib = Memo.Lazy.force findlib
           and* env = builder.env in
           let toolchain kind =
             let+ toolchain =
               Ocaml_toolchain.of_env_with_findlib
                 builder.name
                 env
                 findlib
                 ~which:which_outside_lockdir
             in
             toolchain, kind
           in
           match kind with
           | Default -> toolchain `Default
           | Opam _ -> toolchain `Opam
           | Lock _ ->
             Pkg_rules.ocaml_toolchain builder.name
             >>= (function
              | None -> toolchain `Lock
              | Some toolchain ->
                let+ toolchain, _ = Action_builder.evaluate_and_collect_facts toolchain in
                toolchain, `Lock)
         in
         Ocaml_toolchain.register_response_file_support ocaml;
         ocaml, env)
  in
  let default_ocamlpath =
    Memo.Lazy.create ~name:"default_ocamlpath" ~cutoff:(List.equal Path.equal) (fun () ->
      let* ocaml, kind = Memo.Lazy.force ocaml_and_build_env_kind in
      let+ default_ocamlpath =
        let* findlib = Memo.Lazy.force findlib
        and* env = builder.env in
        Build_environment_kind.query
          ~kind
          ~findlib_toolchain:builder.findlib_toolchain
          ~env
        |> Build_environment_kind.findlib_paths ~findlib ~ocaml_bin:ocaml.bin_dir
      in
      if Ocaml.Version.has_META_files ocaml.version
      then ocaml.lib_config.stdlib_dir :: default_ocamlpath
      else default_ocamlpath)
  in
  let builder =
    let installed_env =
      Memo.lazy_
        ~name:"context-installed-env"
        ~human_readable_description:(fun () ->
          Pp.textf
            "creating installed environment for %S"
            (Context_name.to_string builder.name))
        (fun () ->
           let* findlib = Memo.Lazy.force findlib in
           let+ env = builder.env in
           make_installed_env env builder.name findlib builder.env_nodes builder.profile)
    in
    { builder with env = Memo.Lazy.force installed_env }
  in
  { kind
  ; builder
  ; installed_env =
      Memo.Lazy.create ~name:"context-installed-env-with-lock-dir-path" (fun () ->
        let* env = builder.env in
        let+ bin_path =
          Pkg_rules.bin_paths_for_packages
            ~packages:Package.Name.Selection.All
            builder.name
        in
        Env_path.cons_multi env ~dirs:bin_path)
  ; build_dir = Context_name.build_dir builder.name
  ; ocaml = Memo.of_thunk (fun () -> Memo.Lazy.force ocaml_and_build_env_kind >>| fst)
  ; findlib_paths =
      Memo.Lazy.create ~name:"findlib_paths" (fun () ->
        let+ ocamlpath = Memo.Lazy.force ocamlpath
        and+ default_ocamlpath = Memo.Lazy.force default_ocamlpath in
        ocamlpath @ default_ocamlpath)
  ; default_ocamlpath
  ; build_context = Build_context.create ~name:builder.name
  ; which_narrowed_to_packages
  }
;;

module Group = struct
  type nonrec t =
    { native : t Memo.Lazy.t
    ; targets : t Memo.Lazy.t list
    }

  let create builder ~(kind : Kind.t) ~targets =
    let name, native =
      let implicit =
        not
          (List.mem
             targets
             ~equal:Workspace.Context.Target.equal
             Workspace.Context.Target.Native)
      in
      let builder = { builder with implicit } in
      ( builder.name
      , Memo.Lazy.create ~name:"native-context" (fun () ->
          Memo.return (create builder ~kind)) )
    in
    let targets =
      let builder =
        { builder with
          implicit = false
        ; merlin = false
        ; for_host = Some (name, Memo.Lazy.force native)
        }
      in
      List.filter_map targets ~f:(function
        | Native -> None
        | Named { name = findlib_toolchain; target_exec } ->
          Some
            (Memo.Lazy.create ~name:"findlib_toolchain" (fun () ->
               let name = Context_name.target builder.name ~toolchain:findlib_toolchain in
               create
                 { builder with
                   name
                 ; findlib_toolchain = Some findlib_toolchain
                 ; target_exec = default_target_exec ~target_exec findlib_toolchain
                 }
                 ~kind
               |> Memo.return)))
    in
    { native; targets }
  ;;

  let default (builder : Builder.t) ~lock ~targets =
    let* path =
      let+ env = builder.env in
      Env_path.path (Global.remove_build_dir_from_env env)
    in
    let+ (kind : Kind.t) =
      if lock
      then Memo.return @@ Kind.Lock { default = true }
      else
        Pkg_rules.lock_dir_active builder.name
        >>| function
        | true -> Kind.Lock { default = true }
        | false -> Default
    in
    create { builder with path } ~kind ~targets
  ;;

  let create_for_opam (builder : Builder.t) ~switch ~loc ~targets =
    let* env = builder.env in
    let+ vars = Opam.env ~env switch in
    if not (Env.Map.mem vars Opam_switch.opam_switch_prefix_var_name)
    then
      User_error.raise
        ~loc
        [ Pp.textf
            "opam doesn't set the environment variable %s. I cannot create an opam build \
             context without opam setting this variable."
            (Env.Var.to_string Opam_switch.opam_switch_prefix_var_name)
        ];
    let path =
      match Env.Map.find vars Env_path.var with
      | None ->
        (* CR-someday rgrinberg: Is this even possible? *)
        Env_path.path (Global.remove_build_dir_from_env env)
      | Some s -> Bin.parse_path (Global.remove_build_dir_from_path s)
    in
    let builder = { builder with path; env = Memo.return (Env.extend env ~vars) } in
    create builder ~kind:(Opam switch) ~targets
  ;;

  module rec Instantiate : sig
    val instantiate : Context_name.t -> t Memo.t
  end = struct
    let instantiate_impl name : t Memo.t =
      let* workspace = Workspace.workspace () in
      let context =
        List.find_exn workspace.contexts ~f:(fun ctx ->
          Context_name.equal (Workspace.Context.name ctx) name)
      in
      let* host_context =
        match Workspace.Context.host_context context with
        | None -> Memo.return None
        | Some context_name ->
          let+ { native; targets = _ } = Instantiate.instantiate context_name in
          Some (context_name, Memo.Lazy.force native)
      in
      let builder : Builder.t =
        let builder =
          let env_nodes =
            let context = Workspace.Context.env context in
            { Env_nodes.context; workspace = workspace.env }
          in
          { Builder.empty with env_nodes; for_host = host_context }
        in
        match context with
        | Opam opam -> Builder.set_workspace_base builder opam.base
        | Default default ->
          let builder = Builder.set_workspace_base builder default.base in
          let merlin =
            workspace.merlin_context = Some (Workspace.Context.name context)
            ||
            match default.base.merlin with
            | Rules_only -> true
            | Not_selected | Selected -> false
          in
          { builder with merlin }
      in
      match context with
      | Opam { base; switch } ->
        create_for_opam builder ~switch ~loc:base.loc ~targets:base.targets
      | Default { lock_dir; base } ->
        let* builder =
          match builder.findlib_toolchain with
          | Some _ -> Memo.return builder
          | None ->
            let+ env = builder.env in
            (match Env.get env (Env.Var.of_string "OCAMLFIND_TOOLCHAIN") with
             | None -> builder
             | Some name ->
               { builder with
                 findlib_toolchain = Some (Context_name.parse_string_exn (Loc.none, name))
               })
        in
        let lock = Option.is_some lock_dir in
        default builder ~targets:base.targets ~lock
    ;;

    let memo =
      Memo.create "instantiate-context" ~input:(module Context_name) instantiate_impl
    ;;

    let instantiate name = Memo.exec memo name
  end

  include Instantiate
end

module DB = struct
  let all =
    let impl () =
      let* workspace = Workspace.workspace () in
      let* contexts =
        Memo.parallel_map workspace.contexts ~f:(fun c ->
          let+ { Group.native; targets } = Group.instantiate (Workspace.Context.name c) in
          native :: targets)
      in
      let+ all = List.concat contexts |> Memo.parallel_map ~f:Memo.Lazy.force in
      List.iter all ~f:(fun t -> Log.info "Dune context" [ "context", to_dyn t ]);
      all
    in
    let memo = Memo.lazy_ ~name:"build-contexts" impl in
    fun () -> Memo.Lazy.force memo
  ;;

  let get =
    let memo =
      Memo.create
        "context-db-get"
        ~input:(module Context_name)
        (fun name ->
           let+ contexts = all () in
           List.find_exn contexts ~f:(fun c -> Context_name.equal name c.builder.name))
    in
    Memo.exec memo
  ;;

  let by_dir dir =
    let context =
      match Install.Context.of_path dir with
      | Some name -> name
      | None ->
        Code_error.raise
          "directory does not have an associated context"
          [ "dir", Path.Build.to_dyn dir ]
    in
    get context
  ;;
end

let map_exe ~force_host (context : t) =
  match force_host, context.builder with
  | false, { target_exec = Some (wrapper, wrapper_args); _ } ->
    fun prog args ->
      (match Path.extract_build_context_dir prog with
       | Some (dir, _) when Path.equal dir (Path.build context.build_dir) ->
         let args = wrapper_args @ (Path.to_absolute_filename prog :: args) in
         let wrapper =
           match Bin.which ~path:(Env_path.path Env.initial) wrapper with
           | Some p -> p
           | None ->
             User_error.raise
               [ Pp.textf "Target exec wrapper %s could not be found in the path!" wrapper
               ]
         in
         prog, wrapper, args
       | _ -> prog, prog, args)
  | _, { for_host = None; _ } -> fun prog args -> prog, prog, args
  | _, { for_host = Some (name, _); _ } ->
    let build_dir = Context_name.build_dir name in
    fun prog args ->
      let prog =
        match Path.extract_build_context_dir prog with
        | Some (dir, prog) when Path.equal dir (Path.build context.build_dir) ->
          Path.append_source (Path.build build_dir) prog
        | _ -> prog
      in
      prog, prog, args
;;

let roots =
  lazy
    (let open Setup in
     match prefix with
     | None -> roots
     | Some prefix ->
       let prefix = Install.Roots.make prefix ~relative:Filename.concat in
       Install.Roots.map2 roots prefix ~f:(fun root prefix ->
         match root with
         | None -> Some prefix
         | Some _ -> root))
;;

let roots t =
  let module Roots = Install.Roots in
  let+ prefix_roots =
    let+ env = t.builder.env in
    match Env.get env Opam_switch.opam_switch_prefix_var_name with
    | None -> Roots.make_all None
    | Some prefix ->
      let prefix = Path.of_filename_relative_to_initial_cwd prefix in
      Roots.opam_from_prefix prefix ~relative:Path.relative
      |> Roots.map ~f:(fun s -> Some s)
  in
  match t.kind with
  | Lock _ | Default ->
    let setup_roots = Roots.map ~f:(Option.map ~f:Path.of_string) (Lazy.force roots) in
    Roots.first_has_priority setup_roots prefix_roots
  | Opam _ -> prefix_roots
;;
