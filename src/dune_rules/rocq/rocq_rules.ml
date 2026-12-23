(***********************************************)
(* This file is licensed under The MIT License *)
(* (c) MINES ParisTech 2018-2019               *)
(* (c) INRIA 2019-2024                         *)
(* (c) Emilio J. Gallego Arias 2024-2025       *)
(* (c) CNRS 2025                               *)
(***********************************************)
(* Written by: Ali Caglayan                    *)
(* Written by: Emilio Jesús Gallego Arias      *)
(* Written by: Rudi Grinberg                   *)
(* Written by: Rodolphe Lepigre                *)
(***********************************************)

open Import
open Memo.O

(* Utilities independent from Rocq, they should be eventually moved
   elsewhere; don't mix with the rest of the code. *)
module Util : sig
  (** Given a list of library names, we try to resolve them in order, returning
      the first one that exists. *)
  val resolve_first : Lib.DB.t -> string list -> Lib.t Resolve.Memo.t
end = struct
  (* CR-someday alizter: move this to Lib.DB *)

  (** Given a list of library names, we try to resolve them in order, returning
      the first one that exists. *)
  let rec resolve_first lib_db = function
    | [] -> Code_error.raise "resolve_first: empty list" []
    | [ n ] -> Lib.DB.resolve lib_db (Loc.none, Lib_name.of_string n)
    | n :: l ->
      let open Memo.O in
      Lib.DB.resolve_when_exists lib_db (Loc.none, Lib_name.of_string n)
      >>= (function
       | Some l -> Resolve.Memo.lift l
       | None -> resolve_first lib_db l)
  ;;
end

let rocq ~loc ~dir ~sctx =
  Super_context.resolve_program_memo
    sctx
    "rocq"
    ~where:Original_path
    ~dir
    ~loc:(Some loc)
    ~hint:"opam install rocq-runtime"
;;

let check_rocq_version ~sctx ~dir (buildable : Rocq_stanza.Buildable.t) =
  if buildable.rocq_lang_version < (0, 15)
  then Memo.return ()
  else
    let* rocq = rocq ~sctx ~dir ~loc:buildable.loc in
    let+ version = Rocq_config.Version.make ~rocq in
    match version with
    | Error message ->
      User_error.raise
        ~loc:buildable.loc
        [ Pp.text "Unable to determine Rocq version."; message ]
    | Ok version ->
      if not (Rocq_config.Version.is_at_least version ~major:9 ~minor:3)
      then
        User_error.raise
          ~loc:buildable.loc
          [ Pp.textf
              "Rocq language 0.15 requires Rocq 9.3 or newer, but version %s was found."
              (Rocq_config.Version.to_string version)
          ]
;;

let select_native_mode ~sctx ~dir (buildable : Rocq_stanza.Buildable.t) =
  let* () = check_rocq_version ~sctx ~dir buildable in
  Memo.Option.value buildable.mode ~default:(fun () ->
    let* rocq = rocq ~sctx ~dir ~loc:buildable.loc in
    let+ config = Rocq_config.make ~rocq in
    match config with
    | Error _ -> Rocq_mode.VoOnly
    | Ok config ->
      (match Rocq_config.by_name config "rocq_native_compiler_default" with
       | Some (String "yes") | Some (String "ondemand") -> Rocq_mode.Native
       | _ -> Rocq_mode.VoOnly))
;;

let rocq_env =
  let f =
    Env_stanza_db_flags.flags
      ~name:"rocq-env"
      ~root:(fun _ _ -> Memo.return (Action_builder.return Rocq_flags.default))
      ~f:(fun ~parent expander (config : Dune_env.config) ->
        Memo.return
        @@
        let open Action_builder.O in
        let parent = Action_builder.of_memo_join parent in
        let expand_flags flags ~get =
          let standard = Action_builder.map parent ~f:get in
          Expander.expand_and_eval_set expander flags ~standard
        in
        let expand_path path ~get =
          match path with
          | None -> Action_builder.map parent ~f:get
          | Some path ->
            let+ path = Expander.expand_path expander path in
            Some path
        in
        let+ rocq_flags =
          expand_flags (Rocq_env.flags config.rocq) ~get:(fun x -> x.rocq_flags)
        and+ rocqdep_flags =
          expand_flags (Rocq_env.rocqdep_flags config.rocq) ~get:(fun x ->
            x.rocqdep_flags)
        and+ rocqdoc_flags =
          expand_flags (Rocq_env.rocqdoc_flags config.rocq) ~get:(fun x ->
            x.rocqdoc_flags)
        and+ rocqdoc_header =
          expand_path (Rocq_env.rocqdoc_header config.rocq) ~get:(fun x ->
            x.rocqdoc_header)
        and+ rocqdoc_footer =
          expand_path (Rocq_env.rocqdoc_footer config.rocq) ~get:(fun x ->
            x.rocqdoc_footer)
        and+ wrapper =
          expand_path (Rocq_env.wrapper config.rocq) ~get:(fun x -> x.wrapper)
        in
        { Rocq_flags.rocq_flags
        ; rocqdep_flags
        ; rocqdoc_flags
        ; rocqdoc_header
        ; rocqdoc_footer
        ; wrapper
        })
  in
  fun ~dir ->
    (let* () = Memo.return () in
     (Staged.unstage f) dir)
    |> Action_builder.of_memo_join
;;

let rocq_command ~dir rocq =
  let wrapper =
    Action_builder.map (rocq_env ~dir) ~f:(fun flags -> flags.Rocq_flags.wrapper)
    |> Action_builder.memoize ~cutoff:(Option.equal Path.equal) "rocq command wrapper"
  in
  let program =
    Action_builder.map wrapper ~f:(function
      | None -> rocq
      | Some wrapper -> Ok wrapper)
  in
  let actual_rocq =
    Command.Args.Expand
      (fun ~dir ->
        let open Action_builder.O in
        let* wrapper = wrapper in
        match wrapper with
        | None -> Action_builder.return Appendable_list.empty
        | Some _ ->
          let rocq = Action.Prog.ok_exn rocq in
          let+ () = Action_builder.path rocq in
          Appendable_list.singleton (Path.reach rocq ~from:dir))
  in
  program, actual_rocq
;;

let rocq_flags ~dir ~stanza_flags ~per_file_flags ~expander =
  let standard, flags_to_expand =
    match per_file_flags with
    | None ->
      ( Action_builder.map
          ~f:(fun { Rocq_flags.rocq_flags; _ } -> rocq_flags)
          (rocq_env ~dir)
      , stanza_flags )
    | Some per_file_flags ->
      ( Action_builder.bind
          ~f:(fun { Rocq_flags.rocq_flags; _ } ->
            let standard = Action_builder.return rocq_flags in
            Expander.expand_and_eval_set expander stanza_flags ~standard)
          (rocq_env ~dir)
      , per_file_flags )
  in
  Expander.expand_and_eval_set expander flags_to_expand ~standard
;;

let rocqdep_flags ~dir ~stanza_rocqdep_flags ~expander =
  Expander.expand_and_eval_set
    expander
    stanza_rocqdep_flags
    ~standard:
      (Action_builder.map
         ~f:(fun { Rocq_flags.rocqdep_flags; _ } -> rocqdep_flags)
         (rocq_env ~dir))
;;

let rocqdoc_flags ~dir ~stanza_rocqdoc_flags ~expander =
  Expander.expand_and_eval_set
    expander
    stanza_rocqdoc_flags
    ~standard:
      (Action_builder.map
         ~f:(fun { Rocq_flags.rocqdoc_flags; _ } -> rocqdoc_flags)
         (rocq_env ~dir))
;;

let rocqdoc_path ~dir ~stanza_path ~expander ~get =
  match stanza_path with
  | None -> Action_builder.map ~f:get (rocq_env ~dir)
  | Some path -> Action_builder.map ~f:Option.some (Expander.expand_path expander path)
;;

let rocqdoc_flags_and_paths ~sctx ~dir (s : Rocq_stanza.Theory.t) =
  let open Action_builder.O in
  let* expander = Action_builder.of_memo (Super_context.expander sctx ~dir) in
  let path stanza_path get = rocqdoc_path ~dir ~stanza_path ~expander ~get in
  let+ flags = rocqdoc_flags ~dir ~stanza_rocqdoc_flags:s.rocqdoc_flags ~expander
  and+ header = path s.rocqdoc_header (fun t -> t.Rocq_flags.rocqdoc_header)
  and+ footer = path s.rocqdoc_footer (fun t -> t.Rocq_flags.rocqdoc_footer) in
  flags, header, footer
;;

let theory_rocqc_flag lib =
  match Rocq_lib.package_name lib with
  | Some package -> Command.Args.S [ A "-package"; A (Lib_name.to_string package) ]
  | None ->
    let name = Rocq_lib_name.wrapper (Rocq_lib.name lib) in
    let dir = Rocq_lib.obj_root lib in
    let binding_flag = if Rocq_lib.implicit lib then "-R" else "-Q" in
    Command.Args.S [ A binding_flag; Path dir; A name ]
;;

let theories_flags ~theories_deps =
  Resolve.Memo.args
    (let open Resolve.Memo.O in
     let+ libs = theories_deps in
     Command.Args.S (List.map ~f:theory_rocqc_flag libs))
;;

module Bootstrap : sig
  type t =
    | No_corelib (** The user set no_corelib, or we are compiling Corelib itself. *)
    | Corelib of Rocq_lib.t (** Regular case, where [Corelib] is implicit *)

  val empty : t

  val make
    :  scope:Scope.t
    -> use_corelib:bool
    -> rocq_lang_version:Dune_sexp.Syntax.Version.t
    -> wrapper_name:string
    -> Rocq_module.t
    -> t Resolve.Memo.t

  val flags : t -> 'a Command.Args.t
end = struct
  type t =
    | No_corelib (** The user set no_corelib, or we are compiling Corelib itself. *)
    | Corelib of Rocq_lib.t (** Regular case, where [Corelib] is implicit *)

  (* With no module to inspect, conservatively use the mode for Corelib's Init
     modules. *)
  let empty = No_corelib

  (* Hack to know if a module is a prelude module *)
  let check_init_module bootlib wrapper_name rocq_module =
    String.equal (Rocq_lib_name.wrapper (Rocq_lib.name bootlib)) wrapper_name
    && Option.equal
         String.equal
         (List.hd_opt (Rocq_module.prefix rocq_module))
         (Some "Init")
  ;;

  (* [Bootstrap.t] determines, for a concrete Rocq module, how Corelib is being
     handled. See the main modes above. *)
  let make ~scope ~use_corelib ~rocq_lang_version ~wrapper_name rocq_module =
    let open Resolve.Memo.O in
    let* boot_lib =
      Scope.rocq_libs scope |> Resolve.Memo.lift_memo >>= Rocq_lib.DB.resolve_boot
    in
    if use_corelib
    then (
      match boot_lib with
      | None ->
        if rocq_lang_version >= (0, 15)
        then Resolve.Memo.return (Corelib (Rocq_lib.Package Rocq_lib.Findlib.corelib))
        else
          Resolve.Memo.fail
            (User_message.make
               [ Pp.text
                   "Couldn't find Rocq Corelib, and the theory does not disable \
                    automatic Corelib inclusion with (no_corelib)."
               ])
      | Some (_loc, boot_lib) ->
        let boot_lib =
          if rocq_lang_version >= (0, 15)
          then (
            match boot_lib with
            | Rocq_lib.Dune _ -> boot_lib
            | Rocq_lib.Legacy _ | Rocq_lib.Package _ ->
              Rocq_lib.Package Rocq_lib.Findlib.corelib)
          else boot_lib
        in
        Resolve.Memo.return
        @@
        (* TODO: replace with per_file flags *)
        let init = check_init_module boot_lib wrapper_name rocq_module in
        if init then No_corelib else Corelib boot_lib)
    else Resolve.Memo.return No_corelib
  ;;

  let flags t : _ Command.Args.t =
    match t with
    | Corelib _ -> As [ "-boot" ]
    | No_corelib -> As [ "-noinit"; "-boot" ]
  ;;
end

let package_ocamlpath_flags package_ocamlpath =
  Command.Args.Dyn
    (Action_builder.map package_ocamlpath ~f:(fun paths ->
       Command.Args.S
         (List.concat_map paths ~f:(fun path ->
            [ Command.Args.A "-I"; Command.Args.Path (Path.build path) ]))))
;;

let rocqc_file_flags ~dir ~theories_deps ~wrapper_name ~package_ocamlpath
  : _ Command.Args.t list
  =
  let file_flags : _ Command.Args.t list =
    [ package_ocamlpath_flags package_ocamlpath
    ; theories_flags ~theories_deps
    ; A "-R"
    ; Path (Path.build dir)
    ; A wrapper_name
    ]
  in
  [ S file_flags ]
;;

let native_includes ~dir =
  let* scope = Scope.DB.find_by_dir dir in
  let lib_db = Scope.libs scope in
  (* We want the cmi files *)
  Resolve.Memo.map ~f:(fun lib ->
    let info = Lib.info lib in
    let obj_dir = Obj_dir.public_cmi_ocaml_dir (Lib_info.obj_dir info) in
    Path.Set.singleton obj_dir)
  @@ Util.resolve_first lib_db [ "rocq-runtime.kernel" ]
;;

let directories_of_lib ~sctx lib =
  let name = Rocq_lib.name lib in
  match lib with
  | Rocq_lib.Dune lib ->
    let dir = Rocq_lib.Dune.src_root lib in
    let* dir_contents = Dir_contents.get sctx ~dir in
    let+ rocq_sources = Dir_contents.rocq dir_contents in
    Rocq_sources.directories rocq_sources ~name
  | Rocq_lib.Legacy _ | Rocq_lib.Package _ ->
    (* TODO: we could return this if we don't restrict ourselves to
       Path.Build.t here.

       EJGA: We need to understand how this interacts with globally
       installed stuff, that's more tricky than it looks actually!

       This function is used in order to determine the -nI flags that
       Rocq native compiler will pass to OCaml so it can find the .cmxs
       files. For things in user-contrib we don't need to pass these
       flags but only because Rocq has a very large hack adding this
       directories on require. *)
    Memo.return []
;;

let setup_native_theory_includes ~sctx ~theories_deps ~theory_dirs =
  Resolve.Memo.bind theories_deps ~f:(fun theories_deps ->
    let+ theory_dirs =
      Memo.map_reduce
        theories_deps
        ~empty:theory_dirs
        ~combine:Path.Build.Set.union
        ~f:(fun lib ->
          let+ theory_dirs = directories_of_lib ~sctx lib in
          Path.Build.Set.of_list theory_dirs)
    in
    Resolve.return theory_dirs)
;;

let rocqc_native_flags ~sctx ~dir ~theories_deps ~theory_dirs ~(mode : Rocq_mode.t) =
  match mode with
  | VoOnly ->
    Command.Args.As
      [ "-w"
      ; "-deprecated-native-compiler-option"
      ; "-w"
      ; "-native-compiler-disabled"
      ; "-native-compiler"
      ; "ondemand"
      ]
  | VosOnly ->
    Command.Args.As
      [ "-vos"
      ; "-w"
      ; "-deprecated-native-compiler-option"
      ; "-w"
      ; "-native-compiler-disabled"
      ; "-native-compiler"
      ; "ondemand"
      ]
  | Native ->
    let args =
      let open Action_builder.O in
      let* native_includes = Resolve.Memo.read @@ native_includes ~dir in
      let+ native_theory_includes =
        Resolve.Memo.read
        @@ setup_native_theory_includes ~sctx ~theories_deps ~theory_dirs
      in
      let include_ dir acc = Command.Args.Path dir :: A "-nI" :: acc in
      let native_include_ml_args = Path.Set.fold native_includes ~init:[] ~f:include_ in
      let native_include_theory_output =
        Path.Build.Set.fold native_theory_includes ~init:[] ~f:(fun dir acc ->
          include_ (Path.build dir) acc)
      in
      (* This dir is relative to the file, by default [.coq-native/] *)
      Command.Args.S
        [ Command.Args.As [ "-w"; "-deprecated-native-compiler-option" ]
        ; As [ "-native-output-dir"; "." ]
        ; As [ "-native-compiler"; "on" ]
        ; S (List.rev native_include_ml_args)
        ; S (List.rev native_include_theory_output)
        ]
    in
    Command.Args.Dyn args
;;

(* closure of all the ML libs a theory depends on *)
let libs_of_theory ~lib_db ~theories_deps plugins : (Lib.t list * _) Resolve.Memo.t =
  let open Resolve.Memo.O in
  let* libs =
    Resolve.Memo.List.map plugins ~f:(fun (loc, name) ->
      let+ lib = Lib.DB.resolve lib_db (loc, name) in
      loc, lib)
  in
  let* theories = theories_deps in
  (* Filter dune theories *)
  let f (t : Rocq_lib.t) =
    match t with
    | Dune t -> Left t
    | Legacy t -> Right (Some t)
    | Package _ -> Right None
  in
  let dune_theories, legacy_theories = List.partition_map ~f theories in
  let legacy_theories = List.filter_opt legacy_theories in
  let* dlibs =
    Resolve.List.concat_map ~f:Rocq_lib.Dune.libraries dune_theories |> Resolve.Memo.lift
  in
  let libs = libs @ dlibs in
  let+ findlib_libs = Lib.closure ~linking:false (List.map ~f:snd libs) ~for_:Ocaml in
  findlib_libs, legacy_theories
;;

let package_ocamlpath_of_buildable
      ~context
      ~lib_db
      ~theories_deps
      (buildable : Rocq_stanza.Buildable.t)
  =
  let open Action_builder.O in
  let* all_libs, _legacy_theories =
    Resolve.Memo.read (libs_of_theory ~lib_db ~theories_deps buildable.plugins)
  in
  let plugin_loc = List.hd_opt buildable.plugins |> Option.map ~f:fst in
  let plugin_packages =
    List.fold_left all_libs ~init:Package.Name.Set.empty ~f:(fun packages lib ->
      match Lib_info.status (Lib.info lib) with
      | Installed _ -> packages
      | Public (_, pkg) -> Package.Name.Set.add packages (Package.name pkg)
      | Installed_private _ | Private _ ->
        let name = Lib.name lib |> Lib_name.to_string in
        User_error.raise
          ?loc:plugin_loc
          [ Pp.textf "Using private library %s as a Rocq plugin is not supported" name ])
  in
  let* theories = Resolve.Memo.read theories_deps in
  let theory_packages =
    List.fold_left theories ~init:Package.Name.Set.empty ~f:(fun packages theory ->
      match Rocq_lib.package_name theory with
      | None -> packages
      | Some name -> Package.Name.Set.add packages (Lib_name.package_name name))
  in
  Install_layout.For_rocq_only.lib_roots context ~theory_packages ~plugin_packages
;;

let dep_theory_file ~dir ~wrapper_name =
  Path.Build.relative dir ("." ^ wrapper_name)
  |> Path.Build.set_extension ~ext:Filename.Extension.theory_d
;;

let rocq_stanza_flags ~sctx ~dir ~stanza_flags ~per_file_flags ~remove_q =
  let+ expander = Super_context.expander sctx ~dir in
  let flags = rocq_flags ~expander ~dir ~stanza_flags ~per_file_flags in
  let flags =
    if remove_q
    then (
      let rec remove_q = function
        | "-q" :: flags -> remove_q flags
        | flag :: flags -> flag :: remove_q flags
        | [] -> []
      in
      Action_builder.map flags ~f:remove_q)
    else flags
  in
  Command.Args.dyn flags
;;

let theory_rocq_args
      ~sctx
      ~dir
      ~wrapper_name
      ~boot_flags
      ~stanza_flags
      ~theories_deps
      ~theory_dirs
      ~package_ocamlpath
  =
  let+ rocq_stanza_flags =
    rocq_stanza_flags ~sctx ~dir ~stanza_flags ~per_file_flags:None ~remove_q:true
  in
  let rocq_native_flags =
    let mode = Rocq_mode.VoOnly in
    rocqc_native_flags ~sctx ~dir ~theories_deps ~theory_dirs ~mode
  in
  let file_flags =
    rocqc_file_flags ~dir ~theories_deps ~wrapper_name ~package_ocamlpath
  in
  [ rocq_stanza_flags; rocq_native_flags; Dyn boot_flags; S file_flags ]
;;

let bootstrap_flags ~scope ~use_corelib ~rocq_lang_version ~wrapper_name modules =
  (match modules with
   | [] -> Resolve.Memo.return Bootstrap.empty
   | m :: _ -> Bootstrap.make ~scope ~use_corelib ~rocq_lang_version ~wrapper_name m)
  |> Resolve.Memo.read
  |> Action_builder.map ~f:Bootstrap.flags
;;

let setup_rocqproject_for_theory_rule
      ~scope
      ~sctx
      ~dir
      ~loc
      ~theories_deps
      ~wrapper_name
      ~use_corelib
      ~rocq_lang_version
      ~package_ocamlpath
      ~stanza_flags
      ~theory_dirs
      rocq_modules
  =
  (* Process rocqdep and generate rules *)
  let boot_flags =
    bootstrap_flags ~scope ~use_corelib ~rocq_lang_version ~wrapper_name rocq_modules
  in
  let* args =
    theory_rocq_args
      ~sctx
      ~dir
      ~wrapper_name
      ~boot_flags
      ~stanza_flags
      ~theories_deps
      ~theory_dirs
      ~package_ocamlpath
  in
  let contents : string With_targets.t =
    let open With_targets.O in
    let dir = Path.build dir in
    let+ args_bld = Command.expand ~dir (Command.Args.S args) >>| Appendable_list.to_list
    and+ args_src =
      let dir = Path.source (Path.drop_build_context_exn dir) in
      Command.expand ~dir (Command.Args.S args) >>| Appendable_list.to_list
    in
    let contents = Buffer.create 73 in
    let rec add_args args_bld args_src =
      match args_bld, args_src with
      | (("-R" | "-Q") as o) :: db :: mb :: args_bld, _ :: ds :: ms :: args_src ->
        Buffer.add_string contents o;
        Buffer.add_char contents ' ';
        Buffer.add_string contents db;
        Buffer.add_char contents ' ';
        Buffer.add_string contents mb;
        Buffer.add_char contents '\n';
        if db <> ds
        then (
          Buffer.add_string contents o;
          Buffer.add_char contents ' ';
          Buffer.add_string contents ds;
          Buffer.add_char contents ' ';
          Buffer.add_string contents ms;
          Buffer.add_char contents '\n');
        add_args args_bld args_src
      | "-I" :: _ :: args_bld, "-I" :: d :: args_src ->
        Buffer.add_string contents "-I ";
        Buffer.add_string contents d;
        Buffer.add_char contents '\n';
        add_args args_bld args_src
      | o :: args_bld, _ :: args_src ->
        Buffer.add_string contents "-arg ";
        Buffer.add_string contents o;
        Buffer.add_char contents '\n';
        add_args args_bld args_src
      | [], [] -> ()
      | _, _ -> assert false
    in
    add_args args_bld args_src;
    Buffer.contents contents
  in
  let mode =
    let open Rule.Promote in
    let lifetime = Lifetime.Until_clean in
    Rule.Mode.Promote { lifetime; into = None; only = None }
  in
  let rocqproject = Path.Build.relative dir "_RocqProject" in
  Super_context.add_rule
    ~mode
    ~loc
    sctx
    ~dir
    (Action_builder.write_file_dyn rocqproject contents.build)
  >>> Rules.Produce.Alias.add_deps
        (Alias.make Alias0.rocqproject ~dir)
        ~loc
        (Action_builder.path (Path.build rocqproject))
;;

let setup_rocqdep_for_theory_rule
      ~sctx
      ~dir
      ~loc
      ~theories_deps
      ~wrapper_name
      ~source_rule
      ~boot_flags
      ~stanza_rocqdep_flags
      ~package_ocamlpath
      rocq_modules
  =
  (* rocqdep needs the full source + plugin's mlpack to be present :( *)
  let sources = List.rev_map ~f:Rocq_module.source rocq_modules in
  let file_flags =
    [ Command.Args.S
        (rocqc_file_flags ~dir ~theories_deps ~wrapper_name ~package_ocamlpath)
    ; As [ "-dyndep"; "opt"; "-vos" ]
    ; Deps sources
    ]
  in
  let extra_rocqdep_flags =
    (* Standard flags for rocqdep *)
    let open Action_builder.O in
    let* expander = Action_builder.of_memo @@ Super_context.expander sctx ~dir in
    rocqdep_flags ~dir ~stanza_rocqdep_flags ~expander
  in
  let rocqdep_flags =
    Command.Args.A "dep"
    :: Command.Args.Dyn boot_flags
    :: Command.Args.dyn extra_rocqdep_flags
    :: file_flags
  in
  let stdout_to = dep_theory_file ~dir ~wrapper_name in
  let* rocq = rocq ~loc ~sctx ~dir in
  let rocq, actual_rocq = rocq_command ~dir rocq in
  (* Rocqdep has to be called in the stanza's directory *)
  Super_context.add_rule
    ~loc
    sctx
    ~dir
    (let open Action_builder.With_targets.O in
     Action_builder.(with_no_targets (goal source_rule))
     >>> Command.run_dyn_prog
           ~dir:(Path.build dir)
           ~stdout_to
           rocq
           (actual_rocq :: rocqdep_flags))
;;

module Dep_map = Stdune.Map.Make (Path)

let rocqdep_invalid phase line =
  Code_error.raise
    "coqdep returned invalid output"
    [ "phase", Dyn.string phase; "line", Dyn.string line ]
;;

(* Handle the case where the path contains ":" and rocqdep escapes this
   as "\:" causing Dune to misinterpret the path. We revert
   the escaping, which allows dune to work on Windows.

   Note that rocqdep escapes a few more things, including spaces, $, #,
   [], ?, %, homedir... How to handle that seems tricky.
*)
let escaped_colon = Re.compile (Re.str "\\:")
let unescape_rocqdep string = Re.replace_string escaped_colon ~by:":" string

let parse_line ~dir line =
  match String.lsplit2 line ~on:':' with
  | None -> rocqdep_invalid "split" line
  | Some (basename, deps) ->
    (* This should always have a file, but let's handle the error
       properly *)
    let target =
      match String.extract_blank_separated_words basename with
      | [] -> rocqdep_invalid "target" line
      | vo :: _ -> vo
    in
    (* let depname, ext = Filename.split_extension ff in *)
    let target = Path.relative (Path.build dir) target in
    (* EJGA: XXX using `String.extract_blank_separated_words` works
       for OCaml, but not for Rocq as we don't use `-modules` *)
    let deps = unescape_rocqdep deps |> String.extract_blank_separated_words in
    (* Add prelude deps for when Corelib is in scope and we are not actually
       compiling the prelude *)
    let deps = List.map ~f:(Path.relative (Path.build dir)) deps in
    target, deps
;;

let get_dep_map ~dir ~wrapper_name : Path.t list Dep_map.t Action_builder.t =
  let file = dep_theory_file ~dir ~wrapper_name in
  let open Action_builder.O in
  let f = parse_line ~dir in
  Action_builder.lines_of (Path.build file)
  >>| fun lines ->
  List.map ~f lines
  |> Dep_map.of_list
  |> function
  | Ok map -> map
  | Error (k, r1, r2) ->
    Code_error.raise
      "get_dep_map: duplicate keys"
      [ "lines", Dyn.list Dyn.string lines
      ; "key", Path.to_dyn k
      ; "entry 1", Dyn.list Path.to_dyn r1
      ; "entry 2", Dyn.list Path.to_dyn r2
      ]
;;

(* EJGA: Would be nice to have a functor in [Stdune.Tuple] to do this *)
module DWInput : Memo.Input with type t = Path.Build.t * string = struct
  type t = Path.Build.t * string

  let hash = Tuple.T2.hash Path.Build.hash String.hash
  let equal = Tuple.T2.equal Path.Build.equal String.equal
  let to_dyn = Tuple.T2.to_dyn Path.Build.to_dyn String.to_dyn
end

(* EJGA: with this code, we have a combined memo node that will be
   re-executed iff [dir], [wrapper_name], or the deps of the original
   action builder (the [.v.d] file from [dep_theory_file ~dir
   ~wrapper_name]) change *)
let memo_get_dep_map =
  Action_builder.create_memo
    "rocq_dep_map"
    ~input:(module DWInput)
    (fun (dir, wrapper_name) -> get_dep_map ~dir ~wrapper_name)
;;

let deps_of ~dir ~boot_type ~wrapper_name ~mode rocq_module =
  let open Action_builder.O in
  let vo_target =
    let ext =
      match mode with
      | Rocq_mode.VosOnly -> Filename.Extension.vos
      | _ -> Filename.Extension.vo
    in
    Path.set_extension ~ext (Rocq_module.source rocq_module)
  in
  let* dep_map = Action_builder.exec_memo memo_get_dep_map (dir, wrapper_name) in
  let* boot_type = Resolve.Memo.read boot_type in
  match Dep_map.find dep_map vo_target with
  | None ->
    Code_error.raise
      "Dep_map.find failed for"
      [ "rocq_module", Rocq_module.to_dyn rocq_module
      ; "dep_map", Dep_map.to_dyn (Dyn.list Path.to_dyn) dep_map
      ]
  | Some deps ->
    (* Inject prelude deps *)
    let deps =
      let prelude = "Init/Prelude.vo" in
      match boot_type with
      | Bootstrap.No_corelib -> deps
      | Bootstrap.Corelib (Rocq_lib.Package _) -> deps
      | Bootstrap.Corelib lib -> Path.relative (Rocq_lib.obj_root lib) prelude :: deps
    in
    Action_builder.paths deps
;;

let generic_rocq_args
      ~sctx
      ~dir
      ~wrapper_name
      ~boot_flags
      ~per_file_flags
      ~mode
      ~rocq_prog
      ~stanza_flags
      ~theories_deps
      ~theory_dirs
      ~package_ocamlpath
  =
  let+ rocq_stanza_flags =
    rocq_stanza_flags
      ~sctx
      ~dir
      ~stanza_flags
      ~per_file_flags
      ~remove_q:
        (match rocq_prog with
         | `Rocqtop -> true
         | `Rocqc -> false)
  in
  let rocq_native_flags =
    let mode =
      (* Tweak the modes for rocqtop since it has no "-vos" option *)
      match mode, rocq_prog with
      | Rocq_mode.VosOnly, `Rocqtop -> Rocq_mode.VoOnly
      | _ -> mode
    in
    rocqc_native_flags ~sctx ~dir ~theories_deps ~theory_dirs ~mode
  in
  let file_flags =
    rocqc_file_flags ~dir ~theories_deps ~wrapper_name ~package_ocamlpath
  in
  [ rocq_stanza_flags; rocq_native_flags; Dyn boot_flags; S file_flags ]
;;

module Per_file = struct
  let match_ map rocq_module =
    let open Option.O in
    let* map = map in
    let rocq_lib_name = Rocq_module.name rocq_module in
    Rocq_module.Name.Map.find map rocq_lib_name
  ;;
end

let setup_output_diff_rule ~loc ~dir ~sctx ~rocq_lang_version ~rocq_sources rocq_module =
  match Rocq_sources.expected_file ~rocq_lang_version rocq_sources rocq_module with
  | None -> Memo.return ()
  | Some expected ->
    let output = Rocq_module.output_file ~obj_dir:dir rocq_module in
    let diff =
      { Action_types.Diff.file1 = Path.build expected
      ; file2 = output
      ; optional = false
      ; mode = Text
      ; directory_diffs = true
      }
    in
    let alias_dir = Path.Build.parent_exn expected in
    let basename = Path.Build.basename expected |> Filename.remove_extension in
    let alias_name = Alias.Name.of_string (Filename.to_string basename ^ ".diff") in
    let alias = Alias.make ~dir:alias_dir alias_name in
    let runtest_alias = Alias.make ~dir:alias_dir Alias0.runtest in
    Simple_rules.Alias_rules.add
      sctx
      ~loc
      ~aliases:[ alias ]
      (let open Action_builder.O in
       let+ () = Action_builder.paths [ diff.file1; Path.build diff.file2 ] in
       Action.Full.make (Action.Diff diff))
    >>> Rules.Produce.Alias.add_deps
          runtest_alias
          ~loc
          (Action_builder.dep (Dep.alias alias))
;;

let setup_rocqc_rule
      ~scope
      ~loc
      ~dir
      ~sctx
      ~rocqc_dir
      ~file_targets
      ~stanza_flags
      ~rocq_lang_version
      ~modules_flags
      ~timing
      ~profiling
      ~theories_deps
      ~mode
      ~wrapper_name
      ~use_corelib
      ~theory_dirs
      ~rocq_sources
      ~package_ocamlpath
      rocq_module
  =
  (* Process rocqdep and generate rules *)
  let boot_type =
    Bootstrap.make ~scope ~use_corelib ~rocq_lang_version ~wrapper_name rocq_module
  in
  let boot_flags = Resolve.Memo.read boot_type |> Action_builder.map ~f:Bootstrap.flags in
  (* TODO: merge with boot_type *)
  let per_file_flags = Per_file.match_ modules_flags rocq_module in
  let* rocq = rocq ~loc ~dir ~sctx in
  let rocq, actual_rocq = rocq_command ~dir rocq in
  let* expander = Super_context.expander sctx ~dir in
  let obj_files =
    Rocq_module.obj_files
      ~wrapper_name
      ~mode
      ~obj_files_mode:Rocq_module.Build
      ~obj_dir:dir
      rocq_module
    |> List.map ~f:fst
  in
  let output_file =
    Option.map
      (Rocq_sources.expected_file ~rocq_lang_version rocq_sources rocq_module)
      ~f:(fun _ -> Rocq_module.output_file ~obj_dir:dir rocq_module)
  in
  let targets =
    let targets = Option.to_list output_file @ obj_files in
    Command.Args.Hidden_targets targets
  in
  let enabled stanza get =
    match stanza with
    | Some condition -> Expander.eval_blang expander condition
    | None ->
      Env_stanza_db.value ~default:Blang.false_ ~dir ~f:(fun (config : Dune_env.config) ->
        Memo.return (get config.rocq))
      >>= Expander.eval_blang expander
  in
  let* timing_args =
    let+ timing = enabled timing Rocq_env.timing
    and+ profiling = enabled profiling Rocq_env.profiling in
    Command.Args.S
      [ (if timing
         then
           S [ A "-time-file"; Target (Rocq_module.timing_file rocq_module ~obj_dir:dir) ]
         else Command.Args.empty)
      ; (if profiling
         then
           S
             [ A "-profile"
             ; Target (Rocq_module.profile_file rocq_module ~obj_dir:dir ~mode)
             ]
         else Command.Args.empty)
      ]
  in
  let* args =
    generic_rocq_args
      ~sctx
      ~dir
      ~wrapper_name
      ~boot_flags
      ~per_file_flags
      ~stanza_flags
      ~theories_deps
      ~theory_dirs
      ~mode
      ~rocq_prog:`Rocqc
      ~package_ocamlpath
  in
  let deps_of = deps_of ~dir ~boot_type ~wrapper_name ~mode rocq_module in
  let cflag = Command.Args.A "compile" in
  let open Action_builder.With_targets.O in
  Super_context.add_rule
    ~loc
    ~dir
    sctx
    (Action_builder.with_no_targets deps_of
     (* The way we handle the transitive dependencies of .vo files is not safe for
        sandboxing *)
     >>> Action_builder.With_targets.add ~file_targets
         @@ Command.run_dyn_prog
              ~dir:(Path.build rocqc_dir)
              ?stdout_to:output_file
              ~sandbox:Sandbox_config.no_sandboxing
              rocq
              [ actual_rocq
              ; cflag
              ; targets
              ; S args
              ; timing_args
              ; Dep (Rocq_module.source rocq_module)
              ])
;;

let rocq_modules_of_theory ~sctx lib =
  Action_builder.of_memo
  @@
  let name = Rocq_lib.name lib in
  match lib with
  | Rocq_lib.Legacy lib -> Memo.return @@ Rocq_lib.Legacy.vo lib
  | Rocq_lib.Package _ -> Memo.return []
  | Rocq_lib.Dune lib ->
    let dir = Rocq_lib.Dune.src_root lib in
    let* dir_contents = Dir_contents.get sctx ~dir in
    let+ rocq_sources = Dir_contents.rocq dir_contents in
    Rocq_sources.library rocq_sources ~name |> List.rev_map ~f:Rocq_module.source
;;

let source_rule ~sctx theories =
  (* sources for depending libraries rocqdep requires all the files to be in the
     tree to produce correct dependencies, including those of dependencies *)
  Action_builder.dyn_paths_unit
    (let open Action_builder.O in
     let+ l = Action_builder.List.map theories ~f:(rocq_modules_of_theory ~sctx) in
     List.concat l)
;;

let setup_rocqdoc_rules ~sctx ~dir ~theories_deps (s : Rocq_stanza.Theory.t) rocq_modules =
  let loc, name = s.buildable.loc, snd s.name in
  let rule =
    let file_flags =
      (* BUG: We need to pass --rocqlib depending on the boot_type otherwise
         rocqdoc will not work. *)
      [ theories_flags ~theories_deps
      ; A "-R"
      ; Path (Path.build dir)
      ; A (Rocq_lib_name.wrapper (snd s.name))
      ]
    in
    fun mode ->
      let* () =
        let* rocq = rocq ~loc ~sctx ~dir in
        let rocq, actual_rocq = rocq_command ~dir rocq in
        (let doc_dir = Rocq_doc.rocqdoc_directory ~mode ~obj_dir:dir ~name in
         let file_flags =
           let globs =
             let open Action_builder.O in
             let* theories_deps = Resolve.Memo.read theories_deps in
             Action_builder.of_memo
             @@
             let open Memo.O in
             let+ deps =
               Memo.map_reduce
                 theories_deps
                 ~empty:Dep.Set.empty
                 ~combine:Dep.Set.union
                 ~f:(fun theory ->
                   let+ theory_dirs = directories_of_lib ~sctx theory in
                   Dep.Set.of_list_map theory_dirs ~f:(fun dir ->
                     (* TODO *)
                     Glob.of_string_exn Loc.none "*.glob"
                     |> File_selector.of_glob ~dir:(Path.build dir)
                     |> Dep.file_selector))
             in
             Command.Args.Hidden_deps deps
           in
           let mode_flag =
             match mode with
             | `Html -> "--html"
             | `Latex -> "--latex"
           in
           let rocqdoc = rocqdoc_flags_and_paths ~sctx ~dir s in
           let extra_rocqdoc_flags =
             Action_builder.map rocqdoc ~f:(fun (flags, _, _) -> flags)
           in
           let path_arg flag get =
             Action_builder.map rocqdoc ~f:(fun paths ->
               match get paths with
               | None -> Command.Args.empty
               | Some path -> Command.Args.S [ A flag; Dep path ])
           in
           let header = path_arg "--with-header" (fun (_, header, _) -> header) in
           let footer = path_arg "--with-footer" (fun (_, _, footer) -> footer) in
           let when_html dyn =
             match mode with
             | `Html -> Command.Args.Dyn dyn
             | `Latex -> Command.Args.empty
           in
           [ Command.Args.A "doc"
           ; Command.Args.S file_flags
           ; Command.Args.dyn extra_rocqdoc_flags
           ; when_html header
           ; when_html footer
           ; A mode_flag
           ; A "-d"
           ; Path (Path.build doc_dir)
           ; Deps (List.map ~f:Rocq_module.source rocq_modules)
           ; Dyn globs
           ; Hidden_deps
               (Dep.Set.of_files
                @@ List.map ~f:Path.build
                @@ List.map ~f:(Rocq_module.glob_file ~obj_dir:dir) rocq_modules)
           ]
         in
         Command.run_dyn_prog
           ~sandbox:Sandbox_config.needs_sandboxing
           ~dir:(Path.build dir)
           rocq
           (actual_rocq :: file_flags)
         |> Action_builder.With_targets.map
              ~f:
                (Action.Full.map ~f:(fun rocqdoc ->
                   Action.Progn [ Action.mkdir doc_dir; rocqdoc ]))
         |> Action_builder.With_targets.add_directories ~directory_targets:[ doc_dir ])
        |> Super_context.add_rule ~loc ~dir sctx
      in
      let alias =
        match mode with
        | `Html -> Alias.make Alias0.doc ~dir
        | `Latex -> Alias.make (Alias.Name.of_string "doc-latex") ~dir
      in
      Rocq_doc.rocqdoc_directory ~mode ~obj_dir:dir ~name
      |> Path.build
      |> Action_builder.path
      |> Rules.Produce.Alias.add_deps alias ~loc
  in
  rule `Html >>> rule `Latex
;;

(* Common context for a theory, deps and rules *)
let theory_context ~context ~scope (s : Rocq_stanza.Theory.t) =
  let buildable = s.buildable in
  let theory =
    let* rocq_lib_db = Scope.rocq_libs scope in
    match s.public_name with
    | Some public_name ->
      Rocq_lib.DB.resolve_package
        rocq_lib_db
        (Public_lib.loc public_name, Public_lib.name public_name)
    | None -> Rocq_lib.DB.resolve rocq_lib_db s.name
  in
  let theories_deps =
    Resolve.Memo.bind theory ~f:(fun theory ->
      Resolve.Memo.lift @@ Rocq_lib.theories_closure theory)
  in
  (* ML-level flags for depending libraries *)
  let package_ocamlpath =
    let lib_db = Scope.libs scope in
    package_ocamlpath_of_buildable ~context ~theories_deps ~lib_db buildable
  in
  theory, theories_deps, package_ocamlpath
;;

(* Common context for extraction, almost the same than above *)
let extraction_context ~context ~scope (buildable : Rocq_stanza.Buildable.t) =
  let rocq_lib_db = Scope.rocq_libs scope in
  let theories_deps =
    let* rocq_lib_db = rocq_lib_db in
    Resolve.Memo.List.map buildable.theories ~f:(Rocq_lib.DB.resolve_dep rocq_lib_db)
  in
  (* Extraction requires a boot library so we do this unconditionally
     for now. We must do this because it can happen that
     s.buildable.theories is empty *)
  let boot =
    let open Resolve.Memo.O in
    let* rocq_lib_db = Resolve.Memo.lift_memo rocq_lib_db in
    let* boot = Rocq_lib.DB.resolve_boot rocq_lib_db in
    if buildable.rocq_lang_version >= (0, 15)
    then (
      match boot with
      | Some (_, Rocq_lib.Dune _) -> Resolve.Memo.return boot
      | None | Some (_, (Rocq_lib.Legacy _ | Rocq_lib.Package _)) ->
        Resolve.Memo.return (Some (Loc.none, Rocq_lib.Package Rocq_lib.Findlib.corelib)))
    else Resolve.Memo.return boot
  in
  let theories_deps =
    let open Resolve.Memo.O in
    let+ boot = boot
    and+ theories_deps = theories_deps in
    match boot with
    | None -> theories_deps
    | Some (_, boot) -> boot :: theories_deps
  in
  let package_ocamlpath =
    let lib_db = Scope.libs scope in
    package_ocamlpath_of_buildable ~context ~theories_deps ~lib_db buildable
  in
  theories_deps, package_ocamlpath
;;

let setup_theory_rules ~sctx ~dir ~dir_contents (s : Rocq_stanza.Theory.t) =
  let* scope = Scope.DB.find_by_dir dir in
  let rocq_lang_version = s.buildable.rocq_lang_version in
  let theory, theories_deps, package_ocamlpath =
    let context = Super_context.context sctx |> Context.name in
    theory_context ~context ~scope s
  in
  let wrapper_name = Rocq_lib_name.wrapper (snd s.name) in
  let use_corelib = s.buildable.use_corelib in
  let name = snd s.name in
  let loc = s.buildable.loc in
  let stanza_flags = s.buildable.flags in
  let modules_flags = Option.map s.modules_flags ~f:Rocq_module.Name.Map.of_list_exn in
  let* rocq_dir_contents = Dir_contents.rocq dir_contents in
  let theory_dirs =
    Rocq_sources.directories rocq_dir_contents ~name |> Path.Build.Set.of_list
  in
  let rocq_modules = Rocq_sources.library rocq_dir_contents ~name in
  let source_rule =
    let theories =
      let open Resolve.Memo.O in
      let+ theory = theory
      and+ theories = theories_deps in
      theory :: theories
    in
    let open Action_builder.O in
    let* theories = Resolve.Memo.read theories in
    source_rule ~sctx theories
  in
  let rocqc_dir = Super_context.context sctx |> Context.build_dir in
  let* mode = select_native_mode ~sctx ~dir s.buildable in
  (* First we setup the rule calling rocqdep *)
  let boot_flags =
    bootstrap_flags ~scope ~use_corelib ~rocq_lang_version ~wrapper_name rocq_modules
  in
  (if not (snd s.generate_project_file)
   then Memo.return ()
   else
     setup_rocqproject_for_theory_rule
       ~scope
       ~sctx
       ~dir
       ~loc
       ~theories_deps
       ~wrapper_name
       ~use_corelib
       ~rocq_lang_version
       ~package_ocamlpath
       ~stanza_flags
       ~theory_dirs
       rocq_modules)
  >>> setup_rocqdep_for_theory_rule
        ~sctx
        ~dir
        ~loc
        ~theories_deps
        ~wrapper_name
        ~source_rule
        ~boot_flags
        ~stanza_rocqdep_flags:s.rocqdep_flags
        ~package_ocamlpath
        rocq_modules
  >>> Memo.parallel_iter rocq_modules ~f:(fun rocq_module ->
    setup_rocqc_rule
      ~scope
      ~loc
      ~dir
      ~sctx
      ~file_targets:[]
      ~stanza_flags
      ~rocq_lang_version
      ~modules_flags
      ~timing:s.timing
      ~profiling:s.profiling
      ~rocqc_dir
      ~theories_deps
      ~mode
      ~wrapper_name
      ~use_corelib
      ~theory_dirs
      ~rocq_sources:rocq_dir_contents
      ~package_ocamlpath
      rocq_module
    >>> setup_output_diff_rule
          ~loc
          ~dir
          ~sctx
          ~rocq_lang_version
          ~rocq_sources:rocq_dir_contents
          rocq_module)
  (* And finally the rocqdoc rules *)
  >>> setup_rocqdoc_rules ~sctx ~dir ~theories_deps s rocq_modules
;;

let rocqtop_args_theory ~sctx ~dir ~dir_contents (s : Rocq_stanza.Theory.t) rocq_module =
  let* scope = Scope.DB.find_by_dir dir in
  let _theory, theories_deps, package_ocamlpath =
    let context = Super_context.context sctx |> Context.name in
    theory_context ~context ~scope s
  in
  let wrapper_name = Rocq_lib_name.wrapper (snd s.name) in
  let* mode = select_native_mode ~sctx ~dir s.buildable in
  let name = snd s.name in
  let use_corelib = s.buildable.use_corelib in
  let boot_type =
    Bootstrap.make
      ~scope
      ~use_corelib
      ~rocq_lang_version:s.buildable.rocq_lang_version
      ~wrapper_name
      rocq_module
  in
  let* rocq_dir_contents = Dir_contents.rocq dir_contents in
  let theory_dirs =
    Rocq_sources.directories rocq_dir_contents ~name |> Path.Build.Set.of_list
  in
  let boot_flags = Resolve.Memo.read boot_type |> Action_builder.map ~f:Bootstrap.flags in
  let stanza_flags = s.buildable.flags in
  let per_file_flags = None in
  generic_rocq_args
    ~sctx
    ~dir
    ~wrapper_name
    ~boot_flags
    ~per_file_flags
    ~mode
    ~rocq_prog:`Rocqtop
    ~stanza_flags
    ~theories_deps
    ~theory_dirs
    ~package_ocamlpath
;;

(******************************************************************************)
(* Install rules *)
(******************************************************************************)

let install_rules ~sctx ~dir s =
  match s with
  | { Rocq_stanza.Theory.package = None; _ } -> Memo.return []
  | { Rocq_stanza.Theory.package = Some _package; buildable; _ } ->
    let loc = s.buildable.loc in
    let* mode = select_native_mode ~sctx ~dir buildable in
    let* scope = Scope.DB.find_by_dir dir in
    (* We force the rocq scope for this DB as to fail early in case of
       some library conflicts that would also generate conflicting
       install rules. This is needed as now install rules less lazy
       than the theory rules. *)
    let _ = Scope.rocq_libs scope in
    let* dir_contents = Dir_contents.get sctx ~dir in
    let name = snd s.name in
    (* This must match the wrapper prefix for now to remain compatible *)
    let dst_suffix = Rocq_lib_name.dir name in
    let legacy_dst_dir =
      if s.boot
      then (* We drop the "Corelib" prefix (!) *)
        Path.Local.of_string "coq/theories"
      else (
        let rocq_root = Path.Local.of_string "coq/user-contrib" in
        Path.Local.relative rocq_root dst_suffix)
    in
    let findlib_dst_dir public_name =
      let base =
        match Public_lib.sub_dir public_name with
        | None -> Path.Local.root
        | Some sub_dir -> Path.Local.of_string sub_dir
      in
      Path.Local.relative base "rocq.d"
    in
    let layouts =
      match s.public_name with
      | None -> [ Section.Lib_root, legacy_dst_dir ]
      | Some public_name ->
        let layouts = [ Section.Lib, findlib_dst_dir public_name ] in
        if s.legacy_install
        then (Section.Lib_root, legacy_dst_dir) :: layouts
        else layouts
    in
    let wrapper_name = Rocq_lib_name.wrapper name in
    let to_path f = Path.reach ~from:(Path.build dir) (Path.build f) in
    let make_entry ~section ~dst_dir (orig_file : Path.Build.t) (dst_file : string) =
      let dst = Path.Local.to_string @@ Path.Local.relative dst_dir dst_file in
      let entry =
        Install.Entry.Unexpanded.make
          section
          ~dst
          orig_file
          ~kind:Install.Entry.Unexpanded.File
      in
      Install.Entry.Sourced.Unexpanded.create ~loc entry
    in
    let+ rocq_sources = Dir_contents.rocq dir_contents in
    let modules = Rocq_sources.library rocq_sources ~name in
    List.concat_map layouts ~f:(fun (section, dst_dir) ->
      modules
      |> List.concat_map ~f:(fun (vfile : Rocq_module.t) ->
        let make_entry = make_entry ~section ~dst_dir in
        let obj_files =
          Rocq_module.obj_files
            ~wrapper_name
            ~mode
            ~obj_dir:dir
            ~obj_files_mode:Rocq_module.Install
            vfile
          |> List.map ~f:(fun ((vo_file : Path.Build.t), (install_vo_file : string)) ->
            make_entry vo_file install_vo_file)
        in
        let vfile = Rocq_module.source vfile |> Path.as_in_build_dir_exn in
        let vfile_dst = to_path vfile in
        make_entry vfile vfile_dst :: obj_files))
;;

let setup_rocqpp_rules ~sctx ~dir ({ loc; modules } : Rocq_stanza.Rocqpp.t) =
  let* rocq = rocq ~loc ~sctx ~dir
  and* mlg_files = Rocq_sources.mlg_files ~sctx ~dir ~modules in
  let rocq, actual_rocq = rocq_command ~dir rocq in
  let mlg_rule m =
    let source = Path.build m in
    let target = Path.Build.set_extension m ~ext:Filename.Extension.ml in
    let args = [ Command.Args.A "pp-mlg"; Dep source; Hidden_targets [ target ] ] in
    let build_dir = Super_context.context sctx |> Context.build_dir in
    Command.run_dyn_prog ~dir:(Path.build build_dir) rocq (actual_rocq :: args)
  in
  List.rev_map ~f:mlg_rule mlg_files |> Super_context.add_rules ~loc ~dir sctx
;;

let extraction_wrapper_name (s : Rocq_stanza.Extraction.t) : string =
  "Dune_Extraction_" ^ Rocq_module.Name.to_string (snd s.prelude)
;;

let setup_extraction_rules ~sctx ~dir ~dir_contents (s : Rocq_stanza.Extraction.t) =
  let wrapper_name = extraction_wrapper_name s in
  let* rocq_sources = Dir_contents.rocq dir_contents in
  let rocq_module = Rocq_sources.extract rocq_sources s in
  let file_targets =
    Rocq_stanza.Extraction.target_fnames s |> List.map ~f:(Path.Build.relative dir)
  in
  let loc = s.buildable.loc in
  let use_corelib = s.buildable.use_corelib in
  let rocq_lang_version = s.buildable.rocq_lang_version in
  let* scope = Scope.DB.find_by_dir dir in
  let theories_deps, package_ocamlpath =
    let context = Super_context.context sctx |> Context.name in
    extraction_context ~context ~scope s.buildable
  in
  let source_rule =
    let open Action_builder.O in
    let* theories_deps = Resolve.Memo.read theories_deps in
    source_rule ~sctx theories_deps
    >>> Action_builder.path (Rocq_module.source rocq_module)
  in
  let* mode = select_native_mode ~sctx ~dir s.buildable in
  let boot_flags =
    bootstrap_flags ~scope ~use_corelib ~rocq_lang_version ~wrapper_name [ rocq_module ]
  in
  let modules_flags = None in
  setup_rocqdep_for_theory_rule
    ~sctx
    ~dir
    ~loc
    ~theories_deps
    ~wrapper_name
    ~source_rule
    ~boot_flags
    ~stanza_rocqdep_flags:Ordered_set_lang.Unexpanded.standard
    ~package_ocamlpath
    [ rocq_module ]
  >>> setup_rocqc_rule
        ~scope
        ~file_targets
        ~stanza_flags:s.buildable.flags
        ~rocq_lang_version
        ~modules_flags
        ~timing:None
        ~profiling:None
        ~sctx
        ~loc
        ~rocqc_dir:dir
        ~package_ocamlpath
        ~dir
        ~theories_deps
        ~mode
        ~wrapper_name
        ~use_corelib:s.buildable.use_corelib
        ~theory_dirs:Path.Build.Set.empty
        ~rocq_sources
        rocq_module
  >>> setup_output_diff_rule ~loc ~dir ~sctx ~rocq_lang_version ~rocq_sources rocq_module
;;

let rocqtop_args_extraction ~sctx ~dir (s : Rocq_stanza.Extraction.t) rocq_module =
  let use_corelib = s.buildable.use_corelib in
  let* scope = Scope.DB.find_by_dir dir in
  let theories_deps, package_ocamlpath =
    let context = Super_context.context sctx |> Context.name in
    extraction_context ~context ~scope s.buildable
  in
  let wrapper_name = extraction_wrapper_name s in
  let boot_type =
    Bootstrap.make
      ~scope
      ~use_corelib
      ~rocq_lang_version:s.buildable.rocq_lang_version
      ~wrapper_name
      rocq_module
  in
  let boot_flags = Resolve.Memo.read boot_type |> Action_builder.map ~f:Bootstrap.flags in
  let per_file_flags = None in
  let* mode = select_native_mode ~sctx ~dir s.buildable in
  generic_rocq_args
    ~sctx
    ~dir
    ~wrapper_name
    ~boot_flags
    ~per_file_flags
    ~mode
    ~rocq_prog:`Rocqtop
    ~stanza_flags:s.buildable.flags
    ~theories_deps
    ~theory_dirs:Path.Build.Set.empty
    ~package_ocamlpath
;;

(* Version for export *)
let deps_of ~dir ~use_corelib ~rocq_lang_version ~wrapper_name ~mode rocq_module =
  let boot_type =
    let open Memo.O in
    let* scope = Scope.DB.find_by_dir dir in
    Bootstrap.make ~scope ~use_corelib ~rocq_lang_version ~wrapper_name rocq_module
  in
  deps_of ~dir ~boot_type ~wrapper_name ~mode rocq_module
;;
