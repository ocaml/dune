module Toggle0 = Toggle
open Import
module Toggle = Toggle0
module Versioned_file = Dune_sexp.Versioned_file
module Execution_parameters = Dune_engine.Execution_parameters
module Compound_user_error = Dune_rpc.Private.Compound_user_error

module Implicit_transitive_deps = struct
  type t =
    | Enabled
    | Disabled
    | Disabled_with_hidden_includes

  let to_bool = function
    | Enabled -> true
    | Disabled | Disabled_with_hidden_includes -> false
  ;;

  module Stanza = struct
    type mode = t

    type t =
      | Enabled
      | Disabled
      | Disabled_if_hidden_includes_supported

    let default ~lang:_ = Enabled

    let repr =
      Repr.variant
        "implicit-transitive-deps-stanza"
        [ Repr.case0 "Enabled" ~test:(function
            | Enabled -> true
            | Disabled | Disabled_if_hidden_includes_supported -> false)
        ; Repr.case0 "Disabled" ~test:(function
            | Disabled -> true
            | Enabled | Disabled_if_hidden_includes_supported -> false)
        ; Repr.case0 "Disabled_if_hidden_includes_supported" ~test:(function
            | Disabled_if_hidden_includes_supported -> true
            | Enabled | Disabled -> false)
        ]
    ;;

    include Repr.Poly (struct
        type nonrec t = t

        let repr = repr
      end)

    let to_dyn = Repr.to_dyn repr

    let encode = function
      | Enabled -> Encoder.bool true
      | Disabled -> Encoder.bool false
      | Disabled_if_hidden_includes_supported ->
        Encoder.string "false-if-hidden-includes-supported"
    ;;

    let decode =
      let open Decoder in
      let check ver = Syntax.since Stanza.syntax ver in
      enum'
        [ "true", check (1, 7) >>> return Enabled
        ; "false", check (1, 7) >>> return Disabled
        ; ( "false-if-hidden-includes-supported"
          , check (3, 20) >>> return Disabled_if_hidden_includes_supported )
        ]
    ;;

    let mode t ~ocaml_version ~dune_version : mode =
      match t with
      | Enabled -> Enabled
      | Disabled ->
        if Ocaml.Version.supports_hidden_includes ocaml_version && dune_version >= (3, 17)
        then Disabled_with_hidden_includes
        else Disabled
      | Disabled_if_hidden_includes_supported ->
        if Ocaml.Version.supports_hidden_includes ocaml_version
        then Disabled_with_hidden_includes
        else Enabled
    ;;
  end
end

module Id = Id.Make ()

type t =
  { id : Id.t
  ; name : Dune_project_name.t
  ; root : Path.Local.t (* In context, see the interface. *)
  ; version : Package_version.t option
  ; dune_version : Syntax.Version.t
  ; info : Package_info.t
  ; packages : Package.t Package.Name.Map.t
  ; exclusive_dir_packages :
      (Package_id.t * Path.t) Path.Local.Map.t (* Keys in context. *)
  ; display_root : Path.t (* Where [root] is, for messages. *)
  ; stanza_parser : Stanza.t list Decoder.t
  ; project_file : Path.Local.t option (* In context. *)
  ; extension_args : Univ_map.t
  ; parsing_context : Univ_map.t
  ; implicit_transitive_deps : Implicit_transitive_deps.Stanza.t
  ; wrapped_executables : bool
  ; map_workspace_root : bool
  ; executables_implicit_empty_intf : bool
  ; accept_alternative_dune_file_name : bool
  ; generate_opam_files : bool
  ; generate_compile_commands : bool
  ; warnings : Warning.Settings.t
  ; use_standard_c_and_cxx_flags : bool option
  ; dialects : Dialect.DB.t
  ; explicit_js_mode : bool
  ; format_config : Format_config.t option
  ; format_generated_corrections : bool
  ; subst_config : (Loc.t * Subst_config.t) option
  ; strict_package_deps : bool
  ; allow_approximate_merlin : Loc.t option
  ; pins : Pin_stanza.Project.t
  ; cram : bool
  ; gitignore : bool
  ; expand_aliases_in_sandbox : bool
  ; opam_file_location : [ `Relative_to_project | `Inside_opam_directory ]
  }

let key = Univ_map.Key.create ~name:"dune-project" Dyn.opaque
let get () = Decoder.get key

let get_exn () =
  get ()
  |> Decoder.map ~f:(function
    | Some t -> t
    | None -> Code_error.raise "Current project is unset" [])
;;

let equal : t -> t -> bool = ( == )
let hash t = Id.hash t.id
let including_hidden_packages t = t.packages
let name t = t.name
let version t = t.version
let root t = t.root

let dir_in_context dir =
  match Path.Build.split_first_component dir with
  | Some (_, dir) -> dir
  | None ->
    Code_error.raise "directory outside a build context" [ "dir", Path.Build.to_dyn dir ]
;;

let is_root t ~dir = Path.Local.equal t.root (dir_in_context dir)

let stanza_parser t ~dir =
  let mask = Package_mask.package_env ~dir ~packages:t.exclusive_dir_packages in
  let parser = Decoder.set key t t.stanza_parser in
  Decoder.set Package_mask.key mask parser
;;

let exclusive_package t ~dir =
  match Package_mask.package_env ~dir ~packages:t.exclusive_dir_packages with
  | Inside_package p -> Some p
  | Forbidden_packages _ -> None
;;

let file t = t.project_file

let implicit_transitive_deps t ocaml_version =
  Implicit_transitive_deps.Stanza.mode
    t.implicit_transitive_deps
    ~ocaml_version
    ~dune_version:t.dune_version
;;

let generate_opam_files t = t.generate_opam_files
let generate_compile_commands t = t.generate_compile_commands
let warnings t = t.warnings

let set_generate_opam_files generate_opam_files t =
  { t with id = Id.gen (); generate_opam_files }
;;

let use_standard_c_and_cxx_flags t = t.use_standard_c_and_cxx_flags
let dialects t = t.dialects
let explicit_js_mode t = t.explicit_js_mode
let format_generated_corrections t = t.format_generated_corrections
let dune_version t = t.dune_version

let to_dyn
      { id = _
      ; name
      ; root
      ; version
      ; dune_version
      ; info
      ; project_file
      ; parsing_context = _
      ; extension_args = _
      ; stanza_parser = _
      ; packages
      ; implicit_transitive_deps
      ; wrapped_executables
      ; map_workspace_root
      ; executables_implicit_empty_intf
      ; accept_alternative_dune_file_name
      ; generate_opam_files
      ; generate_compile_commands
      ; warnings
      ; use_standard_c_and_cxx_flags
      ; dialects
      ; explicit_js_mode
      ; format_config
      ; format_generated_corrections
      ; subst_config
      ; strict_package_deps
      ; allow_approximate_merlin
      ; pins
      ; cram
      ; gitignore
      ; expand_aliases_in_sandbox
      ; opam_file_location
      ; exclusive_dir_packages = _
      ; display_root = _
      }
  =
  let open Dyn in
  record
    [ "name", Dune_project_name.to_dyn name
    ; "root", Path.Local.to_dyn root
    ; "version", (option Package_version.to_dyn) version
    ; "dune_version", Syntax.Version.to_dyn dune_version
    ; "info", Package_info.to_dyn info
    ; "project_file", Dyn.option Path.Local.to_dyn project_file
    ; ( "packages"
      , (list (pair Package.Name.to_dyn Package.to_dyn))
          (Package.Name.Map.to_list packages) )
    ; ( "implicit_transitive_deps"
      , Implicit_transitive_deps.Stanza.to_dyn implicit_transitive_deps )
    ; "wrapped_executables", bool wrapped_executables
    ; "map_workspace_root", bool map_workspace_root
    ; "executables_implicit_empty_intf", bool executables_implicit_empty_intf
    ; "accept_alternative_dune_file_name", bool accept_alternative_dune_file_name
    ; "generate_opam_files", bool generate_opam_files
    ; "generate_compile_commands", bool generate_compile_commands
    ; "warnings", Warning.Settings.to_dyn warnings
    ; "use_standard_c_and_cxx_flags", option bool use_standard_c_and_cxx_flags
    ; "dialects", Dialect.DB.to_dyn dialects
    ; "explicit_js_mode", bool explicit_js_mode
    ; "format_config", option Format_config.to_dyn format_config
    ; "format_generated_corrections", bool format_generated_corrections
    ; "subst_config", option Toggle.to_dyn (Option.map ~f:snd subst_config)
    ; "strict_package_deps", bool strict_package_deps
    ; "pins", Pin_stanza.Project.to_dyn pins
    ; "cram", bool cram
    ; "gitignore", bool gitignore
    ; "allow_approximate_merlin", opaque allow_approximate_merlin
    ; "expand_aliases_in_sandbox", bool expand_aliases_in_sandbox
    ; ( "opam_file_location"
      , match opam_file_location with
        | `Relative_to_project -> variant "Relative_to_project" []
        | `Inside_opam_directory -> variant "Inside_opam_directory" [] )
    ]
;;

let is_extension_set t key = Univ_map.mem t.extension_args key

let find_extension_version t syntax =
  match Univ_map.find t.parsing_context (Syntax.key syntax) with
  | None | Some (Inactive _) -> None
  | Some (Active v) -> Some v
;;

let find_extension_args t key = Univ_map.find t.extension_args key

include Versioned_file.Make (struct
    type t = Stanza.Parser.t list
  end)

let default_dune_language_version =
  ref (Syntax.greatest_supported_version_exn Stanza.syntax)
;;

let get_dune_lang () =
  { (Lang.get_exn Syntax.Name.dune) with version = !default_dune_language_version }
;;

module Extension = struct
  type 'a t = 'a Univ_map.Key.t

  type 'a poly_info =
    { syntax : Syntax.t
    ; stanzas : ('a * Stanza.Parser.t list) Decoder.t
    ; key : 'a t
    }

  type packed_extension = Packed : 'a poly_info -> packed_extension

  type info =
    | Extension of packed_extension
    | Deleted_in of
        { version : Syntax.Version.t
        ; hints : User_message.Style.t Pp.t list
        }

  type instance =
    { extension : packed_extension
    ; version : Syntax.Version.t
    ; loc : Loc.t
    ; parse_args :
        (Univ_map.t * Stanza.Parser.t list) Decoder.t -> Univ_map.t * Stanza.Parser.t list
    }

  (* CR-someday amokhov: convert this mutable table to a memoized function,
     which depends on the contents of dune files that declare extensions. *)
  let extensions = Table.create (module Syntax.Name) 32

  let register syntax stanzas arg_to_dyn =
    let name = Syntax.name syntax in
    if Table.mem extensions name
    then
      Code_error.raise
        "Dune_project.Extension.register: already registered"
        [ "name", Syntax.Name.to_dyn name ];
    let key = Univ_map.Key.create ~name:(Syntax.Name.to_string name) arg_to_dyn in
    let ext = { syntax; stanzas; key } in
    Table.add_exn extensions name (Extension (Packed ext));
    key
  ;;

  let register_deleted ~name ?(hints = []) ~deleted_in () =
    Table.add_exn extensions name (Deleted_in { version = deleted_in; hints })
  ;;

  let register_unit syntax stanzas =
    let unit_stanzas =
      let open Decoder in
      let+ r = stanzas in
      (), r
    in
    register syntax unit_stanzas Unit.to_dyn
  ;;

  let register_simple syntax stanzas =
    let (_ : unit t) = register_unit syntax stanzas in
    ()
  ;;

  let instantiate ~dune_lang_ver ~loc ~parse_args (name_loc, name) (ver_loc, ver) =
    match Table.find extensions name with
    | None ->
      let name = Syntax.Name.to_string name in
      let candidates = Table.keys extensions |> List.map ~f:Syntax.Name.to_string in
      User_error.raise
        ~loc:name_loc
        [ Pp.textf "Unknown extension %S." name ]
        ~hints:(User_message.did_you_mean name ~candidates)
    | Some (Deleted_in { version; hints }) ->
      let name = Syntax.Name.to_string name in
      User_error.raise
        ~loc
        ~hints
        [ Pp.textf
            "Extension %s was deleted in the %s version of the dune language"
            name
            (Syntax.Version.to_string version)
        ]
    | Some (Extension (Packed e)) ->
      Syntax.check_supported ~dune_lang_ver e.syntax (ver_loc, ver);
      { extension = Packed e; version = ver; loc; parse_args }
  ;;

  type automatic =
    | Selected of instance
    | Not_selected of packed_extension

  let automatic ~explicitly_selected : automatic list =
    Table.foldi extensions ~init:[] ~f:(fun name extension acc ->
      match Syntax.Name.Map.find explicitly_selected name with
      | Some instance -> Selected instance :: acc
      | None ->
        (match extension with
         | Deleted_in _ -> acc
         | Extension e -> Not_selected e :: acc))
  ;;

  let explicit_extensions_map explicit_extensions =
    match
      Syntax.Name.Map.of_list
        (List.map explicit_extensions ~f:(fun (e : instance) ->
           let syntax =
             let (Packed e) = e.extension in
             e.syntax
           in
           Syntax.name syntax, e))
    with
    | Error (name, _, ext) ->
      let name = Syntax.Name.to_string name in
      User_error.raise
        ~loc:ext.loc
        [ Pp.textf "Extension %S specified for the second time." name ]
    | Ok map -> map
  ;;

  let parse_extensions ~lang_version =
    let open Decoder in
    let* explicit_extensions =
      multi_field
        "using"
        (let+ loc = loc
         and+ name = located Syntax.Name.decode
         and+ ver = located Syntax.Version.decode
         and+ parse_args = capture in
         (* We don't parse the arguments quite yet as we want to set the
          version of extensions before parsing them. *)
         instantiate ~dune_lang_ver:lang_version ~loc ~parse_args name ver)
    in
    String_with_vars.set_decoding_env
      (let extensions =
         List.map explicit_extensions ~f:(fun (instance : instance) ->
           let (Packed { syntax; _ }) = instance.extension in
           syntax, instance.version)
       in
       Pform.Env.initial ~stanza:lang_version ~extensions)
    @@
    let explicit_extensions_map = explicit_extensions_map explicit_extensions in
    return (explicit_extensions_map, explicit_extensions)
  ;;
end

let make_parsing_context ~(lang : Lang.Instance.t) extensions =
  let init =
    let init = Univ_map.singleton (Syntax.key lang.syntax) (Active lang.version) in
    let extensions =
      List.fold_left extensions ~init:[] ~f:(fun acc (ext : Extension.automatic) ->
        match ext with
        | Not_selected _ -> acc
        | Selected ext ->
          let syntax =
            let (Extension.Packed ext) = ext.extension in
            ext.syntax
          in
          (syntax, ext.version) :: acc)
    in
    Univ_map.set
      init
      String_with_vars.decoding_env_key
      (Pform.Env.initial ~stanza:lang.version ~extensions)
  in
  List.fold_left extensions ~init ~f:(fun acc (ext : Extension.automatic) ->
    let syntax =
      let (Extension.Packed ext) =
        match ext with
        | Selected e -> e.extension
        | Not_selected e -> e
      in
      ext.syntax
    in
    let status : Syntax.Key.t =
      match ext with
      | Selected ext -> Active ext.version
      | Not_selected (Packed e) ->
        Inactive { lang = e.syntax; dune_lang_ver = lang.version }
    in
    Univ_map.set acc (Syntax.key syntax) status)
;;

let interpret_lang_and_extensions ~(lang : Lang.Instance.t) ~explicit_extensions =
  let explicit_extensions = Extension.explicit_extensions_map explicit_extensions in
  let extensions = Extension.automatic ~explicitly_selected:explicit_extensions in
  let parsing_context = make_parsing_context ~lang extensions in
  let extension_args, extension_stanzas =
    List.fold_left
      extensions
      ~init:(Univ_map.empty, [])
      ~f:(fun (args_acc, stanzas_acc) (ext : Extension.automatic) ->
        match ext with
        | Not_selected (Packed e) ->
          let stanzas =
            let stanzas =
              match Syntax.greatest_supported_version e.syntax with
              | None -> []
              | Some greatest_supported_version ->
                let parsing_context =
                  (* Temporarily mark the extension as active so that we can
                     call the parser and extract the list of stanza names this
                     extension registers *)
                  Univ_map.set
                    parsing_context
                    (Syntax.key e.syntax)
                    (Active greatest_supported_version)
                in
                Decoder.parse
                  (Decoder.enter e.stanzas)
                  parsing_context
                  (List (Loc.of_pos __POS__, []))
                |> snd
            in
            List.map stanzas ~f:(fun (name, _) ->
              ( name
              , Syntax.get_exn e.syntax
                |> Decoder.map ~f:(fun _ ->
                  (* The above [get_exn] will raise because the extension is
                   inactive *)
                  assert false) ))
          in
          args_acc, stanzas :: stanzas_acc
        | Selected instance ->
          let (Packed e) = instance.extension in
          let args_acc, stanzas =
            let args =
              let open Decoder in
              let+ arg, stanzas = Decoder.set_many parsing_context e.stanzas in
              Univ_map.set args_acc e.key arg, stanzas
            in
            instance.parse_args args
          in
          args_acc, stanzas :: stanzas_acc)
  in
  let stanza_parser =
    let stanzas = List.concat (lang.data :: extension_stanzas) in
    Decoder.(set_many parsing_context (sum stanzas))
  in
  parsing_context, stanza_parser, extension_args
;;

let parse_workspace_parsing_context ~syntax ~version =
  let open Decoder in
  let+ _, explicit_extensions = Extension.parse_extensions ~lang_version:version in
  let lang = { Lang.Instance.syntax; version; data = [] } in
  let parsing_context, _stanza_parser, _extension_args =
    interpret_lang_and_extensions ~lang ~explicit_extensions
  in
  parsing_context
;;

let filename = Filename.dune_project
let opam_file_location_default ~lang:_ = `Relative_to_project
let wrapped_executables_default ~(lang : Lang.Instance.t) = lang.version >= (2, 0)
let map_workspace_root_default ~(lang : Lang.Instance.t) = lang.version >= (3, 0)

let executables_implicit_empty_intf_default ~(lang : Lang.Instance.t) =
  lang.version >= (3, 0)
;;

let strict_package_deps_default ~lang:_ = false
let explicit_js_mode_default ~(lang : Lang.Instance.t) = lang.version >= (2, 0)

let accept_alternative_dune_file_name_default ~(lang : Lang.Instance.t) =
  lang.version >= (3, 0)
;;

let cram_default ~(lang : Lang.Instance.t) = lang.version >= (3, 0)
let gitignore_default ~lang:_ = false
let expand_aliases_in_sandbox_default ~lang:_ = false

let use_standard_c_and_cxx_flags_default ~(lang : Lang.Instance.t) =
  if lang.version >= (3, 0) then Some true else None
;;

let format_extension_key =
  Extension.register Format_config.syntax Format_config.dparse_args Format_config.to_dyn
;;

let format_config t =
  let ext = find_extension_args t format_extension_key in
  let dune_lang = t.format_config in
  let version = dune_version t in
  Format_config.of_config ~ext ~dune_lang ~version
;;

let subst_config t =
  let loc, subst_config =
    match t.subst_config with
    | None -> Loc.none, None
    | Some (loc, config) -> loc, Some config
  in
  loc, Subst_config.of_config subst_config
;;

let default_name ~dir ~(packages : Package.t Package.Name.Map.t) =
  match
    (* CR-someday rgrinberg: why do we pick a name randomly? How about just making it
       anonymous here *)
    Package.Name.Map.min_binding packages
  with
  | None -> Dune_project_name.anonymous dir
  | Some (name, pkg) ->
    let loc = Package.loc pkg in
    (* TODO: This is a strange error: [name] comes from a package but is
       rejected as a valid Dune project name. It would be better to make the
       set of allowed package names and the set of project names coincide. *)
    Dune_project_name.named loc (Package.Name.to_string name)
;;

(* Where a directory of the project is, for error messages. The source tree
   that loaded the project says where its root is. *)
let display ~root ~display_root dir =
  match Path.Local.descendant dir ~of_:root with
  | Some dir -> Path.append_local display_root dir
  | None ->
    Code_error.raise
      "directory outside of its project"
      [ "dir", Path.Local.to_dyn dir; "root", Path.Local.to_dyn root ]
;;

let display_path t dir = display ~root:t.root ~display_root:t.display_root dir

let name_hum t =
  match Dune_project_name.name t.name with
  | Some name -> name
  | None -> sprintf "<anonymous %s>" (Path.to_string_maybe_quoted t.display_root)
;;

let make_exclusive_dir_packages ~root ~display_root packages =
  match
    Package.Name.Map.values packages
    |> List.filter_map ~f:(fun package ->
      Package.exclusive_dir package
      |> Option.map ~f:(fun (loc, dir) -> loc, dir, Package.id package))
    |> Path.Local.Map.of_list_map ~f:(fun (_loc, dir, id) -> dir, id)
  with
  | Ok s -> Path.Local.Map.mapi s ~f:(fun dir id -> id, display ~root ~display_root dir)
  | Error (dir, (loc, _, _), (_, _, id)) ->
    User_error.raise
      ~loc
      [ Pp.textf
          "package %s is already defined in %S"
          (display ~root ~display_root dir |> Path.to_string_maybe_quoted)
          (Package.Name.to_string id.name)
      ]
;;

let infer ~dir ~display_dir info packages =
  let lang = get_dune_lang () in
  let name = default_name ~dir ~packages in
  let parsing_context, stanza_parser, extension_args =
    interpret_lang_and_extensions ~lang ~explicit_extensions:[]
  in
  let implicit_transitive_deps = Implicit_transitive_deps.Stanza.default ~lang in
  let wrapped_executables = wrapped_executables_default ~lang in
  let map_workspace_root = map_workspace_root_default ~lang in
  let executables_implicit_empty_intf = executables_implicit_empty_intf_default ~lang in
  let explicit_js_mode = explicit_js_mode_default ~lang in
  let strict_package_deps = strict_package_deps_default ~lang in
  let cram = cram_default ~lang in
  let gitignore = gitignore_default ~lang in
  let expand_aliases_in_sandbox = expand_aliases_in_sandbox_default ~lang in
  let root = dir in
  let opam_file_location = opam_file_location_default ~lang in
  let exclusive_dir_packages =
    make_exclusive_dir_packages ~root ~display_root:display_dir packages
  in
  { id = Id.gen ()
  ; name
  ; allow_approximate_merlin = None
  ; pins = Pin_stanza.Project.empty
  ; packages
  ; root
  ; info
  ; version = None
  ; dune_version = lang.version
  ; implicit_transitive_deps
  ; wrapped_executables
  ; map_workspace_root
  ; executables_implicit_empty_intf
  ; accept_alternative_dune_file_name = false
  ; stanza_parser
  ; project_file = None
  ; extension_args
  ; parsing_context
  ; generate_opam_files = false
  ; generate_compile_commands = false
  ; warnings = Warning.Settings.empty
  ; use_standard_c_and_cxx_flags = use_standard_c_and_cxx_flags_default ~lang
  ; dialects = Dialect.DB.builtin
  ; explicit_js_mode
  ; format_config = None
  ; format_generated_corrections = false
  ; subst_config = None
  ; strict_package_deps
  ; cram
  ; gitignore
  ; expand_aliases_in_sandbox
  ; opam_file_location
  ; exclusive_dir_packages
  ; display_root = display_dir
  }
;;

let anonymous ~dir ~display_dir info packages = infer ~dir ~display_dir info packages

let encode : t -> Dune_sexp.t list =
  fun { id = _
      ; name
      ; allow_approximate_merlin = _
      ; pins
      ; version
      ; dune_version
      ; info
      ; packages
      ; implicit_transitive_deps
      ; wrapped_executables
      ; map_workspace_root
      ; executables_implicit_empty_intf
      ; accept_alternative_dune_file_name
      ; generate_opam_files
      ; generate_compile_commands
      ; warnings = _
      ; use_standard_c_and_cxx_flags
      ; dialects
      ; explicit_js_mode
      ; format_config
      ; format_generated_corrections
      ; strict_package_deps
      ; cram
      ; gitignore
      ; subst_config
        (* The next three fields all get parsed out from the `using` stanza, but
           we don't need them for project initialization. They should be
           reconstructed if you ever want a full encoding of the project record
           tho. *)
      ; extension_args = _
      ; parsing_context = _
      ; stanza_parser =
          _
          (* The next three fields hold metadata that is about the dune-project
             file, but not represented in its content *)
      ; project_file = _
      ; root = _
      ; expand_aliases_in_sandbox
      ; opam_file_location = _
      ; exclusive_dir_packages = _
      ; display_root = _
      } ->
  let open Encoder in
  let lang = Lang.get_exn Syntax.Name.dune in
  let flags =
    let flag name value default =
      if Bool.equal value (default ~lang) then None else Some (constr name bool value)
    in
    (* Flags that don't take a boolean for some reason *)
    let flag' name v default =
      if v && not (Bool.equal (default ~lang) v)
      then Some (list string [ name ])
      else None
    in
    List.filter_opt
      [ flag "generate_opam_files" generate_opam_files (fun ~lang:_ ->
          not generate_opam_files)
      ; flag "generate_compile_commands" generate_compile_commands (fun ~lang:_ -> false)
      ; (if
           Implicit_transitive_deps.Stanza.equal
             implicit_transitive_deps
             (Implicit_transitive_deps.Stanza.default ~lang)
         then None
         else
           Some
             (constr
                "implicit_transitive_deps"
                Implicit_transitive_deps.Stanza.encode
                implicit_transitive_deps))
      ; flag "wrapped_executables" wrapped_executables wrapped_executables_default
      ; flag "map_workspace_root" map_workspace_root map_workspace_root_default
      ; flag
          "executables_implicit_empty_intf"
          executables_implicit_empty_intf
          executables_implicit_empty_intf_default
      ; flag "strict_package_deps" strict_package_deps strict_package_deps_default
      ; flag "format_generated_corrections" format_generated_corrections (fun ~lang:_ ->
          false)
      ; flag'
          "accept_alternative_dune_file_name"
          accept_alternative_dune_file_name
          accept_alternative_dune_file_name_default
      ; flag' "explicit_js_mode" explicit_js_mode explicit_js_mode_default
        (* Two other ways of dealing with flags *)
      ; (match use_standard_c_and_cxx_flags with
         | None -> None
         | Some b ->
           if
             not
               (Option.equal
                  Bool.equal
                  (Some b)
                  (use_standard_c_and_cxx_flags_default ~lang))
           then Some (constr "use_standard_c_and_cxx_flags" bool b)
           else None)
      ; (if Bool.equal cram (cram_default ~lang)
         then None
         else Some (constr "cram" Toggle.encode (Toggle.of_bool cram)))
      ; (if Bool.equal gitignore (gitignore_default ~lang)
         then None
         else Some (constr "gitignore" Toggle.encode (Toggle.of_bool gitignore)))
      ; flag
          "expand_aliases_in_sandbox"
          expand_aliases_in_sandbox
          expand_aliases_in_sandbox_default
      ]
  in
  let lang_stanza =
    list sexp [ string "lang"; string "dune"; Syntax.Version.encode dune_version ]
  in
  let dialects =
    if Dialect.DB.is_default dialects
    then []
    else Dialect.DB.fold ~f:(fun d ls -> Dialect.encode d :: ls) ~init:[] dialects
  in
  let formatting =
    Option.bind format_config ~f:Format_config.encode_opt |> Option.to_list
  in
  let packages =
    Package.Name.Map.to_list_map packages ~f:(fun name package ->
      Package.encode name package)
  in
  let subst_config =
    Option.map subst_config ~f:(fun (_loc, x) -> constr "subst" Subst_config.encode x)
    |> Option.to_list
  in
  let name = constr "name" Dune_project_name.encode name in
  let version =
    Option.map ~f:(constr "version" Package_version.encode) version |> Option.to_list
  in
  let pins = Pin_stanza.Project.encode pins in
  List.concat
    [ [ lang_stanza; name ]
    ; flags
    ; version
    ; Package_info.encode_fields info
    ; formatting
    ; dialects
    ; packages
    ; subst_config
    ; pins
    ]
;;

let forbid_opam_files_relative_to_project opam_file_location packages =
  match opam_file_location with
  | `Relative_to_project -> ()
  | `Inside_opam_directory ->
    if not (Package.Name.Map.is_empty packages)
    then
      User_error.raise
        [ Pp.text
            "When (opam_file_location inside_opam_directory) is set, all opam files must \
             live in the opam/ subdirecotry. The following opam files must be moved:"
        ; Pp.enumerate (Package.Name.Map.values packages) ~f:(fun ((loc : Loc.t), _) ->
            Pp.text (Loc.start loc).pos_fname)
        ]
;;

let set_parsing_context t parser =
  let parsing_context = Univ_map.set t.parsing_context key t in
  Decoder.set_many parsing_context parser
;;

let wrapped_executables t = t.wrapped_executables
let executables_implicit_empty_intf t = t.executables_implicit_empty_intf
let accept_alternative_dune_file_name t = t.accept_alternative_dune_file_name
let () = Extension.register_simple Action.Action_plugin.syntax (Decoder.return [])

let dune_site_extension =
  Extension.register_unit Site.dune_site_syntax (Decoder.return [])
;;

let strict_package_deps t = t.strict_package_deps
let allow_approximate_merlin t = t.allow_approximate_merlin
let cram t = t.cram
let gitignore t = t.gitignore
let info t = t.info
let pins t = t.pins

let update_execution_parameters t ep =
  ep
  |> Execution_parameters.set_expand_aliases_in_sandbox t.expand_aliases_in_sandbox
  |> Execution_parameters.set_workspace_root_to_build_path_prefix_map
       (if t.map_workspace_root then Set "/workspace_root" else Unset)
  |> Execution_parameters.set_action_project_root
       (if t.dune_version >= (3, 23) then Some t.root else None)
  |> Execution_parameters.set_use_sandbox_policy (t.dune_version >= (3, 25))
;;

let opam_file_location t = t.opam_file_location

let set_package_version t ~package ~version =
  let set p =
    Package.set_version_and_info p ~version:(Some version) ~info:(Package.info p)
  in
  { t with
    id = Id.gen ()
  ; packages = Package.Name.Map.update t.packages package ~f:(Option.map ~f:set)
  }
;;

let make_packages
      ~opam_packages
      ~dir
      ~dune_version
      ~generate_opam_files
      ~opam_file_location
      packages
      name
  =
  (match packages, Option.bind ~f:Dune_project_name.name name with
   | [ p ], Some name ->
     if Package.Name.to_string (Package.name p) <> name
     then
       User_error.raise
         ~loc:(Package.loc p)
         [ Pp.textf
             "when a single package is defined, it must have the same name as the \
              project name: %s"
             name
         ]
   | _, _ -> ());
  (let package_defined_twice name loc1 loc2 =
     let main_message =
       [ Pp.textf "Package name %s is defined twice:" (Package.Name.to_string name) ]
     in
     let compound =
       let message loc =
         User_message.make
           ~loc
           [ Pp.textf "package named %s" (Package.Name.to_string name) ]
       in
       let related = [ message loc1; message loc2 ] in
       [ Compound_user_error.make ~main:(User_message.make main_message) ~related ]
     in
     User_error.raise
       ~compound
       (main_message
        @ [ Pp.textf "- %s" (Loc.to_file_colon_line loc1)
          ; Pp.textf "- %s" (Loc.to_file_colon_line loc2)
          ])
   in
   let deprecated_package_names =
     List.fold_left packages ~init:Package.Name.Map.empty ~f:(fun acc package ->
       let deprecated_package_names = Package.deprecated_package_names package in
       Package.Name.Map.union acc deprecated_package_names ~f:package_defined_twice)
   in
   List.iter packages ~f:(fun p ->
     let name = Package.name p in
     Package.Name.Map.find deprecated_package_names name
     |> Option.iter ~f:(fun loc -> package_defined_twice name loc (Package.loc p))));
  match Package.Name.Map.of_list_map packages ~f:(fun p -> Package.name p, p) with
  | Error (_, _, p) ->
    User_error.raise
      ~loc:(Package.loc p)
      [ Pp.textf "package %s is already defined" (Package.name p |> Package.Name.to_string)
      ]
  | Ok packages ->
    let generated_opam_file =
      if generate_opam_files
      then (
        let has_opam_file =
          if dune_version >= (3, 23) then Package.Generated_with_diff else Generated
        in
        fun p -> Package.set_has_opam_file p has_opam_file)
      else Fun.id
    in
    (match opam_file_location with
     | `Inside_opam_directory ->
       Package.Name.Map.map packages ~f:(fun p ->
         let dir = Path.Local.relative dir "opam" in
         let p = Package.set_inside_opam_dir p ~dir in
         generated_opam_file p)
     | `Relative_to_project ->
       Package.Name.Map.merge packages opam_packages ~f:(fun _name dune opam ->
         match dune, opam with
         | None, None -> assert false
         | Some p, None -> Some (generated_opam_file p)
         | Some p, Some _ ->
           let p = Package.set_has_opam_file p (Exists true) in
           Some (generated_opam_file p)
         | None, Some (loc, _) ->
           User_error.raise
             ~loc
             [ Pp.text
                 "This opam file doesn't have a corresponding (package ...) stanza in \
                  the dune-project file. Since you have at least one other (package ...) \
                  stanza in your dune-project file, you must a (package ...) stanza for \
                  each opam package in your project."
             ]))
;;

let parse_packages
      name
      ~info
      ~dir
      ~dune_version
      ~version
      packages
      opam_file_location
      ~generate_opam_files
      opam_packages
  =
  forbid_opam_files_relative_to_project opam_file_location opam_packages;
  let open Memo.O in
  (if List.is_empty packages
   then
     Package.Name.Map.to_list opam_packages
     |> Memo.parallel_map ~f:(fun (name, (_loc, pkg)) ->
       let+ pkg = pkg in
       name, pkg)
     |> Memo.map ~f:Package.Name.Map.of_list_exn
   else
     Memo.return
       (make_packages
          ~opam_packages
          ~dir
          ~dune_version
          ~generate_opam_files
          ~opam_file_location
          packages
          name))
  >>| Package.Name.Map.map ~f:(fun p ->
    let info = Package_info.superpose info (Package.info p) in
    let version =
      match Package.version p with
      | Some _ as v -> v
      | None -> version
    in
    Package.set_version_and_info p ~version ~info)
;;

let parse ~dir ~display_dir ~(lang : Lang.Instance.t) ~file =
  let open Decoder in
  fields
  @@
  let* explicit_extensions_map, explicit_extensions =
    Extension.parse_extensions ~lang_version:lang.version
  in
  let parsing_context, stanza_parser, extension_args =
    interpret_lang_and_extensions ~lang ~explicit_extensions
  in
  Decoder.set_many parsing_context
  @@
  let+ name = field_o "name" Dune_project_name.decode
  and+ version = field_o "version" Package_version.decode
  and+ info = Package_info.decode ()
  and+ packages = multi_field "package" (Package.decode ~dir)
  and+ pins = Pin_stanza.Project.decode
  and+ implicit_transitive_deps =
    field_o "implicit_transitive_deps" Implicit_transitive_deps.Stanza.decode
  and+ wrapped_executables =
    field_o_b "wrapped_executables" ~check:(Syntax.since Stanza.syntax (1, 11))
  and+ map_workspace_root =
    field_o_b "map_workspace_root" ~check:(Syntax.since Stanza.syntax (3, 7))
  and+ allow_approximate_merlin =
    (* TODO DUNE4 remove this field from parsing *)
    let+ loc = loc
    and+ field =
      field_b "allow_approximate_merlin" ~check:(Syntax.since Stanza.syntax (1, 9))
    in
    Option.some_if field loc
  and+ executables_implicit_empty_intf =
    field_o_b "executables_implicit_empty_intf" ~check:(Syntax.since Stanza.syntax (2, 9))
  and+ accept_alternative_dune_file_name =
    field_b "accept_alternative_dune_file_name" ~check:(Syntax.since Stanza.syntax (3, 0))
  and+ () = Versioned_file.no_more_lang
  and+ generate_opam_files =
    field_o_b "generate_opam_files" ~check:(Syntax.since Stanza.syntax (1, 10))
  and+ generate_compile_commands =
    field
      "generate_compile_commands"
      ~default:false
      (Syntax.since Stanza.syntax (3, 26) >>> bool)
  and+ use_standard_c_and_cxx_flags =
    field_o_b "use_standard_c_and_cxx_flags" ~check:(Syntax.since Stanza.syntax (2, 8))
  and+ dialects =
    multi_field "dialect" (Syntax.since Stanza.syntax (1, 11) >>> located Dialect.decode)
  and+ explicit_js_mode =
    field_o_b "explicit_js_mode" ~check:(Syntax.since Stanza.syntax (1, 11))
  and+ format_config = Format_config.field ~since:(2, 0)
  and+ format_generated_corrections =
    field
      "format_generated_corrections"
      ~default:false
      (Syntax.since Stanza.syntax (3, 26) >>> bool)
  and+ subst_config = Subst_config.field
  and+ strict_package_deps =
    field_o_b "strict_package_deps" ~check:(Syntax.since Stanza.syntax (2, 3))
  and+ cram = Toggle.field "cram" ~check:(Syntax.since Stanza.syntax (2, 7))
  and+ gitignore = Toggle.field "gitignore" ~check:(Syntax.since Stanza.syntax (3, 26))
  and+ expand_aliases_in_sandbox =
    field_o_b "expand_aliases_in_sandbox" ~check:(Syntax.since Stanza.syntax (3, 0))
  and+ opam_file_location =
    field_o
      "opam_file_location"
      (Syntax.since Stanza.syntax (3, 8)
       >>> enum
             [ "relative_to_project", `Relative_to_project
             ; "inside_opam_directory", `Inside_opam_directory
             ])
  and+ warnings =
    field
      "warnings"
      ~default:Warning.Settings.empty
      (Syntax.since Stanza.syntax (3, 11) >>> Warning.Settings.decode)
  and+ () =
    field_o
      "pkg"
      (let+ loc = loc
       and+ () = junk_everything in
       loc)
    >>| Option.iter ~f:(fun loc ->
      User_error.raise
        ~loc
        ~hints:
          [ Pp.text
              "Move this stanza to your dune-workspace file. If you don't have one, \
               create one in your workspace root."
          ]
        [ Pp.text "The (pkg ...) stanza is only valid in dune-workspace files." ])
  in
  fun (opam_packages : (Loc.t * Package.t Memo.t) Package.Name.Map.t) ->
    let opam_file_location =
      Option.value opam_file_location ~default:(opam_file_location_default ~lang)
    in
    let generate_opam_files = Option.value ~default:false generate_opam_files in
    let open Memo.O in
    let+ packages =
      parse_packages
        name
        ~info
        ~dir
        ~dune_version:lang.version
        ~version
        packages
        opam_file_location
        ~generate_opam_files
        opam_packages
    in
    let name =
      match name with
      | Some n -> n
      | None -> default_name ~dir ~packages
    in
    let implicit_transitive_deps =
      Option.value
        implicit_transitive_deps
        ~default:(Implicit_transitive_deps.Stanza.default ~lang)
    in
    let wrapped_executables =
      Option.value wrapped_executables ~default:(wrapped_executables_default ~lang)
    in
    let map_workspace_root =
      Option.value map_workspace_root ~default:(map_workspace_root_default ~lang)
    in
    let executables_implicit_empty_intf =
      Option.value
        executables_implicit_empty_intf
        ~default:(executables_implicit_empty_intf_default ~lang)
    in
    let strict_package_deps =
      Option.value strict_package_deps ~default:(strict_package_deps_default ~lang)
    in
    let dune_version = lang.version in
    let explicit_js_mode =
      Option.value explicit_js_mode ~default:(explicit_js_mode_default ~lang)
    in
    let use_standard_c_and_cxx_flags =
      match use_standard_c_and_cxx_flags with
      | None -> use_standard_c_and_cxx_flags_default ~lang
      | some -> some
    in
    let cram =
      match cram with
      | None -> cram_default ~lang
      | Some t -> Toggle.enabled t
    in
    let gitignore =
      match gitignore with
      | None -> gitignore_default ~lang
      | Some t -> Toggle.enabled t
    in
    let expand_aliases_in_sandbox =
      Option.value
        expand_aliases_in_sandbox
        ~default:(expand_aliases_in_sandbox_default ~lang)
    in
    let root = dir in
    let exclusive_dir_packages =
      make_exclusive_dir_packages ~root ~display_root:display_dir packages
    in
    let dialects =
      let dialects =
        match
          Syntax.Name.Map.find explicit_extensions_map (Syntax.name Melange.syntax)
        with
        | Some extension when extension.version < (1, 0) ->
          (extension.loc, Dialect.rescript) :: dialects
        | Some _ | None -> dialects
      in
      List.fold_left dialects ~init:Dialect.DB.builtin ~f:(fun dialects (loc, dialect) ->
        Dialect.DB.add dialects ~loc dialect)
    in
    { id = Id.gen ()
    ; name
    ; root
    ; version
    ; dune_version
    ; info
    ; packages
    ; stanza_parser
    ; project_file = Some file
    ; extension_args
    ; parsing_context
    ; implicit_transitive_deps
    ; wrapped_executables
    ; map_workspace_root
    ; executables_implicit_empty_intf
    ; accept_alternative_dune_file_name
    ; generate_opam_files
    ; generate_compile_commands
    ; warnings
    ; use_standard_c_and_cxx_flags
    ; dialects
    ; explicit_js_mode
    ; format_config
    ; format_generated_corrections
    ; subst_config
    ; strict_package_deps
    ; allow_approximate_merlin
    ; pins
    ; cram
    ; gitignore
    ; expand_aliases_in_sandbox
    ; opam_file_location
    ; exclusive_dir_packages
    ; display_root = display_dir
    }
;;

let load_dune_project ~read ~dir ~display_dir opam_packages : t Memo.t =
  let file = Path.Local.relative_fname dir filename in
  let open Memo.O in
  let* lexbuf =
    let+ contents = read file in
    Lexbuf.from_string
      contents
      ~fname:(Path.relative display_dir (Filename.to_string filename) |> Path.to_string)
  in
  parse_contents lexbuf ~f:(fun lang -> parse ~dir ~display_dir ~lang ~file) opam_packages
;;

let gen_load ~read ~dir ~files ~infer_from_opam_files ~load_opam_file_with_contents
  : t option Memo.t
  =
  let open Memo.O in
  let display_dir = dir in
  let dir = Path.drop_optional_build_context dir |> Path.local_part in
  let opam_packages =
    Filename.Array.Set.fold files ~init:[] ~f:(fun fn acc ->
      match Package.Name.of_opam_file_basename fn with
      | None -> acc
      | Some name ->
        let opam_file = Path.Local.relative_fname dir fn in
        let display_file = Path.relative display_dir (Filename.to_string fn) in
        let loc = Loc.in_file display_file in
        let pkg =
          let+ contents = read opam_file in
          load_opam_file_with_contents ~contents ~dir display_file name
        in
        (name, (loc, pkg)) :: acc)
    |> Package.Name.Map.of_list_exn
  in
  if Filename.Array.Set.mem files filename
  then load_dune_project ~read ~dir ~display_dir opam_packages >>| Option.some
  else if infer_from_opam_files && not (Package.Name.Map.is_empty opam_packages)
  then
    let+ opam_packages =
      let module Memo_package_name = Memo.Map (Package.Name.Map) in
      Memo_package_name.parallel_map opam_packages ~f:(fun _ (_loc, pkg) -> pkg)
    in
    Some (infer Package_info.empty ~dir ~display_dir opam_packages)
  else Memo.return None
;;

let load ~dir =
  let read file =
    Dune_engine.Fs_memo.file_contents
      (Path.Outside_build_dir.In_source_dir (Path.Source.of_local file))
  in
  gen_load ~read ~dir:(Path.source dir)
;;

let () =
  (* This is required to register the extension because OxCaml doesn't have any
     stanzas. *)
  Extension.register_simple Oxcaml.syntax (Decoder.return [])
;;

let () = Extension.register_simple Unreleased.syntax (Decoder.return [])

let () =
  Extension.register_deleted
    ~name:(Syntax.Name.parse "coq")
    ~hints:
      [ Pp.text
          "The Coq Build Language has been replaced by the Rocq Build Language. Use \
           (using rocq <version>) instead."
      ]
    ~deleted_in:(3, 24)
    ()
;;
