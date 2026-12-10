open Import
open Memo.O

let remove_extension file =
  let dir = Path.Build.parent_exn file in
  let basename =
    let basename = Path.Build.basename file |> Filename.to_string in
    match String.lsplit2 basename ~on:'.' with
    | Some (basename, _ext) -> basename
    | None -> basename
  in
  Path.Build.relative dir basename
;;

let source_extension ~for_ file =
  match String.lsplit2 (Path.Build.basename file |> Filename.to_string) ~on:'.' with
  | None -> ""
  | Some (_, extension) ->
    let extension =
      match for_, String.lsplit2 extension ~on:'.' with
      | Compilation_mode.Melange, Some ("melange", extension) -> extension
      | (Ocaml | Melange), (Some _ | None) -> extension
    in
    "." ^ extension
;;

module Processed = struct
  (* The actual content of the merlin file as built by the [Unprocessed.process]
     function from the unprocessed info gathered through [gen_rules]. The first
     three fields map directly to Merlin's B, S and FLG directives and the last
     one represents a list of preprocessors described by a preprocessing flag
     and its arguments. *)

  module Pp_kind = Merlin_db.Pp_kind

  type pp_flag = Merlin_db.pp_flag =
    { flag : Pp_kind.t
    ; args : string
    }

  let pp_flag_repr = Merlin_db.pp_flag_repr
  let pp_kind x = x.flag
  let pp_args x = x.args

  (* Most of the configuration is shared across a same lib/exe... *)
  type config =
    { stdlib_dir : Path.t option
    ; source_root : Path.t
    ; obj_dirs : Path.Set.t
    ; cmt_dirs : Path.Set.t
    ; src_dirs : Path.Set.t
    ; hidden_obj_dirs : Path.Set.t
    ; hidden_src_dirs : Path.Set.t
    ; flags : string list
    ; extensions : string option Ml_kind.Dict.t list
    ; indexes : Path.t list
    ; parameters : Module_name.t list
    ; pp_deps : Path.Set.t option
      (* [None] when the preprocessor dependencies cannot be expressed as a
         set of files, in which case Merlin's PPX cache is disabled. *)
    }

  let path_set_repr = Repr.abstract Path.Set.to_dyn

  let ml_kind_dict_repr value_repr =
    Repr.record
      "ml-kind-dict"
      [ Repr.field "impl" value_repr ~get:(fun t -> t.Ml_kind.Dict.impl)
      ; Repr.field "intf" value_repr ~get:(fun t -> t.Ml_kind.Dict.intf)
      ]
  ;;

  let config_repr =
    Repr.record
      "merlin-config"
      [ Repr.field "stdlib_dir" (Repr.option Path.repr) ~get:(fun t -> t.stdlib_dir)
      ; Repr.field "source_root" Path.repr ~get:(fun t -> t.source_root)
      ; Repr.field "obj_dirs" path_set_repr ~get:(fun t -> t.obj_dirs)
      ; Repr.field "cmt_dirs" path_set_repr ~get:(fun t -> t.cmt_dirs)
      ; Repr.field "src_dirs" path_set_repr ~get:(fun t -> t.src_dirs)
      ; Repr.field "hidden_obj_dirs" path_set_repr ~get:(fun t -> t.hidden_obj_dirs)
      ; Repr.field "hidden_src_dirs" path_set_repr ~get:(fun t -> t.hidden_src_dirs)
      ; Repr.field "flags" (Repr.list Repr.string) ~get:(fun t -> t.flags)
      ; Repr.field
          "extensions"
          (Repr.list (ml_kind_dict_repr (Repr.option Repr.string)))
          ~get:(fun t -> t.extensions)
      ; Repr.field "indexes" (Repr.list Path.repr) ~get:(fun t -> t.indexes)
      ; Repr.field "parameters" (Repr.list Module_name.repr) ~get:(fun t -> t.parameters)
      ; Repr.field "pp_deps" (Repr.option path_set_repr) ~get:(fun t -> t.pp_deps)
      ]
  ;;

  let union_pp_deps pp_deps1 pp_deps2 =
    Option.both pp_deps1 pp_deps2
    |> Option.map ~f:(fun (pp_deps1, pp_deps2) -> Path.Set.union pp_deps1 pp_deps2)
  ;;

  type source =
    { path : Path.Build.t
    ; kind : Ml_kind.t
    ; has_counterpart : bool
    }

  let source_repr =
    Repr.record
      "merlin-source"
      [ Repr.field "path" Path.Build.repr ~get:(fun t -> t.path)
      ; Repr.field "kind" Ml_kind.repr ~get:(fun t -> t.kind)
      ; Repr.field "has_counterpart" Repr.bool ~get:(fun t -> t.has_counterpart)
      ]
  ;;

  type module_config =
    { opens : Module_name.t list
    ; module_path : Module_name.Path.t
    ; unit_name : string
    ; sources : source list
    }

  let module_config_repr =
    Repr.record
      "merlin-module-config"
      [ Repr.field "opens" (Repr.list Module_name.repr) ~get:(fun t -> t.opens)
      ; Repr.field
          "module_path"
          (Repr.view (Repr.list Module_name.repr) ~to_:Nonempty_list.to_list)
          ~get:(fun t -> t.module_path)
      ; Repr.field "unit_name" Repr.string ~get:(fun t -> t.unit_name)
      ; Repr.field "sources" (Repr.list source_repr) ~get:(fun t -> t.sources)
      ]
  ;;

  type file_config =
    { module_config : module_config
    ; reader : string Nonempty_list.t option
    ; kind : Ml_kind.t option
    ; has_counterpart : bool
    }

  let file_config_repr =
    Repr.record
      "merlin-file-config"
      [ Repr.field "module_config" module_config_repr ~get:(fun t -> t.module_config)
      ; Repr.field
          "reader"
          (Repr.option (Repr.view (Repr.list Repr.string) ~to_:Nonempty_list.to_list))
          ~get:(fun t -> t.reader)
      ; Repr.field "kind" (Repr.option Ml_kind.repr) ~get:(fun t -> t.kind)
      ; Repr.field "has_counterpart" Repr.bool ~get:(fun t -> t.has_counterpart)
      ]
  ;;

  (* ...but modules can have different preprocessing specifications*)
  type configuration =
    { config : config
    ; per_file_config : file_config Path.Build.Map.t
    ; pp_config : pp_flag option Module_reference.Per_item.t
    ; for_ : Compilation_mode.t
    ; counterpart_src_dirs : Path.Source.Set.t option
    }

  type t = configuration Nonempty_list.t

  type output_format =
    [ `Text
    | `Json
    ]

  module Dump_entry = struct
    type t =
      { module_name : Module_name.t
      ; source_path : Path.Build.t
      ; config : Sexp.t
      }

    let rec sexp_to_json = function
      | Sexp.Atom atom -> Json.string atom
      | Sexp.List items -> Json.list (List.map items ~f:sexp_to_json)
    ;;

    let to_json { module_name; source_path; config } =
      let context, source_path = Path.Build.extract_build_context_exn source_path in
      Json.assoc
        [ "module_name", Json.string (Module_name.to_string module_name)
        ; ( "source_path"
          , Json.string
              (Filename.concat
                 (Filename.to_string context)
                 (Path.Source.to_string source_path)) )
        ; "config", sexp_to_json config
        ]
    ;;
  end

  let configuration_repr =
    Repr.record
      "merlin-processed"
      [ Repr.field "config" config_repr ~get:(fun t -> t.config)
      ; Repr.field
          "per_file_config"
          (Repr.abstract (Path.Build.Map.to_dyn (Repr.to_dyn file_config_repr)))
          ~get:(fun t -> t.per_file_config)
      ; Repr.field
          "pp_config"
          (Module_reference.Per_item.repr (Repr.option pp_flag_repr))
          ~get:(fun t -> t.pp_config)
      ; Repr.field "for_" Compilation_mode.repr ~get:(fun t -> t.for_)
      ]
  ;;

  let repr = Repr.view (Repr.list configuration_repr) ~to_:Nonempty_list.to_list
  let to_dyn = Repr.to_dyn repr

  module Unindexed = struct
    type t =
      { config : config
      ; modules : module_config list
      ; pp_config : pp_flag option Module_reference.Per_item.t
      ; readers : string Nonempty_list.t String.Map.t
      ; for_ : Compilation_mode.t
      }
  end

  module D = struct
    type t = Unindexed.t Nonempty_list.t

    let name = "merlin-conf"
    let sharing = false
    let version = 16

    let repr =
      Repr.view Repr.string ~to_:(fun _ -> "Use [dune ocaml dump-dot-merlin] instead")
    ;;
  end

  module Persist = Dune_util.Persistent.Make (D)

  let index_configuration { Unindexed.config; modules; pp_config; readers; for_ } =
    let per_file_config =
      (* Module rows are stored in reverse fold order. Keep the original order
         when choosing between entries with the same extensionless path. *)
      List.fold_right modules ~init:[] ~f:(fun ({ sources; _ } as module_config) init ->
        let sources =
          List.map sources ~f:(fun ({ path; _ } as source) ->
            source, remove_extension path)
        in
        let ambiguous_fallback =
          match sources with
          | [ (_, first); (_, second) ] -> Path.Build.equal first second
          | _ -> false
        in
        List.fold_left
          sources
          ~init
          ~f:(fun acc ({ path = src; kind; has_counterpart }, src_without_extension) ->
            let reader = String.Map.find readers (source_extension ~for_ src) in
            let config = { module_config; reader; kind = Some kind; has_counterpart } in
            (* Also index the path without its extension for preprocessed files. *)
            let fallback =
              if ambiguous_fallback then { config with kind = None } else config
            in
            (src, config) :: (src_without_extension, fallback) :: acc))
      |> Path.Build.Map.of_list_reduce ~f:(fun existing _ -> existing)
    in
    { config; per_file_config; pp_config; for_; counterpart_src_dirs = None }
  ;;

  let load_file f =
    (* Failing to load the file at that point means that the configuration file
       has been written by a version of Dune with a different persistent
       representation. *)
    match Persist.load f with
    | Some s -> Ok (Nonempty_list.map s ~f:index_configuration)
    | None ->
      Error
        "The current Merlin configuration has been generated by another, incompatible, \
         version of Dune. Please rebuild the project. (Using the same version of Dune as \
         the one running the 'ocaml-merlin' server.)"
  ;;

  let of_db_entry (resolved : Merlin_db.Resolved.t) : t =
    Nonempty_list.map
      resolved
      ~f:
        (fun
          { Merlin_db.Resolved_entry.stanza =
              { for_
              ; project_root = _
              ; obj_dir
              ; more_src_dirs
              ; direct_requires = _
              ; implicit_transitive_deps = _
              ; flags
              ; parameters
              ; pp_config
              ; pp_deps
              ; modules
              }
          ; context = { ocaml_stdlib_dir; melange_stdlib_dir; use_hidden_includes }
          ; indexes
          ; dialects = { extensions; readers }
          ; compile_libs
          ; hidden_libs
          }
        ->
        let fold_libs libs =
          List.fold_left
            libs
            ~init:(Path.Set.empty, Path.Set.empty, Path.Set.empty)
            ~f:
              (fun
                (src_dirs, obj_dirs, cmt_dirs)
                { Merlin_db.Lib_entry.public_obj_dir
                ; cmt_dir
                ; src_dirs = lib_src_dirs
                ; requires = _
                }
              ->
              let src_dirs = List.fold_left lib_src_dirs ~init:src_dirs ~f:Path.Set.add in
              let obj_dirs = Path.Set.add obj_dirs public_obj_dir in
              let cmt_dirs =
                match cmt_dir with
                | None -> cmt_dirs
                | Some cmt_dir -> Path.Set.add cmt_dirs cmt_dir
              in
              src_dirs, obj_dirs, cmt_dirs)
        in
        let deps_src_dirs, deps_obj_dirs, deps_cmt_dirs = fold_libs compile_libs in
        let hidden_src_dirs, hidden_obj_dirs, hidden_cmt_dirs = fold_libs hidden_libs in
        let src_dirs =
          List.fold_left more_src_dirs ~init:deps_src_dirs ~f:(fun acc d ->
            Path.Set.add acc (Path.source d))
        in
        let obj_dirs = Path.Set.add deps_obj_dirs obj_dir in
        let cmt_dirs = Path.Set.union deps_cmt_dirs hidden_cmt_dirs in
        let hidden_obj_dirs =
          if use_hidden_includes
          then Path.Set.union hidden_obj_dirs cmt_dirs
          else hidden_obj_dirs
        in
        let stdlib_dir =
          match for_ with
          | Ocaml -> ocaml_stdlib_dir
          | Melange -> melange_stdlib_dir
        in
        let source_root = Path.Source.root |> Path.source in
        let more_src_dirs_set = Path.Source.Set.of_list more_src_dirs in
        let modules =
          List.map
            modules
            ~f:(fun { Merlin_db.Module_entry.opens; module_path; unit_name; sources } ->
              let sources =
                List.map sources ~f:(fun { Merlin_db.Source.path; kind } ->
                  { path; kind; has_counterpart = false })
              in
              { opens; module_path; unit_name; sources })
        in
        let config =
          { stdlib_dir
          ; source_root
          ; obj_dirs
          ; cmt_dirs
          ; src_dirs
          ; hidden_obj_dirs
          ; hidden_src_dirs
          ; flags
          ; extensions
          ; indexes
          ; parameters
          ; pp_deps
          }
        in
        { (index_configuration { Unindexed.config; modules; pp_config; readers; for_ }) with
          counterpart_src_dirs = Some more_src_dirs_set
        })
  ;;

  let serialize_path = Path.to_absolute_filename

  let get_ext { Ml_kind.Dict.impl; intf } =
    match impl, intf with
    | Some impl, Some intf -> Some (impl, intf)
    | Some impl, None -> Some (impl, impl)
    | None, Some intf -> Some (intf, intf)
    | None, None -> None
  ;;

  let to_sexp
        ~unit_name
        ~opens
        ~pp
        ~reader
        { stdlib_dir
        ; source_root
        ; obj_dirs
        ; cmt_dirs
        ; src_dirs
        ; hidden_obj_dirs
        ; hidden_src_dirs
        ; flags
        ; extensions
        ; indexes
        ; parameters
        ; pp_deps
        }
    =
    let make_directive tag value = Sexp.List [ Atom tag; value ] in
    let make_directive_of_path tag path =
      make_directive tag (Sexp.Atom (serialize_path path))
    in
    let index_files = List.map indexes ~f:(fun p -> make_directive_of_path "INDEX" p) in
    let stdlib_dir =
      match stdlib_dir with
      | None -> []
      | Some stdlib_dir -> [ make_directive_of_path "STDLIB" stdlib_dir ]
    in
    let source_root = [ make_directive_of_path "SOURCE_ROOT" source_root ] in
    let exclude_query_dir = [ Sexp.List [ Atom "EXCLUDE_QUERY_DIR" ] ] in
    let obj_dirs = Path.Set.to_list_map obj_dirs ~f:(make_directive_of_path "B") in
    let cmt_dirs = Path.Set.to_list_map cmt_dirs ~f:(make_directive_of_path "CMT") in
    let src_dirs = Path.Set.to_list_map src_dirs ~f:(make_directive_of_path "S") in
    let hidden_obj_dirs =
      Path.Set.to_list_map hidden_obj_dirs ~f:(make_directive_of_path "BH")
    in
    let hidden_src_dirs =
      Path.Set.to_list_map hidden_src_dirs ~f:(make_directive_of_path "SH")
    in
    let flags =
      (* Order matters here. The flags should be communicated to Merlin in the
         same order that they are passed to the compiler: user flags, pp flags
         and then opens *)
      let flag_directive flags =
        let flags = List.map flags ~f:(fun s -> Sexp.Atom s) in
        make_directive "FLG" (Sexp.List flags)
      in
      let base_flags =
        match flags with
        | [] -> None
        | flags -> Some (flag_directive flags)
      in
      let pp_flags =
        match pp with
        | None -> None
        | Some { flag; args } -> Some (flag_directive [ Pp_kind.to_flag flag; args ])
      in
      let open_flags =
        match opens with
        | [] -> None
        | opens -> Some (flag_directive (Ocaml_flags.open_flags opens))
      in
      let parameter_flags =
        match parameters with
        | [] -> None
        | params ->
          Some
            (flag_directive
               (List.concat_map params ~f:(fun m ->
                  [ "-parameter"; Module_name.to_string m ])))
      in
      List.filter_opt [ base_flags; pp_flags; open_flags; parameter_flags ]
    in
    let unit_name = [ make_directive "UNIT_NAME" (Sexp.Atom unit_name) ] in
    let suffixes =
      List.filter_map extensions ~f:(fun x ->
        let open Option.O in
        let+ impl, intf = get_ext x in
        make_directive "SUFFIX" (Sexp.Atom (Printf.sprintf "%s %s" impl intf)))
    in
    let reader =
      match reader with
      | Some reader ->
        [ make_directive
            "READER"
            (Sexp.List (Nonempty_list.to_list_map reader ~f:(fun r -> Sexp.Atom r)))
        ]
      | None -> []
    in
    let ppx_cache =
      match pp_deps with
      | None -> []
      | Some pp_deps ->
        Path.Set.to_list_map
          ~f:(fun pp_dep -> make_directive "PPX_DEPS" (Atom (serialize_path pp_dep)))
          pp_deps
        @ [ Sexp.List [ Atom "USE_PPX_CACHE" ] ]
    in
    Sexp.List
      (List.concat
         [ index_files
         ; stdlib_dir
         ; source_root
         ; exclude_query_dir
         ; obj_dirs
         ; cmt_dirs
         ; src_dirs
         ; hidden_obj_dirs
         ; hidden_src_dirs
         ; flags
         ; unit_name
         ; suffixes
         ; reader
         ; ppx_cache
         ])
  ;;

  let quote_for_dot_merlin s =
    let s =
      if Sys.win32
      then
        (* We need this hack because merlin unescapes backslashes (except when
           protected by single quotes). It is only a problem on windows because
           Filename.quote is using double quotes. *)
        String.escape_only '\\' s
      else s
    in
    if String.need_quoting s then Filename.quote s else s
  ;;

  let to_dot_merlin
        { stdlib_dir
        ; source_root
        ; pp_deps
        ; flags = _
        ; obj_dirs
        ; cmt_dirs
        ; src_dirs
        ; hidden_obj_dirs
        ; hidden_src_dirs
        ; extensions
        ; indexes
        ; parameters
        }
        ~pp_configs
        ~flags
    =
    let b = Buffer.create 256 in
    let printf = Printf.bprintf b in
    let print s = Buffer.add_string b s in
    print "EXCLUDE_QUERY_DIR\n";
    Option.iter stdlib_dir ~f:(fun stdlib_dir ->
      printf "STDLIB %s\n" (serialize_path stdlib_dir));
    printf "SOURCE_ROOT %s\n" (serialize_path source_root);
    Path.Set.iter obj_dirs ~f:(fun p -> printf "B %s\n" (serialize_path p));
    Path.Set.iter cmt_dirs ~f:(fun p -> printf "CMT %s\n" (serialize_path p));
    Path.Set.iter src_dirs ~f:(fun p -> printf "S %s\n" (serialize_path p));
    Path.Set.iter hidden_obj_dirs ~f:(fun p -> printf "BH %s\n" (serialize_path p));
    Path.Set.iter hidden_src_dirs ~f:(fun p -> printf "SH %s\n" (serialize_path p));
    List.iter indexes ~f:(fun p -> printf "INDEX %s\n" (serialize_path p));
    List.iter extensions ~f:(fun x ->
      Option.iter (get_ext x) ~f:(fun (impl, intf) ->
        printf "SUFFIX %s\n" (Printf.sprintf "%s %s" impl intf)));
    Option.iter pp_deps ~f:(fun pp_deps ->
      Path.Set.iter pp_deps ~f:(fun s -> printf "PPX_DEPS %s\n" (serialize_path s));
      print "USE_PPX_CACHE\n");
    (* We print all FLG directives as comments *)
    List.iter
      pp_configs
      ~f:
        (Module_reference.Per_item.fold ~init:() ~f:(fun pp () ->
           Option.iter pp ~f:(fun { flag; args } ->
             printf "# FLG %s\n" (Pp_kind.to_flag flag ^ " " ^ quote_for_dot_merlin args))));
    List.iter flags ~f:(fun flags ->
      match flags with
      | [] -> ()
      | flags ->
        print "# FLG";
        List.iter flags ~f:(fun f -> printf " %s" (quote_for_dot_merlin f));
        print "\n");
    let () =
      match parameters with
      | [] -> ()
      | params ->
        print "# FLG";
        List.iter params ~f:(fun f -> printf " -parameter %s" (Module_name.to_string f));
        print "\n"
    in
    Buffer.contents b
  ;;

  type match_kind =
    | Exact_or_copy
    | Without_extension

  type file_configuration =
    { mode : Compilation_mode.t
    ; is_default : bool
    ; kind : Ml_kind.t
    ; counterpart : Path.t option
    ; directives : Sexp.t
    }

  let directives
        { pp_config; config; _ }
        { module_config = { module_path; unit_name; opens; _ }; reader; _ }
    =
    let pp = Module_reference.Per_item.find pp_config module_path in
    to_sexp ~unit_name ~opens ~pp ~reader config
  ;;

  let get_configuration { per_file_config; for_; _ } ~file ~allow_ambiguous =
    let open Option.O in
    let* match_kind, ({ kind; _ } as module_config) =
      let find file =
        match Path.Build.Map.find per_file_config file with
        | Some { kind = None; _ } when not allow_ambiguous -> None
        | config -> config
      in
      match find file with
      | Some config -> Some (Exact_or_copy, config)
      | None ->
        (match Copy_line_directive.DB.follow file |> List.filter_map ~f:find with
         | config :: rest ->
           let same_source { module_config; kind; _ } =
             String.equal config.module_config.unit_name module_config.unit_name
             &&
             match config.kind, kind with
             | None, None | Some Impl, Some Impl | Some Intf, Some Intf -> true
             | _ -> false
           in
           if allow_ambiguous || List.for_all rest ~f:same_source
           then Some (Exact_or_copy, config)
           else None
         | [] ->
           (* Fallback to handle preprocessed files (where the preprocessor has
              the file extensison changed).

              We choose to fallback by a lookup by filename without extension.

              This is too rough but, really, preprocessors should emit copy
              line directives instead and then Dune should have the database
              similar to Copy_line_directive to handle this. *)
           let+ ({ module_config = { sources; _ }; _ } as fallback) =
             Path.Build.Map.find per_file_config (remove_extension file)
           in
           let basename = Path.Build.basename file |> Filename.to_string in
           let _, matching_sources =
             List.fold_left
               sources
               ~init:(0, [])
               ~f:(fun ((length, matches) as acc) ({ path; _ } as source) ->
                 let extension = source_extension ~for_ path in
                 let extension =
                   (* [Module.pped] inserts ".pp" before the final extension. *)
                   match String.rsplit2 extension ~on:'.' with
                   | None -> extension
                   | Some (prefix, suffix) ->
                     let preprocessed = prefix ^ ".pp." ^ suffix in
                     if String.ends_with basename ~suffix:preprocessed
                     then preprocessed
                     else extension
                 in
                 if
                   String.is_empty extension
                   || not (String.ends_with basename ~suffix:extension)
                 then acc
                 else (
                   let source_length = String.length extension in
                   match Int.compare source_length length with
                   | Lt -> acc
                   | Eq -> length, source :: matches
                   | Gt -> source_length, [ source ]))
           in
           let matching_sources =
             match matching_sources with
             | _ :: _ -> matching_sources
             | [] ->
               let extension =
                 Path.Build.extension file |> Filename.Extension.Or_empty.to_string
               in
               List.filter sources ~f:(fun { path; _ } ->
                 String.equal
                   extension
                   (Path.Build.extension path |> Filename.Extension.Or_empty.to_string))
           in
           let config =
             match matching_sources with
             | [ { path; _ } ] -> find path |> Option.value ~default:fallback
             | _ -> fallback
           in
           Without_extension, config)
    in
    match allow_ambiguous, kind with
    | false, None -> None
    | true, _ | false, Some _ -> Some (match_kind, module_config)
  ;;

  let matching_configurations =
    let rec loop configurations ~file ~allow_ambiguous ~exact ~without_extension =
      match configurations with
      | [] ->
        (match exact with
         | _ :: _ -> List.rev exact
         | [] -> List.rev without_extension)
      | (is_default, configuration) :: configurations ->
        (match get_configuration configuration ~file ~allow_ambiguous with
         | None -> loop configurations ~file ~allow_ambiguous ~exact ~without_extension
         | Some (Exact_or_copy, module_config) ->
           let match_ = is_default, configuration, module_config in
           loop
             configurations
             ~file
             ~allow_ambiguous
             ~exact:(match_ :: exact)
             ~without_extension
         | Some (Without_extension, module_config) ->
           let match_ = is_default, configuration, module_config in
           loop
             configurations
             ~file
             ~allow_ambiguous
             ~exact
             ~without_extension:(match_ :: without_extension))
    in
    fun (default :: alternatives : t) ~file ~allow_ambiguous ->
      let configurations =
        (true, default)
        :: List.map alternatives ~f:(fun configuration -> false, configuration)
      in
      loop configurations ~file ~allow_ambiguous ~exact:[] ~without_extension:[]
  ;;

  let configurations t ~file =
    let to_file_configuration
          ( is_default
          , ({ for_; _ } as configuration)
          , ({ kind; has_counterpart; module_config = { sources; _ }; _ } as module_config :
              file_config) )
      =
      let open Option.O in
      let+ kind = kind in
      let counterpart =
        match configuration.counterpart_src_dirs with
        | None ->
          if not has_counterpart
          then None
          else
            List.find_map sources ~f:(fun { path; kind = source_kind; _ } ->
              match kind, source_kind with
              | Ml_kind.Impl, Ml_kind.Intf | Intf, Impl ->
                Some (Path.build path |> Path.drop_optional_build_context)
              | Impl, Impl | Intf, Intf -> None)
        | Some more_src_dirs_set ->
          List.find_map sources ~f:(fun { path; kind = source_kind; _ } ->
            match kind, source_kind with
            | Ml_kind.Impl, Ml_kind.Intf | Intf, Impl ->
              let src = Path.Build.drop_build_context_exn path in
              if
                Path.Source.Set.mem more_src_dirs_set (Path.Source.parent_exn src)
                && Fpath.exists (Path.to_absolute_filename (Path.source src))
              then Some (Path.source src)
              else None
            | Impl, Impl | Intf, Intf -> None)
      in
      { mode = for_
      ; is_default
      ; kind
      ; counterpart
      ; directives = directives configuration module_config
      }
    in
    matching_configurations t ~file ~allow_ambiguous:false
    |> List.filter_map ~f:to_file_configuration
    |> Nonempty_list.of_list
  ;;

  let get t ~file =
    match matching_configurations t ~file ~allow_ambiguous:true with
    | (_, configuration, module_config) :: _ ->
      Some (directives configuration module_config)
    | [] -> None
  ;;

  let dump_entries ({ per_file_config; _ } as configuration) : Dump_entry.t list =
    Path.Build.Map.to_list per_file_config
    |> List.map
         ~f:
           (fun
             (source_path, ({ module_config = { module_path; _ }; _ } as module_config))
           ->
           let module_name = Nonempty_list.last module_path in
           let config = directives configuration module_config in
           Dump_entry.{ module_name; source_path; config })
  ;;

  let print_entry (Dump_entry.{ module_name; source_path; config } : Dump_entry.t) =
    let open Pp.O in
    let pp =
      Pp.hvbox
        (Pp.textf
           "%s: %s"
           (Module_name.to_string module_name)
           (Path.Build.to_string source_path))
      ++ Pp.newline
      ++ Pp.vbox (Sexp.pp config)
    in
    Format.printf "%a%a@." Format.pp_set_margin 1000 Pp.to_fmt pp
  ;;

  let print_config = function
    | Error msg -> Printf.eprintf "%s\n" msg
    | Ok configurations ->
      Nonempty_list.to_list_map configurations ~f:dump_entries
      |> List.concat
      |> List.iter ~f:print_entry
  ;;

  let print_file path = load_file path |> print_config

  let print_configs format configs =
    match format with
    | `Text -> List.iter configs ~f:print_config
    | `Json ->
      (match
         Result.List.map configs ~f:(function
           | Error msg -> Error msg
           | Ok configurations ->
             Ok (Nonempty_list.to_list_map configurations ~f:dump_entries |> List.concat))
       with
       | Error msg -> Printf.eprintf "%s\n" msg
       | Ok entries ->
         let entries = List.concat entries in
         Json.list (List.map entries ~f:Dump_entry.to_json)
         |> Json.to_string
         |> print_endline)
  ;;

  let print_files format paths = List.map paths ~f:load_file |> print_configs format

  let print_generic_dot_merlin_configs configs =
    match Result.List.map configs ~f:(Result.map ~f:Nonempty_list.hd) with
    | Error msg -> Printf.eprintf "%s\n" msg
    | Ok [] -> Printf.eprintf "No merlin configuration found.\n"
    | Ok (init :: tl) ->
      let config, pp_configs, flags =
        (* We merge what is easy to merge and keep the first configuration's defaults. *)
        List.fold_left
          tl
          ~init:(init.config, [ init.pp_config ], [ init.config.flags ])
          ~f:(fun (acc, pp_configs, flags) { pp_config; config; _ } ->
            ( { acc with
                obj_dirs = Path.Set.union acc.obj_dirs config.obj_dirs
              ; cmt_dirs = Path.Set.union acc.cmt_dirs config.cmt_dirs
              ; src_dirs = Path.Set.union acc.src_dirs config.src_dirs
              ; hidden_obj_dirs =
                  Path.Set.union acc.hidden_obj_dirs config.hidden_obj_dirs
              ; hidden_src_dirs =
                  Path.Set.union acc.hidden_src_dirs config.hidden_src_dirs
              ; extensions = config.extensions @ acc.extensions
              ; indexes = config.indexes @ acc.indexes
              ; pp_deps = union_pp_deps config.pp_deps acc.pp_deps
              }
            , pp_config :: pp_configs
            , config.flags :: flags ))
      in
      Printf.printf "%s\n" (to_dot_merlin config ~pp_configs ~flags)
  ;;

  let print_generic_dot_merlin paths =
    List.map paths ~f:load_file |> print_generic_dot_merlin_configs
  ;;
end

module Write = struct
  module Spec = struct
    type ('path, 'target) t = Processed.Unindexed.t Nonempty_list.t * Digest.t * 'target

    let name = "write-merlin-conf"
    let version = 1
    let runs_process = false
    let can_run_in_action_runner = false
    let is_useful_to_memoize = true
    let bimap (configurations, digest, target) _path f = configurations, digest, f target

    let encode (_, digest, target) _path target_to_sexp : Sexp.t =
      List [ target_to_sexp target; Atom (Digest.to_string digest) ]
    ;;

    let action (configurations, _, target) ~ectx:_ ~eenv:_ =
      Processed.Persist.dump (Path.build target) configurations;
      Fiber.return ()
    ;;
  end

  module A = Action_ext.Make (Spec)

  let action configurations_with_digests ~target =
    let configurations = Nonempty_list.map configurations_with_digests ~f:fst in
    let without_indexes =
      Nonempty_list.map
        configurations
        ~f:(fun ({ Processed.Unindexed.config; _ } as configuration) ->
          { configuration with config = { config with indexes = [] } })
    in
    let content = Processed.Persist.to_string without_indexes in
    let index_digests = Nonempty_list.to_list_map configurations_with_digests ~f:snd in
    let digest =
      let d = Digest.Manual.create () in
      Digest.Manual.string d content;
      Digest.Manual.list d index_digests ~f:Digest.Manual.digest;
      Digest.Manual.get d
    in
    A.action (configurations, digest, target)
  ;;
end

let compilation_mode_to_string = function
  | Compilation_mode.Ocaml -> "ocaml"
  | Melange -> "melange"
;;

module Write_project_db = struct
  type payload =
    { ctx : Context_name.t
    ; mode : Compilation_mode.t
    ; project_root : Path.Source.t
    ; context_info : Merlin_db.Context_info.t
    ; indexes : Path.t list
    ; dialects : Merlin_db.Dialect_info.t
    ; digest : Digest.t
    }

  module Spec = struct
    type (_, _) t = payload

    let name = "write-merlin-db-project"
    let version = 1
    let runs_process = false
    let can_run_in_action_runner = false
    let is_useful_to_memoize = false
    let bimap t _path _target = t

    let encode { ctx; mode; project_root; digest; _ } _path _target : Sexp.t =
      List
        [ Atom (Context_name.to_string ctx)
        ; Atom (compilation_mode_to_string mode)
        ; Atom (Path.Source.to_string project_root)
        ; Atom (Digest.to_string digest)
        ]
    ;;

    let action
          { ctx; mode; project_root; context_info; indexes; dialects; digest = _ }
          ~ectx:_
          ~eenv:_
      =
      Merlin_db.write_project
        (Merlin_db.default_rw ())
        ~ctx
        ~mode
        ~project_root
        ~context_info
        ~indexes
        ~dialects;
      Fiber.return ()
    ;;
  end

  module A = Action_ext.Make (Spec)

  let action ~ctx ~mode ~project_root ~context_info ~indexes ~indexes_digest ~dialects =
    let digest =
      let d = Digest.Manual.create () in
      Merlin_db.Context_info.digest d context_info;
      Digest.Manual.digest d indexes_digest;
      Merlin_db.Dialect_info.digest d dialects;
      Digest.Manual.get d
    in
    A.action { ctx; mode; project_root; context_info; indexes; dialects; digest }
    |> Action.Full.make
         ~can_go_in_shared_cache:false
         ~sandbox:Sandbox_config.no_sandboxing
  ;;
end

module Write_stanza_db = struct
  type payload =
    { ctx : Context_name.t
    ; dir : Path.Source.t
    ; ident : string
    ; melange_stdlib_dir : Path.t option
    ; libs : (Compilation_mode.t * string * Merlin_db.Lib_entry.t) list
    ; stanza : Merlin_db.Stanza.t
    ; digest : Digest.t
    }

  module Spec = struct
    type (_, _) t = payload

    let name = "write-merlin-db-stanza"
    let version = 1
    let runs_process = false
    let can_run_in_action_runner = false
    let is_useful_to_memoize = false
    let bimap t _path _target = t

    let encode { ctx; dir; ident; digest; _ } _path _target : Sexp.t =
      List
        [ Atom (Context_name.to_string ctx)
        ; Atom (Path.Source.to_string dir)
        ; Atom ident
        ; Atom (Digest.to_string digest)
        ]
    ;;

    let action
          { ctx; dir; ident; melange_stdlib_dir; libs; stanza; digest = _ }
          ~ectx:_
          ~eenv:_
      =
      Merlin_db.write_stanza
        (Merlin_db.default_rw ())
        ~ctx
        ~dir
        ~ident
        ~melange_stdlib_dir
        ~libs
        ~stanza;
      Fiber.return ()
    ;;
  end

  module A = Action_ext.Make (Spec)

  let action ~ctx ~dir ~ident ~melange_stdlib_dir ~libs ~stanza =
    let digest =
      let d = Digest.Manual.create () in
      Merlin_db.Stanza.digest d stanza;
      Digest.Manual.option d melange_stdlib_dir ~f:(fun d p ->
        Digest.Manual.string d (Path.to_string p));
      Digest.Manual.list d libs ~f:(fun d (mode, key, entry) ->
        Digest.Manual.string d (compilation_mode_to_string mode);
        Digest.Manual.string d key;
        Merlin_db.Lib_entry.digest d entry);
      Digest.Manual.get d
    in
    A.action { ctx; dir; ident; melange_stdlib_dir; libs; stanza; digest }
    |> Action.Full.make
         ~can_go_in_shared_cache:false
         ~sandbox:Sandbox_config.no_sandboxing
  ;;
end

let obj_dir_of_lib kind mode obj_dir =
  (match kind, mode with
   | `Private, Compilation_mode.Ocaml -> Obj_dir.byte_dir
   | `Private, Melange -> Obj_dir.melange_dir
   | `Public, Ocaml -> Obj_dir.public_cmi_ocaml_dir
   | `Public, Melange -> Obj_dir.public_cmi_melange_dir)
    obj_dir
;;

module Unprocessed = struct
  (* We store separate information for each "module". These information do not
     reflect the actual content of the Merlin configuration yet but are needed
     for its elaboration by [process]. *)
  type config =
    { stdlib_dir : Path.t
    ; direct_requires : Lib.t list Resolve.Memo.t
    ; requires_compile : Lib.t list Resolve.Memo.t
    ; requires_hidden : Lib.t list Resolve.Memo.t
    ; flags : string list Action_builder.t
    ; preprocess :
        Preprocess.Without_instrumentation.t Preprocess.t Module_reference.Per_item.t
    ; preprocessor_deps : Dep_conf.t list
    ; libname : Lib_name.Local.t option
    ; obj_dir : Path.Build.t Obj_dir.t
    ; objs_dirs : Path.Set.t
    ; extensions : string option Ml_kind.Dict.t list
    ; readers : string Nonempty_list.t String.Map.t
    ; for_ : Compilation_mode.t
    ; parameters : Module_name.t list Resolve.t
    }

  type t =
    { ident : Merlin_ident.t
    ; config : config
    ; modules : Modules.With_vlib.t
    }

  let make
        ~direct_requires
        ~requires_compile
        ~requires_hidden
        ~stdlib_dir
        ~flags
        ~preprocess
        ~preprocessor_deps
        ~libname
        ~modules
        ~obj_dir
        ~dialects
        ~ident
        ~for_
        ~parameters
    =
    (* Merlin shouldn't cause the build to fail, so we just ignore errors *)
    let objs_dirs =
      Path.Set.singleton @@ obj_dir_of_lib `Private for_ (Obj_dir.of_local obj_dir)
    in
    let flags =
      Ocaml_flags.get
        flags
        (match for_ with
         | Melange -> Melange
         | Ocaml -> Ocaml Byte)
    in
    let { Dialect.DB.extensions; readers } = Dialect.DB.for_merlin dialects ~for_ in
    let config =
      { stdlib_dir
      ; for_
      ; direct_requires
      ; requires_compile
      ; requires_hidden
      ; flags
      ; preprocess
      ; preprocessor_deps
      ; libname
      ; obj_dir
      ; objs_dirs
      ; extensions
      ; readers
      ; parameters
      }
    in
    { ident; config; modules }
  ;;

  let encode_command =
    let quote_if_needed s = if String.need_quoting s then Filename.quote s else s in
    fun ~bin ~args ->
      Path.to_absolute_filename bin :: args
      |> List.map ~f:quote_if_needed
      |> String.concat ~sep:" "
  ;;

  let pp_flag_of_action ~expander ~loc ~action : Processed.pp_flag option Action_builder.t
    =
    match (action : Dune_lang.Action.t) with
    | Run args ->
      (match
         let open Option.O in
         let* args, input_file = List.destruct_last args in
         match input_file with
         | Slang.Literal input_file ->
           if String_with_vars.is_pform input_file (Var Input_file)
           then Some args
           else None
         | _ -> None
       with
       | None -> Action_builder.return None
       | Some args ->
         let open Action_builder.O in
         let+ action =
           let action = Action_unexpanded.Run args in
           let chdir = Expander.context expander |> Context_name.build_dir in
           Action_unexpanded.expand_no_targets
             ~loc
             ~expander
             ~deps:[]
             ~chdir
             ~what:"preprocessing actions"
             action
             Sandbox_config.no_special_requirements
         in
         let pp_of_action exe args =
           match exe with
           | Error _ -> None
           | Ok bin ->
             let args =
               let args = Appendable_list.to_list args in
               encode_command ~bin ~args
             in
             Some { Processed.flag = Processed.Pp_kind.Pp; args }
         in
         (match action.action with
          | Run { prog; args; can_run_in_action_runner = _ } -> pp_of_action prog args
          | Chdir (_, Run { prog; args; can_run_in_action_runner = _ }) ->
            pp_of_action prog args
          | Chdir (_, Chdir (_, Run { prog; args; can_run_in_action_runner = _ })) ->
            pp_of_action prog args
          | _ -> None))
    | _ -> Action_builder.return None
  ;;

  let pp_flags ctx ~for_ ~expander lib_name preprocess
    : Processed.pp_flag option Action_builder.t
    =
    match preprocess with
    | Preprocess.No_preprocessing -> Action_builder.return None
    | Action _ | Pps _ | Future_syntax _ ->
      let open Action_builder.O in
      let* ocaml = Action_builder.of_memo (Context.ocaml ctx) in
      (match Preprocess.remove_future_syntax preprocess ~for_:Merlin ocaml.version with
       | Action (loc, (action : Dune_lang.Action.t)) ->
         pp_flag_of_action ~expander ~loc ~action
       | No_preprocessing -> Action_builder.return None
       | Pps { loc; pps; flags; staged = _ } ->
         let open Action_builder.O in
         let+ exe, flags =
           let* scope =
             Expander.dir expander |> Scope.DB.find_by_dir |> Action_builder.of_memo
           in
           Ppx_driver.get_ppx_driver ctx ~for_ ~loc ~expander ~lib_name ~flags ~scope pps
         in
         let args = encode_command ~bin:(Path.build exe) ~args:("--as-ppx" :: flags) in
         Some { Processed.flag = Processed.Pp_kind.Ppx; args })
  ;;

  let local_src_dirs =
    let module Key = struct
      module Super_context = Super_context.As_memo_key

      type t = Super_context.t * Lib.Local.t * Compilation_mode.t

      let equal =
        Tuple.T3.equal Super_context.equal Lib.Local.equal Compilation_mode.equal
      ;;

      let hash = Tuple.T3.hash Super_context.hash Lib.Local.hash Poly.hash

      let repr =
        Repr.triple
          (Repr.abstract Super_context.to_dyn)
          (Repr.abstract Lib.Local.to_dyn)
          Compilation_mode.repr
      ;;

      let to_dyn = Repr.to_dyn repr
    end
    in
    let local =
      Memo.create
        "merlin-src-dirs"
        ~input:(module Key)
        ~cutoff:Path.Set.equal
        (fun (sctx, lib, for_) ->
           Dir_contents.modules_of_local_lib sctx lib ~for_
           >>| Modules.source_dirs
           >>| Path.Set.map ~f:Path.drop_optional_build_context)
    in
    fun sctx lib ~for_ -> Memo.exec local (sctx, lib, for_)
  ;;

  module Per_item_action_builder =
    Module_reference.Per_item.Make_monad_traversals (Action_builder)

  (* Evaluates [builder] and returns the files it depends on, to be given to
     Merlin as [PPX_DEPS]. Returns [None] when some dependencies cannot be
     expressed as files, in which case Merlin's PPX cache must be disabled. *)
  let ppx_deps_of_builder builder =
    Action_builder.dyn_memo_deps
      (let open Memo.O in
       let+ x, facts = Action_builder.evaluate_and_collect_facts builder in
       let only_files =
         Dep.Map.for_alli facts ~f:(fun dep _ ->
           match (dep : Dep.t) with
           | File _ | File_selector _ -> true
           | Env _ | Alias _ | Universe -> false)
       in
       let pp_deps =
         Option.some_if only_files (Dep.Facts.paths facts ~expand_aliases:false)
       in
       Dep.Map.map facts ~f:ignore, (x, pp_deps))
  ;;

  let pp_config t ctx ~expander =
    Per_item_action_builder.map
      t.config.preprocess
      ~f:(pp_flags ctx ~for_:t.config.for_ ~expander t.config.libname)
  ;;

  (* Like [pp_config], but also returns the dependencies of the PPX rewriters
     (see [ppx_deps_of_builder]). *)
  let pp_config_and_deps t ctx ~expander =
    let open Action_builder.O in
    let+ pp_config_and_deps =
      Per_item_action_builder.map t.config.preprocess ~f:(fun preprocess ->
        let pp_flag =
          pp_flags ctx ~for_:t.config.for_ ~expander t.config.libname preprocess
        in
        match preprocess with
        | Pps _ -> ppx_deps_of_builder pp_flag
        | No_preprocessing | Action _ | Future_syntax _ ->
          (* Merlin never caches the output of [-pp] preprocessors, so their
             dependencies are irrelevant to its PPX cache. *)
          let+ pp_flag = pp_flag in
          pp_flag, Some Path.Set.empty)
    in
    ( Module_reference.Per_item.map pp_config_and_deps ~f:fst
    , Module_reference.Per_item.fold
        pp_config_and_deps
        ~init:(Some Path.Set.empty)
        ~f:(fun (_, pp_deps) acc -> Processed.union_pp_deps pp_deps acc) )
  ;;

  let add_lib_dirs sctx ~for_ libs =
    let cmi_kind : Lib_mode.Cm_kind.t =
      match for_ with
      | Compilation_mode.Ocaml -> Ocaml Cmi
      | Melange -> Melange Cmi
    in
    let local_libs, installed_src_dirs, obj_dirs, cmt_dirs =
      List.fold_left
        libs
        ~init:([], [], [], [])
        ~f:(fun (local_libs, src_dirs, obj_dirs, cmt_dirs) lib ->
          let info = Lib.info lib in
          let obj_dir = Lib_info.obj_dir info in
          let public_obj_dir = obj_dir_of_lib `Public for_ obj_dir in
          let obj_dirs = public_obj_dir :: obj_dirs in
          let cmt_dir = Obj_dir.cm_dir obj_dir cmi_kind Public in
          let cmt_dirs =
            if Path.equal public_obj_dir cmt_dir then cmt_dirs else cmt_dir :: cmt_dirs
          in
          match Lib.Local.of_lib lib with
          | None ->
            let src_dirs = Lib_info.src_dir info :: src_dirs in
            local_libs, src_dirs, obj_dirs, cmt_dirs
          | Some lib -> lib :: local_libs, src_dirs, obj_dirs, cmt_dirs)
    in
    let installed_src_dirs = Path.Set.of_list installed_src_dirs in
    let obj_dirs = Path.Set.of_list obj_dirs in
    let cmt_dirs = Path.Set.of_list cmt_dirs in
    let dirs =
      let+ src_dirs =
        Memo.map_reduce
          (List.rev local_libs)
          ~empty:Path.Set.empty
          ~combine:Path.Set.union
          ~f:(fun lib -> local_src_dirs sctx lib ~for_)
      in
      Path.Set.union src_dirs installed_src_dirs, obj_dirs, cmt_dirs
    in
    Action_builder.of_memo dirs
  ;;

  let eval_preprocessor_deps ~expander = function
    | [] -> Action_builder.return ((), Some Path.Set.empty)
    | _ :: _ as preprocessor_deps ->
      let open Action_builder.O in
      let env, _sandbox =
        Dep_conf_eval.unnamed
          Sandbox_config.no_special_requirements
          ~expander
          preprocessor_deps
      in
      let* _, deps =
        Action_builder.of_memo (Action_builder.evaluate_and_collect_deps env)
      in
      if
        Dep.Set.for_all deps ~f:(function
          | File _ | File_selector _ -> true
          | Env _ | Alias _ | Universe -> false)
      then ppx_deps_of_builder (Action_builder.ignore env)
      else Action_builder.return ((), None)
  ;;

  let with_melange_lib ~context ~expander ~for_ libs =
    let open Memo.O in
    match for_ with
    | Compilation_mode.Ocaml -> Memo.return libs
    | Melange ->
      let* scope = Scope.DB.find_by_dir (Expander.dir expander) in
      Lib.DB.find (Scope.libs scope) (Lib_name.of_string "melange")
      >>= (function
       | None -> Memo.return libs
       | Some lib ->
         let+ melange_libs =
           let* linking =
             let+ ocaml = Context.ocaml context in
             Dune_project.implicit_transitive_deps (Scope.project scope) ocaml.version
             |> Dune_project.Implicit_transitive_deps.to_bool
           in
           Lib.closure [ lib ] ~linking ~for_
           |> Resolve.Memo.peek
           >>| function
           | Ok libs -> libs
           | Error _ -> []
         in
         List.concat [ libs; melange_libs ])
  ;;

  let process
        ({ modules
         ; ident = _
         ; config =
             { stdlib_dir
             ; extensions
             ; readers
             ; flags
             ; obj_dir = _
             ; objs_dirs
             ; direct_requires = _
             ; requires_compile
             ; requires_hidden
             ; preprocess = _
             ; preprocessor_deps
             ; libname = _
             ; for_
             ; parameters
             }
         } as t)
        sctx
        ~dir
        ~more_src_dirs
        ~expander
    =
    let open Action_builder.O in
    let context = Super_context.context sctx in
    let* pp_config, pp_config_deps = pp_config_and_deps t context ~expander in
    let* (), preprocessor_deps = eval_preprocessor_deps ~expander preprocessor_deps in
    let pp_deps = Processed.union_pp_deps pp_config_deps preprocessor_deps in
    let+ config, indexes_digest =
      let* stdlib_dir =
        Action_builder.of_memo
        @@
        match for_ with
        | Ocaml -> Memo.return (Some stdlib_dir)
        | Melange ->
          let open Memo.O in
          Melange_binary.where sctx ~loc:None ~dir
          >>| (function
           | [] -> None
           | stdlib_dir :: _ -> Some stdlib_dir)
      in
      let* requires_compile =
        Action_builder.of_memo
          (let open Memo.O in
           let* requires_compile =
             Resolve.Memo.peek requires_compile >>| Result.value ~default:[]
           in
           with_melange_lib ~context ~expander ~for_ requires_compile)
      in
      let+ flags = flags
      and+ indexes, indexes_digest = Ocaml_index.context_indexes context ~for_
      and+ use_hidden_includes =
        let+ ocaml = Action_builder.of_memo (Context.ocaml context) in
        Ocaml.Version.supports_hidden_includes ocaml.version
      and+ deps_src_dirs, deps_obj_dirs, deps_cmt_dirs =
        add_lib_dirs sctx ~for_ requires_compile
      and+ hidden_src_dirs, hidden_obj_dirs, hidden_cmt_dirs =
        let* requires_hidden =
          Resolve.Memo.peek requires_hidden
          |> Memo.map ~f:(Result.value ~default:[])
          |> Action_builder.of_memo
        in
        add_lib_dirs sctx ~for_ requires_hidden
      in
      let parameters = Resolve.peek parameters |> Result.value ~default:[] in
      let src_dirs =
        Path.Set.of_list_map ~f:Path.source more_src_dirs |> Path.Set.union deps_src_dirs
      in
      let obj_dirs = Path.Set.union deps_obj_dirs objs_dirs in
      let cmt_dirs = Path.Set.union deps_cmt_dirs hidden_cmt_dirs in
      let hidden_obj_dirs =
        if use_hidden_includes
        then Path.Set.union hidden_obj_dirs cmt_dirs
        else hidden_obj_dirs
      in
      let source_root = Path.Source.root |> Path.source in
      ( { Processed.stdlib_dir
        ; source_root
        ; src_dirs
        ; obj_dirs
        ; cmt_dirs
        ; hidden_src_dirs
        ; hidden_obj_dirs
        ; flags
        ; extensions
        ; indexes
        ; parameters
        ; pp_deps
        }
      , indexes_digest )
    and+ source_dirs =
      Action_builder.of_memo
        (let open Memo.O in
         let+ dirs = Memo.List.filter_map more_src_dirs ~f:Source_tree.find_dir in
         List.fold_left dirs ~init:Path.Source.Map.empty ~f:(fun dirs dir ->
           Path.Source.Map.set
             dirs
             (Source_tree.Dir.path dir)
             (Source_tree.Dir.filenames dir)))
    in
    let module_configs =
      modules
      |> Modules.With_vlib.drop_vlib
      |> Modules.fold ~init:[] ~f:(fun m init ->
        let sources =
          let source kind =
            match Module.source m ~ml_kind:kind with
            | None -> None
            | Some source ->
              let path = Module.File.original_path source |> Path.as_in_build_dir_exn in
              let counterpart_kind =
                match kind with
                | Ml_kind.Impl -> Ml_kind.Intf
                | Intf -> Ml_kind.Impl
              in
              let has_counterpart =
                match Module.source m ~ml_kind:counterpart_kind with
                | None -> false
                | Some source ->
                  let source =
                    Module.File.original_path source
                    |> Path.drop_optional_build_context_src_exn
                  in
                  (match
                     Path.Source.Map.find source_dirs (Path.Source.parent_exn source)
                   with
                   | None -> false
                   | Some files ->
                     Filename.Array.Set.mem files (Path.Source.basename source))
              in
              Some { Processed.path; kind; has_counterpart }
          in
          match source Impl, source Intf with
          | None, None -> []
          | Some source, None | None, Some source -> [ source ]
          | ( Some ({ path = impl; _ } as impl_source)
            , Some ({ path = intf; _ } as intf_source) ) ->
            (* Preserve the legacy fallback preference for later filenames. *)
            (match Path.Build.compare impl intf with
             | Eq -> [ impl_source ]
             | Lt -> [ impl_source; intf_source ]
             | Gt -> [ intf_source; impl_source ])
        in
        match sources with
        | [] -> init
        | _ :: _ ->
          let module_path = Module.path m in
          let unit_name = Module_name.Unique.to_string (Module.obj_name m) in
          let opens = Modules.With_vlib.local_open modules m in
          { Processed.opens; module_path; unit_name; sources } :: init)
    in
    ( { Processed.Unindexed.config
      ; modules = module_configs
      ; pp_config
      ; readers
      ; for_ = t.config.for_
      }
    , indexes_digest )
  ;;

  let local_lib_key ~src_dir name =
    "L:" ^ Path.Source.to_string src_dir ^ "\000" ^ Lib_name.to_string name
  ;;

  let lib_key_of_lib lib =
    let info = Lib.info lib in
    let name = Lib_info.name info in
    match Lib.Local.of_lib lib with
    | None -> "E:" ^ Lib_name.to_string name
    | Some local_lib ->
      let src_dir =
        Lib.Local.obj_dir local_lib |> Obj_dir.dir |> Path.Build.drop_build_context_exn
      in
      local_lib_key ~src_dir name
  ;;

  let make_lib_entry ~for_ ~obj_dir ~src_dirs ~requires =
    let cmi_kind : Lib_mode.Cm_kind.t =
      match for_ with
      | Compilation_mode.Ocaml -> Ocaml Cmi
      | Melange -> Melange Cmi
    in
    let public_obj_dir = obj_dir_of_lib `Public for_ obj_dir in
    let cmt_dir =
      let cmt_dir = Obj_dir.cm_dir obj_dir cmi_kind Public in
      if Path.equal public_obj_dir cmt_dir then None else Some cmt_dir
    in
    { Merlin_db.Lib_entry.public_obj_dir; cmt_dir; src_dirs; requires }
  ;;

  let merlin_db_alias_of_lib lib =
    match Lib.Local.of_lib lib with
    | None -> Memo.return None
    | Some local_lib ->
      let info = Lib.Local.info local_lib in
      (match Lib_info.kind info with
       | Parameter -> Memo.return None
       | Dune_file _ | Virtual ->
         let dir = Obj_dir.dir (Lib.Local.obj_dir local_lib) in
         let+ scope = Scope.DB.find_by_dir dir in
         if Dune_project.merlin_db (Scope.project scope)
         then
           Some
             (Merlin_ident.merlin_alias dir (Merlin_ident.for_lib (Lib_info.name info)))
         else None)
  ;;

  let direct_libs_for_db t ~context ~expander =
    let open Memo.O in
    let { direct_requires; for_; _ } = t.config in
    let* direct_libs = Resolve.Memo.peek direct_requires >>| Result.value ~default:[] in
    with_melange_lib ~context ~expander ~for_ direct_libs
  ;;

  (* Walk only dependencies that do not have their own merlin-db alias (i.e.
     external/installed libraries, parameter libraries, or local libraries in a
     project with [(merlin_db disable)]). Stops immediately at any local
     merlin-db library and collects its alias instead. *)
  let collect_non_db_libs_and_aliases sctx ~for_ direct_libs =
    let open Memo.O in
    let rec loop visited entries aliases = function
      | [] -> Memo.return (entries, aliases)
      | lib :: rest ->
        let key = lib_key_of_lib lib in
        if String.Set.mem visited key
        then loop visited entries aliases rest
        else (
          let visited = String.Set.add visited key in
          merlin_db_alias_of_lib lib
          >>= function
          | Some alias -> loop visited entries (alias :: aliases) rest
          | None ->
            let info = Lib.info lib in
            let obj_dir = Lib_info.obj_dir info in
            let* src_dirs =
              match Lib.Local.of_lib lib with
              | None -> Memo.return [ Lib_info.src_dir info ]
              | Some local_lib -> local_src_dirs sctx local_lib ~for_ >>| Path.Set.to_list
            in
            let* deps =
              Lib.requires lib ~for_ |> Resolve.Memo.peek >>| Result.value ~default:[]
            in
            let requires = List.map deps ~f:lib_key_of_lib in
            let entry = make_lib_entry ~for_ ~obj_dir ~src_dirs ~requires in
            loop
              visited
              ((for_, key, entry) :: entries)
              aliases
              (List.rev_append deps rest))
    in
    loop String.Set.empty [] [] direct_libs
  ;;

  let process_for_db
        ({ modules
         ; ident
         ; config =
             { stdlib_dir = _
             ; extensions = _
             ; readers = _
             ; flags
             ; obj_dir
             ; objs_dirs
             ; direct_requires = _
             ; requires_compile = _
             ; requires_hidden = _
             ; preprocess = _
             ; preprocessor_deps
             ; libname = _
             ; for_
             ; parameters
             }
         } as t)
        sctx
        ~dir
        ~project
        ~more_src_dirs
        ~expander
        ~deps_lazy
    =
    let open Action_builder.O in
    let context = Super_context.context sctx in
    let project_root = Dune_project.root project in
    let* pp_config, pp_config_deps = pp_config_and_deps t context ~expander in
    let* (), preprocessor_deps = eval_preprocessor_deps ~expander preprocessor_deps in
    let pp_deps = Processed.union_pp_deps pp_config_deps preprocessor_deps in
    let* melange_stdlib_dir =
      match for_ with
      | Ocaml -> Action_builder.return None
      | Melange ->
        Action_builder.of_memo
          (let open Memo.O in
           Melange_binary.where sctx ~loc:None ~dir
           >>| function
           | [] -> None
           | stdlib_dir :: _ -> Some stdlib_dir)
    in
    let+ flags = flags
    and+ implicit_transitive_deps =
      Action_builder.of_memo
        (let open Memo.O in
         let+ ocaml = Context.ocaml context in
         Dune_project.implicit_transitive_deps project ocaml.version)
    and+ direct_requires, non_db_libs, _aliases =
      Action_builder.of_memo (Memo.Lazy.force deps_lazy)
    in
    let parameters = Resolve.peek parameters |> Result.value ~default:[] in
    let modules_without_vlib = Modules.With_vlib.drop_vlib modules in
    let collect_own_src_dirs = Option.is_some (Merlin_ident.lib_name ident) in
    let module_entries, own_src_dirs =
      Modules.fold
        modules_without_vlib
        ~init:([], Path.Set.empty)
        ~f:(fun m (init, src_dirs) ->
          let src_dirs =
            if not collect_own_src_dirs
            then src_dirs
            else (
              let add_source acc kind =
                match Module.source m ~ml_kind:kind with
                | None -> acc
                | Some f ->
                  let dir =
                    Module.File.path f
                    |> Path.parent_exn
                    |> Path.drop_optional_build_context
                  in
                  Path.Set.add acc dir
              in
              add_source (add_source src_dirs Impl) Intf)
          in
          let sources =
            let source kind =
              match Module.source m ~ml_kind:kind with
              | None -> None
              | Some source ->
                let path = Module.File.original_path source |> Path.as_in_build_dir_exn in
                Some { Merlin_db.Source.path; kind }
            in
            match source Impl, source Intf with
            | None, None -> []
            | Some source, None | None, Some source -> [ source ]
            | ( Some ({ path = impl; _ } as impl_source)
              , Some ({ path = intf; _ } as intf_source) ) ->
              (match Path.Build.compare impl intf with
               | Eq -> [ impl_source ]
               | Lt -> [ impl_source; intf_source ]
               | Gt -> [ intf_source; impl_source ])
          in
          match sources with
          | [] -> init, src_dirs
          | _ :: _ ->
            let module_path = Module.path m in
            let unit_name = Module_name.Unique.to_string (Module.obj_name m) in
            let opens = Modules.With_vlib.local_open modules m in
            ( { Merlin_db.Module_entry.opens; module_path; unit_name; sources } :: init
            , src_dirs ))
    in
    let own_lib =
      match Merlin_ident.lib_name ident with
      | None -> []
      | Some name ->
        let src_dir = Path.Build.drop_build_context_exn dir in
        let key = local_lib_key ~src_dir name in
        let entry =
          make_lib_entry
            ~for_
            ~obj_dir:(Obj_dir.of_local obj_dir)
            ~src_dirs:(Path.Set.to_list own_src_dirs)
            ~requires:direct_requires
        in
        [ for_, key, entry ]
    in
    let stanza_entry =
      { Merlin_db.Stanza_entry.for_
      ; project_root
      ; obj_dir = Path.Set.choose_exn objs_dirs
      ; more_src_dirs
      ; direct_requires
      ; implicit_transitive_deps
      ; flags
      ; parameters
      ; pp_config
      ; pp_deps
      ; modules = module_entries
      }
    in
    let libs = List.rev_append own_lib non_db_libs in
    stanza_entry, libs, melange_stdlib_dir
  ;;
end

type group = Unprocessed.t Nonempty_list.t

let group ~default ~alternatives = (default :: alternatives : group)

let dot_merlin_file sctx ~dir ~more_src_dirs ~expander (default :: alternatives : group) =
  let { Unprocessed.ident; _ } = default in
  let merlin_file = Merlin_ident.merlin_file_path dir ident in
  let* () =
    Rules.Produce.Alias.add_deps
      (Alias.make Alias0.check ~dir)
      (Action_builder.path (Path.build merlin_file))
  in
  let configurations =
    let open Action_builder.O in
    let process configuration =
      Unprocessed.process configuration sctx ~dir ~more_src_dirs ~expander
    in
    let+ default = process default
    and+ alternatives = List.map alternatives ~f:process |> Action_builder.all in
    (default :: alternatives : (Processed.Unindexed.t * Digest.t) Nonempty_list.t)
  in
  let action =
    configurations
    |> Action_builder.map ~f:(fun configurations ->
      Write.action configurations ~target:merlin_file |> Action.Full.make)
    |> Action_builder.with_file_targets ~file_targets:[ merlin_file ]
  in
  Super_context.add_rule sctx ~dir action
;;

let dot_merlin_db
      sctx
      ~dir
      ~project
      ~more_src_dirs
      ~expander
      (default :: alternatives : group)
  =
  let { Unprocessed.ident; _ } = default in
  let ctx = Super_context.context sctx in
  let ctx_name = Context.name ctx in
  let src_dir = Path.Build.drop_build_context_exn dir in
  let project_root = Dune_project.root project in
  let project_build_dir = Path.Build.append_source (Context.build_dir ctx) project_root in
  let merlin_alias = Merlin_ident.merlin_alias dir ident in
  let all_configs = default :: alternatives in
  let make_deps_lazy cfg =
    ( cfg
    , Memo.lazy_ ~name:"merlin-db-direct-deps" (fun () ->
        let open Memo.O in
        let* direct_libs = Unprocessed.direct_libs_for_db cfg ~context:ctx ~expander in
        let direct_keys = List.map direct_libs ~f:Unprocessed.lib_key_of_lib in
        let+ non_db_libs, aliases =
          Unprocessed.collect_non_db_libs_and_aliases
            sctx
            ~for_:cfg.Unprocessed.config.for_
            direct_libs
        in
        direct_keys, non_db_libs, aliases) )
  in
  let default_pair = make_deps_lazy default in
  let alt_pairs = List.map alternatives ~f:make_deps_lazy in
  let deps_lazies = default_pair :: alt_pairs in
  let modes =
    let has_ocaml =
      List.exists all_configs ~f:(fun t ->
        Compilation_mode.equal t.Unprocessed.config.for_ Ocaml)
    in
    let has_melange =
      List.exists all_configs ~f:(fun t ->
        Compilation_mode.equal t.Unprocessed.config.for_ Melange)
    in
    List.filter_opt
      [ Option.some_if has_ocaml Compilation_mode.Ocaml
      ; Option.some_if has_melange Compilation_mode.Melange
      ]
  in
  let project_deps =
    List.map modes ~f:(fun mode ->
      Dep.alias (Merlin_ident.merlin_project_alias project_build_dir mode))
  in
  let* () =
    Rules.Produce.Alias.add_deps
      merlin_alias
      (let open Action_builder.O in
       let* deps =
         Action_builder.of_memo
           (let open Memo.O in
            let+ dep_aliases =
              match deps_lazies with
              | [ (_, deps_lazy) ] ->
                let+ _, _, aliases = Memo.Lazy.force deps_lazy in
                [ aliases ]
              | _ ->
                Memo.parallel_map deps_lazies ~f:(fun (_, deps_lazy) ->
                  let+ _, _, aliases = Memo.Lazy.force deps_lazy in
                  aliases)
            in
            List.fold_left dep_aliases ~init:project_deps ~f:(fun acc aliases ->
              List.fold_left aliases ~init:acc ~f:(fun acc a -> Dep.alias a :: acc))
            |> Dep.Set.of_list)
       in
       Action_builder.deps deps)
  in
  let* () =
    Rules.Produce.Alias.add_deps
      (Alias.make Alias0.check ~dir)
      (Action_builder.dep (Dep.alias merlin_alias))
  in
  let action =
    let open Action_builder.O in
    let process (configuration, deps_lazy) =
      Unprocessed.process_for_db
        configuration
        sctx
        ~dir
        ~project
        ~more_src_dirs
        ~expander
        ~deps_lazy
    in
    let+ default = process default_pair
    and+ alternatives = List.map alt_pairs ~f:process |> Action_builder.all in
    let all = Nonempty_list.(default :: alternatives) in
    let stanza = Nonempty_list.map all ~f:(fun (s, _, _) -> s) in
    let melange_stdlib_dir =
      Nonempty_list.to_list all |> List.find_map ~f:(fun (_, _, mel_dir) -> mel_dir)
    in
    let libs =
      Nonempty_list.to_list all
      |> List.fold_left ~init:String.Map.empty ~f:(fun acc (_, libs, _) ->
        List.fold_left libs ~init:acc ~f:(fun acc (mode, key, entry) ->
          let map_key = compilation_mode_to_string mode ^ "\000" ^ key in
          String.Map.set acc map_key (mode, key, entry)))
      |> String.Map.values
    in
    Write_stanza_db.action
      ~ctx:ctx_name
      ~dir:src_dir
      ~ident:(Merlin_ident.to_string ident)
      ~melange_stdlib_dir
      ~libs
      ~stanza
  in
  Rules.Produce.Alias.add_action [ merlin_alias ] ~loc:Loc.none action
;;

let dot_merlin sctx ~dir ~more_src_dirs ~expander group =
  let* scope = Scope.DB.find_by_dir dir in
  let project = Scope.project scope in
  if Dune_project.merlin_db project
  then dot_merlin_db sctx ~dir ~project ~more_src_dirs ~expander group
  else dot_merlin_file sctx ~dir ~more_src_dirs ~expander group
;;

let gen_project_rules sctx project =
  let ctx = Super_context.context sctx in
  Memo.when_
    (Context.merlin ctx && Dune_project.merlin_db project)
    (fun () ->
       let ctx_name = Context.name ctx in
       let project_root = Dune_project.root project in
       let project_build_dir =
         Path.Build.append_source (Context.build_dir ctx) project_root
       in
       let dialects_db = Dune_project.dialects project in
       let add_mode mode =
         let alias = Merlin_ident.merlin_project_alias project_build_dir mode in
         let { Dialect.DB.extensions; readers } =
           Dialect.DB.for_merlin dialects_db ~for_:mode
         in
         let dialects = { Merlin_db.Dialect_info.extensions; readers } in
         let action =
           let open Action_builder.O in
           let+ ocaml = Action_builder.of_memo (Context.ocaml ctx)
           and+ indexes, indexes_digest = Ocaml_index.context_indexes ctx ~for_:mode in
           let use_hidden_includes =
             Ocaml.Version.supports_hidden_includes ocaml.version
           in
           let context_info =
             let ocaml_stdlib_dir =
               match mode with
               | Compilation_mode.Ocaml -> Some ocaml.lib_config.stdlib_dir
               | Melange -> None
             in
             { Merlin_db.Context_info.ocaml_stdlib_dir
             ; melange_stdlib_dir = None
             ; use_hidden_includes
             }
           in
           Write_project_db.action
             ~ctx:ctx_name
             ~mode
             ~project_root
             ~context_info
             ~indexes
             ~indexes_digest
             ~dialects
         in
         Rules.Produce.Alias.add_action [ alias ] ~loc:Loc.none action
       in
       let* () = add_mode Compilation_mode.Ocaml in
       add_mode Compilation_mode.Melange)
;;

let add_rules sctx ~dir ~more_src_dirs ~expander group =
  Memo.when_
    (Context.merlin (Super_context.context sctx))
    (fun () -> dot_merlin sctx ~more_src_dirs ~expander ~dir group)
;;

let more_src_dirs dir_contents ~source_dirs =
  let lib_src_dirs =
    Dir_contents.dirs dir_contents
    |> List.map ~f:(fun dc -> Path.Build.drop_build_context_exn (Dir_contents.dir dc))
  in
  List.rev_append source_dirs lib_src_dirs
;;

include Unprocessed
