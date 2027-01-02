open Import
open Memo.O

let with_watch_build = Copy_line_directive.DB.with_watch_build

let watch_goal goal =
  with_watch_build (fun () -> Action_builder.evaluate_and_collect_facts goal)
  |> Memo.ignore
  |> Action_builder.record_success
;;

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

  module Pp_kind = struct
    type t =
      | Pp
      | Ppx

    let repr =
      Repr.variant
        "merlin-pp-kind"
        [ Repr.case0 "Pp" ~test:(function
            | Pp -> true
            | Ppx -> false)
        ; Repr.case0 "Ppx" ~test:(function
            | Ppx -> true
            | Pp -> false)
        ]
    ;;

    let to_flag = function
      | Pp -> "-pp"
      | Ppx -> "-ppx"
    ;;
  end

  type pp_flag =
    { flag : Pp_kind.t
    ; args : string
    }

  let pp_flag_repr =
    Repr.record
      "merlin-pp-flag"
      [ Repr.field "flag" Pp_kind.repr ~get:(fun t -> t.flag)
      ; Repr.field "args" Repr.string ~get:(fun t -> t.args)
      ]
  ;;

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
    { config; per_file_config; pp_config; for_ }
  ;;

  let load_file f =
    (* Failing to load the file at that point means that the configuration file
       has been written by a version of Dune with a different persistent
       representation. *)
    match Persist.load f with
    | exception (Sys_error _ | Unix.Unix_error _) ->
      Error
        (sprintf "Cannot read Merlin configuration %s" (Path.to_string_maybe_quoted f))
    | Some s -> Ok (Nonempty_list.map s ~f:index_configuration)
    | None ->
      Error
        "The current Merlin configuration has been generated by another, incompatible, \
         version of Dune. Please rebuild the project. (Using the same version of Dune as \
         the one running the 'ocaml-merlin' server.)"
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
    | Source
    | Copy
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

  let follow_copies =
    let rec loop destinations visited acc = function
      | [] -> List.rev acc
      | path :: rest ->
        if Path.Build.Set.mem visited path
        then loop destinations visited acc rest
        else (
          let visited = Path.Build.Set.add visited path in
          let rest =
            match Path.Build.Map.find destinations path with
            | None -> rest
            | Some paths -> paths @ rest
          in
          loop destinations visited (path :: acc) rest)
    in
    fun destinations path ->
      let paths = Path.Build.Map.find destinations path |> Option.value ~default:[] in
      loop destinations (Path.Build.Set.singleton path) [] paths
  ;;

  type file =
    { original : Path.Build.t
    ; copies : Path.Build.t list Lazy.t
    ; directives : bool Path.Build.Table.t Lazy.t
    }

  let file original =
    { original
    ; copies = lazy (follow_copies (Copy_line_directive.DB.load_destinations ()) original)
    ; directives = lazy (Path.Build.Table.create 4)
    }
  ;;

  let copy_destinations { original; copies; _ } =
    let context, _ = Path.Build.extract_build_context_dir_exn original in
    List.filter (Lazy.force copies) ~f:(Path.Build.is_descendant ~of_:context)
  ;;

  (* A destination without an extension may be a temporary intermediate.
     Check the module source itself, once per path and request. *)
  let valid_copy { original; directives; _ } { module_config = { sources; _ }; kind; _ } =
    List.exists sources ~f:(fun { path; kind = source_kind; _ } ->
      Option.forall kind ~f:(Ml_kind.equal source_kind)
      && Path.Build.Table.find_or_add (Lazy.force directives) path ~f:(fun dst ->
        Copy_line_directive.has_directive ~src:original ~dst))
  ;;

  let get_configuration
        { per_file_config; for_; _ }
        ~file:({ original = file; copies; _ } as lookup)
        ~allow_ambiguous
    =
    let open Option.O in
    let* match_kind, ({ kind; _ } as module_config) =
      let find file =
        match Path.Build.Map.find per_file_config file with
        | Some { kind = None; _ } when not allow_ambiguous -> None
        | config -> config
      in
      (* The index also contains paths without their extension. *)
      let is_source path { module_config; _ } =
        List.exists module_config.sources ~f:(fun source ->
          Path.Build.equal source.path path)
      in
      match find file with
      | Some config when is_source file config -> Some (Source, config)
      | Some _ | None ->
        let exact, aliases =
          List.filter_partition_map (Lazy.force copies) ~f:(fun dst ->
            match find dst with
            | None -> Skip
            | Some config -> if is_source dst config then Left config else Right config)
        in
        let verified matches =
          let check = valid_copy lookup in
          if allow_ambiguous
          then Option.to_list (List.find matches ~f:check)
          else List.filter matches ~f:check
        in
        let match_kind, matches =
          match verified exact with
          | [] -> Without_extension, verified aliases
          | _ :: _ as matches -> Copy, matches
        in
        (match matches with
         | config :: rest ->
           let same_source { module_config; kind; _ } =
             String.equal config.module_config.unit_name module_config.unit_name
             && Option.equal Ml_kind.equal config.kind kind
           in
           if List.for_all rest ~f:same_source then Some (match_kind, config) else None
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

  type selection =
    | Single
    | All

  let matching_configurations =
    let rec loop ~file ~selection exact fallback = function
      | [] -> List.rev (if List.is_empty exact then fallback else exact)
      | (is_default, configuration) :: rest ->
        let allow_ambiguous =
          match selection with
          | Single -> true
          | All -> false
        in
        (match get_configuration configuration ~file ~allow_ambiguous with
         | None -> loop ~file ~selection exact fallback rest
         | Some (kind, module_config) ->
           let match_ = kind, is_default, configuration, module_config in
           (match kind, selection with
            | Source, Single -> [ match_ ]
            | Source, All | Copy, _ ->
              loop ~file ~selection (match_ :: exact) fallback rest
            | Without_extension, _ ->
              loop ~file ~selection exact (match_ :: fallback) rest))
    in
    fun (default :: alternatives : t) ~file ~selection ->
      let configurations =
        (true, default)
        :: List.map alternatives ~f:(fun configuration -> false, configuration)
      in
      loop ~file ~selection [] [] configurations
  ;;

  let configurations t ~file =
    let to_file_configuration
          ( _
          , is_default
          , ({ for_; _ } as configuration)
          , ({ kind; has_counterpart; module_config = { sources; _ }; _ } as module_config :
              file_config) )
      =
      let open Option.O in
      let+ kind = kind in
      let counterpart =
        if not has_counterpart
        then None
        else
          List.find_map sources ~f:(fun { path; kind = source_kind; _ } ->
            match kind, source_kind with
            | Ml_kind.Impl, Ml_kind.Intf | Intf, Impl ->
              Some (Path.build path |> Path.drop_optional_build_context)
            | Impl, Impl | Intf, Intf -> None)
      in
      { mode = for_
      ; is_default
      ; kind
      ; counterpart
      ; directives = directives configuration module_config
      }
    in
    matching_configurations t ~file ~selection:All
    |> List.filter_map ~f:to_file_configuration
    |> Nonempty_list.of_list
  ;;

  let get t ~file =
    match matching_configurations t ~file ~selection:Single with
    | (kind, _, configuration, module_config) :: _ ->
      Some (kind, directives configuration module_config)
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

  let print_file path =
    match load_file path with
    | Error msg -> Printf.eprintf "%s\n" msg
    | Ok configurations ->
      Nonempty_list.iter configurations ~f:(fun c ->
        List.iter (dump_entries c) ~f:print_entry)
  ;;

  let print_files format paths =
    match format with
    | `Text -> List.iter paths ~f:print_file
    | `Json ->
      (match
         Result.List.concat_map paths ~f:(fun path ->
           match load_file path with
           | Error msg -> Error msg
           | Ok configurations ->
             Ok (Nonempty_list.to_list_map configurations ~f:dump_entries |> List.concat))
       with
       | Error msg -> Printf.eprintf "%s\n" msg
       | Ok entries ->
         Json.list (List.map entries ~f:Dump_entry.to_json)
         |> Json.to_string
         |> print_endline)
  ;;

  let print_generic_dot_merlin paths =
    match
      Result.List.map paths ~f:(fun path ->
        Result.map (load_file path) ~f:Nonempty_list.hd)
    with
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
    ; requires_compile : Lib.t list Resolve.Memo.t
    ; requires_hidden : Lib.t list Resolve.Memo.t
    ; flags : string list Action_builder.t
    ; preprocess :
        Preprocess.Without_instrumentation.t Preprocess.t Module_reference.Per_item.t
    ; preprocessor_deps : Dep_conf.t list
    ; libname : Lib_name.Local.t option
    ; objs_dirs : Path.Set.t
    ; extensions : string option Ml_kind.Dict.t list
    ; readers : string Nonempty_list.t String.Map.t
    ; for_ : Compilation_mode.t
    ; parameters : Module_name.t list Resolve.Memo.t
    }

  type t =
    { ident : Merlin_ident.t
    ; config : config
    ; modules : Modules.With_vlib.t
    }

  let make cctx ~preprocess ~preprocessor_deps ~libname ~ident =
    let for_ = Compilation_context.for_ cctx in
    let obj_dir = Compilation_context.obj_dir cctx in
    let flags = Compilation_context.flags cctx in
    let dialects =
      Compilation_context.scope cctx |> Scope.project |> Dune_project.dialects
    in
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
      { stdlib_dir = (Compilation_context.ocaml cctx).lib_config.stdlib_dir
      ; for_
      ; requires_compile = Compilation_context.requires_compile cctx
      ; requires_hidden = Compilation_context.requires_hidden cctx
      ; flags
      ; preprocess
      ; preprocessor_deps
      ; libname
      ; objs_dirs
      ; extensions
      ; readers
      ; parameters = Compilation_context.parameters cctx
      }
    in
    { ident; config; modules = Compilation_context.modules cctx }
  ;;

  let encode_command =
    let quote_if_needed s = if String.need_quoting s then Filename.quote s else s in
    fun ~bin ~args ->
      String.concat_map
        (Path.to_absolute_filename bin :: args)
        ~sep:" "
        ~f:quote_if_needed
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

      let hash = Tuple.T3.hash Super_context.hash Lib.Local.hash Compilation_mode.hash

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
           | File _ | Unstaged_file _ | File_selector _ -> true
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

  let module_configs modules ~more_src_dirs =
    let+ dirs = Memo.List.filter_map more_src_dirs ~f:Source_tree.find_dir in
    let source_dirs =
      List.fold_left dirs ~init:Path.Source.Map.empty ~f:(fun dirs dir ->
        Path.Source.Map.set
          dirs
          (Source_tree.Dir.path dir)
          (Source_tree.Dir.filenames dir))
    in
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
  ;;

  let process
        ({ modules
         ; ident = _
         ; config =
             { stdlib_dir
             ; extensions
             ; readers
             ; flags
             ; objs_dirs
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
    let* (), preprocessor_deps =
      match preprocessor_deps with
      | [] -> Action_builder.return ((), Some Path.Set.empty)
      | _ :: _ ->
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
            | File _ | Unstaged_file _ | File_selector _ -> true
            | Env _ | Alias _ | Universe -> false)
        then ppx_deps_of_builder (Action_builder.ignore env)
        else Action_builder.return ((), None)
    in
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
        let* requires_compile =
          Resolve.Memo.peek requires_compile
          |> Memo.map ~f:(Result.value ~default:[])
          |> Action_builder.of_memo
        in
        match for_ with
        | Ocaml -> Action_builder.return requires_compile
        | Melange ->
          Action_builder.of_memo
            (let open Memo.O in
             let* scope = Scope.DB.find_by_dir (Expander.dir expander) in
             let libs = Scope.libs scope in
             Lib.DB.find libs (Lib_name.of_string "melange")
             >>= function
             | None -> Memo.return requires_compile
             | Some lib ->
               let+ libs =
                 let* linking =
                   let+ ocaml = Context.ocaml context in
                   Dune_project.implicit_transitive_deps
                     (Scope.project scope)
                     ocaml.version
                   |> Dune_project.Implicit_transitive_deps.to_bool
                 in
                 Lib.closure [ lib ] ~linking ~for_
                 |> Resolve.Memo.peek
                 >>| function
                 | Ok libs -> libs
                 | Error _ -> []
               in
               List.concat [ requires_compile; libs ])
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
      and+ parameters =
        Resolve.Memo.peek parameters
        |> Memo.map ~f:(Result.value ~default:[])
        |> Action_builder.of_memo
      in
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
    and+ modules = Action_builder.of_memo (module_configs modules ~more_src_dirs) in
    ( { Processed.Unindexed.config; modules; pp_config; readers; for_ = t.config.for_ }
    , indexes_digest )
  ;;
end

type group = Unprocessed.t Nonempty_list.t

let group ~default ~alternatives = (default :: alternatives : group)

let dot_merlin sctx ~dir ~more_src_dirs ~expander (default :: alternatives : group) =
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
      Write.action configurations ~target:merlin_file
      |> Action.Full.make ~sandbox:Sandbox_config.no_special_requirements)
    |> Action_builder.with_file_targets ~file_targets:[ merlin_file ]
  in
  Super_context.add_rule sctx ~dir action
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
