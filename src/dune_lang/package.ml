open Import
module Name = Package_name
module Id = Package_id

type opam_file =
  | Exists of bool
  | Generated
  | Generated_with_diff

(* we need the original opam file when passing it [$ dune pkg lock] we want to
   to allow the opam library interpret the opam file directly. *)
type original_opam_file =
  { file : Path.t (* Display path. *)
  ; contents : string
  }

module Duplicate_dep_warning = struct
  type field =
    | Depends
    | Conflicts
    | Depopts

  let make ~loc ~dep_string field =
    let field_name, combine_op =
      match field with
      | Depends -> "depends", "(and ...)"
      | Conflicts -> "conflicts", "(or ...)"
      | Depopts -> "depopts", "(and ...)"
    in
    User_message.make
      ~loc
      [ Pp.textf
          "Duplicate dependency on package %s in '%s' field. If you want to specify \
           multiple constraints, combine them using %s."
          dep_string
          field_name
          combine_op
      ]
  ;;
end

type t =
  { id : Id.t
  ; opam_file : Path.Local.t (* In context. *)
  ; loc : Loc.t
  ; synopsis : string option
  ; description : string option
  ; depends : Package_dependency.t list
  ; conflicts : Package_dependency.t list
  ; depopts : Package_dependency.t list
  ; enabled_if : Blang.t option
  ; info : Package_info.t
  ; version : Package_version.t option
  ; has_opam_file : opam_file
  ; tags : string list
  ; deprecated_package_names : Loc.t Name.Map.t
  ; sites : Section.t Site.Map.t
  ; allow_empty : bool
  ; original_opam_file : original_opam_file option
  ; exclusive_dir : (Loc.t * Path.Local.t) option (* In context. *)
  ; duplicate_dep_warnings : User_message.t list
  }

(* Package name are globally unique, so we can reasonably expect that there will
   always be only a single value of type [t] with a given name in memory. That's
   why we only hash the name. *)
let hash t = Id.hash t.id
let name t = t.id.name
let dir t = t.id.dir
let loc t = t.loc
let deprecated_package_names t = t.deprecated_package_names
let set_has_opam_file t has_opam_file = { t with has_opam_file }
let version t = t.version
let depends t = t.depends
let conflicts t = t.conflicts
let depopts t = t.depopts
let tags t = t.tags
let synopsis t = t.synopsis
let info t = t.info
let description t = t.description
let id t = t.id
let original_opam_file t = t.original_opam_file
let set_inside_opam_dir t ~dir = { t with opam_file = Name.file t.id.name ~dir }
let set_version_and_info t ~version ~info = { t with version; info }
let exclusive_dir t = t.exclusive_dir
let duplicate_dep_warnings t = t.duplicate_dep_warnings
let enabled_if t = t.enabled_if

let encode
      (name : Name.t)
      { id = _
      ; loc = _
      ; has_opam_file = _
      ; synopsis
      ; description
      ; depends
      ; conflicts
      ; depopts
      ; info
      ; version
      ; tags
      ; deprecated_package_names
      ; sites
      ; allow_empty
      ; opam_file = _
      ; original_opam_file = _
      ; exclusive_dir
      ; duplicate_dep_warnings = _
      ; enabled_if
      }
  =
  let open Encoder in
  let fields =
    Package_info.encode_fields info
    @ record_fields
        [ field "name" Name.encode name
        ; field_o "synopsis" string synopsis
        ; field_o "description" string description
        ; field_l "depends" Package_dependency.encode depends
        ; field_l "conflicts" Package_dependency.encode conflicts
        ; field_l "depopts" Package_dependency.encode depopts
        ; field_o "enabled_if" Blang.encode enabled_if
        ; field_o "version" Package_version.encode version
        ; field "tags" (list string) ~default:[] tags
        ; field_l
            "deprecated_package_names"
            Name.encode
            (Name.Map.keys deprecated_package_names)
        ; field_l "sites" (pair Site.encode Section.encode) (Site.Map.to_list sites)
        ; field_b "allow_empty" allow_empty
        ; field_o
            "dir"
            (fun (_, dir) ->
               Path.Local.basename dir
               |> Filename.to_string
               |> Dune_sexp.atom_or_quoted_string)
            exclusive_dir
        ]
  in
  list sexp (string "package" :: fields)
;;

let decode_name ~version =
  if version >= (3, 11) then Name.decode_opam_compatible else Name.decode
;;

let decode =
  let open Decoder in
  let enabled_if ~version =
    let decode_bare_literal =
      let+ sw = String_with_vars.decode in
      match String_with_vars.text_only sw with
      | Some ("true" | "false") -> sw
      | Some s ->
        User_error.raise
          ~loc:(String_with_vars.loc sw)
          [ Pp.textf "Expected a boolean expression (true or false), got %S." s ]
      | None ->
        User_error.raise
          ~loc:(String_with_vars.loc sw)
          [ Pp.text
              "Variables in package 'enabled_if' expand to strings and cannot be used \
               directly as booleans."
          ]
          ~hints:[ Pp.text "Compare it against a value instead, e.g. (= %{os} linux)." ]
    in
    String_with_vars.set_decoding_env
      (Pform.Env.package_enabled_if ~stanza:version)
      (Blang.Ast.decode
         ~override_decode_bare_literal:(Some decode_bare_literal)
         String_with_vars.decode)
  in
  let name_map syntax of_list_map to_string name decode print_value error_msg =
    let+ names = field ~default:[] name (syntax >>> repeat decode) in
    match of_list_map names ~f:(fun (loc, s) -> s, loc) with
    | Ok x -> x
    | Error (name, (loc1, _), (loc2, _)) ->
      User_error.raise
        [ Pp.textf "%s %s is declared twice:" error_msg (to_string name)
        ; Pp.textf "- %s" (print_value loc1)
        ; Pp.textf "- %s" (print_value loc2)
        ]
  in
  let collect_duplicate_deps deps field =
    let warnings, _ =
      List.fold_left deps ~init:([], []) ~f:(fun (warnings, seen) (loc, dep) ->
        let is_duplicate =
          List.exists seen ~f:(fun (_, seen_dep) ->
            Package_name.equal
              dep.Package_dependency.name
              seen_dep.Package_dependency.name)
        in
        if is_duplicate
        then (
          let dep_string = Package_dependency.encode dep |> Dune_sexp.to_string in
          let warning = Duplicate_dep_warning.make ~loc ~dep_string field in
          warning :: warnings, (loc, dep) :: seen)
        else warnings, (loc, dep) :: seen)
    in
    warnings
  in
  fun ~dir ->
    fields
    @@ let* lang_version = Syntax.get_exn Stanza.syntax in
       let+ loc = loc
       and+ name = field "name" (decode_name ~version:lang_version)
       and+ synopsis = field_o "synopsis" string
       and+ description = field_o "description" string
       and+ version =
         field_o "version" (Syntax.since Stanza.syntax (2, 5) >>> Package_version.decode)
       and+ depends_with_locs =
         field ~default:[] "depends" (repeat (located Package_dependency.decode))
       and+ conflicts_with_locs =
         field ~default:[] "conflicts" (repeat (located Package_dependency.decode))
       and+ depopts_with_locs =
         field ~default:[] "depopts" (repeat (located Package_dependency.decode))
       and+ enabled_if =
         field_o "enabled_if" (Unreleased.since () >>> enabled_if ~version:lang_version)
       and+ info = Package_info.decode ~since:(2, 0) ()
       and+ tags = field "tags" (enter (repeat string)) ~default:[]
       and+ exclusive_dir =
         field_o
           "dir"
           (let+ loc, s = Syntax.since Stanza.syntax (3, 21) >>> located string in
            let outside what =
              User_error.raise
                ~loc
                [ Pp.textf
                    "Directory %S is outside the project rooted at %S."
                    what
                    (Path.Local.to_string dir)
                ; Pp.text "The directory of a package must be inside its project."
                ]
            in
            if not (Filename.is_relative s) then outside s;
            let path = Path.Local.relative ~error_loc:loc dir s in
            if not (Path.Local.is_descendant path ~of_:dir)
            then outside (Path.Local.to_string path);
            loc, path)
       and+ deprecated_package_names =
         name_map
           (Syntax.since Stanza.syntax (2, 0))
           Name.Map.of_list_map
           Name.to_string
           "deprecated_package_names"
           (located Name.decode)
           Loc.to_file_colon_line
           "Deprecated package name"
       and+ sites =
         name_map
           (Syntax.since Stanza.syntax (2, 8))
           Site.Map.of_list_map
           Site.to_string
           "sites"
           (pair Section.decode Site.decode)
           Section.to_string
           "Site location name"
       and+ allow_empty =
         field_b "allow_empty" ~check:(Syntax.since Stanza.syntax (3, 0))
       in
       let allow_empty = lang_version < (3, 0) || allow_empty in
       let duplicate_dep_warnings =
         List.concat
           [ collect_duplicate_deps depends_with_locs Depends
           ; collect_duplicate_deps conflicts_with_locs Conflicts
           ; collect_duplicate_deps depopts_with_locs Depopts
           ]
       in
       let depends = List.map ~f:snd depends_with_locs in
       let conflicts = List.map ~f:snd conflicts_with_locs in
       let depopts = List.map ~f:snd depopts_with_locs in
       let id = Id.create ~name ~dir in
       let opam_file = Name.file id.name ~dir:id.dir in
       { id
       ; loc
       ; synopsis
       ; description
       ; depends
       ; conflicts
       ; depopts
       ; info
       ; version
       ; has_opam_file = Exists false
       ; tags
       ; deprecated_package_names
       ; sites
       ; allow_empty
       ; opam_file
       ; original_opam_file = None
       ; exclusive_dir
       ; duplicate_dep_warnings
       ; enabled_if
       }
;;

let dyn_of_opam_file =
  let open Dyn in
  function
  | Exists b -> variant "Exists" [ bool b ]
  | Generated -> variant "Generated" []
  | Generated_with_diff -> variant "Generated_with_diff" []
;;

let to_dyn
      { id
      ; version
      ; synopsis
      ; description
      ; depends
      ; conflicts
      ; depopts
      ; info
      ; has_opam_file
      ; tags
      ; loc = _
      ; deprecated_package_names
      ; sites
      ; allow_empty
      ; opam_file = _
      ; original_opam_file = _
      ; exclusive_dir = _
      ; duplicate_dep_warnings = _
      ; enabled_if
      }
  =
  let open Dyn in
  record
    [ "id", Id.to_dyn id
    ; "synopsis", option string synopsis
    ; "description", option string description
    ; "depends", list Package_dependency.to_dyn depends
    ; "conflicts", list Package_dependency.to_dyn conflicts
    ; "depopts", list Package_dependency.to_dyn depopts
    ; "info", Package_info.to_dyn info
    ; "has_opam_file", dyn_of_opam_file has_opam_file
    ; "tags", list string tags
    ; "version", option Package_version.to_dyn version
    ; "deprecated_package_names", Name.Map.to_dyn Loc.to_dyn_hum deprecated_package_names
    ; "sites", Site.Map.to_dyn Section.to_dyn sites
    ; "allow_empty", Bool allow_empty
    ; "enabled_if", (option Blang.to_dyn) enabled_if
    ]
;;

let opam_file t = t.opam_file
let sites t = t.sites
let has_opam_file t = t.has_opam_file
let allow_empty t = t.allow_empty
let map_depends t ~f = { t with depends = f t.depends }

let create
      ~name
      ~loc
      ~version
      ~conflicts
      ~depends
      ~depopts
      ~enabled_if
      ~info
      ~has_opam_file
      ~dir
      ~sites
      ~allow_empty
      ~synopsis
      ~description
      ~tags
      ~original_opam_file
      ~deprecated_package_names
      ~contents_basename
  =
  let id = Id.create ~name ~dir in
  { id
  ; loc
  ; version
  ; synopsis
  ; description
  ; depends
  ; conflicts
  ; info
  ; depopts
  ; has_opam_file
  ; tags
  ; deprecated_package_names
  ; sites
  ; allow_empty
  ; opam_file = Name.file name ~dir
  ; original_opam_file
  ; exclusive_dir =
      Option.map contents_basename ~f:(fun (loc, s) ->
        loc, Path.Local.relative_fname dir s)
  ; duplicate_dep_warnings = []
  ; enabled_if
  }
;;
