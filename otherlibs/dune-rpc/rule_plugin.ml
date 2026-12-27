open Import
module Loc = Stdune.Loc
module Sexp = Stdune.Dune_sexp

module Path = struct
  module Filename = struct
    type t = Stdune.Filename.t

    let of_string = Stdune.Filename.of_string

    let of_string_exn s =
      match of_string s with
      | Some t -> t
      | None -> invalid_arg (Printf.sprintf "invalid filename %S" s)
    ;;

    let to_string = Stdune.Filename.to_string
    let equal = Stdune.Filename.equal
    let compare a b = Ordering.to_int (Stdune.Filename.compare a b)
    let remove_extension = Stdune.Filename.remove_extension
    let check_suffix t suffix = Stdune.Filename.check_suffix (to_string t) suffix

    let sexp =
      Conv.iso_result
        Conv.string
        (fun s ->
           match of_string s with
           | Some t -> Ok t
           | None -> Error (Invalid_argument (Printf.sprintf "invalid filename %S" s)))
        to_string
    ;;
  end

  type t = Stdune.Path.Source.t

  let root = Stdune.Path.Source.root
  let is_root = Stdune.Path.Source.is_root
  let parent = Stdune.Path.Source.parent
  let basename = Stdune.Path.Source.basename_opt
  let relative_filename = Stdune.Path.Source.relative_fname
  let to_string = Stdune.Path.Source.to_string
  let equal = Stdune.Path.Source.equal
  let compare a b = Ordering.to_int (Stdune.Path.Source.compare a b)

  let reach t ~from =
    Stdune.Path.Local.reach
      (Stdune.Path.Source.to_local t)
      ~from:(Stdune.Path.Source.to_local from)
  ;;

  let relative t rel =
    if not (Stdlib.Filename.is_relative rel)
    then None
    else if String.equal rel "" || String.equal rel "."
    then Some t
    else (
      let raw = if is_root t then rel else to_string t ^ "/" ^ rel in
      match Stdune.Path.Local.parse_string_result raw with
      | Ok local -> Some (Stdune.Path.Source.of_local local)
      | Error `Outside_the_workspace -> None)
  ;;

  let relative_exn t rel =
    match relative t rel with
    | Some p -> p
    | None ->
      invalid_arg (Printf.sprintf "invalid relative path %S from %S" rel (to_string t))
  ;;

  let sexp =
    Conv.iso_result
      Conv.string
      (fun s ->
         match relative root s with
         | Some p -> Ok p
         | None -> Error (Invalid_argument (Printf.sprintf "invalid source path %S" s)))
      to_string
  ;;
end

let loc = Conv.iso Exported_types.Loc.sexp Loc.of_lexbuf_loc Loc.to_lexbuf_loc

let atom =
  Conv.iso_result
    Conv.string
    (fun string ->
       match Sexp.Atom.parse string with
       | Some atom -> Ok atom
       | None -> Error (Failure "invalid Dune atom"))
    Sexp.Atom.to_string
;;

let pform_payload =
  Conv.iso
    Conv.string
    Sexp.Template.Pform.Payload.of_string
    Sexp.Template.Pform.Payload.to_string
;;

let pform =
  let open Conv in
  record
    (Record.make (fun name payload ->
       { Sexp.Template.Pform.loc = Loc.none; name; payload })
     |> Record.field "name" (required string) ~get:Sexp.Template.Pform.name
     |> Record.field "payload" (optional pform_payload) ~get:Sexp.Template.Pform.payload
     |> Record.finish)
;;

let located_pform =
  let open Conv in
  record
    (Record.make (fun loc name payload -> { Sexp.Template.Pform.loc; name; payload })
     |> Record.field "loc" (required loc) ~get:Sexp.Template.Pform.loc
     |> Record.field "name" (required string) ~get:Sexp.Template.Pform.name
     |> Record.field "payload" (optional pform_payload) ~get:Sexp.Template.Pform.payload
     |> Record.finish)
;;

let make_template_part pform =
  let open Conv in
  let text = constr "text" string (fun text -> Sexp.Template.Part.Text text) in
  let pform = constr "pform" pform (fun pform -> Sexp.Template.Part.Pform pform) in
  sum
    [ econstr text; econstr pform ]
    (function
      | Sexp.Template.Part.Text value -> case value text
      | Pform value -> case value pform)
;;

let template =
  let open Conv in
  let template_part = make_template_part pform in
  record
    (Record.make (fun quoted parts -> { Sexp.Template.quoted; parts; loc = Loc.none })
     |> Record.field "quoted" (required bool) ~get:(fun { Sexp.Template.quoted; _ } ->
       quoted)
     |> Record.field
          "parts"
          (required (list template_part))
          ~get:(fun { Sexp.Template.parts; _ } -> parts)
     |> Record.finish)
;;

let located_template =
  let open Conv in
  let template_part = make_template_part located_pform in
  record
    (Record.make (fun loc quoted parts -> { Sexp.Template.quoted; parts; loc })
     |> Record.field "loc" (required loc) ~get:(fun { Sexp.Template.loc; _ } -> loc)
     |> Record.field "quoted" (required bool) ~get:(fun { Sexp.Template.quoted; _ } ->
       quoted)
     |> Record.field
          "parts"
          (required (list template_part))
          ~get:(fun { Sexp.Template.parts; _ } -> parts)
     |> Record.finish)
;;

let sexp =
  let open Conv in
  fixpoint (fun sexp ->
    let atom = constr "atom" atom (fun atom -> Sexp.Atom atom) in
    let quoted = constr "quoted" string (fun string -> Sexp.Quoted_string string) in
    let template = constr "template" template (fun template -> Sexp.Template template) in
    let list = constr "list" (list sexp) (fun sexps -> Sexp.List sexps) in
    sum
      [ econstr atom; econstr quoted; econstr template; econstr list ]
      (function
        | Sexp.Atom value -> case value atom
        | Quoted_string value -> case value quoted
        | Template value -> case value template
        | List value -> case value list))
;;

let ast =
  let open Conv in
  fixpoint (fun ast ->
    let atom =
      constr "atom" (pair loc atom) (fun (loc, atom) -> Sexp.Ast.Atom (loc, atom))
    in
    let quoted =
      constr "quoted" (pair loc string) (fun (loc, string) ->
        Sexp.Ast.Quoted_string (loc, string))
    in
    let template =
      constr "template" located_template (fun template -> Sexp.Ast.Template template)
    in
    let list =
      constr "list" (pair loc (list ast)) (fun (loc, asts) -> Sexp.Ast.List (loc, asts))
    in
    sum
      [ econstr atom; econstr quoted; econstr template; econstr list ]
      (function
        | Sexp.Ast.Atom (loc, value) -> case (loc, value) atom
        | Quoted_string (loc, value) -> case (loc, value) quoted
        | Template value -> case value template
        | List (loc, value) -> case (loc, value) list))
;;

module Invocation_id = struct
  type t = int

  let of_int t = t
  let to_int t = t
  let equal = Int.equal
  let hash = Int.hash
  let repr = Repr.int
  let to_dyn = Repr.to_dyn repr
  let sexp = Conv.int
end

module Request = struct
  type t =
    { id : Invocation_id.t
    ; dir : Path.t
    ; project_root : Path.t
    ; loc : Loc.t
    ; arguments : Sexp.Ast.t list
    }

  let decode decoder ~loc arguments =
    Sexp.Decoder.parse
      (Sexp.Decoder.enter decoder)
      Univ_map.empty
      (Sexp.Ast.List (loc, arguments))
  ;;

  let sexp =
    let open Conv in
    record
      (Record.make (fun id dir project_root loc arguments ->
         { id; dir; project_root; loc; arguments })
       |> Record.field "id" (required Invocation_id.sexp) ~get:(fun { id; _ } -> id)
       |> Record.field "dir" (required Path.sexp) ~get:(fun { dir; _ } -> dir)
       |> Record.field
            "project_root"
            (required Path.sexp)
            ~get:(fun { project_root; _ } -> project_root)
       |> Record.field "loc" (required loc) ~get:(fun { loc; _ } -> loc)
       |> Record.field
            "arguments"
            (required (list ast))
            ~get:(fun { arguments; _ } -> arguments)
       |> Record.finish)
  ;;
end

module Query = struct
  module Dir_contents = struct
    type t =
      { files : Path.Filename.t list
      ; sub_dirs : Path.Filename.t list
      }

    let sexp =
      let open Conv in
      record
        (Record.make (fun files sub_dirs -> { files; sub_dirs })
         |> Record.field
              "files"
              (required (list Path.Filename.sexp))
              ~get:(fun { files; _ } -> files)
         |> Record.field
              "sub_dirs"
              (required (list Path.Filename.sexp))
              ~get:(fun { sub_dirs; _ } -> sub_dirs)
         |> Record.finish)
    ;;
  end

  type t =
    | Directory
    | Profile
    | Project_root
    | Ocaml_config of string
    | File_exists of Path.t
    | Dir_exists of Path.t
    | File_contents of Path.t
    | Read_dir of Path.t

  let sexp =
    let open Conv in
    let directory = constr "directory" unit (fun () -> Directory) in
    let profile = constr "profile" unit (fun () -> Profile) in
    let project_root = constr "project-root" unit (fun () -> Project_root) in
    let ocaml_config = constr "ocaml-config" string (fun k -> Ocaml_config k) in
    let file_exists = constr "file-exists" Path.sexp (fun p -> File_exists p) in
    let dir_exists = constr "dir-exists" Path.sexp (fun p -> Dir_exists p) in
    let file_contents = constr "file-contents" Path.sexp (fun p -> File_contents p) in
    let read_dir = constr "read-dir" Path.sexp (fun p -> Read_dir p) in
    sum
      [ econstr directory
      ; econstr profile
      ; econstr project_root
      ; econstr ocaml_config
      ; econstr file_exists
      ; econstr dir_exists
      ; econstr file_contents
      ; econstr read_dir
      ]
      (function
        | Directory -> case () directory
        | Profile -> case () profile
        | Project_root -> case () project_root
        | Ocaml_config k -> case k ocaml_config
        | File_exists p -> case p file_exists
        | Dir_exists p -> case p dir_exists
        | File_contents p -> case p file_contents
        | Read_dir p -> case p read_dir)
  ;;

  module Response = struct
    type t =
      | Directory of Path.t
      | Profile of string
      | Project_root of Path.t
      | Ocaml_config of string option
      | File_exists of bool
      | Dir_exists of bool
      | File_contents of string option
      | Read_dir of Dir_contents.t option

    let sexp =
      let open Conv in
      let directory = constr "directory" Path.sexp (fun s -> Directory s) in
      let profile = constr "profile" string (fun s -> Profile s) in
      let project_root = constr "project-root" Path.sexp (fun s -> Project_root s) in
      let ocaml_config =
        constr "ocaml-config" (option string) (fun s -> Ocaml_config s)
      in
      let file_exists = constr "file-exists" bool (fun b -> File_exists b) in
      let dir_exists = constr "dir-exists" bool (fun b -> Dir_exists b) in
      let file_contents =
        constr "file-contents" (option string) (fun s -> File_contents s)
      in
      let read_dir = constr "read-dir" (option Dir_contents.sexp) (fun d -> Read_dir d) in
      sum
        [ econstr directory
        ; econstr profile
        ; econstr project_root
        ; econstr ocaml_config
        ; econstr file_exists
        ; econstr dir_exists
        ; econstr file_contents
        ; econstr read_dir
        ]
        (function
          | Directory s -> case s directory
          | Profile s -> case s profile
          | Project_root s -> case s project_root
          | Ocaml_config s -> case s ocaml_config
          | File_exists b -> case b file_exists
          | Dir_exists b -> case b dir_exists
          | File_contents s -> case s file_contents
          | Read_dir d -> case d read_dir)
    ;;
  end

  module Request = struct
    type query = t

    type t =
      { id : Invocation_id.t
      ; queries : query list
      }

    let sexp =
      let query_sexp = sexp in
      let open Conv in
      record
        (Record.make (fun id queries -> { id; queries })
         |> Record.field "id" (required Invocation_id.sexp) ~get:(fun { id; _ } -> id)
         |> Record.field
              "queries"
              (required (list query_sexp))
              ~get:(fun { queries; _ } -> queries)
         |> Record.finish)
    ;;
  end
end

let response =
  let dune_sexp = sexp in
  let open Conv in
  let ok = constr "ok" (list dune_sexp) Result.ok in
  let error =
    constr "error" Exported_types.User_message.sexp_without_annots Result.error
  in
  sum
    [ econstr ok; econstr error ]
    (function
      | Ok value -> case value ok
      | Error value -> case value error)
;;

let instance_id_env_var = "DUNE_RULES_PLUGIN_ID"

let where_from_env () =
  match Where.of_env Env.initial with
  | Ok where -> where
  | Error `Missing ->
    invalid_arg
      (Printf.sprintf
         "%s is not set; this program must be started by Dune"
         (Env.Var.to_string Where.env_var))
  | Error (`Exn exn) -> raise exn
;;

let user_error ~loc msg = Stdune.User_error.raise ~loc [ Stdune.Pp.text msg ]

let user_error_of_exn = function
  | Stdune.User_error.E msg -> Some msg
  | _ -> None
;;

let user_message_to_string = Stdune.User_message.to_string

let load_rules =
  let generation =
    Types.Decl.Request.make_current_gen ~req:Request.sexp ~resp:response ~version:6
  in
  Types.Decl.Request.make
    ~method_:(Types.Method.Name.of_string "dune/rules-plugin/load-rules")
    ~generations:[ generation ]
;;

let query =
  let generation =
    Types.Decl.Request.make_current_gen
      ~req:Query.Request.sexp
      ~resp:(Conv.list Query.Response.sexp)
      ~version:3
  in
  Types.Decl.Request.make
    ~method_:(Types.Method.Name.of_string "dune/rules-plugin/query")
    ~generations:[ generation ]
;;
