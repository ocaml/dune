open Import
module Loc = Stdune.Loc
module Sexp = Stdune.Dune_sexp

let loc = Conv.iso Exported_types.Loc.sexp Loc.of_lexbuf_loc Loc.to_lexbuf_loc

let atom =
  Conv.iso
    Conv.string
    (fun string ->
       match Sexp.Atom.parse string with
       | Some atom -> atom
       | None ->
         Conv.error
           (Parse_error
              { message = "invalid Dune atom"; payload = [ "atom", Atom string ] }))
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
      (Record.make (fun id loc arguments -> { id; loc; arguments })
       |> Record.field "id" (required Invocation_id.sexp) ~get:(fun { id; _ } -> id)
       |> Record.field "loc" (required loc) ~get:(fun { loc; _ } -> loc)
       |> Record.field
            "arguments"
            (required (list ast))
            ~get:(fun { arguments; _ } -> arguments)
       |> Record.finish)
  ;;
end

module Query = struct
  type t =
    | Directory
    | Profile

  let sexp =
    let open Conv in
    let directory = constr "directory" unit (fun () -> Directory) in
    let profile = constr "profile" unit (fun () -> Profile) in
    sum
      [ econstr directory; econstr profile ]
      (function
        | Directory -> case () directory
        | Profile -> case () profile)
  ;;

  module Response = struct
    type t =
      | Directory of string
      | Profile of string

    let sexp =
      let open Conv in
      let directory = constr "directory" string (fun s -> Directory s) in
      let profile = constr "profile" string (fun s -> Profile s) in
      sum
        [ econstr directory; econstr profile ]
        (function
          | Directory s -> case s directory
          | Profile s -> case s profile)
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
let user_error ~loc msg = Stdune.User_error.raise ~loc [ Stdune.Pp.text msg ]

let user_error_of_exn = function
  | Stdune.User_error.E msg -> Some msg
  | _ -> None
;;

let user_message_to_string = Stdune.User_message.to_string

let load_rules =
  let generation =
    Types.Decl.Request.make_current_gen ~req:Request.sexp ~resp:response ~version:4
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
      ~version:1
  in
  Types.Decl.Request.make
    ~method_:(Types.Method.Name.of_string "dune/rules-plugin/query")
    ~generations:[ generation ]
;;
