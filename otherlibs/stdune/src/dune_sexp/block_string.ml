type t =
  { lines : string list
  ; parts : Template.Part.t list
  }

let repr =
  Repr.record
    "dune-sexp-block-string"
    [ Repr.field "lines" (Repr.list Repr.string) ~get:(fun t -> t.lines)
    ; Repr.field "parts" (Repr.list Template.Part.repr) ~get:(fun t -> t.parts)
    ]
;;

let to_ast ~loc { parts; lines = _ } =
  match parts with
  | [] -> Ast.Quoted_string (loc, "")
  | [ Text text ] -> Quoted_string (loc, text)
  | parts -> Template { Template.quoted = true; parts; loc }
;;
