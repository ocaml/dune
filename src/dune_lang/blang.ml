open Import

type 'string ast =
  | Const of bool
  | Not of 'string ast
  | Expr of 'string
  | And of 'string ast list
  | Or of 'string ast list
  | Compare of Relop.t * 'string * 'string
  | Compare_versions of Relop.t * 'string * 'string

module Ast = struct
  type 'string t = 'string ast

  let true_ = Const true
  let false_ = Const false

  let rec equal f t1 t2 =
    match t1, t2 with
    | Const b1, Const b2 -> Bool.equal b1 b2
    | Not t1, Not t2 -> equal f t1 t2
    | Expr x1, Expr x2 -> f x1 x2
    | And tl1, And tl2 | Or tl1, Or tl2 -> List.equal (equal f) tl1 tl2
    | Compare (op1, x1, y1), Compare (op2, x2, y2)
    | Compare_versions (op1, x1, y1), Compare_versions (op2, x2, y2) ->
      Relop.equal op1 op2 && f x1 x2 && f y1 y2
    | (Const _ | Not _ | Expr _ | And _ | Or _ | Compare _ | Compare_versions _), _ ->
      false
  ;;

  let rec to_dyn string_to_dyn =
    let open Dyn in
    function
    | Const b -> variant "Const" [ bool b ]
    | Not t -> variant "Not" [ to_dyn string_to_dyn t ]
    | Expr e -> variant "Expr" [ string_to_dyn e ]
    | And t -> variant "And" (List.map ~f:(to_dyn string_to_dyn) t)
    | Or t -> variant "Or" (List.map ~f:(to_dyn string_to_dyn) t)
    | Compare (o, s1, s2) ->
      variant "Compare" [ Relop.to_dyn o; string_to_dyn s1; string_to_dyn s2 ]
    | Compare_versions (o, s1, s2) ->
      variant "Compare_versions" [ Relop.to_dyn o; string_to_dyn s1; string_to_dyn s2 ]
  ;;

  let rec map_string ~f = function
    | Const b -> Const b
    | Not t -> Not (map_string ~f t)
    | Expr s -> Expr (f s)
    | And ts -> And (List.map ts ~f:(map_string ~f))
    | Or ts -> Or (List.map ts ~f:(map_string ~f))
    | Compare (o, s1, s2) -> Compare (o, f s1, f s2)
    | Compare_versions (o, s1, s2) -> Compare_versions (o, f s1, f s2)
  ;;

  let decode_term decode_string =
    let open Decoder in
    let ops =
      List.map Relop.map ~f:(fun (name, op) ->
        ( name
        , let+ x = decode_string
          and+ y = decode_string in
          Compare (op, x, y) ))
    in
    let version_ops =
      List.map Relop.map ~f:(fun (name, op) ->
        ( "ver" ^ name
        , let+ () = Syntax.since Stanza.syntax (3, 26)
          and+ x = decode_string
          and+ y = decode_string in
          Compare_versions (op, x, y) ))
    in
    let ops = ops @ version_ops in
    fun decode_blang ->
      sum
        ~force_parens:true
        (("or", repeat decode_blang >>| fun x -> Or x)
         :: ("and", repeat decode_blang >>| fun x -> And x)
         :: ("not", Syntax.since Stanza.syntax (3, 2) >>> decode_blang >>| fun x -> Not x)
         :: ops)
  ;;

  let decode ~override_decode_bare_literal decode_string =
    let open Decoder in
    let decode_bare_literal =
      match override_decode_bare_literal with
      | None -> decode_string
      | Some decode_bare_literal -> decode_bare_literal
    in
    let decode_term = decode_term decode_string in
    let decode =
      fix (fun t ->
        decode_term t
        <|> let+ v = decode_bare_literal in
            Expr v)
    in
    let+ () = Syntax.since Stanza.syntax (1, 1)
    and+ decode = decode in
    decode
  ;;

  let decode_compound decode_string =
    let open Decoder in
    let decode_term = decode_term decode_string in
    let decode_blang = decode ~override_decode_bare_literal:None decode_string in
    let+ () = Syntax.since Stanza.syntax (1, 1)
    and+ term = decode_term decode_blang in
    term
  ;;

  let rec encode encode_string t =
    let open Encoder in
    match t with
    | Const bool -> string (Bool.to_string bool)
    | Not t -> List [ string "not"; encode encode_string t ]
    | Expr e -> encode_string e
    | And ts -> List (string "and" :: List.map ts ~f:(encode encode_string))
    | Or ts -> List (string "or" :: List.map ts ~f:(encode encode_string))
    | Compare (o, s1, s2) -> List [ Relop.encode o; encode_string s1; encode_string s2 ]
    | Compare_versions (o, s1, s2) ->
      List [ string ("ver" ^ Relop.to_string o); encode_string s1; encode_string s2 ]
  ;;
end

type t = String_with_vars.t ast

let true_ = Ast.true_
let false_ = Ast.false_
let to_dyn = Ast.to_dyn String_with_vars.to_dyn
let decode = Ast.decode ~override_decode_bare_literal:None String_with_vars.decode
let encode = Ast.encode String_with_vars.encode
let equal = Ast.equal String_with_vars.equal
