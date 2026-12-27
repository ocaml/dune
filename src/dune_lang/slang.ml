open Import
open Dune_sexp

type t =
  | Nil
  | Undefined
  | Literal of String_with_vars.t
  | Form of (Loc.t * form)

and blang = t Blang.Ast.t

and form =
  | Concat of t list
  | When of (blang * t)
  | If of
      { condition : blang
      ; then_ : t
      ; else_ : t
      }
  | Has_undefined_var of t
  | Catch_undefined_var of
      { value : t
      ; fallback : t
      }
  | And_absorb_undefined_var of blang list
  | Or_absorb_undefined_var of blang list
  | Blang of blang

let rec equal a b =
  let form_equal a b =
    match a, b with
    | Concat a, Concat b -> List.equal equal a b
    | When a, When b -> Tuple.T2.equal blang_equal equal a b
    | ( If { condition = a_condition; then_ = a_then_; else_ = a_else_ }
      , If { condition = b_condition; then_ = b_then_; else_ = b_else_ } ) ->
      blang_equal a_condition b_condition
      && equal a_then_ b_then_
      && equal a_else_ b_else_
    | Has_undefined_var a, Has_undefined_var b -> equal a b
    | ( Catch_undefined_var { value = a_value; fallback = a_fallback }
      , Catch_undefined_var { value = b_value; fallback = b_fallback } ) ->
      equal a_value b_value && equal a_fallback b_fallback
    | And_absorb_undefined_var a, And_absorb_undefined_var b
    | Or_absorb_undefined_var a, Or_absorb_undefined_var b -> List.equal blang_equal a b
    | Blang a, Blang b -> blang_equal a b
    | _, _ -> false
  in
  match a, b with
  | Nil, Nil -> true
  | Undefined, Undefined -> true
  | Literal a, Literal b -> String_with_vars.equal a b
  | Form a, Form b -> Tuple.T2.equal Loc.equal form_equal a b
  | _, _ -> false

and blang_equal a b = Blang.Ast.equal equal a b

let decode_literal =
  let open Decoder in
  let+ x = String_with_vars.decode in
  Literal x
;;

let decode =
  let open Decoder in
  fix (fun decode ->
    let decode_blang = Blang.Ast.decode ~override_decode_bare_literal:None decode in
    let decode_form =
      sum
        ~force_parens:true
        [ ( "concat"
          , let+ x = repeat decode in
            Concat x )
        ; ( "when"
          , let+ condition = decode_blang
            and+ t = decode in
            When (condition, t) )
        ; ( "if"
          , let+ condition = decode_blang
            and+ then_ = decode
            and+ else_ = decode in
            If { condition; then_; else_ } )
        ; ( "has_undefined_var"
          , let+ x = decode in
            Has_undefined_var x )
        ; ( "catch_undefined_var"
          , let+ value = decode
            and+ fallback = decode in
            Catch_undefined_var { value; fallback } )
        ; ( "and_absorb_undefined_var"
          , let+ x = repeat decode_blang in
            And_absorb_undefined_var x )
        ; ( "or_absorb_undefined_var"
          , let+ x = repeat decode_blang in
            Or_absorb_undefined_var x )
        ]
    in
    located decode_form
    >>| (fun (loc, x) -> Form (loc, x))
    <|> decode_literal
    <|>
    (* Bare literals are already handled by [decode_literal] above, so only
       decode compound blang forms here to avoid infinite recursion on
       unrecognized forms. *)
    let+ loc, x = located (Blang.Ast.decode_compound decode) in
    Form (loc, Blang x))
;;

let rec encode t =
  let open Encoder in
  match t with
  | Nil ->
    (* there is no syntax for [Nil] so represent it with an expression that
       will always resolve to [Nil] *)
    encode
      (Form
         ( Loc.none
         , When (Blang.Ast.false_, Literal (String_with_vars.make_text Loc.none "")) ))
  | Undefined ->
    (* Undefined should be simplified away before encoding. If it reaches here,
       encode it as something that will fail at runtime. *)
    Code_error.raise "Undefined should not be encoded" []
  | Literal sw -> String_with_vars.encode sw
  | Form (_loc, form) ->
    (match form with
     | Concat ts -> List (string "concat" :: List.map ts ~f:encode)
     | When (condition, t) ->
       List [ string "when"; Blang.Ast.encode encode condition; encode t ]
     | If { condition; then_; else_ } ->
       List [ string "if"; Blang.Ast.encode encode condition; encode then_; encode else_ ]
     | Has_undefined_var t -> List [ string "has_undefined_var"; encode t ]
     | Catch_undefined_var { value; fallback } ->
       List [ string "catch_undefined_var"; encode value; encode fallback ]
     | And_absorb_undefined_var blangs ->
       List
         (string "and_absorb_undefined_var"
          :: List.map blangs ~f:(Blang.Ast.encode encode))
     | Or_absorb_undefined_var blangs ->
       List
         (string "or_absorb_undefined_var" :: List.map blangs ~f:(Blang.Ast.encode encode))
     | Blang b -> Blang.Ast.encode encode b)
;;

let rec to_dyn = function
  | Nil -> Dyn.variant "Nil" []
  | Undefined -> Dyn.variant "Undefined" []
  | Literal sw -> Dyn.variant "Literal" [ String_with_vars.to_dyn sw ]
  | Form (_loc, form) ->
    (match form with
     | Concat ts -> Dyn.variant "Concat" (List.map ts ~f:to_dyn)
     | When (condition, t) -> Dyn.variant "When" [ blang_to_dyn condition; to_dyn t ]
     | If { condition; then_; else_ } ->
       Dyn.variant "If" [ Blang.Ast.to_dyn to_dyn condition; to_dyn then_; to_dyn else_ ]
     | Has_undefined_var t -> Dyn.variant "Has_undefined_var" [ to_dyn t ]
     | Catch_undefined_var { value; fallback } ->
       Dyn.variant "Catch_undefined_var" [ to_dyn value; to_dyn fallback ]
     | And_absorb_undefined_var blangs ->
       Dyn.variant "And_absorb_undefined_var" (List.map blangs ~f:blang_to_dyn)
     | Or_absorb_undefined_var blangs ->
       Dyn.variant "Or_absorb_undefined_var" (List.map blangs ~f:blang_to_dyn)
     | Blang b -> Dyn.variant "Blang" [ blang_to_dyn b ])

and blang_to_dyn blang = Blang.Ast.to_dyn to_dyn blang

let loc = function
  | Nil -> Loc.none
  | Undefined -> Loc.none
  | Literal sw -> String_with_vars.loc sw
  | Form (loc, _form) -> loc
;;

let map ~loc ~literal =
  let rec slang = function
    | Nil -> Nil
    | Undefined -> Undefined
    | Literal sw -> Literal (literal sw)
    | Form (l, f) ->
      let l = loc l in
      Form (l, form f)
  and form = function
    | Concat ts -> Concat (List.map ~f:slang ts)
    | When (b, t) ->
      let b = blang b in
      When (b, slang t)
    | If { condition; then_; else_ } ->
      let condition = blang condition in
      let then_ = slang then_ in
      let else_ = slang else_ in
      If { condition; then_; else_ }
    | Has_undefined_var t -> Has_undefined_var (slang t)
    | Catch_undefined_var { value; fallback } ->
      let value = slang value in
      Catch_undefined_var { value; fallback = slang fallback }
    | And_absorb_undefined_var bs -> And_absorb_undefined_var (List.map bs ~f:blang)
    | Or_absorb_undefined_var bs -> Or_absorb_undefined_var (List.map bs ~f:blang)
    | Blang b -> Blang (blang b)
  and blang b = Blang.Ast.map_string ~f:slang b in
  slang
;;

let map_loc ~f = map ~loc:f ~literal:(String_with_vars.map_loc ~f)
let map_string_with_vars ~f = map ~loc:Fun.id ~literal:f
let remove_locs = map ~loc:(fun _ -> Loc.none) ~literal:String_with_vars.remove_locs
let concat ?(loc = Loc.none) ts = Form (loc, Concat ts)
let when_ ?(loc = Loc.none) condition t = Form (loc, When (condition, t))

let if_ ?(loc = Loc.none) condition ~then_ ~else_ =
  Form (loc, If { condition; then_; else_ })
;;

let has_undefined_var ?(loc = Loc.none) t = Form (loc, Has_undefined_var t)

let catch_undefined_var ?(loc = Loc.none) value ~fallback =
  Form (loc, Catch_undefined_var { value; fallback })
;;

let or_absorb_undefined_var ?(loc = Loc.none) blangs =
  Form (loc, Or_absorb_undefined_var blangs)
;;

let and_absorb_undefined_var ?(loc = Loc.none) blangs =
  Form (loc, And_absorb_undefined_var blangs)
;;

let blang ?(loc = Loc.none) t = Form (loc, Blang t)
let pform ?(loc = Loc.none) pform = Literal (String_with_vars.make_pform loc pform)

let text ?(loc = Loc.none) text =
  Literal (String_with_vars.make_text ~quoted:true loc text)
;;

let bool ?(loc = Loc.none) bool = Form (loc, Blang (Blang.Const bool))

let is_nil = function
  | Nil -> true
  | _ -> false
;;

let rec blang_has_undefined = function
  | Blang.Const _ -> false
  | Expr Undefined -> true
  | Expr (Form (_, (And_absorb_undefined_var bs | Or_absorb_undefined_var bs)))
  | And bs
  | Or bs -> List.exists bs ~f:blang_has_undefined
  | Expr (Form (_, Blang b)) | Not b -> blang_has_undefined b
  | Expr _ | Compare _ | Compare_versions _ -> false
;;

let as_blang = function
  | Form (_, Blang b) -> Some b
  | Form (_, (And_absorb_undefined_var _ | Or_absorb_undefined_var _)) as t ->
    Some (Blang.Expr t)
  | _ -> None
;;

(* Project a simplified blang containing [Undefined] into an [Undefined]-free
   blang that evaluates to [true] iff the original evaluates to [want_true]
   (and to [false] or runtime undefined otherwise). *)
let rec blang_must_be ~want_true (b : blang) : blang =
  if not (blang_has_undefined b)
  then if want_true then b else Not b
  else (
    match b with
    | Expr Undefined -> Const false
    | Not b -> blang_must_be ~want_true:(not want_true) b
    | Expr (Form (_, Blang b)) -> blang_must_be ~want_true b
    | And bs | Expr (Form (_, And_absorb_undefined_var bs)) ->
      let bs = List.map bs ~f:(blang_must_be ~want_true) in
      if want_true
      then Expr (and_absorb_undefined_var bs)
      else Expr (or_absorb_undefined_var bs)
    | Or bs | Expr (Form (_, Or_absorb_undefined_var bs)) ->
      let bs = List.map bs ~f:(blang_must_be ~want_true) in
      if want_true
      then Expr (or_absorb_undefined_var bs)
      else Expr (and_absorb_undefined_var bs)
    | Const _ | Expr _ | Compare _ | Compare_versions _ -> if want_true then b else Not b)
;;

let rec simplify_rec = function
  | Nil -> Nil
  | Undefined -> Undefined
  | Literal sw -> Literal sw
  | Form (loc, form) ->
    (match form with
     | Concat xs ->
       (* Simplify each element and drop any that simplify to [Nil] in a single
          pass, then combine the remaining terms. *)
       let xs = List.map xs ~f:simplify_rec in
       if
         List.exists xs ~f:(function
           | Undefined -> true
           | _ -> false)
       then Undefined
       else (
         let xs = List.filter xs ~f:(fun x -> not (is_nil x)) in
         match xs with
         | [] -> Literal (String_with_vars.make_text ~quoted:true loc "")
         | [ x ] -> x
         | xs ->
           let simple_terms =
             Option.List.traverse xs ~f:(function
               | Literal sw ->
                 (match String_with_vars.text_only sw with
                  | Some text -> Some (`Text text)
                  | None ->
                    (match String_with_vars.pform_only sw with
                     | Some pform -> Some (`Pform pform)
                     | None -> None))
               | _ -> None)
           in
           (match simple_terms with
            | None -> Form (loc, Concat xs)
            | Some parts ->
              (* Each element of the concatenated list is either a string or pform
                 so it's trivial to combine them into a single [String_with_vars.t].
              *)
              let quoted =
                (* only quote strings when not quoting them would be an error *)
                not
                  (List.for_all parts ~f:(function
                     | `Pform _ -> true
                     | `Text s -> Atom.is_valid s))
              in
              let combined_sw = String_with_vars.make ~quoted loc parts in
              Literal combined_sw))
     | When (condition, t) ->
       (match (simplify_blang_rec condition : blang) with
        | Const true -> simplify_rec t
        | Const false -> Nil
        | Expr Undefined -> Undefined
        | simplified_condition ->
          (match simplify_rec t with
           | Nil -> Nil
           | t -> Form (loc, When (simplified_condition, t))))
     | If { condition; then_; else_ } ->
       (match simplify_blang_rec condition with
        | Const true -> simplify_rec then_
        | Const false -> simplify_rec else_
        | Expr Undefined -> Undefined
        | condition ->
          let then_ = simplify_rec then_ in
          let else_ = simplify_rec else_ in
          (match then_, else_ with
           | Form (_, Blang (Const true)), Form (_, Blang (Const false)) ->
             Form (loc, Blang condition)
           | Form (_, Blang (Const false)), Form (_, Blang (Const true)) ->
             Form (loc, Blang (Not condition))
           | _ when equal then_ else_ -> then_
           | _ -> Form (loc, If { condition; then_; else_ })))
     | Has_undefined_var t ->
       (match simplify_rec t with
        | Undefined | Form (_, Blang (Expr Undefined)) -> Form (loc, Blang (Const true))
        | Nil | Form (_, Blang (Const _)) -> Form (loc, Blang (Const false))
        | Literal sw when Option.is_some (String_with_vars.text_only sw) ->
          Form (loc, Blang (Const false))
        | t ->
          (match as_blang t with
           | Some b when blang_has_undefined b ->
             let catch b =
               Blang.Expr
                 (Form
                    ( loc
                    , Catch_undefined_var
                        { value = Form (loc, Blang b)
                        ; fallback = Form (loc, Blang (Const false))
                        } ))
             in
             let is_defined =
               Form
                 ( loc
                 , Or_absorb_undefined_var
                     [ catch (blang_must_be ~want_true:true b)
                     ; catch (blang_must_be ~want_true:false b)
                     ] )
             in
             simplify_rec (Form (loc, Blang (Not (Expr is_defined))))
           | _ -> Form (loc, Has_undefined_var t)))
     | Catch_undefined_var { value; fallback } ->
       (match simplify_rec value with
        | Undefined | Form (_, Blang (Expr Undefined)) -> simplify_rec fallback
        | (Nil | Form (_, Blang (Const _))) as value -> value
        | Literal sw as value when Option.is_some (String_with_vars.text_only sw) -> value
        | value ->
          let fallback = simplify_rec fallback in
          (match as_blang value with
           | Some b when blang_has_undefined b ->
             let catch b =
               Form
                 ( loc
                 , Catch_undefined_var
                     { value = Form (loc, Blang b)
                     ; fallback = Form (loc, Blang (Const false))
                     } )
             in
             let catch_true = catch (blang_must_be ~want_true:true b) in
             (match fallback with
              | Form (_, Blang (Const false)) -> simplify_rec catch_true
              | _ ->
                let catch_false = catch (blang_must_be ~want_true:false b) in
                simplify_rec
                  (Form
                     ( loc
                     , If
                         { condition = Blang.Expr catch_true
                         ; then_ = Form (loc, Blang (Const true))
                         ; else_ =
                             Form
                               ( loc
                               , If
                                   { condition = Blang.Expr catch_false
                                   ; then_ = Form (loc, Blang (Const false))
                                   ; else_ = fallback
                                   } )
                         } )))
           | _ -> Form (loc, Catch_undefined_var { value; fallback })))
     | And_absorb_undefined_var blangs ->
       (match
          simplify_blangs
            blangs
            ~flatten_nested:(function
              | Blang.Expr (Form (_, And_absorb_undefined_var blangs)) -> Some blangs
              | _ -> None)
            ~identity:true
        with
        | None -> Form (loc, Blang (Const false))
        | Some [] -> Form (loc, Blang (Const true))
        | Some [ b ] -> Form (loc, Blang b)
        | Some blangs -> Form (loc, And_absorb_undefined_var blangs))
     | Or_absorb_undefined_var blangs ->
       (match
          simplify_blangs
            blangs
            ~flatten_nested:(function
              | Blang.Expr (Form (_, Or_absorb_undefined_var blangs)) -> Some blangs
              | _ -> None)
            ~identity:false
        with
        | None -> Form (loc, Blang (Const true))
        | Some [] -> Form (loc, Blang (Const false))
        | Some [ b ] -> Form (loc, Blang b)
        | Some blangs -> Form (loc, Or_absorb_undefined_var blangs))
     | Blang b -> Form (loc, Blang (simplify_blang_rec b)))

(* Simplify a list of blangs for And/Or-like operations.

   This function simplifies each blang, flattens nested same-kind operations
   (e.g., And within And), applies boolean absorption/identity rules, and
   removes duplicates:

   - [flatten_nested] detects nested same-kind operations and extracts their
     children for flattening. For example, when simplifying [And(a, And(b, c))],
     the caller provides a [flatten_nested] that returns [Some [b; c]] for the
     inner And, resulting in a flat [And(a, b, c)]. Returns [None] for blangs
     that should not be flattened.

   - [Const (not identity)] is the absorbing element: if any element simplifies
     to this value, the entire expression is dominated and we short-circuit.
     (For And: false absorbs. For Or: true absorbs.)

   - [Const identity] is the identity element and is filtered out.
     (For And: true is identity. For Or: false is identity.)

   - Duplicate blangs (compared via [blang_equal]) are removed, keeping only
     the first occurrence.

   Returns [None] if dominated by the absorbing element, or [Some blangs] with
   the simplified list (identity elements removed, flattened, and deduplicated). *)
and simplify_blangs blangs ~flatten_nested ~identity =
  Option.List.concat_map blangs ~f:(fun blang ->
    let simplified = simplify_blang_rec blang in
    Option.value (flatten_nested simplified) ~default:[ simplified ]
    |> Option.List.concat_map ~f:(function
      | Blang.Const b when b <> identity -> None
      | Blang.Const _ -> Some []
      | b -> Some [ b ]))
  |> Option.map ~f:(fun blangs ->
    List.fold_left blangs ~init:[] ~f:(fun acc b ->
      if List.exists acc ~f:(blang_equal b) then acc else b :: acc)
    |> List.rev)

and simplify_blang_rec = function
  | Const b -> Const b
  | Expr (Literal s) as expr ->
    (match String_with_vars.text_only s with
     | Some "true" -> Const true
     | Some "false" -> Const false
     | _ -> expr)
  | Expr (Form (_, Blang blang)) -> simplify_blang_rec blang
  | Expr Undefined -> Expr Undefined
  | Expr s ->
    (match simplify_rec s with
     | Undefined -> Expr Undefined
     | Form (_, Blang blang) -> simplify_blang_rec blang
     | s -> Expr s)
  | Compare (op, lhs, rhs) ->
    let lhs = simplify_rec lhs in
    let rhs = simplify_rec rhs in
    (match lhs, rhs with
     | Undefined, _ | _, Undefined -> Expr Undefined
     | Literal l, Literal r ->
       (match op, String_with_vars.text_only l, String_with_vars.text_only r with
        | Relop.Eq, Some l, Some r -> Const (String.equal l r)
        | Relop.Neq, Some l, Some r -> Const (not (String.equal l r))
        | _ -> Compare (op, lhs, rhs))
     | _ -> Compare (op, lhs, rhs))
  | Compare_versions (op, lhs, rhs) ->
    (match simplify_rec lhs, simplify_rec rhs with
     | Undefined, _ | _, Undefined -> Expr Undefined
     | lhs, rhs -> Compare_versions (op, lhs, rhs))
  | Not blang ->
    (match simplify_blang_rec blang with
     | Const b -> Const (not b)
     | Expr Undefined -> Expr Undefined
     | Not blang -> blang
     | blang -> Not blang)
  | And blangs ->
    (match
       simplify_blangs
         blangs
         ~flatten_nested:(function
           | And xs -> Some xs
           | _ -> None)
         ~identity:true
     with
     | None -> Const false
     | Some [] -> Const true
     | Some [ b ] -> b
     | Some blangs -> And blangs)
  | Or blangs ->
    (match
       simplify_blangs
         blangs
         ~flatten_nested:(function
           | Or xs -> Some xs
           | _ -> None)
         ~identity:false
     with
     | None -> Const true
     | Some [] -> Const false
     | Some [ b ] -> b
     | Some blangs -> Or blangs)
;;

let simplify_blang b =
  let b = simplify_blang_rec b in
  if blang_has_undefined b
  then blang_must_be ~want_true:true b |> simplify_blang_rec
  else b
;;

let simplify t =
  match simplify_rec t with
  | Form (loc, Blang b) when blang_has_undefined b ->
    Form (loc, Blang (blang_must_be ~want_true:true b |> simplify_blang_rec))
  | Form (loc, (And_absorb_undefined_var _ | Or_absorb_undefined_var _)) as t
    when blang_has_undefined (Expr t) ->
    Form (loc, Blang (blang_must_be ~want_true:true (Expr t) |> simplify_blang_rec))
  | Form (loc, When (condition, body)) when blang_has_undefined condition ->
    simplify_rec
      (Form
         (loc, When (blang_must_be ~want_true:true condition |> simplify_blang_rec, body)))
  | Form (loc, If { condition; then_; else_ }) when blang_has_undefined condition ->
    simplify_rec
      (Form
         ( loc
         , If
             { condition = blang_must_be ~want_true:true condition |> simplify_blang_rec
             ; then_
             ; else_
             } ))
  | t -> t
;;

module Blang = struct
  type t = blang

  let equal = blang_equal
  let to_dyn = blang_to_dyn
  let remove_locs = Blang.Ast.map_string ~f:remove_locs
  let map_loc ~f = Blang.Ast.map_string ~f:(map_loc ~f)
  let true_ = Blang.Const true
  let false_ = Blang.Const false
  let decode = Blang.Ast.decode ~override_decode_bare_literal:None decode
  let encode = Blang.Ast.encode encode
end
