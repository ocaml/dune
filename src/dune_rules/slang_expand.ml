open Import
open Memo.O

type expander =
  String_with_vars.t
  -> ( Value.Deferred_concat.t list
       , [ `Undefined_pkg_var of Dune_lang.Package_variable_name.t | `Unavailable ] )
       result
       Memo.t

type error =
  | Undefined_pkg_var of
      { literal : String_with_vars.t
      ; variable_name : Package_variable_name.t
      }
  | Unavailable

let rec eval_rec (t : Slang.t) ~dir ~(f : expander)
  : (Value.Deferred_concat.t list, error) result Memo.t
  =
  match t with
  | Nil -> Memo.return (Ok [])
  | Undefined ->
    (* Undefined should be simplified away before expansion *)
    Code_error.raise "Unexpected Undefined in slang expansion" []
  | Literal sw ->
    f sw
    >>| Result.map_error ~f:(function
      | `Undefined_pkg_var variable_name ->
        Undefined_pkg_var { literal = sw; variable_name }
      | `Unavailable -> Unavailable)
  | Form (_loc, form) ->
    (match form with
     | Concat xs ->
       Memo.List.map xs ~f:(eval_rec ~dir ~f)
       >>| Result.List.all
       >>| Result.map ~f:(fun xs_evaluated ->
         [ Value.Deferred_concat.concat (List.concat xs_evaluated) ~sep:None ])
     | When (condition, t) ->
       let* condition = eval_blang_rec condition ~dir ~f in
       (match condition with
        | Error _ as e -> Memo.return e
        | Ok false -> Memo.return (Ok [])
        | Ok true -> eval_rec t ~dir ~f)
     | If { condition; then_; else_ } ->
       let* condition = eval_blang_rec condition ~dir ~f in
       (match condition with
        | Error _ as e -> Memo.return e
        | Ok true -> eval_rec then_ ~dir ~f
        | Ok false -> eval_rec else_ ~dir ~f)
     | Has_undefined_var t ->
       let+ result = eval_rec t ~dir ~f in
       (match result with
        | Error Unavailable -> Error Unavailable
        | Ok _ | Error (Undefined_pkg_var _) ->
          Ok
            [ Result.is_error result |> Value.of_bool |> Value.Deferred_concat.singleton ])
     | Catch_undefined_var { value; fallback } ->
       let* value = eval_rec value ~dir ~f in
       (match value with
        | Ok value -> Memo.return @@ Ok value
        | Error Unavailable as e -> Memo.return e
        | Error (Undefined_pkg_var _) -> eval_rec fallback ~dir ~f)
     | (And_absorb_undefined_var blangs | Or_absorb_undefined_var blangs) as form ->
       let identity, absorbing =
         match form with
         | And_absorb_undefined_var _ -> true, false
         | Or_absorb_undefined_var _ -> false, true
         | _ -> assert false
       in
       let value bool = Ok [ Value.Deferred_concat.singleton (Value.of_bool bool) ] in
       let rec loop acc = function
         | [] -> Memo.return acc
         | x :: xs ->
           let* x = eval_blang_rec x ~dir ~f in
           (match x with
            | Error e ->
              (* Propagate the first error rather than the last, unless a value
                 is unavailable: it could still be the absorbing one. *)
              let acc =
                match acc, e with
                | Ok _, _ | Error (Undefined_pkg_var _), Unavailable -> Error e
                | Error _, _ -> acc
              in
              loop acc xs
            | Ok result ->
              if result = absorbing then Memo.return (value result) else loop acc xs)
       in
       loop (value identity) blangs
     | Blang b ->
       eval_blang_rec b ~dir ~f
       >>| Result.map ~f:(fun bool ->
         [ Value.of_bool bool |> Value.Deferred_concat.singleton ]))

and eval_to_bool (t : Slang.t) ~dir ~f =
  let+ result = eval_rec t ~dir ~f in
  Result.map result ~f:(fun (result : Value.Deferred_concat.t list) ->
    (* Force the concatenation so that we can treat the value as a bool. *)
    let result = List.map result ~f:(fun r -> Value.Deferred_concat.force r ~dir) in
    match result with
    | [ x ] when Value.(equal true_ x) -> true
    | [ x ] when Value.(equal false_ x) -> false
    | [ ((Value.String _ | Jobs _) as value) ] ->
      let other = Value.to_string value ~dir in
      User_error.raise
        ~loc:(Slang.loc t)
        [ Pp.textf
            "This expression is used as a condition and so must evaluate to either \
             \"true\" or \"false\", however it evaluated to %S."
            other
        ]
    | [ (Dir path | Path path) ] ->
      User_error.raise
        ~loc:(Slang.loc t)
        [ Pp.textf
            "This expression is used as a condition and so must evaluate to a string \
             whose value is either \"true\" or \"false\", however it evaluated to the \
             path: %s"
            (Path.to_string path)
        ]
    | [] ->
      User_error.raise
        ~loc:(Slang.loc t)
        [ Pp.text
            "This expression is used as a condition and so must evaluate to a single \
             string whose value is either \"true\" or \"false\", however it evaluated to \
             Nil (ie. zero strings)"
        ]
    | _ :: _ :: _ as multiple_values ->
      User_error.raise
        ~loc:(Slang.loc t)
        [ Pp.textf
            "This expression is used as a condition and so must evaluate to a single \
             string whose value is either \"true\" or \"false\", however it evaluated to \
             multiple strings: %s"
            (List.map multiple_values ~f:(Value.to_string ~dir) |> String.enumerate_and)
        ])

and eval_blang_rec (t : Slang.blang) ~dir ~f =
  match t with
  | Const x -> Memo.return (Ok x)
  | Expr s -> eval_to_bool s ~dir ~f
  | And xs | Or xs ->
    let continue, result =
      match t with
      | And _ -> true, false
      | Or _ -> false, true
      | Const _ | Expr _ | Not _ | Compare _ | Compare_versions _ -> assert false
    in
    let rec loop = function
      | [] -> Memo.return (Ok continue)
      | x :: xs ->
        let* x = eval_blang_rec x ~dir ~f in
        (match x with
         | Error _ as e -> Memo.return e
         | Ok value ->
           if Bool.equal value continue then loop xs else Memo.return (Ok result))
    in
    loop xs
  | Not blang ->
    let+ result = eval_blang_rec blang ~dir ~f in
    Result.map result ~f:not
  | Compare (op, x, y) ->
    let+ x = eval_rec x ~dir ~f
    and+ y = eval_rec y ~dir ~f in
    Result.bind x ~f:(fun x ->
      Result.map y ~f:(fun y ->
        (* Force the concatenation so that we can compare the results. *)
        let concat = List.map ~f:(Value.Deferred_concat.force ~dir) in
        Relop.eval op (Value.L.compare_vals ~dir (concat x) (concat y))))
  | Compare_versions (op, x, y) ->
    let+ x_vals = eval_rec x ~dir ~f
    and+ y_vals = eval_rec y ~dir ~f in
    Result.bind x_vals ~f:(fun x_vals ->
      Result.map y_vals ~f:(fun y_vals ->
        let concat = List.map ~f:(Value.Deferred_concat.force ~dir) in
        Relop.eval
          op
          (Value.L.compare_versions
             ~dir
             (Slang.loc x, concat x_vals)
             (Slang.loc y, concat y_vals))))
;;

let raise_undefined_pkg_var = function
  | Ok x -> x
  | Error (Undefined_pkg_var { literal; variable_name }) ->
    User_error.raise
      ~loc:(String_with_vars.loc literal)
      [ Pp.textf
          "Undefined package variable %S"
          (Package_variable_name.to_string variable_name)
      ]
  | Error Unavailable ->
    Code_error.raise "Unavailable value in a fully known expansion" []
;;

let eval t ~dir ~f : Value.Deferred_concat.t list Memo.t =
  eval_rec t ~dir ~f >>| raise_undefined_pkg_var
;;

let eval_multi_located ts ~dir ~f =
  Memo.List.concat_map ts ~f:(fun t ->
    eval t ~dir ~f >>| List.map ~f:(fun value -> Slang.loc t, value))
;;

let eval_blang blang ~dir ~f = eval_blang_rec blang ~dir ~f >>| raise_undefined_pkg_var

let eval_blang_if_available blang ~dir ~f =
  eval_blang_rec blang ~dir ~f
  >>| function
  | Error Unavailable -> None
  | result -> Some (raise_undefined_pkg_var result)
;;
