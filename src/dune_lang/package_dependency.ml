open Import

type t =
  { name : Package_name.t
  ; constraint_ : Package_constraint.t option
  }

module Well_formed_name = struct
  module T = struct
    include Package_name.Opam_compatible

    let module_ = "Package_dependency.Name"
    let description = "package dependency"
    let description_of_valid_string = Some description_of_valid_string

    let better_hint s =
      match String.lsplit2 s ~on:'.' with
      | None -> make_valid s
      | Some (before, after) ->
        if Option.is_some (of_string_opt before) && not (String.is_empty after)
        then sprintf "(%s (= %s))" before after
        else make_valid s
    ;;

    let hint_valid = Some better_hint
  end

  module TT = Dune_util.Stringlike.Make (T)

  let decode =
    let open Decoder in
    TT.decode >>| T.to_package_name
  ;;
end

let encode { name; constraint_ } =
  let open Encoder in
  match constraint_ with
  | None -> Package_name.encode name
  | Some c -> pair Package_name.encode Package_constraint.encode (name, c)
;;

(* Check for common typos in package dependency constraints *)
let check_for_typo ~loc { name; constraint_ } =
  let open Package_constraint in
  match constraint_ with
  | Some (Uop (Relop.Eq, Value.String_literal "version")) ->
    let message =
      User_message.make
        ~loc
        [ Pp.textf
            "Possible typo in constraint for dependency %S: '(= version)' might be a \
             mistake."
            (Package_name.to_string name)
        ]
        ~hints:
          [ Pp.textf
              "Did you mean to use the `:version` variable instead? Example: (depends \
               (%s (= :version)))"
              (Package_name.to_string name)
          ]
    in
    Some message
  | Some (Bvar var) when String.equal (Package_variable_name.to_string var) "with_test" ->
    let message =
      User_message.make
        ~loc
        [ Pp.textf
            "Possible typo in constraint for dependency %S: ':with_test' might be a \
             mistake."
            (Package_name.to_string name)
        ]
        ~hints:
          [ Pp.textf
              "Did you mean to use ':with-test' instead? Example: (depends (%s \
               :with-test))"
              (Package_name.to_string name)
          ]
    in
    Some message
  | _ -> None
;;

let decode =
  let open Decoder in
  let constrained =
    let+ loc = loc
    and+ name = Package_name.decode
    and+ expr = Package_constraint.decode in
    let result = { name; constraint_ = Some expr } in
    (* Check for typos and emit warnings *)
    (match check_for_typo ~loc result with
     | Some msg -> User_warning.emit_message msg
     | None -> ());
    result
  in
  peek_exn
  >>= function
  | List _ -> enter constrained
  | _ ->
    let+ name = Well_formed_name.decode in
    { name; constraint_ = None }
;;

let repr =
  Repr.record
    "package-dependency"
    [ Repr.field "name" Package_name.repr ~get:(fun t -> t.name)
    ; Repr.field
        "constr"
        Repr.(option (abstract Package_constraint.to_dyn))
        ~get:(fun t -> t.constraint_)
    ]
;;

let to_dyn = Repr.to_dyn repr

let equal { name; constraint_ } t =
  Package_name.equal name t.name
  && Option.equal Package_constraint.equal constraint_ t.constraint_
;;

let hash { name; constraint_ } =
  Tuple.T2.hash Package_name.hash (Option.hash Package_constraint.hash) (name, constraint_)
;;

let rec has_constraint_on var (constraint_ : Package_constraint.t) =
  match constraint_ with
  | Bvar candidate -> Package_variable_name.equal var candidate
  | And constraints -> List.exists ~f:(has_constraint_on var) constraints
  | Or constraints -> List.for_all ~f:(has_constraint_on var) constraints
  | Not constraint_ -> not @@ has_constraint_on var constraint_
  | Uop _ | Bop _ ->
    (* unary or binary operators don't make sense on variable names *)
    false
;;

let has_constraint_on var ({ name = _; constraint_ } : t) =
  match constraint_ with
  | None -> false
  | Some constraint_ -> has_constraint_on var constraint_
;;
