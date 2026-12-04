open Import

type t = { expanded_variables : Package_variable_name.Set.t }

let empty = { expanded_variables = Package_variable_name.Set.empty }

module Updater = struct
  type stats = t
  type t = stats ref

  let init () = ref empty
  let snapshot t = !t

  let expand_variable t variable =
    let { expanded_variables } = !t in
    t
    := { expanded_variables = Package_variable_name.Set.add expanded_variables variable }
  ;;

  let wrap_env t env variable =
    (match OpamVariable.Full.scope variable with
     | Self | Package _ -> ()
     | Global ->
       let variable_name =
         OpamVariable.Full.variable variable |> Package_variable_name.of_opam
       in
       expand_variable t variable_name);
    env variable
  ;;
end

module Expanded_variable_bindings = struct
  type t =
    { variable_values : (Package_variable_name.t * Variable_value.t) list
    ; unset_variables : Package_variable_name.t list
    ; qualifiers : bool Solver_env.Qualifiers.t
    }

  (* The qualifiers of lockdirs with no "qualifiers" entry in their lock
     data. *)
  let default_qualifiers =
    { Solver_env.Qualifiers.with_test = true; with_doc = false; with_dev_setup = false }
  ;;

  let empty =
    { variable_values = []; unset_variables = []; qualifiers = default_qualifiers }
  ;;

  let is_default_qualifiers qualifiers =
    Solver_env.Qualifiers.equal Bool.equal qualifiers default_qualifiers
  ;;

  let is_empty { variable_values; unset_variables; qualifiers } =
    List.is_empty variable_values
    && List.is_empty unset_variables
    && is_default_qualifiers qualifiers
  ;;

  let of_variable_set variables solver_env =
    Package_variable_name.Set.to_list variables
    |> List.fold_left
         ~init:{ empty with qualifiers = Solver_env.qualifiers solver_env }
         ~f:(fun acc variable ->
           match Solver_env.get solver_env variable with
           | Some value ->
             { acc with variable_values = (variable, value) :: acc.variable_values }
           | None -> { acc with unset_variables = variable :: acc.unset_variables })
  ;;

  let decode =
    let open Decoder in
    fields
      (let+ variable_values =
         field
           "variable_values"
           ~default:[]
           (repeat (pair Package_variable_name.decode Variable_value.decode))
       and+ unset_variables =
         field "unset_variables" ~default:[] (repeat Package_variable_name.decode)
       and+ qualifiers =
         field "qualifiers" ~default:default_qualifiers Solver_env.Qualifiers.decode
       in
       { variable_values; unset_variables; qualifiers })
  ;;

  let encode { variable_values; unset_variables; qualifiers } =
    let open Dune_lang.Encoder in
    (if List.is_empty variable_values
     then []
     else
       [ Dune_sexp.List
           (string "variable_values"
            :: List.map
                 ~f:(pair Package_variable_name.encode Variable_value.encode)
                 variable_values)
       ])
    @ (if List.is_empty unset_variables
       then []
       else
         [ Dune_sexp.List
             (string "unset_variables"
              :: List.map ~f:Package_variable_name.encode unset_variables)
         ])
    @
    if is_default_qualifiers qualifiers
    then []
    else
      [ Dune_sexp.List (string "qualifiers" :: Solver_env.Qualifiers.encode qualifiers) ]
  ;;

  let equal { variable_values; unset_variables; qualifiers } t =
    List.equal
      (Tuple.T2.equal Package_variable_name.equal Variable_value.equal)
      variable_values
      t.variable_values
    && List.equal Package_variable_name.equal unset_variables t.unset_variables
    && Solver_env.Qualifiers.equal Bool.equal qualifiers t.qualifiers
  ;;

  let repr =
    Repr.record
      "expanded-variable-bindings"
      [ Repr.field
          "variable_values"
          Repr.(list (pair Package_variable_name.repr Variable_value.repr))
          ~get:(fun t -> t.variable_values)
      ; Repr.field
          "unset_variables"
          Repr.(list Package_variable_name.repr)
          ~get:(fun t -> t.unset_variables)
      ; Repr.field
          "qualifiers"
          (Solver_env.Qualifiers.repr Solver_env.Qualifiers.value_repr)
          ~get:(fun t -> t.qualifiers)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  let to_solver_env { variable_values; unset_variables = _; qualifiers } =
    Solver_env.make
      (List.fold_left
         variable_values
         ~init:Solver_env.Variables.empty
         ~f:(fun acc (variable, value) -> Solver_env.Variables.set acc variable value))
      qualifiers
  ;;

  let validate_against_solver_env t solver_env =
    let hints =
      [ Pp.text
          "This can happen if the \"solver_env\" or the \"with-*\" fields for the \
           lockdir in the dune-workspace file have changed. Regenerate the lockdir by \
           running:"
      ; User_message.command "dune pkg lock"
      ]
    in
    List.iter t.variable_values ~f:(fun (variable_name, variable_value) ->
      Option.iter
        (Solver_env.get solver_env variable_name)
        ~f:(fun variable_value_in_env ->
          if not (Variable_value.equal variable_value_in_env variable_value)
          then
            User_error.raise
              [ Pp.textf
                  "The dependency solution relies on the assignment of the solver \
                   variable %S to %S but the solver environment in the workspace would \
                   assign it the value %S."
                  (Package_variable_name.to_string variable_name)
                  (Variable_value.to_string variable_value)
                  (Variable_value.to_string variable_value_in_env)
              ]
              ~hints));
    List.iter t.unset_variables ~f:(fun variable_name ->
      Option.iter (Solver_env.get solver_env variable_name) ~f:(fun variable_value ->
        User_error.raise
          [ Pp.textf
              "The dependency solution relies on the variable %S not being assigned a \
               value but the solver environment in the workspace would assign it the \
               value %S."
              (Package_variable_name.to_string variable_name)
              (Variable_value.to_string variable_value)
          ]
          ~hints));
    let qualifiers = Solver_env.qualifiers solver_env in
    let changed =
      List.filter_map
        [ Package_variable_name.with_test, t.qualifiers.with_test, qualifiers.with_test
        ; Package_variable_name.with_doc, t.qualifiers.with_doc, qualifiers.with_doc
        ; ( Package_variable_name.with_dev_setup
          , t.qualifiers.with_dev_setup
          , qualifiers.with_dev_setup )
        ]
        ~f:(fun (variable_name, value, workspace_value) ->
          Option.some_if
            (not (Bool.equal value workspace_value))
            (sprintf "%S" (Package_variable_name.to_string variable_name)))
    in
    match changed with
    | [] -> ()
    | _ :: tail ->
      User_error.raise
        [ Pp.textf
            "The lock dir is not in sync with your dune-workspace %s %s."
            (String.enumerate_and changed)
            (if List.is_empty tail then "qualifier" else "qualifiers")
        ]
        ~hints:
          [ Pp.concat
              ~sep:Pp.space
              [ Pp.text "Regenerate the lockdir by running"
              ; User_message.command "dune pkg lock"
              ]
          ]
  ;;

  let remove_platform_specific { variable_values; unset_variables; qualifiers } =
    let is_platform_specific variable_name =
      Package_variable_name.Set.mem Package_variable_name.platform_specific variable_name
    in
    { variable_values =
        List.filter variable_values ~f:(fun (variable_name, _) ->
          not (is_platform_specific variable_name))
    ; unset_variables = List.filter unset_variables ~f:(Fun.negate is_platform_specific)
    ; qualifiers
    }
  ;;
end
