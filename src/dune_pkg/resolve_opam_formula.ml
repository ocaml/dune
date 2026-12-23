open Import
module Relop = Dune_lang.Relop

let apply_filter env ~(formula : OpamTypes.filtered_formula) : OpamTypes.formula =
  OpamFilter.gen_filter_formula
    (OpamFormula.partial_eval (fun (form : _ OpamTypes.filter_or_constraint) ->
       match form with
       | Filter flt ->
         `Formula (Atom (OpamTypes.Filter (OpamFilter.partial_eval env flt)))
       | Constraint (relop, filter) ->
         let filter = OpamFilter.partial_eval env filter in
         `Formula (Atom (Constraint (relop, filter)))))
    formula
  |> OpamFilter.filter_deps ~build:true ~post:false ~dev:false ~default:false
;;

module Version_constraint = struct
  type t = Relop.t * Package_version.t

  let of_opam ((relop, version) : OpamFormula.version_constraint) =
    let package_version = Package_version.of_opam_package_version version in
    Package_dependency.Constraint.Op.of_opam relop, package_version
  ;;

  let repr = Repr.(pair (abstract Relop.to_dyn) Package_version.repr)

  let to_string (op, package_version) =
    sprintf "%s %s" (Relop.to_string op) (Package_version.to_string package_version)
  ;;
end

module Unsatisfied_formula_hint = struct
  type t =
    | Missing_package of Package_name.t
    | Unsatisfied_version_constraint of
        { package_name : Package_name.t
        ; found_version : Package_version.t
        ; version_constraint : Version_constraint.t
        }

  let unsatisfied_version_constraint_repr =
    Repr.record
      "unsatisfied-version-constraint"
      [ Repr.field "package_name" Package_name.repr ~get:(fun (name, _, _) -> name)
      ; Repr.field "found_version" Package_version.repr ~get:(fun (_, version, _) ->
          version)
      ; Repr.field "version_constraint" Version_constraint.repr ~get:(fun (_, _, c) -> c)
      ]
  ;;

  let repr =
    Repr.variant
      "unsatisfied-formula-hint"
      [ Repr.case "Missing_package" Package_name.repr ~proj:(function
          | Missing_package package_name -> Some package_name
          | Unsatisfied_version_constraint _ -> None)
      ; Repr.case
          "Unsatisfied_version_constraint"
          unsatisfied_version_constraint_repr
          ~proj:(function
          | Unsatisfied_version_constraint
              { package_name; found_version; version_constraint } ->
            Some (package_name, found_version, version_constraint)
          | Missing_package _ -> None)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  let pp = function
    | Missing_package missing_package ->
      Pp.textf "Package %S is missing" (Package_name.to_string missing_package)
    | Unsatisfied_version_constraint { package_name; found_version; version_constraint }
      ->
      Pp.textf
        "Found version %S of package %S which doesn't satisfy the required version \
         constraint %S"
        (Package_version.to_string found_version)
        (Package_name.to_string package_name)
        (Version_constraint.to_string version_constraint)
  ;;
end

type unsatisfied_formula =
  [ `Formula_could_not_be_satisfied of Unsatisfied_formula_hint.t list ]

let dedup_package_names package_names =
  let ret_reversed, _ =
    List.fold_left
      package_names
      ~init:([], Package_name.Set.empty)
      ~f:(fun (ret_reversed, seen) x ->
        if Package_name.Set.mem seen x
        then ret_reversed, seen
        else x :: ret_reversed, Package_name.Set.add seen x)
  in
  List.rev ret_reversed
;;

(* Override the setting of the "post" variable to a given boolean
   value by passing [Some value], or force it to be unset by passing
   [None]. *)
let override_post post_value env var =
  match OpamVariable.Full.scope var with
  | Global
    when Package_variable_name.equal
           (Package_variable_name.of_opam @@ OpamVariable.Full.variable var)
           Package_variable_name.post -> Option.map post_value ~f:(fun b -> OpamTypes.B b)
  | _ -> env var
;;

let check_version_formula ~package_name ~found_version (vf : OpamFormula.version_formula) =
  let opam_version = Package_version.to_opam_package_version found_version in
  let rec eval = function
    | OpamFormula.Empty -> Ok ()
    | Block f -> eval f
    | Atom constraint_ ->
      if OpamFormula.check_version_formula (Atom constraint_) opam_version
      then Ok ()
      else
        Error
          [ Unsatisfied_formula_hint.Unsatisfied_version_constraint
              { package_name
              ; found_version
              ; version_constraint = Version_constraint.of_opam constraint_
              }
          ]
    | And (a, b) ->
      (match eval a with
       | Error _ as err -> err
       | Ok () -> eval b)
    | Or (a, b) ->
      (match eval a with
       | Ok () -> Ok ()
       | Error errs_a ->
         (match eval b with
          | Ok () -> Ok ()
          | Error errs_b -> Error (errs_a @ errs_b)))
  in
  eval vf
;;

let filtered_formula_to_package_names ~env ~packages formula =
  let env_no_post = override_post (Some false) env in
  let eval_atom opam_package_name cond =
    match apply_filter env ~formula:(OpamFormula.Atom (opam_package_name, cond)) with
    | OpamFormula.Empty -> `Empty
    | Atom (_, version_formula) ->
      let package_name = Package_name.of_opam_package_name opam_package_name in
      (match Package_name.Map.find packages package_name with
       | None -> `Error [ Unsatisfied_formula_hint.Missing_package package_name ]
       | Some found_version ->
         (match check_version_formula ~package_name ~found_version version_formula with
          | Error hints -> `Error hints
          | Ok () ->
            let is_regular =
              match
                apply_filter
                  env_no_post
                  ~formula:(OpamFormula.Atom (opam_package_name, cond))
              with
              | Atom (_, regular_vf) ->
                OpamFormula.check_version_formula
                  regular_vf
                  (Package_version.to_opam_package_version found_version)
              | _ -> false
            in
            `Ok (if is_regular then [ package_name ] else [])))
    | _ ->
      Code_error.raise
        "apply_filter on Atom returned non-Atom formula"
        [ "package", Dyn.string (OpamPackage.Name.to_string opam_package_name) ]
  in
  let rec eval = function
    | OpamFormula.Empty -> `Empty
    | Block f -> eval f
    | Atom (opam_package_name, cond) -> eval_atom opam_package_name cond
    | And (a, b) ->
      (match eval a with
       | `Empty -> eval b
       | `Error _ as err -> err
       | `Ok xs ->
         (match eval b with
          | `Empty -> `Ok xs
          | `Error _ as err -> err
          | `Ok ys -> `Ok (xs @ ys)))
    | Or (a, b) ->
      (match eval a with
       | `Empty -> eval b
       | `Ok _ as ok -> ok
       | `Error errs_a ->
         (match eval b with
          | `Empty -> `Error errs_a
          | `Ok _ as ok -> ok
          | `Error errs_b -> `Error (errs_a @ errs_b)))
  in
  match eval formula with
  | `Empty -> Ok []
  | `Ok deps -> Ok (dedup_package_names deps)
  | `Error hints -> Error (`Formula_could_not_be_satisfied hints)
;;
