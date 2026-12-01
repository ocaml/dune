open Import

module Variables = struct
  module T = struct
    type t = Variable_value.t Package_variable_name.Map.t

    let to_dyn = Package_variable_name.Map.to_dyn Variable_value.to_dyn
    let equal = Package_variable_name.Map.equal ~equal:Variable_value.equal
    let compare = Package_variable_name.Map.compare ~compare:Variable_value.compare
  end

  include T
  include Comparable.Make (T)

  let repr =
    Repr.view
      (Repr.list (Repr.pair Package_variable_name.repr Variable_value.repr))
      ~to_:Package_variable_name.Map.to_list
  ;;

  let hash t =
    Package_variable_name.Map.foldi t ~init:0 ~f:(fun key value running_hash ->
      Tuple.T3.hash
        Package_variable_name.hash
        Variable_value.hash
        Int.hash
        (key, value, running_hash))
  ;;

  let empty = Package_variable_name.Map.empty
  let is_empty = Package_variable_name.Map.is_empty

  let is_subset =
    Package_variable_name.Map.is_subset ~f:(fun value ~of_ ->
      Variable_value.equal value of_)
  ;;

  let validate t ~loc =
    match Package_variable_name.Map.find t Package_variable_name.with_test with
    | Some v ->
      if Variable_value.equal v Variable_value.true_
      then
        User_error.raise
          ?loc
          [ Pp.textf
              "Setting the %S solver variable to 'true' is not currently supported. Dune \
               already uses %S for local packages, but it cannot be applied to \
               transitive dependencies."
              Package_variable_name.(to_string with_test)
              Package_variable_name.(to_string with_test)
          ]
      else ()
    | None -> ()
  ;;

  let encode t =
    let open Encoder in
    Package_variable_name.Map.to_list t
    |> list (pair Package_variable_name.encode Variable_value.encode)
  ;;

  let decode =
    let open Decoder in
    let+ loc, bindings =
      located (repeat (pair Package_variable_name.decode Variable_value.decode))
    in
    match Package_variable_name.Map.of_list bindings with
    | Ok t ->
      validate t ~loc:(Some loc);
      t
    | Error (duplicate_key, a, b) ->
      User_error.raise
        ~loc
        [ Pp.textf
            "Duplicate entries for user variable %s (%s, %s)"
            (String.maybe_quoted (Package_variable_name.to_string duplicate_key))
            (String.maybe_quoted (Variable_value.to_string a))
            (String.maybe_quoted (Variable_value.to_string b))
        ]
  ;;

  let set t variable_name variable_value =
    let t = Package_variable_name.Map.set t variable_name variable_value in
    validate t ~loc:None;
    t
  ;;

  let get = Package_variable_name.Map.find
  let mem = Package_variable_name.Map.mem
  let extend a b = Package_variable_name.Map.superpose b a

  let pp t =
    if Package_variable_name.Map.is_empty t
    then Pp.text "(empty)"
    else
      Pp.enumerate (Package_variable_name.Map.to_list t) ~f:(fun (variable, value) ->
        Pp.textf
          "%s = %s"
          (Package_variable_name.to_string variable)
          (String.maybe_quoted (Variable_value.to_string value)))
  ;;

  let pp_oneline t =
    if Package_variable_name.Map.is_empty t
    then Pp.text "(empty)"
    else
      Pp.concat
        ~sep:(Pp.text "; ")
        (List.map (Package_variable_name.Map.to_list t) ~f:(fun (variable, value) ->
           Pp.textf
             "%s = %s"
             (Package_variable_name.to_string variable)
             (String.maybe_quoted (Variable_value.to_string value))))
  ;;

  let unset = Package_variable_name.Map.remove

  let unset_multi t variable_names =
    Package_variable_name.Set.fold variable_names ~init:t ~f:(fun variable_name t ->
      unset t variable_name)
  ;;

  let remove_all_except t variable_names =
    Package_variable_name.Map.filteri t ~f:(fun variable_name _value ->
      Package_variable_name.Set.mem variable_names variable_name)
  ;;

  let remove_all_except_platform_specific t =
    remove_all_except t Package_variable_name.platform_specific
  ;;

  let popular_platform_envs =
    let make ~os ~arch ~os_distribution ~os_family () =
      let env = empty in
      let env = set env Package_variable_name.os (Variable_value.string os) in
      let env =
        match arch with
        | Some arch -> set env Package_variable_name.arch (Variable_value.string arch)
        | None -> env
      in
      let env =
        match os_distribution with
        | Some os_distribution ->
          set
            env
            Package_variable_name.os_distribution
            (Variable_value.string os_distribution)
        | None -> env
      in
      let env =
        match os_family with
        | Some os_family ->
          set env Package_variable_name.os_family (Variable_value.string os_family)
        | None -> env
      in
      env
    in
    [ make ~os:"linux" ~arch:(Some "x86_64") ~os_distribution:None ~os_family:None ()
    ; make ~os:"linux" ~arch:(Some "arm64") ~os_distribution:None ~os_family:None ()
    ; make ~os:"macos" ~arch:(Some "x86_64") ~os_distribution:None ~os_family:None ()
    ; make ~os:"macos" ~arch:(Some "arm64") ~os_distribution:None ~os_family:None ()
    ]
  ;;

  let to_env t variable =
    match OpamVariable.Full.scope variable with
    | Self | Package _ -> None
    | Global ->
      OpamVariable.Full.variable variable
      |> Package_variable_name.of_opam
      |> get t
      |> Option.map ~f:Variable_value.to_opam_variable_contents
  ;;

  let add_sentinel_values_for_unset_platform_vars t =
    Package_variable_name.Set.fold
      Package_variable_name.platform_specific
      ~init:t
      ~f:(fun name acc ->
        if mem acc name
        then acc
        else set acc name (Variable_value.sentinel_value_of_variable_name name))
  ;;
end

module T = struct
  type t = { variables : Variables.t }

  let to_dyn { variables } = Dyn.record [ "variables", Variables.to_dyn variables ]
  let equal { variables } t = Variables.equal variables t.variables
  let compare { variables } t = Variables.compare variables t.variables
end

include T
include Comparable.Make (T)

let hash { variables } = Variables.hash variables
let make variables = { variables }
let pp { variables } = Variables.pp variables
let variables t = t.variables
let get t = Variables.get t.variables
let extend t variables = { variables = Variables.extend t.variables variables }

let unset_multi t variable_names =
  { variables = Variables.unset_multi t.variables variable_names }
;;

let add_sentinel_values_for_unset_platform_vars t =
  { variables = Variables.add_sentinel_values_for_unset_platform_vars t.variables }
;;

let default_variables =
  [ ( Package_variable_name.opam_version
    , OpamVersion.to_string OpamVersion.current |> Variable_value.string )
  ; Package_variable_name.with_doc, Variable_value.false_
  ; Package_variable_name.with_dev_setup, Variable_value.false_
  ; Package_variable_name.post, Variable_value.true_
  ]
  |> List.fold_left ~init:Variables.empty ~f:(fun acc (name, value) ->
    Variables.set acc name value)
;;

let combine ~current_system ~context ~unset =
  let variables =
    [ current_system; context ]
    |> List.filter_opt
    |> List.fold_left ~init:default_variables ~f:Variables.extend
  in
  let variables =
    match unset with
    | None -> variables
    | Some unset -> Variables.unset_multi variables unset
  in
  { variables }
;;

let to_env { variables } = Variables.to_env variables
