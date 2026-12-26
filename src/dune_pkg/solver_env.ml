open Import

module Qualifiers = struct
  let value_enum = Repr.Enum.make "solver-env-with-value" [ "none", false; "local", true ]
  let value_repr = Repr.Enum.repr value_enum
  let value_to_string = Repr.Enum.to_string value_enum

  type 'a t =
    { with_test : 'a
    ; with_doc : 'a
    ; with_dev_setup : 'a
    }

  let repr a =
    Repr.record
      "solver-env-with"
      [ Repr.field "with-test" a ~get:(fun t -> t.with_test)
      ; Repr.field "with-doc" a ~get:(fun t -> t.with_doc)
      ; Repr.field "with-dev-setup" a ~get:(fun t -> t.with_dev_setup)
      ]
  ;;

  let equal equal { with_test; with_doc; with_dev_setup } t =
    equal with_test t.with_test
    && equal with_doc t.with_doc
    && equal with_dev_setup t.with_dev_setup
  ;;

  let compare compare { with_test; with_doc; with_dev_setup } t =
    let open Ordering.O in
    let= () = compare with_test t.with_test in
    let= () = compare with_doc t.with_doc in
    compare with_dev_setup t.with_dev_setup
  ;;

  let hash hash { with_test; with_doc; with_dev_setup } =
    Tuple.T3.hash hash hash hash (with_test, with_doc, with_dev_setup)
  ;;

  let unset = { with_test = None; with_doc = None; with_dev_setup = None }

  let map { with_test; with_doc; with_dev_setup } ~f =
    { with_test = f with_test; with_doc = f with_doc; with_dev_setup = f with_dev_setup }
  ;;

  let encode { with_test; with_doc; with_dev_setup } =
    List.filter_map
      [ Package_variable_name.with_test, with_test
      ; Package_variable_name.with_doc, with_doc
      ; Package_variable_name.with_dev_setup, with_dev_setup
      ]
      ~f:(fun (variable, enabled) ->
        Option.some_if enabled (Package_variable_name.encode variable))
  ;;

  let decode =
    let open Decoder in
    let+ qualifiers = repeat (located Package_variable_name.decode) in
    List.fold_left
      qualifiers
      ~init:{ with_test = false; with_doc = false; with_dev_setup = false }
      ~f:(fun t (loc, variable) ->
        if Package_variable_name.equal variable Package_variable_name.with_test
        then { t with with_test = true }
        else if Package_variable_name.equal variable Package_variable_name.with_doc
        then { t with with_doc = true }
        else if Package_variable_name.equal variable Package_variable_name.with_dev_setup
        then { t with with_dev_setup = true }
        else
          User_error.raise
            ~loc
            [ Pp.textf "Unknown qualifier %S." (Package_variable_name.to_string variable)
            ])
  ;;

  (* The Dune language version from which "with-dev-setup" applies to local
     packages by default. *)
  let dev_setup_enabled_since = 3, 26

  let default ~dune_version =
    { with_test = true
    ; with_doc = false
    ; with_dev_setup = dune_version >= dev_setup_enabled_since
    }
  ;;
end

module Variables = struct
  module T = struct
    type t =
      { map : Variable_value.t Package_variable_name.Map.t
      ; hash : int
      }

    let to_dyn t = Package_variable_name.Map.to_dyn Variable_value.to_dyn t.map

    let equal a b =
      phys_equal a b
      || (Int.equal a.hash b.hash
          && Package_variable_name.Map.equal ~equal:Variable_value.equal a.map b.map)
    ;;

    let compare a b =
      if phys_equal a b
      then Eq
      else Package_variable_name.Map.compare ~compare:Variable_value.compare a.map b.map
    ;;
  end

  include T
  include Comparable.Make (T)

  let of_map map =
    let hash =
      Package_variable_name.Map.foldi map ~init:0 ~f:(fun key value running_hash ->
        Tuple.T3.hash
          Package_variable_name.hash
          Variable_value.hash
          Int.hash
          (key, value, running_hash))
    in
    { map; hash }
  ;;

  let repr =
    Repr.view
      (Repr.list (Repr.pair Package_variable_name.repr Variable_value.repr))
      ~to_:(fun t -> Package_variable_name.Map.to_list t.map)
  ;;

  let hash t = t.hash
  let empty = of_map Package_variable_name.Map.empty
  let is_empty t = Package_variable_name.Map.is_empty t.map

  let is_subset t ~of_ =
    Package_variable_name.Map.is_subset
      ~f:(fun value ~of_ -> Variable_value.equal value of_)
      t.map
      ~of_:of_.map
  ;;

  let encode t =
    let open Encoder in
    Package_variable_name.Map.to_list t.map
    |> list (pair Package_variable_name.encode Variable_value.encode)
  ;;

  let decode =
    let open Decoder in
    let+ loc, bindings =
      located (repeat (pair Package_variable_name.decode Variable_value.decode))
    in
    match Package_variable_name.Map.of_list bindings with
    | Ok map -> of_map map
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

  let set t k v = of_map (Package_variable_name.Map.set t.map k v)
  let get t k = Package_variable_name.Map.find t.map k
  let mem t k = Package_variable_name.Map.mem t.map k
  let extend a b = of_map (Package_variable_name.Map.superpose b.map a.map)

  let pp t =
    if Package_variable_name.Map.is_empty t.map
    then Pp.text "(empty)"
    else
      Pp.enumerate (Package_variable_name.Map.to_list t.map) ~f:(fun (variable, value) ->
        Pp.textf
          "%s = %s"
          (Package_variable_name.to_string variable)
          (String.maybe_quoted (Variable_value.to_string value)))
  ;;

  let pp_oneline t =
    if Package_variable_name.Map.is_empty t.map
    then Pp.text "(empty)"
    else
      Pp.concat
        ~sep:(Pp.text "; ")
        (Package_variable_name.Map.to_list_map t.map ~f:(fun variable value ->
           Pp.textf
             "%s = %s"
             (Package_variable_name.to_string variable)
             (String.maybe_quoted (Variable_value.to_string value))))
  ;;

  let unset t k = of_map (Package_variable_name.Map.remove t.map k)

  let unset_multi t variable_names =
    Package_variable_name.Set.fold variable_names ~init:t.map ~f:(fun variable_name map ->
      Package_variable_name.Map.remove map variable_name)
    |> of_map
  ;;

  let remove_all_except t variable_names =
    Package_variable_name.Map.filteri t.map ~f:(fun variable_name _value ->
      Package_variable_name.Set.mem variable_names variable_name)
    |> of_map
  ;;

  let remove_all_except_platform_specific t =
    remove_all_except t Package_variable_name.platform_specific
  ;;

  let default_platform t =
    remove_all_except
      t
      (Package_variable_name.Set.of_list
         [ Package_variable_name.arch; Package_variable_name.os ])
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

  let to_env t (variable : OpamFilter.Full_variable.t) =
    match variable.scope with
    | Self | Package _ -> None
    | Global ->
      get t variable.variable |> Option.map ~f:Variable_value.to_opam_variable_contents
  ;;

  let add_sentinel_values_for_unset_platform_vars t =
    Package_variable_name.Set.fold
      Package_variable_name.platform_specific
      ~init:t.map
      ~f:(fun name acc ->
        if Package_variable_name.Map.mem acc name
        then acc
        else
          Package_variable_name.Map.set
            acc
            name
            (Variable_value.sentinel_value_of_variable_name name))
    |> of_map
  ;;
end

module T = struct
  type t =
    { variables : Variables.t
    ; qualifiers : bool Qualifiers.t
    }

  let to_dyn { variables; qualifiers } =
    Dyn.record
      [ "variables", Variables.to_dyn variables
      ; "qualifiers", Repr.to_dyn (Qualifiers.repr Qualifiers.value_repr) qualifiers
      ]
  ;;

  let equal { variables; qualifiers } t =
    Variables.equal variables t.variables
    && Qualifiers.equal Bool.equal qualifiers t.qualifiers
  ;;

  let compare { variables; qualifiers } t =
    let open Ordering.O in
    let= () = Variables.compare variables t.variables in
    Qualifiers.compare Bool.compare qualifiers t.qualifiers
  ;;
end

include T
include Comparable.Make (T)

let hash { variables; qualifiers } =
  Tuple.T2.hash Variables.hash (Qualifiers.hash Bool.hash) (variables, qualifiers)
;;

let make variables qualifiers = { variables; qualifiers }

let pp { variables; qualifiers } =
  let qualifiers =
    List.filter
      [ Package_variable_name.with_test, qualifiers.with_test
      ; Package_variable_name.with_doc, qualifiers.with_doc
      ; Package_variable_name.with_dev_setup, qualifiers.with_dev_setup
      ]
      ~f:(fun (variable, _) -> not (Variables.mem variables variable))
  in
  Pp.vbox
    (Pp.concat
       ~sep:Pp.cut
       [ Variables.pp variables
       ; Pp.enumerate qualifiers ~f:(fun (variable, value) ->
           Pp.textf
             "%s = %s"
             (Package_variable_name.to_string variable)
             (Qualifiers.value_to_string value))
       ])
;;

let variables t = t.variables
let qualifiers t = t.qualifiers
let get t = Variables.get t.variables
let extend t variables = { t with variables = Variables.extend t.variables variables }

let unset_multi t variable_names =
  { t with variables = Variables.unset_multi t.variables variable_names }
;;

let add_sentinel_values_for_unset_platform_vars t =
  { t with variables = Variables.add_sentinel_values_for_unset_platform_vars t.variables }
;;

let without_test t =
  { variables = Variables.unset t.variables Package_variable_name.with_test
  ; qualifiers = { t.qualifiers with with_test = false }
  }
;;

let default_variables =
  [ ( Package_variable_name.opam_version
    , Variable_value.string OpamFile.OPAM.current_version )
  ; Package_variable_name.post, Variable_value.true_
  ]
  |> List.fold_left ~init:Variables.empty ~f:(fun acc (name, value) ->
    Variables.set acc name value)
;;

let combine ~dune_version ~current_system ~context ~qualifiers ~unset =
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
  let default = Qualifiers.default ~dune_version in
  let { Qualifiers.with_test; with_doc; with_dev_setup } = qualifiers in
  { variables
  ; qualifiers =
      { with_test = Option.value with_test ~default:default.with_test
      ; with_doc = Option.value with_doc ~default:default.with_doc
      ; with_dev_setup = Option.value with_dev_setup ~default:default.with_dev_setup
      }
  }
;;

let to_env ~local { variables; qualifiers } (variable : OpamFilter.Full_variable.t) =
  match Variables.to_env variables variable with
  | Some _ as value -> value
  | None ->
    (match variable.scope with
     | Self | Package _ -> None
     | Global ->
       let variable_name = variable.variable in
       let value =
         if Package_variable_name.equal variable_name Package_variable_name.with_test
         then Some qualifiers.with_test
         else if Package_variable_name.equal variable_name Package_variable_name.with_doc
         then Some qualifiers.with_doc
         else if
           Package_variable_name.equal variable_name Package_variable_name.with_dev_setup
         then Some qualifiers.with_dev_setup
         else None
       in
       Option.map value ~f:(fun value -> OpamFilter.B (value && local)))
;;
