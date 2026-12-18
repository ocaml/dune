open Import

let add_self_to_filter_env package env variable =
  match OpamVariable.Full.scope variable with
  | Self | Package _ -> env variable
  | Global ->
    let var_name = Package_variable_name.of_opam (OpamVariable.Full.variable variable) in
    if Package_variable_name.(equal var_name name)
    then Some (OpamVariable.S (OpamPackage.Name.to_string (OpamPackage.name package)))
    else if Package_variable_name.(equal var_name version)
    then Some (S (OpamPackage.Version.to_string (OpamPackage.version package)))
    else env variable
;;

let local_package_env (local_package : Local_package.For_solver.t) ~solver_env =
  let opam_package =
    OpamPackage.create
      (Package_name.to_opam_package_name local_package.name)
      (Package_version.to_opam_package_version local_package.version)
  in
  Solver_env.to_env solver_env ~local:true |> add_self_to_filter_env opam_package
;;

let disable names env v =
  if
    OpamVariable.Full.is_global v
    && Package_variable_name.one_of
         (Package_variable_name.of_opam (OpamVariable.Full.variable v))
         names
  then Some (OpamVariable.B false)
  else env v
;;

let filtered_names env formula =
  Resolve_opam_formula.apply_filter env ~formula
  |> OpamFormula.atoms
  |> List.map ~f:(fun (name, _) -> Package_name.of_opam_package_name name)
;;

let local_package_dependencies local_package ~solver_env ~packages ~dune_version =
  let env = local_package_env local_package ~solver_env in
  let packages = Package_name.Map.set packages Dune_dep.name dune_version in
  let formula = Dependency_formula.to_filtered_formula local_package.dependencies in
  Resolve_opam_formula.filtered_formula_to_package_names ~env ~packages formula
  |> Result.map ~f:(fun { Resolve_opam_formula.regular; post } ->
    let depends =
      match post with
      | [] -> regular
      | _ ->
        let env = disable Package_variable_name.[ with_test; with_dev_setup ] env in
        let non_dev = Package_name.Set.of_list (filtered_names env formula) in
        regular
        @ List.filter post ~f:(fun name -> not (Package_name.Set.mem non_dev name))
    in
    List.filter depends ~f:(Fun.negate (Package_name.equal Dune_dep.name)))
;;

let filtered_depopt_names env (local_package : Local_package.For_solver.t) =
  List.concat_map local_package.depopts ~f:(fun depopt ->
    filtered_names env (Package_dependency.to_opam_filtered_formula depopt))
;;

let local_package_dependencies_with_depopts
      (local_package : Local_package.For_solver.t)
      ~solver_env
      ~packages
      ~dune_version
  =
  local_package_dependencies local_package ~solver_env ~packages ~dune_version
  |> Result.map ~f:(fun depends ->
    let depopts =
      let env = local_package_env local_package ~solver_env in
      filtered_depopt_names env local_package
      |> List.filter ~f:(Package_name.Map.mem packages)
    in
    depends @ depopts)
;;

let local_package_install_dependency_names local_package ~solver_env =
  let env =
    local_package_env local_package ~solver_env
    |> disable Package_variable_name.[ with_test; with_dev_setup; with_doc ]
  in
  filtered_names env (Dependency_formula.to_filtered_formula local_package.dependencies)
  @ filtered_depopt_names env local_package
;;

let partial_eval_filter = function
  | None -> `Filter None
  | Some f ->
    let env = Fun.const None in
    (match OpamFilter.eval_to_bool env f with
     | exception (Failure _ | Invalid_argument _) -> `Filter (Some f)
     | b -> if b then `Filter None else `Skip)
;;

let is_valid_global_variable_name = function
  | "root" -> false
  | _ -> true
;;

(* CR-rgrinberg: we need this validation in substitution actions as well *)
let is_valid_package_variable_name = function
  | "hash" | "misc" | "opam-version" | "depends" | "build" | "opamfile" -> false
  | _ -> true
;;

let invalid_variable_error ~loc variable =
  User_error.raise
    ~loc
    [ Pp.textf "Cannot translate opam variable %S." (OpamVariable.to_string variable)
    ; Pp.text "Dune only supports a subset of opam variables when translating opam files."
    ]
;;

(* CR-someday Alizter: This function is very mysterious and does a lot of
   things. We should either make it easier to understand or refactor it into
   more logical steps. Comments explaining what [packages] is would also be
   useful. (It's for {foo+bar+zar:asdf} payloads). *)
let opam_variable_to_slang =
  let opam_var_to_pform variable_name scope =
    Package_variable.to_pform { Package_variable.name = variable_name; scope }
    |> Slang.pform
  in
  fun ~loc ~packages_in_solution ~for_string_interp packages variable ->
    let variable_string = OpamVariable.to_string variable in
    let variable_name = Package_variable_name.of_string variable_string in
    let convert_with_package_name package_name =
      match is_valid_package_variable_name variable_string with
      | false -> invalid_variable_error ~loc variable
      | true ->
        (match package_name with
         | Some p ->
           let pkg_name = Package_name.of_opam_package_name p in
           let pform = opam_var_to_pform variable_name (Package pkg_name) in
           if Package_name.Map.mem packages_in_solution pkg_name
           then pform
           else
             Package_variable_name.absent_package_value ~for_string_interp variable_name
             |> Option.value ~default:pform
         | None -> opam_var_to_pform variable_name Self)
    in
    match packages with
    | [] ->
      (match is_valid_global_variable_name variable_string with
       | false ->
         (* Note that there's no syntactic distinction between global variables
          and package variables in the current package. This check will prevent
          invalid global variable names from being used for package variables in the
          current package where the optional qualifier "_:" is omitted. *)
         invalid_variable_error ~loc variable
       | true ->
         (match Pform.Var.of_opam_global_variable_name variable_string with
          | Some global_var -> Slang.pform (Pform.Var global_var)
          | None -> convert_with_package_name None))
    | [ package_name ] -> convert_with_package_name package_name
    | many ->
      let many = List.map many ~f:convert_with_package_name in
      Slang.blang (Blang.And (List.map many ~f:(fun slang -> Blang.Expr slang)))
;;

(* Handles the special case for packages whose names contain '+' characters
   where a special form of string interpolation is used. From the opam manual:
   Warning: if the package name contains a + character (e.g. conf-g++), their
   variables may only be accessed using opam 2.2 via string interpolation,
   with the following syntax:

     "%{?conf-g++:your-variable:}%"
*)
let desugar_special_string_interpolation_syntax
      ((packages, variable, string_converter) as fident)
  =
  match string_converter with
  | Some (package_and_variable, "")
    when List.is_empty packages && String.is_empty (OpamVariable.to_string variable) ->
    (match String.lsplit2 package_and_variable ~on:':' with
     | Some (package, variable) ->
       ( [ Some (OpamPackage.Name.of_string package) ]
       , OpamVariable.of_string variable
       , None )
     | None -> fident)
  | _ -> fident
;;

let opam_fident_to_slang ~loc ~packages_in_solution ~for_string_interp fident =
  let packages, variable, string_converter =
    OpamFilter.desugar_fident fident |> desugar_special_string_interpolation_syntax
  in
  let for_string_interp =
    match string_converter with
    | Some _ -> false
    | None -> for_string_interp
  in
  let slang =
    opam_variable_to_slang ~loc ~packages_in_solution ~for_string_interp packages variable
  in
  match string_converter with
  | None -> slang
  | Some (then_, else_) ->
    (* The "else" case is also used when evaluating the condition would expand
       an undefined variable. The catch_undefined_var operator is used to
       convert expressions that throw undefined variable exceptions into false.
    *)
    (match slang with
     | Form (_, Blang (Blang.Const false)) | Slang.Undefined -> Slang.text else_
     | _ ->
       let condition =
         Blang.Expr (Slang.catch_undefined_var slang ~fallback:(Slang.bool false))
       in
       Slang.if_ condition ~then_:(Slang.text then_) ~else_:(Slang.text else_))
;;

let opam_raw_fident_to_slang ~loc ~packages_in_solution ~for_string_interp raw_ident =
  OpamTypesBase.filter_ident_of_string raw_ident
  |> opam_fident_to_slang ~loc ~packages_in_solution ~for_string_interp
;;

let opam_string_to_slang ~packages_in_solution ~package ~loc opam_string =
  Re.Seq.split_full OpamFilter.string_interp_regex opam_string
  |> Seq.map ~f:(function
    | `Text text -> Slang.text text
    | `Delim group ->
      (match Re.Group.get group 0 with
       | "%%" -> Slang.text "%"
       | interp
         when String.starts_with ~prefix:"%{" interp
              && String.ends_with ~suffix:"}%" interp ->
         let ident = String.sub ~pos:2 ~len:(String.length interp - 4) interp in
         opam_raw_fident_to_slang ~loc ~packages_in_solution ~for_string_interp:true ident
       | other ->
         User_error.raise
           ~loc
           [ Pp.textf
               "Encountered malformed variable interpolation while processing commands \
                for package %s."
               (OpamPackage.to_string package)
           ; Pp.text "The variable interpolation:"
           ; Pp.text other
           ]))
  |> List.of_seq
  |> Slang.concat
;;

let opam_env_update_to_env_update (var, env_op, value_string, _) : _ Action.Env_update.t =
  { Action.Env_update.op = env_op
  ; var = Env.Var.of_string var
  ; value = String_with_vars.make_text Loc.none value_string
  }
;;

let make_action = function
  | [] -> None
  | [ action ] -> Some action
  | actions -> Some (Action.Progn actions)
;;

let resolve_depopts ~resolve depopts =
  let rec collect acc depopts =
    match (depopts : OpamTypes.filtered_formula) with
    | Or ((Atom (_, _) as dep), depopts) -> collect (dep :: acc) depopts
    | Atom (_, _) as dep -> dep :: acc
    | Empty -> acc
    | _ ->
      (* We rely on depopts always being a list of or'ed package names. Opam
         verifies this for us at parsing time. Packages defined in dune-project
         files have this restriction for depopts and regular deps *)
      Code_error.raise "invalid depopts" [ "depopts", Opam_dyn.filtered_formula depopts ]
  in
  OpamFormula.ors_to_list depopts
  |> List.concat_map ~f:(fun x ->
    collect [] x
    |> List.rev
    |> List.concat_map ~f:(fun depopt ->
      match resolve depopt with
      | Error _ -> []
      | Ok { Resolve_opam_formula.post = _; regular } ->
        (* CR-someday rgrinberg: think about post deps *)
        regular))
;;

(* Translate an Opam filter into Dune's "Slang" DSL. The main difference between
   the two languages is in their treatment of undefined package variables. In
   Opam filters, undefined variables take on the value <undefined> which
   is "falsey" in some contexts and propagates through boolean operators if
   their result could be affected by the <undefined> term. Slang doesn't have an
   <undefined> value but raises an exception when an undefined variable is
   expanded. There are two operators in Slang for handling exceptions:

   - "(has_undefined_var <arg>)" evaluates <arg>, discarding the result, and
     returns a boolean which is true iff evaluating <arg> failed due to an
     undefined variable
   - "(catch_undefined_var <value> <fallback>)" evaluates <value> and returns
     the result unless evaluation failed due to an undefined variable, in which
     case the result of <fallback> is returned

   These two Slang operators are used to emulate Opam's undefined value
   semantics.
*)
let filter_to_blang ~packages_in_solution ~package ~loc filter =
  let filter_to_slang (filter : OpamTypes.filter) =
    match filter with
    | FString s -> opam_string_to_slang ~packages_in_solution ~package ~loc s
    | FIdent fident ->
      (* FIdent in filter context is not string interpolation *)
      opam_fident_to_slang ~loc ~packages_in_solution ~for_string_interp:false fident
    | other ->
      Code_error.raise
        "The opam file parser should only allow identifiers and strings in places where \
         strings are expected"
        [ "package", Dyn.string (OpamPackage.to_string package)
        ; "full filter", Dyn.string (OpamFilter.to_string filter)
        ; "non-string filter", Dyn.string (OpamFilter.to_string other)
        ]
  in
  let rec filter_to_blang (filter : OpamTypes.filter) =
    match filter with
    | FBool true -> Blang.Ast.true_
    | FBool false -> Blang.Ast.false_
    | (FString _ | FIdent _) as slangable ->
      let slang = filter_to_slang slangable in
      Blang.Expr slang
    | FOp (lhs, op, rhs) ->
      let op = Package_dependency.Constraint.Op.of_opam op in
      let lhs = filter_to_slang lhs
      and rhs = filter_to_slang rhs in
      Blang.Compare (op, lhs, rhs)
    | FAnd (lhs, rhs) ->
      let lhs = filter_to_blang lhs
      and rhs = filter_to_blang rhs in
      Blang.Expr (Slang.and_absorb_undefined_var [ lhs; rhs ])
    | FOr (lhs, rhs) ->
      let lhs = filter_to_blang lhs
      and rhs = filter_to_blang rhs in
      Blang.Expr (Slang.or_absorb_undefined_var [ lhs; rhs ])
    | FNot f ->
      let blang = filter_to_blang f in
      Blang.Not blang
    | FDefined f ->
      let blang = filter_to_blang f in
      Blang.Not (Blang.Expr (Slang.has_undefined_var (Slang.blang blang)))
    | FUndef _ ->
      Code_error.raise
        "Encountered undefined filter which should not be possible since no filter \
         reduction has taken place."
        [ "package", Dyn.string (OpamPackage.to_string package)
        ; "filter", Dyn.string (OpamFilter.to_string filter)
        ]
  in
  filter_to_blang filter
;;

let opam_commands_to_actions
      ~packages_in_solution
      env
      loc
      package
      (commands : OpamTypes.command list)
  =
  List.filter_map commands ~f:(fun (args, filter) ->
    let filter = Option.map filter ~f:(OpamFilter.partial_eval env) in
    match partial_eval_filter filter with
    | `Skip -> None
    | `Filter filter ->
      let terms =
        List.filter_map args ~f:(fun ((simple_arg : OpamTypes.simple_arg), filter) ->
          let filter = Option.map filter ~f:(OpamFilter.partial_eval env) in
          match partial_eval_filter filter with
          | `Skip -> None
          | `Filter filter ->
            let slang =
              let slang =
                match simple_arg with
                | CString s -> opam_string_to_slang ~packages_in_solution ~package ~loc s
                | CIdent ident ->
                  opam_raw_fident_to_slang
                    ~loc
                    ~packages_in_solution
                    ~for_string_interp:true
                    ident
              in
              Slang.simplify slang
            in
            let slang =
              let slang =
                match filter with
                | None -> slang
                | Some filter ->
                  let filter_blang =
                    filter_to_blang ~packages_in_solution ~package ~loc filter
                    |> Slang.simplify_blang
                  in
                  let filter_blang_handling_undefined =
                    (* Wrap the blang filter so that if any undefined
                        variables are expanded while evaluating the filter,
                        the filter will return false. *)
                    let slang =
                      Slang.catch_undefined_var
                        (Slang.blang filter_blang)
                        ~fallback:(Slang.bool false)
                    in
                    Blang.Expr slang
                  in
                  Slang.when_ filter_blang_handling_undefined slang
              in
              Slang.simplify slang
            in
            (* Drop arguments that simplify to [Nil] (e.g. an argument whose
               filter is always false) rather than keeping them, which would
               otherwise be re-encoded as [(when false "")] in the lock
               directory. *)
            (match slang with
             | Slang.Nil -> None
             | slang -> Some slang))
      in
      if List.is_empty terms
      then None
      else (
        let action = Action.Run terms in
        match filter with
        | None -> Some action
        | Some filter ->
          let condition =
            filter_to_blang ~packages_in_solution ~package ~loc filter
            |> Slang.simplify_blang
          in
          (match condition with
           | Const true -> Some action
           | Const false -> None
           | _ -> Some (Action.When (condition, action)))))
;;

(* Standard package variables that are always defined at build time.
   CR-Alizter soon: Consolidate with Package_variable_name handling elsewhere. *)
let is_standard_package_variable var_name =
  match var_name with
  | "name" | "version" | "pinned" | "enable" | "installed" | "build-id" | "dev" -> true
  | _ ->
    (* Section directories like bin, lib, etc. *)
    Option.is_some (Pform.Var.Pkg.Section.of_string var_name)
;;

(* Check if all variables in a filter are defined. A variable that isn't a
   known platform variable or standard package variable will be undefined at
   build time. *)
let rec filter_vars_are_defined : OpamTypes.filter -> bool = function
  | FBool _ | FString _ -> true
  | FUndef _ -> false
  | FIdent (_, var, None) ->
    let var_name = OpamVariable.to_string var in
    (* Known platform variable or standard package variable *)
    Option.is_some (Pform.Var.of_opam_global_variable_name var_name)
    || is_standard_package_variable var_name
  | FIdent (_, _, Some _) -> true (* String converter handles undefined *)
  | FOp (l, _, r) | FAnd (l, r) | FOr (l, r) ->
    filter_vars_are_defined l && filter_vars_are_defined r
  | FNot f | FDefined f -> filter_vars_are_defined f
;;

(* Translate the entire depexts field from the opam file into the lockfile by
   way of the slang dsl. Note that this preserves platform variables such as
   "os" and "os-distribution", which is different from how the "build",
   "install" and "depends" fields are treated, where platform variables are
   substituded with concrete values at solve time. There are many different
   Linux distributions and it's possible that some depexts will have different
   names on each distro and possibly also for different versions of the same
   distro. Users are not expected to solve their project for each
   distribution/version as that would take too long, instead opting to solve
   without a distro/version specified to create a package solution that's
   likely to work across all distros (except perhaps some unconventional
   distros such as Alpine). However even when using a general package solution,
   it's important that Dune is able to tell users the names of depexts tailored
   specifically for their current distro at build time. Thus, information
   mapping distro/version to package names must be preserved in lockfiles when
   solving. Opam allows depexts to be filtered by arbitrary filter expressions,
   which is why the slang dsl is needed as opposed to (say) a map from
   distro/version to depext name.

   Depexts with filters that reference undefined variables are excluded, as
   they would error at build time. *)
let depexts_to_conditional_external_dependencies ~packages_in_solution package depexts =
  List.filter_map depexts ~f:(fun (sys_pkgs, filter) ->
    let open Option.O in
    let* () = Option.some_if (filter_vars_are_defined filter) () in
    let condition =
      filter_to_blang ~packages_in_solution ~package ~loc:Loc.none filter
      |> Slang.simplify_blang
    in
    let+ () = Option.some_if (not (Slang.Blang.equal condition Slang.Blang.false_)) () in
    let external_package_names =
      OpamSysPkg.Set.to_list_map OpamSysPkg.to_string sys_pkgs
    in
    let enabled_if =
      if Slang.Blang.equal condition Slang.Blang.true_
      then `Always
      else `Conditional condition
    in
    { Lock_dir.Depexts.external_package_names; enabled_if })
;;

(* Generate lock file entry for a single solver_env.
   This is the core implementation that evaluates filters against one platform. *)
let opam_package_to_lock_file_pkg_single
      solver_env
      stats_updater
      version_by_package_name
      opam_package
      ~pinned
      resolved_package
      ~portable_lock_dir
  =
  let name = Package_name.of_opam_package_name (OpamPackage.name opam_package) in
  let version =
    OpamPackage.version opam_package |> Package_version.of_opam_package_version
  in
  let opam_file = Resolved_package.opam_file resolved_package in
  let loc = Resolved_package.loc resolved_package in
  let extra_sources =
    OpamFile.OPAM.extra_sources opam_file
    |> List.map ~f:(fun (opam_basename, opam_url) ->
      ( Path.Local.of_string (OpamFilename.Base.to_string opam_basename)
      , let url = Loc.none, OpamFile.URL.url opam_url in
        let checksum =
          match OpamHash.sort (OpamFile.URL.checksum opam_url) with
          | [] -> None
          | checksum :: _ -> Some (Loc.none, Checksum.of_opam_hash checksum)
        in
        { Source.url; checksum; subpath = None } ))
  in
  let info =
    let url = OpamFile.OPAM.url opam_file in
    let source =
      Option.map url ~f:(fun (url : OpamFile.URL.t) ->
        let checksum =
          OpamFile.URL.checksum url
          |> OpamHash.sort
          |> List.hd_opt
          |> Option.map ~f:(fun hash -> Loc.none, Checksum.of_opam_hash hash)
        in
        let subpath =
          OpamFile.URL.subpath url
          |> Option.bind ~f:(fun subpath ->
            subpath
            |> OpamFilename.SubPath.normalised_string
            |> Source.subpath_of_string ~loc)
        in
        let url = Loc.none, OpamFile.URL.url url in
        { Source.url; checksum; subpath })
    in
    let dev =
      pinned
      ||
      match url with
      | None -> false
      | Some url -> List.is_empty (OpamFile.URL.checksum url)
    in
    let avoid = List.mem opam_file.flags Pkgflag_AvoidVersion ~equal:Poly.equal in
    { Lock_dir.Pkg_info.name; version; dev; avoid; source; extra_sources }
  in
  let depends =
    let resolve what =
      Resolve_opam_formula.filtered_formula_to_package_names
        ~packages:version_by_package_name
        ~env:
          (add_self_to_filter_env
             opam_package
             (Solver_env.add_sentinel_values_for_unset_platform_vars solver_env
              |> Solver_env.to_env ~local:false))
        what
    in
    let depends =
      match resolve opam_file.depends with
      | Ok { regular; _ } -> regular
      | Error (`Formula_could_not_be_satisfied hints) ->
        Code_error.raise
          "Dependencies of package can't be satisfied from packages in solution"
          [ "package", Dyn.string (opam_package |> OpamPackage.to_string)
          ; "hints", Dyn.list Resolve_opam_formula.Unsatisfied_formula_hint.to_dyn hints
          ]
    in
    let depopts =
      resolve_depopts ~resolve opam_file.depopts
      |> List.filter ~f:(fun package_name ->
        not (List.mem depends package_name ~equal:Package_name.equal))
    in
    depends @ depopts
    |> List.map ~f:(fun name -> { Lock_dir.Dependency.loc = Loc.none; name })
  in
  let build_env action =
    let env_update =
      OpamFile.OPAM.build_env opam_file |> List.map ~f:opam_env_update_to_env_update
    in
    match env_update with
    | [] -> action
    | env_update -> Action.Withenv (env_update, action)
  in
  let filter_env =
    Solver_env.to_env solver_env ~local:false
    |> Solver_stats.Updater.wrap_env stats_updater
  in
  let packages_in_solution = version_by_package_name in
  let build_command =
    if Resolved_package.dune_build resolved_package
    then Some Lock_dir.Build_command.Dune
    else (
      let subst_step =
        OpamFile.OPAM.substs opam_file
        |> List.map ~f:(fun x ->
          let x = OpamFilename.Base.to_string x in
          let input = String_with_vars.make_text Loc.none (x ^ ".in") in
          let output = String_with_vars.make_text Loc.none x in
          Action.Substitute (input, output))
      in
      let patch_step =
        OpamFile.OPAM.patches opam_file
        |> List.map ~f:(fun (basename, filter) ->
          let action =
            Action.Patch
              (String_with_vars.make_text Loc.none (OpamFilename.Base.to_string basename))
          in
          match filter with
          | None -> action
          | Some filter ->
            let blang =
              filter_to_blang
                ~packages_in_solution
                ~package:opam_package
                ~loc:Loc.none
                filter
              |> Slang.simplify_blang
            in
            Action.When (blang, action))
      and build_step =
        opam_commands_to_actions
          ~packages_in_solution
          filter_env
          loc
          opam_package
          (OpamFile.OPAM.build opam_file)
      in
      List.concat [ subst_step; patch_step; build_step ]
      |> make_action
      |> Option.map ~f:build_env
      |> Option.map ~f:(fun action -> Lock_dir.Build_command.Action action))
  in
  (* Some lockfile fields contain a choice of values predicated on a set of
     platform variables to allow lockfiles to be portable across different
     platforms. [lockfile_field_choice value] creates a choice with a single
     possible value predicated by the platform this package is enabled on. *)
  let lockfile_field_choice value =
    Lock_dir.Conditional_choice.singleton_multi [ Solver_env.variables solver_env ] value
  in
  let build_command =
    Option.map build_command ~f:lockfile_field_choice
    |> Option.value ~default:Lock_dir.Conditional_choice.empty
  in
  let depexts =
    if portable_lock_dir
    then
      depexts_to_conditional_external_dependencies
        ~packages_in_solution
        opam_package
        (OpamFile.OPAM.depexts opam_file)
    else (
      (* In the non-portable case, only include depexts for the current platform. *)
      let external_package_names =
        OpamFile.OPAM.depexts opam_file
        |> List.concat_map ~f:(fun (sys_pkgs, filter) ->
          let env = Solver_env.to_env solver_env ~local:false in
          if OpamFilter.eval_to_bool ~default:false env filter
          then OpamSysPkg.Set.to_list_map OpamSysPkg.to_string sys_pkgs
          else [])
      in
      if List.is_empty external_package_names
      then []
      else [ { Lock_dir.Depexts.external_package_names; enabled_if = `Always } ])
  in
  let install_command =
    OpamFile.OPAM.install opam_file
    |> opam_commands_to_actions ~packages_in_solution filter_env loc opam_package
    |> make_action
    |> Option.map ~f:(fun action -> lockfile_field_choice (build_env action))
    |> Option.value ~default:Lock_dir.Conditional_choice.empty
  in
  let exported_env =
    OpamFile.OPAM.env opam_file |> List.map ~f:opam_env_update_to_env_update
  in
  let depends = lockfile_field_choice depends in
  let enabled_on_platforms =
    if portable_lock_dir
    then
      [ Solver_env.Variables.remove_all_except_platform_specific
          (Solver_env.variables solver_env)
      ]
    else []
  in
  { Lock_dir.Pkg.build_command
  ; install_command
  ; depends
  ; depexts
  ; info
  ; exported_env
  ; enabled_on_platforms
  }
;;

(* Evaluate an opam package separately for each platform. The caller computes
   reachability from these branches before merging them, so dependencies from
   an unreachable platform cannot leak into the final package. *)
let opam_package_to_lock_file_pkg_branches
      solver_envs
      stats_updater
      opam_package
      ~pinned
      resolved_package
      ~portable_lock_dir
  =
  try
    let solver_envs =
      match solver_envs with
      | [] ->
        Code_error.raise
          "opam_package_to_lock_file_pkg_branches called with empty solver_envs"
          []
      | first :: _ when not portable_lock_dir -> [ first ]
      | _ -> solver_envs
    in
    Ok
      (List.map solver_envs ~f:(fun (solver_env, version_by_package_name) ->
         ( solver_env
         , opam_package_to_lock_file_pkg_single
             solver_env
             stats_updater
             version_by_package_name
             opam_package
             ~pinned
             resolved_package
             ~portable_lock_dir )))
  with
  | User_error.E exn -> Error exn
;;
