open Import
module Dune_project = Dune_lang.Dune_project
module Package = Dune_lang.Package
module Package_info = Dune_lang.Package_info
module Package_constraint = Dune_lang.Package_constraint
module Source_kind = Dune_lang.Source_kind
module Toggle = Dune_lang.Toggle

let default_build_command =
  let before_1_11 =
    lazy
      (Opam_file.parse_value
         (Lexbuf.from_string
            ~fname:"<internal>"
            {|
[
  [ "dune" "subst" ] {pinned}
  [ "dune" "build" "-p" name "-j" jobs]
  [ "dune" "runtest" "-p" name "-j" jobs] {with-test}
  [ "dune" "build" "-p" name "@doc"] {with-doc}
]
|}))
  and from_1_11_before_2_7 =
    lazy
      (Opam_file.parse_value
         (Lexbuf.from_string
            ~fname:"<internal>"
            {|
[
  [ "dune" "subst" ] {pinned}
  [ "dune" "build" "-p" name "-j" jobs
      "@install"
      "@runtest" {with-test}
      "@doc" {with-doc}
  ]
]
|}))
  and from_2_7 =
    lazy
      (Opam_file.parse_value
         (Lexbuf.from_string
            ~fname:"<internal>"
            {|
[
  [ "dune" "subst" ] {dev}
  [ "dune" "build" "-p" name "-j" jobs
      "@install"
      "@runtest" {with-test}
      "@doc" {with-doc}
  ]
]
|}))
  and from_2_9 =
    lazy
      (Opam_file.parse_value
         (Lexbuf.from_string
            ~fname:"<internal>"
            {|
[
  [ "dune" "subst" ] {dev}
  [ "dune" "build" "-p" name "-j" jobs "--promote-install-files=false"
      "@install"
      "@runtest" {with-test}
      "@doc" {with-doc}
  ]
  [ "dune" "install" "-p" name "--create-install-files" name ]
]
|}))
  and from_3 ~with_subst ~with_sites ~include_install_alias ~runtest =
    let subst = if with_subst then {|  [ "dune" "subst" ] {dev} |} else "" in
    let promote_install_files =
      if with_sites then {|  "--promote-install-files=false" |} else ""
    in
    let install_alias = if include_install_alias then {|      "@install"|} else "" in
    let install =
      if with_sites
      then {| [ "dune" "install" "-p" name "--create-install-files" name ] |}
      else ""
    in
    Opam_file.parse_value
      (Lexbuf.from_string
         ~fname:"<internal>"
         (Printf.sprintf
            {|
[
  %s
  [ "dune" "build" "-p" name "-j" jobs %s
%s
      "%s" {with-test}
      "@doc" {with-doc}
  ]
  %s
]
|}
            subst
            promote_install_files
            install_alias
            runtest
            install))
  in
  fun project package ->
    let version = Dune_project.dune_version project in
    let with_subst = Toggle.enabled (snd (Dune_project.subst_config project)) in
    let with_sites = Dune_project.(is_extension_set project dune_site_extension) in
    if version < (1, 11)
    then Lazy.force before_1_11
    else if version < (2, 7)
    then Lazy.force from_1_11_before_2_7
    else if version < (2, 9)
    then Lazy.force from_2_7
    else if version < (3, 0)
    then Lazy.force from_2_9
    else if version < (3, 23)
    then from_3 ~with_subst ~with_sites ~include_install_alias:true ~runtest:"@runtest"
    else (
      match Package.exclusive_dir package with
      | None ->
        from_3 ~with_subst ~with_sites ~include_install_alias:true ~runtest:"@runtest"
      | Some (_loc, dir) ->
        from_3
          ~with_subst
          ~with_sites
          ~include_install_alias:false
          ~runtest:("@runtest/" ^ Path.Source.to_string dir))
;;

let opam_var_of_pform (pform : Pform.t) =
  match pform with
  | Var Architecture -> Package_variable_name.arch
  | Var (Os Os) -> Package_variable_name.os
  | Var (Os Os_version) -> Package_variable_name.os_version
  | Var (Os Os_distribution) -> Package_variable_name.os_distribution
  | Var (Os Os_family) -> Package_variable_name.os_family
  | _ ->
    Code_error.raise
      "unexpected pform in package enabled_if"
      [ "pform", Pform.to_dyn pform ]
;;

let opam_filter_of_blang (blang : Blang.t) : OpamParserTypes.FullPos.value =
  let open OpamParserTypes.FullPos in
  let nopos pelem = { pelem; pos = Opam_file.nopos } in
  let group e = nopos (Group (nopos [ e ])) in
  let group_if b e = if b then group e else e in
  let opam_value_of_sw sw =
    match String_with_vars.parts sw with
    | [ `Pform p ] ->
      nopos (Ident (opam_var_of_pform p |> Package_variable_name.to_string))
    | parts ->
      let buf = Buffer.create 16 in
      List.iter parts ~f:(function
        | `Text s ->
          String.iter s ~f:(function
            | '%' -> Buffer.add_string buf "%%"
            | c -> Buffer.add_char buf c)
        | `Pform p ->
          Printf.bprintf
            buf
            "%%{%s}%%"
            (opam_var_of_pform p |> Package_variable_name.to_string));
      nopos (String (Buffer.contents buf))
  in
  let rec loop context (blang : Blang.t) =
    match blang with
    | Const b -> nopos (Bool b)
    | Expr sw ->
      (match String_with_vars.text_only sw |> Option.bind ~f:Bool.of_string with
       | Some b -> nopos (Bool b)
       | None ->
         Code_error.raise
           "unexpected non-boolean expression in package enabled_if"
           [ "expr", String_with_vars.to_dyn sw ])
    | Not b -> nopos (Pfxop (nopos `Not, loop `Not b))
    | Compare (op, lhs, rhs) | Compare_versions (op, lhs, rhs) ->
      let relop = Package_dependency.Constraint.Op.to_opam op in
      nopos (Relop (nopos relop, opam_value_of_sw lhs, opam_value_of_sw rhs))
      |> group_if (context = `Not)
    | And [] -> nopos (Bool true)
    | And [ x ] -> loop context x
    | And (x :: xs) ->
      List.fold_left xs ~init:(loop `And x) ~f:(fun acc y ->
        nopos (Logop (nopos `And, acc, loop `And y)))
      |> group_if (context = `Not)
    | Or [] -> nopos (Bool false)
    | Or [ x ] -> loop context x
    | Or (x :: xs) ->
      List.fold_left xs ~init:(loop `Or x) ~f:(fun acc y ->
        nopos (Logop (nopos `Or, acc, loop `Or y)))
      |> group_if (context = `And || context = `Not)
  in
  loop `Or blang
;;

let package_fields package ~project =
  let open Opam_file.Create in
  let tags =
    let tags = Package.tags package in
    if tags = [] then [] else [ "tags", string_list tags ]
  in
  let optional =
    [ "synopsis", Package.synopsis package; "description", Package.description package ]
    |> List.filter_map ~f:(fun (k, v) ->
      match v with
      | None -> None
      | Some v -> Some (k, string v))
  in
  let dep_fields =
    [ "depends", Package.depends package
    ; "conflicts", Package.conflicts package
    ; "depopts", Package.depopts package
    ]
    |> List.filter_map ~f:(fun (k, v) ->
      match v with
      | [] -> None
      | _ :: _ -> Some (k, list Package_dependency.opam_depend v))
  in
  let available =
    match Package.enabled_if package with
    | None -> []
    | Some blang -> [ "available", opam_filter_of_blang blang ]
  in
  let fields = [ optional; dep_fields; available ] in
  let fields =
    let dune_version = Dune_project.dune_version project in
    if dune_version >= (2, 0) && tags <> [] then tags :: fields else fields
  in
  List.concat fields
;;

let dune_name = Package.Name.of_string "dune"
let odoc_name = Package.Name.of_string "odoc"
let menhir_name = Package.Name.of_string "menhir"

let merge_dune_constraints lang_constraint user_constraint =
  match lang_constraint, user_constraint with
  | ( Package_constraint.Uop (Gte, String_literal lang_v)
    , Package_constraint.Uop (Gte, String_literal user_v) ) ->
    if OpamVersionCompare.compare lang_v user_v <= 0
    then user_constraint
    else (
      User_warning.emit
        [ Pp.textf
            "The lower bound >= %s on dune in the depends field is less than the dune \
             language version %s. The generated opam file will use >= %s instead."
            user_v
            lang_v
            lang_v
        ];
      lang_constraint)
  | _ -> And [ lang_constraint; user_constraint ]
;;

let insert_dune_dep depends dune_version =
  let lang_constraint : Package_constraint.t =
    let dune_version = Dune_lang.Syntax.Version.to_string dune_version in
    Uop (Gte, String_literal dune_version)
  in
  let rec loop acc = function
    | [] ->
      let dune_dep =
        { Package_dependency.name = dune_name; constraint_ = Some lang_constraint }
      in
      dune_dep :: List.rev acc
    | (dep : Package_dependency.t) :: rest ->
      if Package.Name.equal dep.name dune_name
      then (
        let dep =
          if dune_version < (2, 6)
          then dep
          else
            { dep with
              constraint_ =
                Some
                  (match dep.constraint_ with
                   | None -> lang_constraint
                   | Some user_constraint ->
                     if dune_version >= (3, 23)
                     then merge_dune_constraints lang_constraint user_constraint
                     else And [ lang_constraint; user_constraint ])
            }
        in
        List.rev_append acc (dep :: rest))
      else loop (dep :: acc) rest
  in
  loop [] depends
;;

let rec already_requires_odoc : Package_constraint.t -> bool = function
  | Uop _ | Bop _ -> true
  | Bvar var -> Dune_lang.Package_variable_name.(one_of var [ with_doc; build; post ])
  | And l -> List.for_all ~f:already_requires_odoc l
  | Or l -> List.exists ~f:already_requires_odoc l
  | Not t -> not (already_requires_odoc t)
;;

let insert_odoc_dep depends =
  let with_doc : Package_constraint.t = Bvar Dune_lang.Package_variable_name.with_doc in
  let odoc_dep = { Package_dependency.name = odoc_name; constraint_ = Some with_doc } in
  let rec loop acc = function
    | [] -> List.rev (odoc_dep :: acc)
    | (dep : Package_dependency.t) :: rest ->
      if
        Package.Name.equal dep.name odoc_name
        && Option.forall ~f:already_requires_odoc dep.constraint_
      then (* Stop now as odoc will be required anyway *)
        List.rev_append (dep :: acc) rest
      else loop (dep :: acc) rest
  in
  loop [] depends
;;

(* Menhir 20180523 added --infer-write-query and --infer-read-reply,
   which dune's menhir rules rely on unconditionally. *)
let menhir_constraint : Package_constraint.t = Uop (Gte, String_literal "20180523")

(* If the package's [(depends ...)] field already lists [menhir]
   without a constraint, fill in the lower bound. Existing user-
   written constraints (whether version bounds, [{with-test}], or
   anything else) are preserved verbatim. We do not add menhir as a
   new dependency: doing so unconditionally is the over-injection
   bug reported in #14428. *)
let upgrade_menhir_constraint depends =
  List.map depends ~f:(fun (dep : Package_dependency.t) ->
    if Package.Name.equal dep.name menhir_name
    then
      { dep with
        constraint_ = Some (Option.value dep.constraint_ ~default:menhir_constraint)
      }
    else dep)
;;

let maintenance_intent dune_version info =
  if dune_version < (3, 18)
  then None
  else (
    match Package_info.maintenance_intent info with
    | None -> Some [ "(latest)" ]
    | x -> x)
;;

let opam_fields project (package : Package.t) =
  let dune_version = Dune_project.dune_version project in
  let package_name = Package.name package in
  let package =
    if dune_version < (1, 11) || Package.Name.equal package_name dune_name
    then package
    else
      Package.map_depends package ~f:(fun depends -> insert_dune_dep depends dune_version)
  in
  let package =
    if dune_version < (2, 7) || Package.Name.equal package_name odoc_name
    then package
    else Package.map_depends package ~f:insert_odoc_dep
  in
  let package =
    match Dune_project.find_extension_version project Dune_lang.Menhir.syntax with
    | None -> package
    | Some _ -> Package.map_depends package ~f:upgrade_menhir_constraint
  in
  let package_fields = package_fields package ~project in
  let open Opam_file.Create in
  let info = Package.info package in
  let optional_fields =
    [ "bug-reports", Package_info.bug_reports info
    ; "homepage", Package_info.homepage info
    ; "doc", Package_info.documentation info
    ; ( "license"
      , match Package_info.license info with
        | Some [ x ] -> Some x
        | _ -> None )
    ; "version", Option.map ~f:Package_version.to_string (Package.version package)
    ; "dev-repo", Option.map ~f:Source_kind.to_string (Package_info.source info)
    ]
    |> List.filter_map ~f:(fun (k, v) -> Option.map v ~f:(fun v -> k, string v))
  in
  let list_fields =
    [ "maintainer", Package_info.maintainers info
    ; "x-maintenance-intent", maintenance_intent dune_version info
    ; "authors", Package_info.authors info
    ; ( "license"
      , match Package_info.license info with
        | None | Some [ _ ] -> None
        | Some l -> Some l )
    ]
    |> List.filter_map ~f:(fun (k, v) ->
      match v with
      | None | Some [] -> None
      | Some (_ :: _ as v) -> Some (k, string_list v))
  in
  let fields =
    [ "opam-version", string "2.0"; "build", default_build_command project package ]
  in
  let fields = List.concat [ fields; list_fields; optional_fields; package_fields ] in
  if dune_version < (1, 11) then fields else Opam_file.Create.normalise_field_order fields
;;

let generate project pkg ~template =
  let opam_fname = Package.opam_file pkg in
  let filter_fields =
    match template with
    | None -> Fun.id
    | Some (fname, contents) ->
      let vars_in_template =
        Lexbuf.from_string ~fname:(Path.to_string fname) contents
        |> Opam_file.parse
        |> Opam_file.existing_variables
      in
      List.filter ~f:(fun (v, _) -> not (String.Set.mem vars_in_template v))
  in
  let generated_fields =
    opam_fields project pkg
    |> filter_fields
    |> Opam_file.Create.of_bindings ~file:(Path.source opam_fname)
  in
  sprintf
    "# This file is generated by dune, edit dune-project instead\n%s\n%s"
    (OpamPrinter.FullPos.opamfile generated_fields)
    (match template with
     | None -> ""
     | Some (_, s) -> s)
;;
