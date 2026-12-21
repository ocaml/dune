open Import
module Package_constraint = Dune_lang.Package_constraint

module Origin = struct
  type t =
    | Opam_file
    | Pin_stanza
end

type pin =
  { loc : Loc.t
  ; version : Package_version.t
  ; url : Loc.t * OpamUrl.t
  ; name : Package_name.t
  ; origin : Origin.t
  }

type pins = pin Package_name.Map.t

type command_source =
  | Assume_defaults
  | Opam_file of
      { build : OpamTypes.command list
      ; install : OpamTypes.command list
      }

type t =
  { name : Package_name.t
  ; version : Package_version.t
  ; dependencies : Dependency_formula.t
  ; conflicts : Package_dependency.t list
  ; conflict_class : Package_name.t list
  ; depopts : Package_dependency.t list
  ; pins : pins
  ; loc : Loc.t
  ; command_source : command_source
  }

module Dependency_hash = struct
  type t = string

  let equal = String.equal
  let to_string = Stdlib.Digest.to_hex
  let to_dyn s = Dyn.variant "digest" [ String (to_string s) ]
  let encode t = to_string t |> Encoder.string

  let decode =
    let open Decoder in
    let+ loc, hash = located string in
    match Stdlib.Digest.from_hex hash with
    | hash -> hash
    | exception Invalid_argument _ ->
      User_error.raise
        ~loc
        [ Pp.textf "Dependency hash is not a valid md5 hash: %s" hash ]
  ;;

  let of_dependency_formula formula =
    match Dependency_formula.has_entries formula with
    | false -> None
    | true ->
      let hashable = formula |> Dependency_formula.to_dyn |> Dyn.to_string in
      Some (Stdlib.Digest.string hashable)
  ;;
end

let to_opam_file
      { name
      ; version
      ; dependencies
      ; conflicts
      ; conflict_class
      ; depopts
      ; pins = _
      ; loc = _
      ; command_source
      }
  =
  let build, install =
    match command_source with
    | Assume_defaults -> [], []
    | Opam_file { build; install } -> build, install
  in
  (* CR-rgrinberg: it's OK to ignore pins here since the solver doesn't touch
     them *)
  OpamFile.OPAM.empty
  |> OpamFile.OPAM.with_name (Package_name.to_opam_package_name name)
  |> OpamFile.OPAM.with_version (Package_version.to_opam_package_version version)
  |> OpamFile.OPAM.with_depends (Dependency_formula.to_filtered_formula dependencies)
  |> OpamFile.OPAM.with_conflicts
       (List.map conflicts ~f:Package_dependency.to_opam_filtered_formula
        |> OpamFormula.ors)
  |> OpamFile.OPAM.with_conflict_class
       (List.map conflict_class ~f:Package_name.to_opam_package_name)
  |> OpamFile.OPAM.with_depopts
       (List.map depopts ~f:Package_dependency.to_opam_filtered_formula |> OpamFormula.ors)
  |> OpamFile.OPAM.with_install install
  |> OpamFile.OPAM.with_build build
;;

let non_local_dependencies local_deps =
  let local_deps_names = Package_name.Set.of_list_map ~f:(fun d -> d.name) local_deps in
  let formula =
    List.map ~f:(fun { dependencies; _ } -> dependencies) local_deps
    |> Dependency_formula.ands
  in
  Dependency_formula.remove_packages formula local_deps_names
;;

let pins_of_opam_file opam_file ~loc =
  match
    OpamFile.OPAM.pin_depends opam_file
    |> List.map ~f:(fun (pkg, url) ->
      let name = Package_name.of_opam_package_name (OpamPackage.name pkg) in
      let version = Package_version.of_opam_package_version (OpamPackage.version pkg) in
      name, { loc; version; url = loc, url; name; origin = Opam_file })
    |> Package_name.Map.of_list
  with
  | Ok x -> x
  | Error (_, pkg, _) ->
    User_error.raise
      ~loc:pkg.loc
      [ Pp.textf "package %s is already pinned" (Package_name.to_string pkg.name) ]
;;

let template_file (t : Dune_lang.Package.t) =
  let module Package = Dune_lang.Package in
  match Package.has_opam_file t with
  | Exists _ -> None
  | Generated | Generated_with_diff ->
    Some (Path.Source.extend_basename (Package.opam_file t) ~suffix:Filename.template)
;;

let of_package project (t : Dune_lang.Package.t) ~template =
  let module Package = Dune_lang.Package in
  let loc = Package.loc t in
  let version = Package.version t |> Option.value ~default:Package_version.dev in
  let name = Package.name t in
  let of_opam_file ~file ~contents ~pins_file ~dune_build =
    let opam_file = Opam_file.opam_file_of_string_exn ~contents (Path.source file) in
    { name
    ; version
    ; dependencies =
        OpamFile.OPAM.depends opam_file |> Dependency_formula.of_filtered_formula
    ; conflicts =
        OpamFile.OPAM.conflicts opam_file
        |> Package_dependency.list_of_opam_disjunction loc
    ; depopts =
        OpamFile.OPAM.depopts opam_file |> Package_dependency.list_of_opam_disjunction loc
    ; loc
    ; conflict_class =
        OpamFile.OPAM.conflict_class opam_file
        |> List.map ~f:Package_name.of_opam_package_name
    ; pins = pins_of_opam_file opam_file ~loc:(Loc.in_file (Path.source pins_file))
    ; command_source =
        (if dune_build
         then Assume_defaults
         else
           Opam_file
             { build = OpamFile.OPAM.build opam_file
             ; install = OpamFile.OPAM.install opam_file
             })
    }
  in
  match Package.original_opam_file t, template with
  | Some { file; contents }, _ ->
    of_opam_file ~file ~contents ~pins_file:file ~dune_build:false
  | None, Some (template_file, template) ->
    (* The template is part of the generated opam file, so we read the opam
       file that would be generated. Dune keeps building the package itself
       unless the template replaces the build command. *)
    let dune_build =
      let vars =
        Lexbuf.from_string ~fname:(Path.Source.to_string template_file) template
        |> Opam_file.parse
        |> Opam_file.existing_variables
      in
      not (String.Set.mem vars "build")
    in
    of_opam_file
      ~file:(Package.opam_file t)
      ~contents:
        (Opam_create.generate
           project
           t
           ~template:(Some (Path.source template_file, template)))
      ~pins_file:template_file
      ~dune_build
  | None, None ->
    { name
    ; version
    ; dependencies = Package.depends t |> Dependency_formula.of_dependencies
    ; conflicts = Package.conflicts t
    ; depopts = Package.depopts t
    ; loc
    ; conflict_class = []
    ; pins = Package_name.Map.empty
    ; command_source = Assume_defaults
    }
;;
