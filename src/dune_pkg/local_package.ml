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
  ; url : Loc.t * Opam_url.t
  ; name : Package_name.t
  ; origin : Origin.t
  }

type pins = pin Package_name.Map.t

type command_source =
  | Assume_defaults
  | Opam_file of
      { build : Opam_manifest.command list
      ; install : Opam_manifest.command list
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
  Opam_manifest.empty
  |> Opam_manifest.with_name name
  |> Opam_manifest.with_version (Package_version.to_opam_package_version version)
  |> Opam_manifest.with_depends (Dependency_formula.to_filtered_formula dependencies)
  |> Opam_manifest.with_conflicts
       (List.map conflicts ~f:Package_dependency.to_opam_filtered_formula
        |> Opam_formula.ors)
  |> Opam_manifest.with_conflict_class conflict_class
  |> Opam_manifest.with_depopts
       (List.map depopts ~f:Package_dependency.to_opam_filtered_formula
        |> Opam_formula.ors)
  |> Opam_manifest.with_install install
  |> Opam_manifest.with_build build
;;

let non_local_dependencies local_deps =
  let local_deps_names = Package_name.Set.of_list_map ~f:(fun d -> d.name) local_deps in
  let formula =
    List.map ~f:(fun { dependencies; _ } -> dependencies) local_deps
    |> Dependency_formula.ands
  in
  Dependency_formula.remove_packages formula local_deps_names
;;

let of_package (t : Dune_lang.Package.t) =
  let module Package = Dune_lang.Package in
  let loc = Package.loc t in
  let version = Package.version t |> Option.value ~default:Package_version.dev in
  let name = Package.name t in
  match Package.original_opam_file t with
  | None ->
    let dependencies = t |> Package.depends |> Dependency_formula.of_dependencies in
    { name
    ; version
    ; dependencies
    ; conflicts = Package.conflicts t
    ; depopts = Package.depopts t
    ; loc
    ; conflict_class = []
    ; pins = Package_name.Map.empty
    ; command_source = Assume_defaults
    }
  | Some { file; contents } ->
    let opam_file = Opam_file.opam_file_of_string_exn ~contents (Path.source file) in
    let command_source =
      Opam_file
        { build = opam_file |> Opam_manifest.build
        ; install = opam_file |> Opam_manifest.install
        }
    in
    let dependencies =
      opam_file |> Opam_manifest.depends |> Dependency_formula.of_filtered_formula
    in
    let conflicts =
      Opam_manifest.conflicts opam_file |> Package_dependency.list_of_opam_disjunction loc
    in
    let depopts =
      Opam_manifest.depopts opam_file |> Package_dependency.list_of_opam_disjunction loc
    in
    let conflict_class = Opam_manifest.conflict_class opam_file in
    let pins =
      match
        Opam_manifest.pin_depends opam_file
        |> Package_name.Map.of_list_map ~f:(fun (pkg, url) ->
          let name = Opam_package.name pkg in
          let version =
            Package_version.of_opam_package_version (Opam_package.version pkg)
          in
          let loc = Loc.in_file (Path.source file) in
          name, { loc; version; url = loc, url; name; origin = Opam_file })
      with
      | Ok x -> x
      | Error (name, _, _) ->
        User_error.raise
          ~loc:(Loc.in_file (Path.source file))
          [ Pp.textf "package %s is already pinned" (Package_name.to_string name) ]
    in
    { name
    ; version
    ; dependencies
    ; conflicts
    ; depopts
    ; loc
    ; conflict_class
    ; pins
    ; command_source
    }
;;
