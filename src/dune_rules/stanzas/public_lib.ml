open Import
open Dune_lang.Decoder

type t =
  { name : Loc.t * Lib_name.t
  ; package : Package.t
  ; sub_dir : string option
  }

let sub_dir t = t.sub_dir
let loc t = fst t.name
let name t = snd t.name
let package t = t.package

(** if [~allow_deprecated_names] is set, then we allow the package name to be
    attached to one of the deprecated packages *)
let make ~allow_deprecated_names project mask ((loc, s) as loc_name) =
  let open Result.O in
  let* pkg, rest =
    match String.split (Lib_name.to_string s) ~on:'.' with
    | [] -> assert false
    | pkg :: rest ->
      let+ pkg = Package.Name.of_string_user_error (loc, pkg) in
      pkg, rest
  in
  match
    match allow_deprecated_names with
    | false -> None
    | true ->
      Dune_project.including_hidden_packages project
      |> Package.Name.Map.values
      |> List.find_map ~f:(fun package ->
        let deprecated_package_names = Package.deprecated_package_names package in
        if Package.Name.Map.mem deprecated_package_names pkg
        then Some { package; sub_dir = None; name = loc_name }
        else None)
  with
  | Some x -> Ok x
  | None ->
    Stanza_pkg.resolve project mask (loc, pkg)
    |> Result.map ~f:(fun pkg ->
      { package = pkg
      ; sub_dir = (if rest = [] then None else Some (String.concat rest ~sep:"/"))
      ; name = loc_name
      })
;;

let decode ~allow_deprecated_names =
  let* mask = Dune_lang.Package_mask.decode () in
  map_validate
    (let+ project = Dune_project.get_exn ()
     and+ loc_name = located Lib_name.decode in
     project, loc_name)
    ~f:(fun (project, loc_name) -> make ~allow_deprecated_names project mask loc_name)
;;
