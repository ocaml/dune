open Import
open Types

type t = Method.Version.t Method.Name.Map.t

let find = Method.Name.Map.find
let filter_methods t ~f = Method.Name.Map.filteri t ~f:(fun k _ -> f k)

let select_common ~local_versions ~remote_versions =
  match Method.Name.Map.of_list remote_versions with
  | Error (method_, _, _) -> Error method_
  | Ok remote_versions ->
    let selected_versions =
      Method.Name.Map.merge local_versions remote_versions ~f:(fun _ local remote ->
        match local, remote with
        | Some local_versions, Some remote_versions ->
          let remote_versions = Method.Version.Set.of_list remote_versions in
          Method.Version.Set.max_elt
            (Method.Version.Set.inter remote_versions local_versions)
        | None, _ | _, None -> None)
    in
    Ok
      (if Method.Name.Map.is_empty selected_versions then None else Some selected_versions)
;;

let of_list = Method.Name.Map.of_list
let to_list = Method.Name.Map.to_list
let to_dyn = Method.Name.Map.to_dyn Int.to_dyn
