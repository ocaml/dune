open Import

let version_of_config contents =
  String.split_lines contents
  |> List.find_map ~f:(fun line ->
    match String.split_on_char ~sep:'=' line |> List.map ~f:String.trim with
    | [ "version"; value ] -> Some (Package_version.of_string value)
    | _ -> None)
;;
