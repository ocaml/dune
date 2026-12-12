open Import

type alias =
  | Alias of string
  | Alias_rec of string

let parse_alias target =
  match String.drop_prefix target ~prefix:"@@" with
  | Some name -> Some (Alias name)
  | None ->
    (match String.drop_prefix target ~prefix:"@" with
     | Some name -> Some (Alias_rec name)
     | None -> None)
;;
