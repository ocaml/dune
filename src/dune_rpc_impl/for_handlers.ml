open Stdune

let source_path_of_string path =
  if Filename.is_relative path
  then Path.Source.(relative root path)
  else (
    let root =
      Path.to_absolute_filename (Path.source Path.Source.root) |> Path.of_string
    in
    match Path.drop_prefix ~prefix:root (Path.of_string path) with
    | None -> User_error.raise [ Pp.textf "path isn't available in workspace" ]
    | Some path -> Path.Source.of_local path)
;;
