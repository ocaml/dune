open Stdune

module T = struct
  type t =
    | Hardlink
    | Copy

  let all = [ "copy", Copy; "hardlink", Hardlink ]
  let enum = Repr.Enum.make "cache-mode" all
  let repr = Repr.Enum.repr enum
end

include T

let to_dyn = Repr.to_dyn repr
let to_string = Repr.Enum.to_string enum

include Repr.Poly (T)

let default () = Hardlink

let detect ~cache_dir ~build_dir =
  let build_dir_exists = Fpath.exists (Path.to_string build_dir) in
  let probe_dir = if build_dir_exists then build_dir else Path.root in
  let same_device =
    match Path.stat cache_dir, Path.stat probe_dir with
    | Ok a, Ok b -> a.st_dev = b.st_dev
    | Error _, _ | _, Error _ -> true
  in
  if not same_device
  then Copy
  else if not build_dir_exists
  then Hardlink
  else
    Temp.with_temp_file
      ~dir:cache_dir
      ~prefix:"dune"
      ~suffix:"hardlink-probe"
      ~f:(function
      | Error _ -> Copy
      | Ok src ->
        let dst = Path.relative_fname build_dir (Path.basename src) |> Path.to_string in
        (match Fpath.link (Path.to_string src) dst with
         | () ->
           Fpath.unlink_no_err dst;
           Hardlink
         | exception Unix.Unix_error (EEXIST, _, _) -> Hardlink
         | exception Unix.Unix_error _ -> Copy))
;;
