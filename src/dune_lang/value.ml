open Import

type t =
  | String of string
  | Dir of Path.t
  | Path of Path.t
  | Jobs of int

(* CR-someday rgrinberg: one day, make these first class *)
let true_ = String "true"
let false_ = String "false"

let of_bool = function
  | true -> true_
  | false -> false_
;;

let compare x y =
  match x, y with
  | Jobs x, Jobs y -> Int.compare x y
  | Jobs _, _ -> Lt
  | _, Jobs _ -> Gt
  | String x, String y -> String.compare x y
  | String _, _ -> Lt
  | _, String _ -> Gt
  | Dir x, Dir y -> Path.compare x y
  | Dir _, _ -> Lt
  | _, Dir _ -> Gt
  | Path x, Path y -> Path.compare x y
;;

let equal x y = Ordering.is_eq (compare x y)

let to_dyn = function
  | String s -> Dyn.variant "string" [ String s ]
  | Path p -> Dyn.variant "path" [ Path.to_dyn p ]
  | Dir p -> Dyn.variant "dir" [ Path.to_dyn p ]
  | Jobs jobs -> Dyn.variant "jobs" [ Int jobs ]
;;

let string_of_path ~dir p = Path.reach_for_running ~from:dir p

let to_string t ~dir =
  match t with
  | String s -> s
  | Jobs jobs -> Int.to_string jobs
  | Dir p | Path p -> string_of_path ~dir p
;;

let compare_vals ~dir x y =
  match x, y with
  | (Path x | Dir x), (Path y | Dir y) -> Path.compare x y
  | _ -> String.compare (to_string ~dir x) (to_string ~dir y)
;;

let to_path ?error_loc t ~dir =
  match t with
  | String s -> Path.relative ?error_loc dir s
  | Jobs jobs -> Path.relative ?error_loc dir (Int.to_string jobs)
  | Dir p | Path p -> p
;;

let to_path_in_build_or_external ?error_loc t ~dir =
  match t with
  | String s -> Path.relative_to_source_in_build_or_external ?error_loc ~dir s
  | Jobs jobs ->
    Path.relative_to_source_in_build_or_external ?error_loc ~dir (Int.to_string jobs)
  | Dir p | Path p ->
    if Path.is_in_source_tree p
    then
      Code_error.raise
        ?loc:error_loc
        "to_path_in_build_or_external got a file in source directory"
        [ "path", Path.to_dyn p ];
    p
;;

module L = struct
  let to_dyn = Dyn.list to_dyn
  let to_strings t ~dir = List.map t ~f:(to_string ~dir)
  let compare_vals ~dir = List.compare ~compare:(compare_vals ~dir)

  let is_valid_version s =
    let len = String.length s in
    len > 0
    &&
    let rec loop i =
      if i = len
      then true
      else (
        match String.unsafe_get s i with
        | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '+' | '.' | '~' ->
          loop (i + 1)
        | _ -> false)
    in
    loop 0
  ;;

  let compare_versions ~dir (x_loc, x) (y_loc, y) =
    let versions ~loc =
      List.map ~f:(fun v ->
        let s = to_string ~dir v in
        if is_valid_version s
        then s
        else User_error.raise ~loc [ Pp.textf "%S is not a valid version." s ])
    in
    let x = versions ~loc:x_loc x in
    let y = versions ~loc:y_loc y in
    List.compare x y ~compare:(fun x y ->
      Opam_version_compare.compare x y |> Ordering.of_int)
  ;;

  let deps_only =
    List.filter_map ~f:(function
      | Dir _ | String _ | Jobs _ -> None
      | Path p -> Some p)
  ;;

  let strings = List.map ~f:(fun x -> String x)
  let paths = List.map ~f:(fun x -> Path x)
  let dirs = List.map ~f:(fun x -> Dir x)
end

module Deferred_concat = struct
  type value = t
  type t = value list

  let singleton value = [ value ]
  let parts values = values

  let concat_values values ~sep =
    match sep with
    | None -> values
    | Some sep -> List.intersperse values ~sep:(String sep)
  ;;

  let concat ts ~sep =
    match sep with
    | None -> List.concat_map ts ~f:parts
    | Some sep ->
      List.map ts ~f:parts |> List.intersperse ~sep:[ String sep ] |> List.concat
  ;;

  let force_string values ~dir = String.concat_map values ~sep:"" ~f:(to_string ~dir)

  let force t ~dir =
    match t with
    | [ x ] -> x
    | _ -> String (force_string t ~dir)
  ;;
end
