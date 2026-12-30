open Path0
module Table = String.Table
include Path0.Extension

type t = string

let to_string t = t
let repr = Repr.view Repr.string ~to_:to_string
let equal = String.equal
let hash = String.hash
let compare = String.compare

let of_string t =
  if Filename.is_relative t
  then Code_error.raise "Path.External.of_string: relative path given" [ "t", String t ];
  t
;;

let parse_string_exn ~loc t =
  if Filename.is_relative t
  then User_error.raise ~loc [ Pp.textf "path %s is not absolute" t ];
  t
;;

let to_dyn t = Dyn.variant "External" [ Dyn.string t ]

let append_component x y =
  (* Strip a trailing directory separator from [x] so we don't produce double
     slashes (e.g. "/root/" + "foo" -> "/root/foo"). We use [is_dir_sep] so
     that on Windows a trailing '\' is also removed, normalising the join to
     always use '/'. *)
  let x =
    let len = String.length x in
    if len > 0 && is_dir_sep x.[len - 1] then String.take x (len - 1) else x
  in
  String.append_with_char x ~sep:'/' y
;;

let relative x y =
  match y with
  | "." -> x
  | _ ->
    let y =
      if String.length y >= 2 && y.[0] = '.' && is_dir_sep y.[1]
      then String.drop y 2
      else y
    in
    (match y with
     | "" | "." -> x
     | _ -> append_component x y)
;;

let relative_fname t fn = append_component t (Filename.to_string fn)
let append_local t local = relative t (Local.to_string local)
let root = of_string "/"
let is_root = equal root

let basename t =
  if is_root t
  then Code_error.raise "Path.External.basename called on the root" []
  else Filename.basename t |> Filename.of_string_exn
;;

let basename_opt = basename_opt ~is_root ~basename
let parent t = if is_root t then None else Some (Filename.dirname t)

let parent_exn t =
  match parent t with
  | None -> Code_error.raise "Path.External.parent_exn called on a root path" []
  | Some p -> p
;;

let cwd () = Sys.getcwd ()
let initial_cwd = Fpath.initial_cwd
let as_local t = "." ^ t

(* Only relativize POSIX-style absolute paths on non-Windows systems. Other
   absolute syntaxes, such as Windows drive-letter and UNC paths, keep their
   absolute spelling. *)
let local_part t =
  match String.drop_prefix t ~prefix:"/" with
  | None -> None
  | Some t when String.starts_with ~prefix:"/" t -> None
  | Some "" -> Some Local.root
  | Some t -> Some (Local.of_string t)
;;

let reach t ~from =
  (* CR-someday rgrinberg: I couldn't get this to work on Windows. *)
  if Sys.win32
  then to_string t
  else (
    match local_part t, local_part from with
    | Some t, Some from -> Local.reach t ~from
    | _ -> to_string t)
;;

let of_filename_relative_to_initial_cwd fn =
  if Filename.is_relative fn then relative initial_cwd fn else of_string fn
;;

let rec normalize t =
  match Unix.realpath t with
  | t -> t
  | exception Unix.Unix_error _ ->
    let parent = Filename.dirname t in
    if String.equal parent t
    then t
    else Filename.concat (normalize parent) (Filename.basename t)
;;

include (
  Comparator.Operators (struct
    type nonrec t = t

    let compare = compare
  end) :
    Comparator.OPS with type t := t)

let to_string_maybe_quoted t = String.maybe_quoted (to_string t)

let is_path_sep =
  if Sys.win32 || Sys.cygwin
  then
    function
    | '/' | '\\' -> true
    | _ -> false
  else Char.equal '/'
;;

let strip_trailing_seps s =
  let rec loop i = if Stdlib.(i > 0) && is_path_sep s.[i - 1] then loop (i - 1) else i in
  String.take s (loop (String.length s))
;;

let is_descendant b ~of_:a =
  is_root a
  ||
  let a_s = strip_trailing_seps (to_string a) in
  if String.is_empty a_s
  then true
  else (
    let b_s = strip_trailing_seps (to_string b) in
    equal a_s b_s
    ||
    let a_len = String.length a_s in
    Stdlib.(String.length b_s > a_len)
    && is_path_sep b_s.[a_len]
    && String.starts_with ~prefix:a_s b_s)
;;

module Map = String.Map

module Set = struct
  include String.Set

  let of_listing ~dir ~filenames = of_list_map filenames ~f:(relative_fname dir)
end
