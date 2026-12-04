open Import

type t =
  | All
  | These of Filename.Set.t

let all = All
let of_set set = These set

let to_dir_set = function
  | All -> Dir_set.universal
  | These s -> Dir_set.of_subdirs s
;;

let of_dir_set d =
  match Dir_set.toplevel_subdirs d with
  | Infinite -> All
  | Finite s -> These s
;;

let of_list l = These (Filename.Set.of_list l)
let empty = These Filename.Set.empty

let is_empty = function
  | All -> false
  | These s -> Filename.Set.is_empty s
;;

let mem t dir =
  match t with
  | All -> true
  | These t -> Filename.Set.mem t dir
;;

let union a b =
  match a, b with
  | All, _ | _, All -> All
  | These a, These b -> These (Filename.Set.union a b)
;;
