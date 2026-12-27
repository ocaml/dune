open Import

type t = Opam_filter.filtered_formula

let of_dependencies deps =
  List.map deps ~f:Package_dependency.to_opam_filtered_formula |> Opam_formula.ands
;;

let to_filtered_formula v = v
let of_filtered_formula v = v
let to_dyn = Opam_dyn.filtered_formula
let ands = Opam_formula.ands

let remove_packages (v : Opam_filter.filtered_formula) pkgs =
  Opam_formula.map_up_formula
    (function
      | Atom (name, _condition) as a ->
        if Package_name.Set.mem pkgs name then Empty else a
      | x -> x)
    v
;;

exception Found of Package_name.t

let any_package_name (v : Opam_filter.filtered_formula) =
  try
    Opam_formula.iter (fun (name, _condition) -> raise_notrace (Found name)) v;
    None
  with
  | Found name -> Some name
;;

let has_entries v = v |> any_package_name |> Option.is_some
