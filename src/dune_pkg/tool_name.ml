open Import

module T = struct
  type t = string

  let compare = String.compare
  let to_dyn = Dyn.string
end

include T

include (
  Stringlike.Make (struct
    type t = string

    let to_string t = t
    let module_ = "Tool_name"
    let description = "tool name"

    let description_of_valid_string =
      Some
        (Pp.text
           "Tool names can contain letters, numbers, '-', '_' and '+', and need to \
            contain at least a letter.")
    ;;

    let hint_valid = Some Package_name.Opam_compatible.make_valid

    let of_string_opt s =
      Option.map (Package_name.Opam_compatible.of_string_opt s) ~f:(fun name ->
        Package_name.Opam_compatible.to_package_name name |> Package_name.to_string)
    ;;
  end) :
    Stringlike with type t := t)

let of_package_name = Package_name.to_string
let equal = String.equal
let hash = String.hash

include Comparable.Make (T)
