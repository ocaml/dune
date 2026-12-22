open Import

module Cm_kind = struct
  type t =
    | Cmi
    | Cmj

  let compare x y =
    match x, y with
    | Cmi, Cmi | Cmj, Cmj -> Eq
    | Cmi, Cmj -> Lt
    | Cmj, Cmi -> Gt
  ;;

  let source = function
    | Cmi -> Ocaml.Ml_kind.Intf
    | Cmj -> Impl
  ;;

  let ext = function
    | Cmi -> Filename.Extension.cmi
    | Cmj -> Filename.Extension.cmj
  ;;

  let repr =
    Repr.variant
      "cm-kind"
      [ Repr.case0 "cmi" ~test:(function
          | Cmi -> true
          | Cmj -> false)
      ; Repr.case0 "cmj" ~test:(function
          | Cmj -> true
          | Cmi -> false)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr

  module Map = struct
    type 'a t =
      { cmi : 'a
      ; cmj : 'a
      }

    let make_all x = { cmi = x; cmj = x }
  end
end

module Source = struct
  let extension_prefix = ".melange"
end

let syntax =
  let supported_versions =
    [ (0, 1), `Since (3, 8); (0, 1), `Deleted_in (3, 25); (1, 0), `Since (3, 20) ]
  in
  Syntax.create
    ~name:(Syntax.Name.parse "melange")
    ~desc:"the Melange extension"
    supported_versions
;;
