open Import

module Scope = struct
  type t =
    | Self
    | Package of Package_name.t

  let compare x y =
    match x, y with
    | Self, Self -> Eq
    | Self, Package _ -> Gt
    | Package _, Self -> Lt
    | Package x, Package y -> Package_name.compare x y
  ;;

  let repr =
    Repr.variant
      "package-variable-scope"
      [ Repr.case0 "Self" ~test:(function
          | Self -> true
          | Package _ -> false)
      ; Repr.case "Package" Package_name.repr ~proj:(function
          | Package name -> Some name
          | Self -> None)
      ]
  ;;
end

module T = struct
  type t =
    { name : Package_variable_name.t
    ; scope : Scope.t
    }

  let compare t { name; scope } =
    match Scope.compare t.scope scope with
    | Eq -> Package_variable_name.compare t.name name
    | x -> x
  ;;

  let repr =
    Repr.record
      "package-variable"
      [ Repr.field "name" Package_variable_name.repr ~get:(fun t -> t.name)
      ; Repr.field "scope" Scope.repr ~get:(fun t -> t.scope)
      ]
  ;;

  let to_dyn = Repr.to_dyn repr
end

include T
module C = Comparable.Make (T)
include C

let self_scoped name = { name; scope = Self }
let package_scoped name package_name = { name; scope = Package package_name }

let of_macro_invocation ~loc ({ Pform.Macro_invocation.macro; _ } as macro_invocation) =
  match macro with
  | Pkg_self ->
    let variable_name = Pform.Macro_invocation.Args.whole macro_invocation in
    Ok (self_scoped (Package_variable_name.of_string variable_name))
  | Pkg ->
    let package_name, variable_name =
      Pform.Macro_invocation.Args.lsplit2_exn macro_invocation loc
    in
    let package_name =
      Package_name.of_string_user_error (loc, package_name) |> User_error.ok_exn
    in
    Ok (package_scoped (Package_variable_name.of_string variable_name) package_name)
  | _ -> Error `Unexpected_macro
;;

let to_macro_invocation { name; scope } =
  match scope with
  | Self ->
    { Pform.Macro_invocation.macro = Pkg_self
    ; payload = Pform.Payload.of_args [ Package_variable_name.to_string name ]
    }
  | Package package_name ->
    { Pform.Macro_invocation.macro = Pkg
    ; payload =
        Pform.Payload.of_args
          [ Package_name.to_string package_name; Package_variable_name.to_string name ]
    }
;;

let to_pform t = Pform.Macro (to_macro_invocation t)
