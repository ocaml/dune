open Import

module T = struct
  type mode =
    | Legacy
    | Path

  type t =
    { loc : Loc.t
    ; path : Module_name.Path.t
    ; mode : mode
    }

  let mode_to_string = function
    | Legacy -> "legacy"
    | Path -> "path"
  ;;

  let compare t1 t2 =
    let open Ordering.O in
    let= () =
      match t1.mode, t2.mode with
      | Legacy, Legacy | Path, Path -> Eq
      | Legacy, Path -> Lt
      | Path, Legacy -> Gt
    in
    Module_name.Path.compare t1.path t2.path
  ;;

  let to_dyn { loc; path; mode } =
    Dyn.record
      [ "loc", Loc.to_dyn loc
      ; "path", Module_name.Path.to_dyn path
      ; "mode", Dyn.string (mode_to_string mode)
      ]
  ;;
end

include T

let path t = t.path
let to_string t = Module_name.Path.to_string t.path

let is_qualified t =
  match t.path with
  | _ :: _ :: _ -> true
  | [ _ ] -> false
;;

let validate_qualified t ~include_subdirs =
  if
    is_qualified t
    &&
    match include_subdirs with
    | Include_subdirs.Include (Qualified _) -> false
    | No | Include Unqualified -> true
  then
    User_error.raise
      ~loc:t.loc
      [ Pp.textf
          "Qualified module reference %S may only be used with (include_subdirs \
           qualified)."
          (to_string t)
      ]
;;

let make ~loc ~mode path = { loc; path; mode }

let slash_separated_path value =
  match String.split value ~on:'/' with
  | first :: second :: rest ->
    Option.List.traverse (first :: second :: rest) ~f:Module_name.of_string_opt
    |> Option.map ~f:Nonempty_list.of_list_exn
  | [] | [ _ ] -> None
;;

let parse_component loc ~mode component =
  match Module_name.of_string_user_error (loc, component) with
  | Ok name -> name
  | Error message ->
    let message =
      match mode with
      | Legacy -> message
      | Path ->
        (match slash_separated_path component with
         | None -> message
         | Some suggestion ->
           { message with
             User_message.hints =
               [ Pp.textf
                   "%s would be a correct module reference"
                   (Module_name.Path.to_string suggestion)
               ]
           })
    in
    User_error.ok_exn (Error message)
;;

let of_string_with_mode ~mode (loc, value) =
  let components = String.split value ~on:'.' in
  (match mode, components with
   | Legacy, _ :: _ :: _ ->
     Syntax.Error.since
       loc
       Stanza.syntax
       (3, 25)
       ~what:"Using qualified module references"
   | (Legacy | Path), _ -> ());
  let path =
    List.map components ~f:(parse_component loc ~mode) |> Nonempty_list.of_list_exn
  in
  make ~loc ~mode path
;;

let of_string version value =
  let mode = if version >= (3, 25) then Path else Legacy in
  of_string_with_mode ~mode value
;;

let of_string_path value = of_string_with_mode ~mode:Path value

let decode =
  let open Decoder in
  let+ value = located string
  and+ version = Syntax.get_exn Stanza.syntax in
  of_string version value
;;

module Per_item = struct
  module Base = Per_item.Make (T)
  include Base
  open Decoder

  let repr value_repr =
    Repr.view
      Repr.(pair (list (triple String.repr String.repr Int.repr)) (list value_repr))
      ~to_:(fun t ->
        let references, values = enumerate t in
        ( List.map references ~f:(fun (reference, index) ->
            to_string reference, mode_to_string reference.mode, index)
        , values ))
  ;;

  let decode ~default value =
    peek_exn
    >>= function
    | List (loc, Atom (_, A "per_module") :: _) ->
      sum
        [ ( "per_module"
          , let+ mappings =
              repeat
                (let+ value, references = pair value (repeat decode) in
                 references, value)
            in
            of_mapping mappings ~default
            |> function
            | Ok t -> t
            | Error (reference, _, _) ->
              User_error.raise
                ~loc
                [ Pp.textf "module %s present in two different sets" (to_string reference)
                ] )
        ]
    | _ -> value >>| for_all
  ;;

  let mode t =
    match fst (enumerate t) with
    | [] -> Path
    | (reference, _) :: _ -> reference.mode
  ;;

  let find t path =
    let mode = mode t in
    let path =
      match mode with
      | Legacy -> Nonempty_list.[ Nonempty_list.last path ]
      | Path -> path
    in
    Base.get t (make ~loc:Loc.none ~mode path)
  ;;

  let explicit_references t = fst (enumerate t) |> List.map ~f:fst

  module Mode = struct
    type t = mode =
      | Legacy
      | Path
  end

  let to_mapping t =
    let references, values = enumerate t in
    match values with
    | [] -> Code_error.raise "Module_reference.Per_item.to_mapping: empty values" []
    | default :: rest ->
      let by_index =
        List.fold_left references ~init:Int.Map.empty ~f:(fun acc (reference, index) ->
          Int.Map.add_multi acc index (reference.mode, reference.path))
      in
      let mappings =
        List.mapi rest ~f:(fun i value ->
          let keys =
            Int.Map.find by_index (i + 1) |> Option.value ~default:[] |> List.rev
          in
          keys, value)
      in
      default, mappings
  ;;

  let of_mapping ~default mappings =
    let mappings =
      List.map mappings ~f:(fun (keys, value) ->
        let keys = List.map keys ~f:(fun (mode, path) -> make ~loc:Loc.none ~mode path) in
        keys, value)
    in
    match Base.of_mapping mappings ~default with
    | Ok t -> t
    | Error (reference, _, _) ->
      Code_error.raise
        "Module_reference.Per_item.of_mapping: duplicate module reference"
        [ "reference", Dyn.string (to_string reference) ]
  ;;
end
