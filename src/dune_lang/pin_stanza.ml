open Import

module Package = struct
  type t =
    { version : Package_version.t option
    ; name : Package_name.t
    ; loc : Loc.t
    }

  let equal { version; name; loc } t =
    Option.equal Package_version.equal version t.version
    && Package_name.equal name t.name
    && Loc.equal loc t.loc
  ;;

  let hash { version; name; loc } =
    Tuple.T3.hash
      (Option.hash Package_version.hash)
      Package_name.hash
      Loc.hash
      (version, name, loc)
  ;;

  let decode =
    let open Decoder in
    fields
    @@
    let+ name = field "name" Package_name.decode
    and+ loc = loc
    and+ version = field_o "version" Package_version.decode in
    { name; version; loc }
  ;;
end

type t =
  { url : Loc.t * Url.t
  ; packages : Package.t list
  }

let equal_url = Tuple.T2.equal Loc.equal Url.equal
let hash_url = Tuple.T2.hash Loc.hash Url.hash
let equal_entry = Tuple.T2.equal equal_url Package.equal
let hash_entry = Tuple.T2.hash hash_url Package.hash

let equal_pin { url; packages } t =
  equal_url url t.url && List.equal Package.equal packages t.packages
;;

let hash_pin { url; packages } =
  Tuple.T2.hash hash_url (List.hash Package.hash) (url, packages)
;;

let equal_package_map = Package_name.Map.equal ~equal:equal_entry

let hash_package_map m =
  List.hash (Tuple.T2.hash Package_name.hash hash_entry) (Package_name.Map.to_list m)
;;

let package_map_of_list list ~loc =
  match Package_name.Map.of_list list with
  | Ok map -> map
  | Error (name, p, _) ->
    User_error.raise
      ~loc:(loc p)
      [ Pp.textf "package %S is already defined" (Package_name.to_string name) ]
;;

let common_fields =
  let open Decoder in
  let+ url = field "url" Url.decode_loc
  and+ packages = multi_field "package" Package.decode in
  { url; packages }
;;

let decode = Decoder.fields common_fields

let decode_with_name =
  let open Decoder in
  fields
  @@
  let+ t = common_fields
  and+ loc = loc
  and+ name = field_o "name" (located string) in
  match name with
  | Some name -> name, t
  | None ->
    User_error.raise
      ~loc
      [ Pp.text "Pin stanzas in dune-workspace must have a name."
      ; Pp.text
          "Workspace pins are named so lock_dir stanzas can choose which pins to use."
      ]
      ~hints:
        [ Pp.text
            "Add a (name <pin>) field to this pin and list the name in the relevant \
             lock_dir's (pins ...) field."
        ]
;;

module Project = struct
  type nonrec t =
    { all : t list
    ; map : ((Loc.t * Url.t) * Package.t) Package_name.Map.t
    }

  let empty = { all = []; map = Package_name.Map.empty }
  let map t = t.map
  let all t = t.all
  let to_dyn = Dyn.opaque
  let hash { all; map } = Tuple.T2.hash (List.hash hash_pin) hash_package_map (all, map)
  let equal { all; map } t = List.equal equal_pin all t.all && equal_package_map map t.map

  let decode : t Decoder.fields_parser =
    let open Decoder in
    let+ all = multi_field "pin" decode in
    let map =
      List.concat_map all ~f:(fun { url; packages } ->
        List.map packages ~f:(fun (package : Package.t) -> package.name, (url, package)))
      |> package_map_of_list ~loc:(fun (_url, (p : Package.t)) -> p.loc)
    in
    { all; map }
  ;;

  let encode _ = (* CR-rgrinberg: needed for dune init *) []
end

module Workspace = struct
  type nonrec t = ((Loc.t * Url.t) * Package.t) Package_name.Map.t String.Map.t

  let map t = t
  let empty = String.Map.empty

  let decode : t Decoder.fields_parser =
    let open Decoder in
    let+ pins = Decoder.multi_field "pin" decode_with_name in
    let pins =
      match
        String.Map.of_list_map pins ~f:(fun ((loc, name), pin) -> name, (loc, pin))
      with
      | Ok s -> s
      | Error (name, ((loc, _), _), _) ->
        User_error.raise ~loc [ Pp.textf "a pin named %S already defined" name ]
    in
    String.Map.map pins ~f:(fun (_, { url; packages }) ->
      List.map packages ~f:(fun (package : Package.t) -> package.name, (url, package))
      |> package_map_of_list ~loc:(fun (_url, (p : Package.t)) -> p.loc))
  ;;

  let equal = String.Map.equal ~equal:equal_package_map
  let to_dyn = Dyn.opaque

  let hash t =
    List.hash (Tuple.T2.hash String.hash hash_package_map) (String.Map.to_list t)
  ;;
end
