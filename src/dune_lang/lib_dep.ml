open Import

module Select = struct
  module Choice = struct
    type t =
      { required : Lib_name.Set.t
      ; forbidden : Lib_name.Set.t
      ; file : Path.Local.t
      }

    let lib_name_set_repr = Repr.view Repr.(list Lib_name.repr) ~to_:Lib_name.Set.to_list

    let repr =
      Repr.record
        "lib-dep-select-choice"
        [ Repr.field "required" lib_name_set_repr ~get:(fun t -> t.required)
        ; Repr.field "forbidden" lib_name_set_repr ~get:(fun t -> t.forbidden)
        ; Repr.field "file" Path.Local.repr ~get:(fun t -> t.file)
        ]
    ;;

    let decode ~result_fn =
      let open Decoder in
      enter
        (let* dune_version = Syntax.get_exn Stanza.syntax in
         let+ loc = loc
         and+ preds, file =
           until_keyword
             "->"
             ~before:
               (let+ s = string
                and+ loc = loc in
                match String.drop_prefix s ~prefix:"!" with
                | Some s -> Either.Right (Lib_name.parse_string_exn (loc, s))
                | None -> Either.Left (Lib_name.parse_string_exn (loc, s)))
             ~after:(located relative_file)
         in
         match file with
         | None ->
           User_error.raise ~loc [ Pp.textf "(<[!]libraries>... -> <file>) expected" ]
         | Some (loc_file, file) ->
           let file_str = file in
           let file = Path.Local.parse_string_exn ~loc:loc_file file in
           let () =
             if dune_version >= (2, 0)
             then (
               let result_prefix, result_suffix =
                 let prefix, ext = Path.Local.split_extension result_fn in
                 Path.Local.to_string prefix, Filename.Extension.Or_empty.to_string ext
               in
               match
                 ( String.starts_with ~prefix:result_prefix (Path.Local.to_string file)
                 , String.ends_with ~suffix:result_suffix file_str )
               with
               | true, true -> ()
               | _result_is_prefix, _result_is_suffix ->
                 User_error.raise
                   ~loc:loc_file
                   [ Pp.textf
                       "The format for files in this select branch must be %s.{name}%s"
                       result_prefix
                       result_suffix
                   ])
           in
           let rec loop required forbidden = function
             | [] ->
               let common = Lib_name.Set.inter required forbidden in
               Option.iter (Lib_name.Set.choose common) ~f:(fun name ->
                 User_error.raise
                   ~loc
                   [ Pp.textf
                       "library %S is both required and forbidden in this clause"
                       (Lib_name.to_string name)
                   ]);
               { required; forbidden; file }
             | Either.Left s :: l -> loop (Lib_name.Set.add required s) forbidden l
             | Either.Right s :: l -> loop required (Lib_name.Set.add forbidden s) l
           in
           loop Lib_name.Set.empty Lib_name.Set.empty preds)
    ;;

    let equal { required; forbidden; file } t =
      Lib_name.Set.equal required t.required
      && Lib_name.Set.equal forbidden t.forbidden
      && Path.Local.equal file t.file
    ;;

    let to_dyn { required; forbidden; file } =
      let open Dyn in
      record
        [ "required", Lib_name.Set.to_dyn required
        ; "forbidden", Lib_name.Set.to_dyn forbidden
        ; "file", Path.Local.to_dyn file
        ]
    ;;
  end

  type t =
    { result_fn : Path.Local.t
    ; choices : Choice.t list
    ; loc : Loc.t
    }

  let repr =
    Repr.record
      "lib-dep-select"
      [ Repr.field "result_fn" Path.Local.repr ~get:(fun t -> t.result_fn)
      ; Repr.field "choices" Repr.(list Choice.repr) ~get:(fun t -> t.choices)
      ]
  ;;

  let equal { result_fn; choices; loc } t =
    Path.Local.equal result_fn t.result_fn
    && List.equal Choice.equal choices t.choices
    && Loc.equal loc t.loc
  ;;

  let to_dyn { result_fn; choices; loc = _ } =
    let open Dyn in
    record
      [ "result_fn", Path.Local.to_dyn result_fn; "choices", list Choice.to_dyn choices ]
  ;;

  let decode =
    let open Decoder in
    let* result_fn = relative_file in
    let result_fn = Path.of_string_allow_outside_workspace result_fn |> Path.local_part in
    let+ loc = loc
    and+ () = keyword "from"
    and+ choices = repeat (Choice.decode ~result_fn) in
    { result_fn; choices; loc }
  ;;
end

type t =
  | Direct of (Loc.t * Lib_name.t)
  | Re_export of (Loc.t * Lib_name.t)
  | Select of Select.t
  | Instantiate of
      { loc : Loc.t
      ; lib : Lib_name.t
      ; arguments : (Loc.t * Lib_name.t) list
      ; new_name : Module_name.t option
      }

let repr =
  Repr.variant
    "lib-dep"
    [ Repr.case "Direct" Lib_name.repr ~proj:(function
        | Direct (_, name) -> Some name
        | _ -> None)
    ; Repr.case "Re_export" Lib_name.repr ~proj:(function
        | Re_export (_, name) -> Some name
        | _ -> None)
    ; Repr.case "Select" Select.repr ~proj:(function
        | Select x -> Some x
        | _ -> None)
    ; Repr.case
        "Instantiate"
        Repr.(triple Lib_name.repr (list Lib_name.repr) (option Module_name.repr))
        ~proj:(function
          | Instantiate { lib; arguments; new_name; loc = _ } ->
            Some (lib, List.map arguments ~f:snd, new_name)
          | _ -> None)
    ]
;;

let equal_located_lib (loc1, lib1) (loc2, lib2) =
  Loc.equal loc1 loc2 && Lib_name.equal lib1 lib2
;;

let equal a b =
  match a, b with
  | Direct x, Direct y -> equal_located_lib x y
  | Re_export x, Re_export y -> equal_located_lib x y
  | Select x, Select y -> Select.equal x y
  | ( Instantiate { loc = loc1; lib = lib1; arguments = args1; new_name = nn1 }
    , Instantiate { loc = loc2; lib = lib2; arguments = args2; new_name = nn2 } ) ->
    Loc.equal loc1 loc2
    && Lib_name.equal lib1 lib2
    && List.equal equal_located_lib args1 args2
    && Option.equal Module_name.equal nn1 nn2
  | (Direct _ | Re_export _ | Select _ | Instantiate _), _ -> false
;;

let to_dyn =
  let open Dyn in
  function
  | Direct (_, name) -> Lib_name.to_dyn name
  | Re_export (_, name) -> variant "re_export" [ Lib_name.to_dyn name ]
  | Select s -> variant "select" [ Select.to_dyn s ]
  | Instantiate { lib; arguments; new_name; loc = _ } ->
    variant
      "instantiate"
      [ Lib_name.to_dyn lib
      ; list (fun (_, arg) -> Lib_name.to_dyn arg) arguments
      ; option Module_name.to_dyn new_name
      ]
;;

let direct x = Direct x
let re_export x = Re_export x

let decode ~allow_re_export =
  let open Decoder in
  let+ loc, t =
    located
      (sum
         ~force_parens:true
         [ ( "re_export"
           , let+ () = Syntax.since Stanza.syntax (2, 0)
             and+ loc, name = located Lib_name.decode in
             Re_export (loc, name) )
         ; ( "select"
           , let+ select = Select.decode in
             Select select )
         ; ( "instantiate"
           , let+ () = Syntax.since Oxcaml.syntax (0, 1)
             and+ loc, lib = located Lib_name.decode
             and+ arguments, new_name =
               until_keyword
                 ":as"
                 ~before:(located Lib_name.decode)
                 ~after:Module_name.decode
             in
             Instantiate { loc; lib; arguments; new_name } )
         ]
       <|> let+ loc, name = located Lib_name.decode in
           Direct (loc, name))
  in
  match t with
  | Re_export _ when not allow_re_export ->
    User_error.raise ~loc [ Pp.text "re_export is not allowed here" ]
  | _ -> t
;;

let encode =
  let open Encoder in
  function
  | Direct (_, name) -> Lib_name.encode name
  | Re_export (_, name) -> constr "re_export" Lib_name.encode name
  | Select select ->
    Code_error.raise
      "Lib_dep.encode: cannot encode select"
      [ "select", Select.to_dyn select ]
  | Instantiate { lib; arguments; new_name; loc = _ } ->
    let as_name =
      match new_name with
      | None -> []
      | Some new_name -> [ string ":as"; Module_name.encode new_name ]
    in
    List
      (string "instantiate"
       :: Lib_name.encode lib
       :: (List.map arguments ~f:(fun (_, arg) -> Lib_name.encode arg) @ as_name))
;;

module L = struct
  type kind =
    | Required
    | Required_multiple
    | Optional
    | Forbidden

  type nonrec t = t list

  let field_encode t ~name =
    let open Encoder in
    field_l name encode t
  ;;

  let decode ~allow_re_export =
    let open Decoder in
    let+ loc = loc
    and+ t = repeat (decode ~allow_re_export) in
    let add kind name acc =
      match Lib_name.Map.find acc name with
      | None -> Lib_name.Map.set acc name kind
      | Some kind' ->
        (match kind, kind' with
         | Required, Required ->
           User_error.raise
             ~loc
             [ Pp.textf "library %S is present twice" (Lib_name.to_string name) ]
         | (Optional | Forbidden), (Optional | Forbidden) -> acc
         | Optional, Required | Required, Optional ->
           User_error.raise
             ~loc
             [ Pp.textf
                 "library %S is present both as an optional and required dependency"
                 (Lib_name.to_string name)
             ]
         | Forbidden, Required | Required, Forbidden ->
           User_error.raise
             ~loc
             [ Pp.textf
                 "library %S is present both as a forbidden and required dependency"
                 (Lib_name.to_string name)
             ]
         | Required_multiple, Required_multiple -> acc
         | Required_multiple, _ | _, Required_multiple ->
           User_error.raise
             ~loc
             [ Pp.textf
                 "parameterised library %S is present in multiple forms"
                 (Lib_name.to_string name)
             ])
    in
    ignore
      (List.fold_left t ~init:Lib_name.Map.empty ~f:(fun acc x ->
         match x with
         | Re_export (_, s) | Direct (_, s) -> add Required s acc
         | Instantiate { lib = s; _ } -> add Required_multiple s acc
         | Select { choices; _ } ->
           List.fold_left choices ~init:acc ~f:(fun acc (c : Select.Choice.t) ->
             let acc = Lib_name.Set.fold c.required ~init:acc ~f:(add Optional) in
             Lib_name.Set.fold c.forbidden ~init:acc ~f:(add Forbidden)))
       : _ Lib_name.Map.t);
    t
  ;;

  let of_pps pps = List.map pps ~f:(fun pp -> direct (Loc.none, pp))
end
