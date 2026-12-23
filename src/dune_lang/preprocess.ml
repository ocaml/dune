open Import
open Decoder

module Pps_and_flags = struct
  let decode =
    let+ loc = loc
    and+ l, flags =
      until_keyword
        "--"
        ~before:String_with_vars.decode
        ~after:(repeat String_with_vars.decode)
    and+ syntax_version = Syntax.get_exn Stanza.syntax in
    let pps, more_flags =
      List.partition_map l ~f:(fun s ->
        match
          ( String_with_vars.is_prefix ~prefix:"-" s
          , String_with_vars.is_prefix ~prefix:"+" s )
        with
        | Yes, _ -> Right s
        | _, Yes ->
          if syntax_version >= (3, 18)
          then Right s
          else
            User_error.raise
              ~loc:(String_with_vars.loc s)
              ~hints:[ Pp.text "Upgrade your dune-project to `(lang dune 3.18)'" ]
              [ Pp.text
                  "PPX args starting with `+' cannot be used before version 3.18 of the \
                   dune language"
              ]
        | (No | Unknown _), _ ->
          let loc = String_with_vars.loc s in
          (match String_with_vars.text_only s with
           | None ->
             User_error.raise ~loc [ Pp.text "No variables allowed in ppx library names" ]
           | Some txt -> Left (loc, Lib_name.parse_string_exn (loc, txt))))
    in
    let all_flags = more_flags @ Option.value flags ~default:[] in
    if syntax_version < (1, 10)
    then
      List.iter
        ~f:(fun flag ->
          if String_with_vars.has_pforms flag
          then
            Syntax.Error.since
              (String_with_vars.loc flag)
              Stanza.syntax
              (1, 10)
              ~what:"Using variables in pps flags")
        all_flags;
    if pps = []
    then User_error.raise ~loc [ Pp.text "You must specify at least one ppx rewriter." ];
    pps, all_flags
  ;;
end

module Pps = struct
  type 'a t =
    { loc : Loc.t
    ; pps : 'a list
    ; flags : String_with_vars.t list
    ; staged : bool
    }

  let repr pps_repr =
    Repr.record
      "preprocess-pps"
      [ Repr.field "pps" Repr.(list pps_repr) ~get:(fun t -> t.pps)
      ; Repr.field "flags" Repr.(list String_with_vars.repr) ~get:(fun t -> t.flags)
      ; Repr.field "staged" Bool.repr ~get:(fun t -> t.staged)
      ]
  ;;

  let equal f t { loc; pps; flags; staged } =
    Loc.equal t.loc loc
    && List.equal f t.pps pps
    && List.equal String_with_vars.equal_no_loc t.flags flags
    && Bool.equal t.staged staged
  ;;

  let compare_no_locs compare_pps { pps; flags; staged; loc = _ } t =
    match Bool.compare staged t.staged with
    | (Lt | Gt) as ordering -> ordering
    | Eq ->
      (match List.compare flags t.flags ~compare:String_with_vars.compare_no_loc with
       | Eq -> List.compare pps t.pps ~compare:compare_pps
       | (Lt | Gt) as ordering -> ordering)
  ;;

  let decode =
    let+ loc = loc
    and+ pps, flags = Pps_and_flags.decode in
    { loc; pps; flags; staged = false }
  ;;
end

type 'a t =
  | No_preprocessing
  | Action of Loc.t * Action.t
  | Pps of 'a Pps.t
  | Future_syntax of Loc.t

let repr pps_repr =
  Repr.variant
    "preprocess"
    [ Repr.case0 "No_preprocessing" ~test:(function
        | No_preprocessing -> true
        | _ -> false)
    ; Repr.case "Action" Action.repr ~proj:(function
        | Action (_, action) -> Some action
        | _ -> None)
    ; Repr.case "Pps" (Pps.repr pps_repr) ~proj:(function
        | Pps x -> Some x
        | _ -> None)
    ; Repr.case0 "Future_syntax" ~test:(function
        | Future_syntax _ -> true
        | _ -> false)
    ]
;;

let equal f x y =
  match x, y with
  | No_preprocessing, No_preprocessing -> true
  | Action (x, y), Action (x', y') -> Tuple.T2.equal Loc.equal Action.equal (x, y) (x', y')
  | Pps x, Pps y -> Pps.equal f x y
  | Future_syntax x, Future_syntax y -> Loc.equal x y
  | _, _ -> false
;;

let map t ~f =
  match t with
  | Pps t -> Pps { t with pps = List.map t.pps ~f }
  | (No_preprocessing | Action _ | Future_syntax _) as t -> t
;;

let filter_map t ~f =
  match t with
  | Pps t ->
    let pps = List.filter_map t.pps ~f in
    if pps = [] then No_preprocessing else Pps { t with pps }
  | (No_preprocessing | Action _ | Future_syntax _) as t -> t
;;

module Without_instrumentation = struct
  type t = Loc.t * Lib_name.t

  let repr = Repr.view Lib_name.repr ~to_:snd
  let compare_no_locs (_, x) (_, y) = Lib_name.compare x y
end

module With_instrumentation = struct
  type t =
    | Ordinary of Without_instrumentation.t
    | Instrumentation_backend of
        { libname : Loc.t * Lib_name.t
        ; deps : Dep_conf.t list
        ; flags : String_with_vars.t list
        }

  let repr =
    Repr.variant
      "preprocess-with-instrumentation"
      [ Repr.case "Ordinary" Without_instrumentation.repr ~proj:(function
          | Ordinary x -> Some x
          | _ -> None)
      ; Repr.case
          "Instrumentation_backend"
          Repr.(
            triple
              Without_instrumentation.repr
              (list Dep_conf.repr)
              (list String_with_vars.repr))
          ~proj:(function
            | Instrumentation_backend { libname; deps; flags } ->
              Some (libname, deps, flags)
            | _ -> None)
      ]
  ;;

  let equal x y =
    match x, y with
    | Ordinary (loc1, lib1), Ordinary (loc2, lib2) ->
      Loc.equal loc1 loc2 && Lib_name.equal lib1 lib2
    | ( Instrumentation_backend { libname = loc1, lib1; deps = deps1; flags = flags1 }
      , Instrumentation_backend { libname = loc2, lib2; deps = deps2; flags = flags2 } )
      ->
      Loc.equal loc1 loc2
      && Lib_name.equal lib1 lib2
      && List.equal Dep_conf.equal deps1 deps2
      && List.equal String_with_vars.equal flags1 flags2
    | (Ordinary _ | Instrumentation_backend _), _ -> false
  ;;
end

let decode =
  sum
    [ "no_preprocessing", return No_preprocessing
    ; ( "action"
      , let+ loc, x =
          located
            (update_var
               String_with_vars.decoding_env_key
               ~f:(fun env ->
                 let env = Option.value_exn env in
                 Some (Pform.Env.lt_renamed_input_file env))
               Action.decode_dune_file)
        in
        Action (loc, x) )
    ; ( "pps"
      , let+ loc = loc
        and+ pps, flags = Pps_and_flags.decode in
        Pps { loc; pps; flags; staged = false } )
    ; ( "staged_pps"
      , let+ () = Syntax.since Stanza.syntax (1, 1)
        and+ loc = loc
        and+ pps, flags = Pps_and_flags.decode in
        Pps { loc; pps; flags; staged = true } )
    ; ( "future_syntax"
      , let+ () = Syntax.since Stanza.syntax (1, 8)
        and+ loc = loc in
        Future_syntax loc )
    ]
;;

let loc = function
  | No_preprocessing -> None
  | Action (loc, _) | Pps { loc; _ } | Future_syntax loc -> Some loc
;;

let pps = function
  | Pps { pps; _ } -> pps
  | _ -> []
;;

module Without_future_syntax = struct
  type 'a t =
    | No_preprocessing
    | Action of Loc.t * Action.t
    | Pps of 'a Pps.t
end

module Pp_flag_consumer = struct
  (* Compiler allows the output of [-pp] to be a binary AST. Merlin requires
     that to be a text file instead. *)
  type t =
    | Compiler
    | Merlin
end

let remove_future_syntax (t : 'a t) ~(for_ : Pp_flag_consumer.t) v
  : 'a Without_future_syntax.t
  =
  match t with
  | No_preprocessing -> No_preprocessing
  | Action (loc, action) -> Action (loc, action)
  | Pps pps -> Pps pps
  | Future_syntax loc ->
    if Ocaml.Version.supports_let_syntax v
    then No_preprocessing
    else
      Action
        ( loc
        , Action.run
            (String_with_vars.make_pform
               loc
               (Macro
                  { Pform.Macro_invocation.macro = Bin
                  ; payload = Pform.Payload.of_args [ "ocaml-syntax-shims" ]
                  }))
            ((match for_ with
              | Compiler -> [ String_with_vars.make_text loc "-dump-ast" ]
              | Merlin ->
                (* We generate a text file instead of AST. That gives you less
                   precise locations, but at least Merlin doesn't fail outright.

                   In general this hack should be applied to all -pp commands
                   that might produce an AST, not just to Future_syntax. But
                   doing so means we need to change dune language so the user
                   can provide two versions of the command.

                   Hopefully this will be fixed in merlin before that becomes a
                   necessity. *)
                [])
             @ [ String_with_vars.make_pform loc (Var Input_file) ]) )
;;

module Instrumentation = struct
  type t =
    { backend : Loc.t * Lib_name.t
    ; flags : String_with_vars.t list
    ; deps : Dep_conf.t list
    ; loc : Loc.t
    }

  let instrumentation =
    multi_field
      "instrumentation"
      (Syntax.since Stanza.syntax (2, 7)
       >>> fields
           @@
           let+ backend, flags =
             field "backend"
             @@ let+ libname = located Lib_name.decode
                and+ flags =
                  let* current_ver = Syntax.get_exn Stanza.syntax in
                  let version_check flag =
                    let ver = 2, 8 in
                    if current_ver >= ver
                    then flag
                    else (
                      let what =
                        "The possibility to pass arguments to instrumentation backends"
                      in
                      Syntax.Error.since
                        (String_with_vars.loc flag)
                        Stanza.syntax
                        ver
                        ~what)
                  in
                  repeat (String_with_vars.decode >>| version_check)
                in
                libname, flags
           and+ deps =
             field
               "deps"
               ~default:[]
               (Syntax.since Stanza.syntax (2, 9) >>> repeat Dep_conf.decode)
           and+ loc = Decoder.loc in
           { backend; deps; flags; loc })
  ;;
end

module Per_module = struct
  module Per_module = Module_reference.Per_item

  type 'a preprocess = 'a t
  type 'a t = 'a preprocess Per_module.t

  let repr preprocess_repr = Per_module.repr (repr preprocess_repr)
  let equal f x y = Per_module.equal (equal f) x y
  let decode = Per_module.decode decode ~default:No_preprocessing
  let no_preprocessing () = Per_module.for_all No_preprocessing
  let find path t = Per_module.find t path
  let default () = Per_module.for_all No_preprocessing

  let pps t =
    Per_module.fold t ~init:Lib_name.Map.empty ~f:(fun pp acc ->
      List.fold_left (pps pp) ~init:acc ~f:(fun acc (loc, pp) ->
        Lib_name.Map.set acc pp loc))
    |> Lib_name.Map.foldi ~init:[] ~f:(fun pp loc acc -> (loc, pp) :: acc)
  ;;

  let add_instrumentation t { Instrumentation.flags; loc; deps; backend = libname } =
    Per_module.map t ~f:(fun pp ->
      match pp with
      | No_preprocessing ->
        let pps =
          [ With_instrumentation.Instrumentation_backend { libname; deps; flags } ]
        in
        Pps { loc; pps; flags = []; staged = false }
      | Pps ({ pps; _ } as t) ->
        (* CR-rgrinberg: Maybe we shouldn't drop the loc of the instrumentation
           stanza? *)
        let pps =
          With_instrumentation.Instrumentation_backend { libname; deps; flags } :: pps
        in
        Pps { t with pps }
      | Action (loc, _) | Future_syntax loc ->
        User_error.raise
          ~loc
          [ Pp.text
              "Preprocessing with actions and future syntax cannot be used in \
               conjunction with (instrumentation ...)"
          ])
  ;;

  let without_instrumentation t =
    let f = function
      | With_instrumentation.Ordinary libname -> Some libname
      | Instrumentation_backend _ -> None
    in
    Per_module.map t ~f:(filter_map ~f)
  ;;
end

let preprocess_fields ~(for_ : Compilation_mode.t) =
  let open Decoder in
  let prefix =
    match for_ with
    | Ocaml -> ""
    | Melange -> "melange."
  in
  let optional_field name decode =
    let decode =
      match for_ with
      | Ocaml -> decode
      | Melange -> Syntax.since Stanza.syntax (3, 24) >>> decode
    in
    field_o (prefix ^ name) decode
  in
  let+ preprocess =
    match for_ with
    | Melange -> optional_field "preprocess" Per_module.decode
    | Ocaml ->
      let+ v = field "preprocess" Per_module.decode ~default:(Per_module.default ()) in
      Some v
  and+ preprocessor_deps =
    let decode =
      let+ loc = loc
      and+ l = repeat Dep_conf.decode in
      loc, l
    in
    optional_field "preprocessor_deps" decode
  and+ syntax = Syntax.get_exn Stanza.syntax in
  let preprocessor_deps =
    match preprocessor_deps, preprocess with
    | Some _, None | None, _ -> []
    | Some (loc, deps), Some preprocess ->
      let deps_might_be_used =
        Module_reference.Per_item.exists preprocess ~f:(fun p ->
          match p with
          | Action _ | Pps _ -> true
          | No_preprocessing | Future_syntax _ -> false)
      in
      if not deps_might_be_used
      then
        User_warning.emit
          ~loc
          ~is_error:(syntax >= (2, 0))
          [ Pp.textf
              "This %spreprocessor_deps field will be ignored because no preprocessor \
               that might use them is configured."
              prefix
          ];
      deps
  in
  preprocess, preprocessor_deps
;;

type preprocess =
  { config : With_instrumentation.t Per_module.t
  ; preprocessor_deps : Dep_conf.t list
  }

let preprocess_config ~preprocess ~instrumentation ~preprocessor_deps =
  let config =
    let init =
      let f libname = With_instrumentation.Ordinary libname in
      Module_reference.Per_item.map preprocess ~f:(map ~f)
    in
    List.fold_left instrumentation ~init ~f:Per_module.add_instrumentation
  in
  { config; preprocessor_deps }
;;
