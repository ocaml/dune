open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module Meta = Dune_findlib.Findlib.Meta
module Lib_name = Dune_lang.Lib_name
module Package_name = Dune_lang.Package_name

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 2_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

let gen_ident =
  Gen.of_list
    [ "version"; "description"; "requires"; "archive"; "plugin"; "directory"; "foo" ]
;;

let gen_pred_name = Gen.of_list [ "byte"; "native"; "mt"; "ppx_driver"; "custom" ]

let is_text_var = function
  | "archive"
  | "plugin"
  | "requires"
  | "ppx_runtime_deps"
  | "linkopts"
  | "jsoo_runtime"
  | "wasmoo_runtime" -> true
  | _ -> false
;;

let gen_value ~allow_newline =
  let extras =
    if allow_newline
    then [ ' '; '"'; '\\'; '#'; '.'; '/'; '-'; '_'; '\t'; '\n' ]
    else [ ' '; '"'; '\\'; '#'; '.'; '/'; '-'; '_'; '\t' ]
  in
  let gen_char = Gen.weighted_union [ 4.0, Gen.char_alphanum; 3.0, Gen.of_list extras ] in
  let* len = Gen.int_uniform_inclusive 0 20 in
  Gen.list_with_length ~length:len gen_char |> Gen.map ~f:String.of_char_list
;;

let gen_rule =
  let* var = gen_ident in
  let* n_preds = Gen.int_uniform_inclusive 0 3 in
  let* predicates =
    Gen.list_with_length
      ~length:n_preds
      (let* pos = Gen.bool in
       let+ name = gen_pred_name in
       if pos then Meta.Pos name else Meta.Neg name)
  in
  let* action = Gen.of_list [ Meta.Set; Meta.Add ] in
  let+ value = gen_value ~allow_newline:(not (is_text_var var)) in
  { Meta.var; predicates; action; value }
;;

let rec gen_entries depth =
  let* n = Gen.int_uniform_inclusive 0 5 in
  Gen.list_with_length
    ~length:n
    (if depth = 0
     then
       Gen.weighted_union
         [ 5.0, Gen.map gen_rule ~f:(fun r -> Meta.Rule r)
         ; 1.0, Gen.of_list [ Meta.Comment "a comment"; Meta.Comment "line 2" ]
         ]
     else
       Gen.weighted_union
         [ 4.0, Gen.map gen_rule ~f:(fun r -> Meta.Rule r)
         ; 1.0, Gen.of_list [ Meta.Comment "header"; Meta.Comment "sub-note" ]
         ; ( 2.0
           , let* sub_name = Gen.of_list [ "sub"; "a"; "b"; "internal" ] in
             let+ entries = gen_entries (depth - 1) in
             Meta.Package { name = Some (Lib_name.of_string sub_name); entries } )
         ])
;;

module Meta_case = struct
  type t =
    { pkg_name : string option
    ; meta : Meta.t
    }

  let sexp_of_t { pkg_name; meta } =
    Sexp.List
      [ Option.sexp_of_t String.sexp_of_t pkg_name
      ; Sexp.Atom (Dyn.to_string (Meta.to_dyn meta))
      ]
  ;;

  let quickcheck_generator =
    let* pkg_name = Gen.option (Gen.of_list [ "foo"; "bar_pkg" ]) in
    let+ entries = gen_entries 2 in
    { pkg_name; meta = { Meta.name = None; entries } }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { pkg_name; meta } ->
      Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) meta.entries
      |> Sequence.map ~f:(fun es -> { pkg_name; meta = { meta with entries = es } }))
  ;;
end

let render_meta entries =
  let buf = Buffer.create 64 in
  let ppf = Stdlib.Format.formatter_of_buffer buf in
  Stdune.Pp.to_fmt ppf (Meta.pp entries);
  Stdlib.Format.pp_print_flush ppf ();
  Buffer.contents buf
;;

let%quick_test
    ("Meta.pp and Meta.of_string round trip with comments and package name"
     [@config quick_test_config])
  =
  fun ({ pkg_name; meta } : Meta_case.t) ->
  let name = Option.map pkg_name ~f:Package_name.of_string in
  let printed1 = render_meta meta.entries in
  let simp1 = Meta.of_string printed1 ~name in
  let recomplex = Meta.complexify simp1 in
  let printed2 = render_meta recomplex.entries in
  let simp2 = Meta.of_string printed2 ~name in
  assert (Meta.Simplified.equal simp1 simp2);
  assert (Int.equal (Meta.Simplified.hash simp1) (Meta.Simplified.hash simp2))
;;

module Raw_string_value = struct
  type t =
    { var : string
    ; value : string
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let* var = Gen.of_list [ "description"; "version"; "directory"; "custom"; "foo" ] in
    let gen_char =
      Gen.weighted_union
        [ 3.0, Gen.char_alphanum
        ; 4.0, Gen.of_list [ ' '; '"'; '\\'; '\n'; '\r'; '\t'; '#'; '('; ')'; '=' ]
        ]
    in
    let* len = Gen.int_uniform_inclusive 0 40 in
    let+ chars = Gen.list_with_length ~length:len gen_char in
    { var; value = String.of_char_list chars }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { var; value } ->
      Shrink.shrink quickcheck_shrinker_string value
      |> Sequence.map ~f:(fun v -> { var; value = v }))
  ;;
end

let%quick_test
    ("Meta.pp preserves arbitrary string values verbatim for non-text variables"
     [@config quick_test_config])
  =
  fun ({ var; value } : Raw_string_value.t) ->
  let entry = Meta.Rule { var; predicates = []; action = Set; value } in
  let printed = render_meta [ entry ] in
  let simp = Meta.of_string printed ~name:None in
  match Stdune.String.Map.find simp.vars var with
  | Some { set_rules = [ r ]; add_rules = [] } -> assert (String.equal r.value value)
  | _ -> assert false
;;

module Noisy_meta = struct
  type t = string [@@deriving sexp_of]

  let gen_tok =
    Gen.weighted_union
      [ ( 5.0
        , Gen.of_list
            [ "package"
            ; "version"
            ; "description"
            ; "requires"
            ; "("
            ; ")"
            ; "{"
            ; "}"
            ; "="
            ; "+="
            ; ","
            ; "-"
            ; "\""
            ; "\"\""
            ; "\"a\\b\""
            ; "\"unterminated"
            ; "# comment\n"
            ; " "
            ; "\n"
            ; "\r\n"
            ] )
      ; 1.0, Gen.string
      ]
  ;;

  let quickcheck_generator =
    let* n = Gen.int_uniform_inclusive 0 14 in
    Gen.list_with_length ~length:n gen_tok |> Gen.map ~f:(String.concat ~sep:"")
  ;;

  let quickcheck_shrinker = quickcheck_shrinker_string
end

let%quick_test
    ("Meta.of_string only raises User_error on noisy META input"
     [@config quick_test_config])
  =
  fun (input : Noisy_meta.t) ->
  match Meta.of_string input ~name:None with
  | (_ : Meta.Simplified.t) -> ()
  | exception Stdune.User_error.E _ -> ()
;;

let%quick_test
    ("Meta.filter_variable and Meta.add_versions invariants" [@config quick_test_config])
  =
  fun ({ pkg_name = _; meta } : Meta_case.t) ->
  let filtered = Meta.filter_variable meta ~f:(fun v -> not (String.equal v "version")) in
  (* Non-version rules are preserved verbatim in order *)
  let rec collect_non_version (m : Meta.t) =
    List.filter_map m.entries ~f:(function
      | Meta.Comment _ -> None
      | Rule r when String.equal r.var "version" -> None
      | Rule r -> Some (`Rule (r.var, r.value))
      | Package sub -> Some (`Pkg (sub.name, collect_non_version sub)))
  in
  let rec has_var name (m : Meta.t) =
    List.exists m.entries ~f:(function
      | Meta.Comment _ -> false
      | Rule r -> String.equal r.var name
      | Package sub -> has_var name sub)
  in
  assert (not (has_var "version" filtered));
  assert (Poly.equal (collect_non_version meta) (collect_non_version filtered));
  (* add_versions writes exact path-derived version where missing and never duplicates *)
  let expected_ver path =
    String.concat ~sep:"." (List.map path ~f:Lib_name.to_string) ^ "-1.0"
  in
  let with_versions =
    Meta.add_versions filtered ~get_version:(fun path -> Some (expected_ver path))
  in
  let rec check_versions rev_path (m : Meta.t) =
    let path =
      match m.name with
      | None -> List.rev rev_path
      | Some n -> List.rev (n :: rev_path)
    in
    let has_direct_rule =
      List.exists m.entries ~f:(function
        | Meta.Rule _ -> true
        | Comment _ | Package _ -> false)
    in
    let direct_versions =
      List.filter_map m.entries ~f:(function
        | Meta.Rule r when String.equal r.var "version" -> Some r.value
        | _ -> None)
    in
    if has_direct_rule
    then assert (List.equal String.equal direct_versions [ expected_ver path ])
    else assert (List.is_empty direct_versions);
    let next_rev =
      match m.name with
      | None -> rev_path
      | Some n -> n :: rev_path
    in
    List.iter m.entries ~f:(function
      | Meta.Package sub -> check_versions next_rev sub
      | Comment _ | Rule _ -> ())
  in
  check_versions [] with_versions;
  (* Running add_versions a second time does not duplicate version rules *)
  let twice =
    Meta.add_versions with_versions ~get_version:(fun _ -> Some "should-not-overwrite")
  in
  check_versions [] twice
;;
