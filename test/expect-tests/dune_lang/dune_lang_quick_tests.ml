open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module PL = Predicate_lang
module OSL = Dune_lang.Ordered_set_lang
module Dune_sexp = Stdune.Dune_sexp

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 3_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

(* === Predicate_lang === *)

module Pl_expr = struct
  type t =
    | PTrue
    | PFalse
    | PElt of string
    | PNot of t
    | PStandard
    | POr of t list
    | PAnd of t list
    | PDiff of t * t
  [@@deriving sexp_of]

  let universe = [ "e0"; "e1"; "e2"; "not"; "or"; "and"; ":standard"; "\\" ]
  let gen_elt = Gen.of_list universe

  let rec gen depth =
    if depth = 0
    then
      Gen.weighted_union
        [ 1.0, Gen.return PTrue
        ; 1.0, Gen.return PFalse
        ; 3.0, Gen.map gen_elt ~f:(fun s -> PElt s)
        ; 1.0, Gen.return PStandard
        ]
    else
      Gen.weighted_union
        [ 2.0, Gen.map gen_elt ~f:(fun s -> PElt s)
        ; 1.0, Gen.return PStandard
        ; 2.0, Gen.map (gen (depth - 1)) ~f:(fun x -> PNot x)
        ; ( 2.0
          , let* n = Gen.int_uniform_inclusive 0 3 in
            Gen.list_with_length ~length:n (gen (depth - 1))
            |> Gen.map ~f:(fun xs -> POr xs) )
        ; ( 2.0
          , let* n = Gen.int_uniform_inclusive 0 3 in
            Gen.list_with_length ~length:n (gen (depth - 1))
            |> Gen.map ~f:(fun xs -> PAnd xs) )
        ; ( 2.0
          , let* a = gen (depth - 1) in
            let+ b = gen (depth - 1) in
            PDiff (a, b) )
        ]
  ;;

  let rec shrink = function
    | PTrue | PFalse | PStandard -> Sequence.empty
    | PElt _ -> Sequence.singleton PFalse
    | PNot x ->
      Sequence.append
        (Sequence.singleton x)
        (Sequence.map (shrink x) ~f:(fun x' -> PNot x'))
    | PDiff (a, b) ->
      Sequence.concat
        (Sequence.of_list
           [ Sequence.of_list [ a; b ]
           ; Sequence.map (shrink a) ~f:(fun a' -> PDiff (a', b))
           ; Sequence.map (shrink b) ~f:(fun b' -> PDiff (a, b'))
           ])
    | POr xs ->
      Sequence.append
        (Sequence.of_list xs)
        (Shrink.shrink (quickcheck_shrinker_list (Shrink.create shrink)) xs
         |> Sequence.map ~f:(fun ys -> POr ys))
    | PAnd xs ->
      Sequence.append
        (Sequence.of_list xs)
        (Shrink.shrink (quickcheck_shrinker_list (Shrink.create shrink)) xs
         |> Sequence.map ~f:(fun ys -> PAnd ys))
  ;;

  let quickcheck_generator = gen 3
  let quickcheck_shrinker = Shrink.create shrink

  let rec to_pl = function
    | PTrue -> PL.true_
    | PFalse -> PL.false_
    | PElt s -> PL.element s
    | PNot x -> PL.not (to_pl x)
    | PStandard -> PL.standard
    | POr xs -> PL.or_ (List.map xs ~f:to_pl)
    | PAnd xs -> PL.and_ (List.map xs ~f:to_pl)
    | PDiff (a, b) -> PL.diff (to_pl a) (to_pl b)
  ;;

  let rec eval ~standard x = function
    | PTrue -> true
    | PFalse -> false
    | PElt s -> String.equal s x
    | PNot e -> not (eval ~standard x e)
    | PStandard -> List.mem standard x ~equal:String.equal
    | POr xs -> List.exists xs ~f:(eval ~standard x)
    | PAnd xs -> List.for_all xs ~f:(eval ~standard x)
    | PDiff (a, b) -> eval ~standard x a && not (eval ~standard x b)
  ;;

  (* Also encode using concrete `\` diff surface syntax *)
  let rec to_surface_sexp = function
    | PTrue -> Dune_sexp.List [ Dune_sexp.atom "and" ]
    | PFalse -> Dune_sexp.List [ Dune_sexp.atom "or" ]
    | PElt s -> Dune_sexp.Quoted_string s
    | PNot x -> Dune_sexp.List [ Dune_sexp.atom "not"; to_surface_sexp x ]
    | PStandard -> Dune_sexp.atom ":standard"
    | POr xs -> Dune_sexp.List (Dune_sexp.atom "or" :: List.map xs ~f:to_surface_sexp)
    | PAnd xs -> Dune_sexp.List (Dune_sexp.atom "and" :: List.map xs ~f:to_surface_sexp)
    | PDiff (a, b) ->
      Dune_sexp.List [ to_surface_sexp a; Dune_sexp.atom "\\"; to_surface_sexp b ]
  ;;
end

let%quick_test
    ("Predicate_lang boolean laws, compare, and encode/decode round trip"
     [@config quick_test_config])
  =
  fun (a : Pl_expr.t) (b : Pl_expr.t) (c : Pl_expr.t) ->
  let std_list = [ "e0"; "e2"; "not" ] in
  let std_pl = PL.of_list std_list in
  let pa = Pl_expr.to_pl a in
  let pb = Pl_expr.to_pl b in
  let pc = Pl_expr.to_pl c in
  let run p x = PL.test p ~standard:std_pl ~test:String.equal x in
  List.iter Pl_expr.universe ~f:(fun x ->
    let ea = Pl_expr.eval ~standard:std_list x a in
    let eb = Pl_expr.eval ~standard:std_list x b in
    assert (Bool.equal (run pa x) ea);
    assert (Bool.equal (run (PL.not (PL.not pa)) x) ea);
    assert (
      Bool.equal
        (run (PL.not (PL.and_ [ pa; pb ])) x)
        (run (PL.or_ [ PL.not pa; PL.not pb ]) x));
    assert (Bool.equal (run (PL.diff pa pb) x) (ea && not eb)));
  (* compare total order axioms *)
  let cmp x y = PL.compare Stdune.String.compare x y in
  assert (Stdune.Ordering.is_eq (cmp pa pa));
  let cmp_ab = cmp pa pb in
  assert (Stdune.Ordering.equal cmp_ab (Stdune.Ordering.reverse cmp pb pa));
  (match cmp_ab, cmp pb pc with
   | (Lt | Eq), (Lt | Eq) ->
     assert (
       match cmp_ab, cmp pb pc, cmp pa pc with
       | Eq, Eq, Eq -> true
       | _, _, Lt -> true
       | _ -> false)
   | _ -> ());
  (* encode -> parse -> decode preserves semantics, including reserved atoms *)
  let sexp = PL.encode (fun s -> Dune_sexp.Quoted_string s) pa in
  let printed = Dune_sexp.to_string sexp in
  let ast = Dune_sexp.Parser.parse_string ~fname:"<test>" ~mode:Single printed in
  let decoded =
    Dune_sexp.Decoder.parse (PL.decode Dune_sexp.Decoder.string) Stdune.Univ_map.empty ast
  in
  (* Surface syntax with `\` diff also decodes with identical semantics *)
  let surface_ast =
    Pl_expr.to_surface_sexp a
    |> Dune_sexp.to_string
    |> Dune_sexp.Parser.parse_string ~fname:"<surface>" ~mode:Single
  in
  let decoded_surface =
    Dune_sexp.Decoder.parse
      (PL.decode_one Dune_sexp.Decoder.string)
      Stdune.Univ_map.empty
      surface_ast
  in
  List.iter Pl_expr.universe ~f:(fun x ->
    assert (Bool.equal (run decoded x) (run pa x));
    assert (Bool.equal (run decoded_surface x) (run pa x)))
;;

module Pl_glob_case = struct
  type t =
    { include_list : string list
    ; exclude_list : string list
    ; probes : string list
    }
  [@@deriving sexp_of]

  let names = [ "a.ml"; "b.mli"; "foo.c"; ".hidden"; "dir/x.ml"; "bar" ]

  let quickcheck_generator =
    let* n1 = Gen.int_uniform_inclusive 0 4 in
    let* include_list = Gen.list_with_length ~length:n1 (Gen.of_list names) in
    let* n2 = Gen.int_uniform_inclusive 0 4 in
    let* exclude_list = Gen.list_with_length ~length:n2 (Gen.of_list names) in
    Gen.return { include_list; exclude_list; probes = names }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { include_list; exclude_list; probes } ->
      Sequence.append
        (Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) include_list
         |> Sequence.map ~f:(fun l -> { include_list = l; exclude_list; probes }))
        (Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) exclude_list
         |> Sequence.map ~f:(fun l -> { include_list; exclude_list = l; probes })))
  ;;
end

let%quick_test
    ("Predicate_lang.Glob encode/decode and diff semantics" [@config quick_test_config])
  =
  fun ({ include_list; exclude_list; probes } : Pl_glob_case.t) ->
  let inc = PL.Glob.of_string_list include_list in
  let exc = PL.Glob.of_string_set (Stdune.String.Set.of_list exclude_list) in
  let expr = PL.diff inc exc in
  let standard = PL.Glob.of_string_list [ "a.ml" ] in
  let printed = PL.Glob.encode expr |> Dune_sexp.to_string in
  let ast = Dune_sexp.Parser.parse_string ~fname:"<glob>" ~mode:Single printed in
  let decoded = Dune_sexp.Decoder.parse PL.Glob.decode Stdune.Univ_map.empty ast in
  List.iter probes ~f:(fun s ->
    let exp =
      List.mem include_list s ~equal:String.equal
      && not (List.mem exclude_list s ~equal:String.equal)
    in
    assert (Bool.equal (PL.Glob.test expr ~standard s) exp);
    assert (Bool.equal (PL.Glob.test decoded ~standard s) exp))
;;

(* === Ordered_set_lang === *)

module Osl_expr = struct
  type t =
    | Elt of string * bool
    | Std
    | Union of t list
    | Diff of t * t
  [@@deriving sexp_of]

  let gen_elt = Gen.of_list [ "a"; "b"; "c"; "d"; "e"; "-f"; ":standard"; ":foo"; "\\" ]

  let rec gen depth =
    let gen_leaf =
      Gen.weighted_union
        [ ( 4.0
          , let* s = gen_elt in
            let+ quoted = Gen.bool in
            (* Reserved atoms must be quoted to be literals *)
            let quoted =
              quoted
              || String.equal s "\\"
              || ((not (String.is_empty s)) && Char.equal s.[0] ':')
            in
            Elt (s, quoted) )
        ; 2.0, Gen.return Std
        ]
    in
    if depth = 0
    then gen_leaf
    else
      Gen.weighted_union
        [ 3.0, gen_leaf
        ; ( 3.0
          , let* n = Gen.int_uniform_inclusive 0 4 in
            Gen.list_with_length ~length:n (gen (depth - 1))
            |> Gen.map ~f:(fun xs -> Union xs) )
        ; ( 3.0
          , let* a = gen (depth - 1) in
            let+ b = gen (depth - 1) in
            Diff (a, b) )
        ]
  ;;

  let rec shrink = function
    | Elt _ | Std -> Sequence.empty
    | Union xs ->
      Sequence.append
        (Sequence.of_list xs)
        (Shrink.shrink (quickcheck_shrinker_list (Shrink.create shrink)) xs
         |> Sequence.map ~f:(fun ys -> Union ys))
    | Diff (a, b) ->
      Sequence.concat
        (Sequence.of_list
           [ Sequence.of_list [ a; b ]
           ; Sequence.map (shrink a) ~f:(fun a' -> Diff (a', b))
           ; Sequence.map (shrink b) ~f:(fun b' -> Diff (a, b'))
           ])
  ;;

  let quickcheck_generator = gen 3
  let quickcheck_shrinker = Shrink.create shrink

  let fix_list_head = function
    | Dune_sexp.Atom a :: rest ->
      let s = Dune_sexp.Atom.to_string a in
      if
        String.is_empty s
        || Char.equal s.[0] '-'
        || Char.equal s.[0] ':'
        || String.equal s "\\"
      then Dune_sexp.Atom a :: rest
      else Dune_sexp.Quoted_string s :: rest
    | xs -> xs
  ;;

  let rec to_sexp_tokens = function
    | Elt (s, true) -> [ Dune_sexp.Quoted_string s ]
    | Elt (s, false) -> [ Dune_sexp.atom s ]
    | Std -> [ Dune_sexp.atom ":standard" ]
    | Union xs ->
      [ Dune_sexp.List (fix_list_head (List.concat_map xs ~f:to_sexp_tokens)) ]
    | Diff (a, b) ->
      [ Dune_sexp.List
          (fix_list_head (to_sexp_tokens a @ [ Dune_sexp.atom "\\" ] @ to_sexp_tokens b))
      ]
  ;;

  let rec eval ~standard = function
    | Elt (s, _) -> [ s ]
    | Std -> standard
    | Union xs -> List.concat_map xs ~f:(eval ~standard)
    | Diff (a, b) ->
      let remove = eval ~standard b in
      List.filter (eval ~standard a) ~f:(fun x ->
        not (List.mem remove x ~equal:String.equal))
  ;;

  let rec has_std = function
    | Elt _ -> false
    | Std -> true
    | Union xs -> List.exists xs ~f:has_std
    | Diff (a, b) -> has_std a || has_std b
  ;;
end

let%quick_test
    ("Ordered_set_lang eval, Unordered_string, Unexpanded, and chained diff"
     [@config quick_test_config])
  =
  fun (expr : Osl_expr.t) ->
  let sexp = Dune_sexp.List (Osl_expr.fix_list_head (Osl_expr.to_sexp_tokens expr)) in
  let printed = Dune_sexp.to_string sexp in
  let ast = Dune_sexp.Parser.parse_string ~fname:"<test>" ~mode:Single printed in
  let osl = Dune_sexp.Decoder.parse OSL.decode Stdune.Univ_map.empty ast in
  let standard = [ "a"; "c"; "a"; "e" ] in
  let actual = OSL.eval osl ~parse:(fun ~loc:_ s -> s) ~eq:String.equal ~standard in
  let expected = Osl_expr.eval ~standard expr in
  assert (List.equal String.equal actual expected);
  assert (Bool.equal (OSL.has_standard osl) (Osl_expr.has_std expr));
  (* Unordered_string agrees with Set.of_list *)
  let unordered =
    OSL.Unordered_string.eval
      osl
      ~parse:(fun ~loc:_ s -> s)
      ~key:Fn.id
      ~standard:(Stdune.String.Set.of_list standard |> Stdune.String.Set.to_map ~f:Fn.id)
    |> Stdune.String.Map.keys
  in
  let exp_set = Set.of_list (module String) expected |> Set.to_list in
  assert (List.equal String.equal unordered exp_set);
  (* replace_standard_with_empty *)
  let no_std = OSL.replace_standard_with_empty osl in
  assert (not (OSL.has_standard no_std));
  let actual_no_std =
    OSL.eval no_std ~parse:(fun ~loc:_ s -> s) ~eq:String.equal ~standard
  in
  let expected_no_std = Osl_expr.eval ~standard:[] expr in
  assert (List.equal String.equal actual_no_std expected_no_std);
  (* Unexpanded decode -> encode -> decode round-trip, equal/hash, and fold_strings polarity *)
  let pform_env =
    Stdune.Univ_map.singleton
      Dune_lang.String_with_vars.decoding_env_key
      (Dune_lang.Pform.Env.initial ~stanza:(3, 0) ~extensions:[])
  in
  let unexp =
    Dune_sexp.Decoder.parse (Dune_sexp.Decoder.enter OSL.Unexpanded.decode) pform_env ast
  in
  assert (Bool.equal (OSL.Unexpanded.has_standard unexp) (Osl_expr.has_std expr));
  let unexp2 =
    Dune_sexp.List (OSL.Unexpanded.encode unexp)
    |> Dune_sexp.to_string
    |> Dune_sexp.Parser.parse_string ~fname:"<unexp>" ~mode:Single
    |> Dune_sexp.Decoder.parse (Dune_sexp.Decoder.enter OSL.Unexpanded.decode) pform_env
  in
  let unexp3 =
    Dune_sexp.List (OSL.Unexpanded.encode unexp2)
    |> Dune_sexp.to_string
    |> Dune_sexp.Parser.parse_string ~fname:"<unexp>" ~mode:Single
    |> Dune_sexp.Decoder.parse (Dune_sexp.Decoder.enter OSL.Unexpanded.decode) pform_env
  in
  assert (Bool.equal (OSL.Unexpanded.has_standard unexp2) (Osl_expr.has_std expr));
  assert (OSL.Unexpanded.equal unexp2 unexp3);
  assert (Int.equal (OSL.Unexpanded.hash unexp2) (OSL.Unexpanded.hash unexp3));
  let rec expected_strings polarity = function
    | Osl_expr.Elt (s, _) -> [ polarity, s ]
    | Std -> []
    | Union xs -> List.concat_map xs ~f:(expected_strings polarity)
    | Diff (a, b) ->
      let neg_pol =
        match polarity with
        | OSL.Unexpanded.Pos -> OSL.Unexpanded.Neg
        | Neg -> Pos
      in
      expected_strings polarity a @ expected_strings neg_pol b
  in
  let actual_strings =
    OSL.Unexpanded.fold_strings unexp ~init:[] ~f:(fun pol sw acc ->
      let s = Option.value_exn (Dune_lang.String_with_vars.text_only sw) in
      (pol, s) :: acc)
    |> List.rev
  in
  assert (
    List.equal
      (fun (p1, s1) (p2, s2) -> Poly.equal p1 p2 && String.equal s1 s2)
      actual_strings
      (expected_strings OSL.Unexpanded.Pos expr));
  (* Flat chained diff: `a b \ c e \ e` is right-associative `a b \ (c e \ e)` *)
  let flat_sexp =
    Dune_sexp.List
      [ Dune_sexp.atom ":standard"
      ; Dune_sexp.atom "b"
      ; Dune_sexp.atom "\\"
      ; Dune_sexp.atom "a"
      ; Dune_sexp.atom "e"
      ; Dune_sexp.atom "\\"
      ; Dune_sexp.atom "e"
      ]
  in
  let flat_osl =
    Dune_sexp.to_string flat_sexp
    |> Dune_sexp.Parser.parse_string ~fname:"<flat>" ~mode:Single
    |> Dune_sexp.Decoder.parse OSL.decode Stdune.Univ_map.empty
  in
  let flat_actual =
    OSL.eval flat_osl ~parse:(fun ~loc:_ s -> s) ~eq:String.equal ~standard
  in
  let flat_expected =
    List.filter (standard @ [ "b" ]) ~f:(fun x -> not (String.equal x "a"))
  in
  assert (List.equal String.equal flat_actual flat_expected)
;;
