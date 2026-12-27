open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker
module OpamFormula = Dune_pkg.OpamFormula
module OpamFilter = Dune_pkg.OpamFilter
module OpamPackage = Dune_pkg.OpamPackage
module Url = Dune_lang.Url

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 2_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

(* === OpamVersionCompare === *)

module Version_triple = struct
  type t = string * string * string [@@deriving sexp_of]

  let gen_ver =
    let gen_part =
      Gen.of_list
        [ "0"
        ; "00"
        ; "1"
        ; "2"
        ; "10"
        ; "a"
        ; "b"
        ; "A"
        ; "~"
        ; "~alpha"
        ; "."
        ; "+"
        ; "-"
        ; ":"
        ; "_"
        ]
    in
    let* n = Gen.int_uniform_inclusive 0 6 in
    Gen.list_with_length ~length:n gen_part |> Gen.map ~f:(String.concat ~sep:"")
  ;;

  let quickcheck_generator =
    let* a = gen_ver in
    let* b = gen_ver in
    let+ c = gen_ver in
    a, b, c
  ;;

  let quickcheck_shrinker = [%quickcheck.shrinker: string * string * string]
end

let%quick_test
    ("OpamVersionCompare.compare is a strict weak ordering obeying Debian/opam version \
      laws"
     [@config quick_test_config])
  =
  fun ((a, b, c) : Version_triple.t) ->
  let cmp = Dune_lang.OpamVersionCompare.compare in
  assert (Int.equal (cmp a a) 0);
  let ab = cmp a b in
  let ba = cmp b a in
  assert (Int.equal ab (-ba));
  let bc = cmp b c in
  let ac = cmp a c in
  if ab <= 0 && bc <= 0 then assert (ac <= 0);
  if ab < 0 && bc <= 0 then assert (ac < 0);
  if ab <= 0 && bc < 0 then assert (ac < 0);
  (* Semantic laws: tilde sorts before empty suffix, non-tilde sorts after *)
  assert (cmp (a ^ "~") a < 0);
  assert (cmp (a ^ "~z") a < 0);
  assert (cmp a (a ^ "a") < 0);
  (* Leading zeros on pure digits are equivalent *)
  let digits = String.filter a ~f:Char.is_digit in
  if not (String.is_empty digits) then assert (Int.equal (cmp ("0" ^ digits) digits) 0)
;;

(* === OpamFormula === *)

module Formula_case = struct
  type atom = int [@@deriving sexp_of]

  type f =
    | Empty
    | Atom of atom
    | Block of f
    | And of f * f
    | Or of f * f
  [@@deriving sexp_of]

  type t =
    { formula : f
    ; valuation : bool list
    }
  [@@deriving sexp_of]

  let rec gen_nonempty depth =
    if depth = 0
    then Gen.map (Gen.int_uniform_inclusive 0 4) ~f:(fun i -> Atom i)
    else
      Gen.weighted_union
        [ 3.0, Gen.map (Gen.int_uniform_inclusive 0 4) ~f:(fun i -> Atom i)
        ; 1.0, Gen.map (gen_nonempty (depth - 1)) ~f:(fun x -> Block x)
        ; ( 3.0
          , let* l = gen_nonempty (depth - 1) in
            let+ r = gen_nonempty (depth - 1) in
            And (l, r) )
        ; ( 3.0
          , let* l = gen_nonempty (depth - 1) in
            let+ r = gen_nonempty (depth - 1) in
            Or (l, r) )
        ]
  ;;

  let gen_f depth = Gen.weighted_union [ 1.0, Gen.return Empty; 9.0, gen_nonempty depth ]

  let rec shrink_nonempty = function
    | Empty | Atom _ -> Sequence.empty
    | Block x ->
      Sequence.append
        (Sequence.singleton x)
        (Sequence.map (shrink_nonempty x) ~f:(fun y -> Block y))
    | And (a, b) ->
      Sequence.concat
        (Sequence.of_list
           [ Sequence.of_list [ a; b ]
           ; Sequence.map (shrink_nonempty a) ~f:(fun a' -> And (a', b))
           ; Sequence.map (shrink_nonempty b) ~f:(fun b' -> And (a, b'))
           ])
    | Or (a, b) ->
      Sequence.concat
        (Sequence.of_list
           [ Sequence.of_list [ a; b ]
           ; Sequence.map (shrink_nonempty a) ~f:(fun a' -> Or (a', b))
           ; Sequence.map (shrink_nonempty b) ~f:(fun b' -> Or (a, b'))
           ])
  ;;

  let shrink_f = function
    | Empty -> Sequence.empty
    | f -> Sequence.append (Sequence.singleton Empty) (shrink_nonempty f)
  ;;

  let quickcheck_generator =
    let* formula = gen_f 3 in
    let+ valuation = Gen.list_with_length ~length:5 Gen.bool in
    { formula; valuation }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { formula; valuation } ->
      shrink_f formula |> Sequence.map ~f:(fun f -> { formula = f; valuation }))
  ;;
end

let rec to_opam_formula = function
  | Formula_case.Empty -> OpamFormula.Empty
  | Atom i -> OpamFormula.Atom i
  | Block f -> Block (to_opam_formula f)
  | And (a, b) -> And (to_opam_formula a, to_opam_formula b)
  | Or (a, b) -> Or (to_opam_formula a, to_opam_formula b)
;;

let rec eval_formula env = function
  | OpamFormula.Empty -> true
  | Atom a -> env a
  | Block f -> eval_formula env f
  | And (a, b) -> eval_formula env a && eval_formula env b
  | Or (a, b) -> eval_formula env a || eval_formula env b
;;

let%quick_test
    ("OpamFormula neg, partial_eval, to_cnf, to_dnf, and check_version_formula preserve \
      semantics"
     [@config quick_test_config])
  =
  fun ({ formula; valuation } : Formula_case.t) ->
  let env i = List.nth_exn valuation i in
  let f = to_opam_formula formula in
  let v = eval_formula env f in
  (* neg flips truth value on formulas with no Empty subtrees *)
  let rec has_empty = function
    | OpamFormula.Empty -> true
    | Atom _ -> false
    | Block x -> has_empty x
    | And (a, b) | Or (a, b) -> has_empty a || has_empty b
  in
  if not (has_empty f)
  then (
    let nf = OpamFormula.neg (fun i -> i) f in
    assert (Bool.equal (eval_formula (fun i -> not (env i)) nf) (not v)));
  (* partial_eval fixing even variables agrees with full eval *)
  let pe =
    OpamFormula.partial_eval
      (fun i ->
         if i % 2 = 0
         then if env i then `True else `False
         else `Formula (OpamFormula.Atom i))
      f
  in
  let pe_val =
    match pe with
    | `True -> true
    | `False -> false
    | `Formula f' -> eval_formula env f'
  in
  assert (Bool.equal pe_val v);
  (* to_cnf and to_dnf agree with eval on formulas without Empty *)
  if not (has_empty f)
  then (
    let pkg_names = Array.of_list [ "p0"; "p1"; "p2"; "p3"; "p4" ] in
    let pkg_of i = Dune_lang.Package_name.of_string pkg_names.(i) in
    let eval_pkg (p, _) =
      let s = Dune_lang.Package_name.to_string p in
      let idx = Int.of_string (String.drop_prefix s 1) in
      env idx
    in
    let pkg_f : OpamFormula.t =
      OpamFormula.map (fun i -> OpamFormula.Atom (pkg_of i, OpamFormula.Empty)) f
    in
    let cnf = OpamFormula.to_cnf pkg_f in
    let cnf_val = List.for_all cnf ~f:(List.exists ~f:eval_pkg) in
    assert (Bool.equal cnf_val v);
    let dnf = OpamFormula.to_dnf pkg_f in
    let dnf_val = List.exists dnf ~f:(List.for_all ~f:eval_pkg) in
    assert (Bool.equal dnf_val v));
  (* check_version_formula agrees with direct relop evaluation *)
  let relops = [| Dune_lang.Relop.Eq; Neq; Gte; Gt; Lte |] in
  let versions =
    Array.map [| "1.0~a"; "1.0"; "1.2"; "1.10"; "2.0" |] ~f:OpamPackage.Version.of_string
  in
  let vf = OpamFormula.map (fun i -> OpamFormula.Atom (relops.(i), versions.(i))) f in
  Array.iter versions ~f:(fun probe ->
    let actual = OpamFormula.check_version_formula vf probe in
    let expected =
      eval_formula
        (fun i ->
           let c = OpamPackage.Version.compare probe versions.(i) in
           Dune_lang.Relop.eval relops.(i) (Stdune.Ordering.of_int c))
        f
    in
    assert (Bool.equal actual expected))
;;

(* === OpamFilter === *)

module Filter_case = struct
  type t =
    { filter : OpamFilter.t
    ; env_map : (string * string option * OpamFilter.variable_contents) list
    ; template_chunks : string list
    }

  let sexp_of_t { filter; template_chunks; _ } =
    Sexp.List
      [ Sexp.Atom (OpamFilter.to_string filter)
      ; String.sexp_of_t (String.concat ~sep:"" template_chunks)
      ]
  ;;

  let var_specs = [ "a", None; "b", None; "c", None; "v", Some "pkg1"; "v", Some "pkg2" ]

  let gen_var =
    let+ name, pkg = Gen.of_list var_specs in
    let pkgs =
      match pkg with
      | None -> []
      | Some p -> [ Some (Dune_lang.Package_name.of_string p) ]
    in
    OpamFilter.FIdent (pkgs, Dune_lang.Package_variable_name.of_string name, None)
  ;;

  let rec gen_filter depth =
    let gen_leaf =
      Gen.weighted_union
        [ 2.0, Gen.map Gen.bool ~f:(fun b -> OpamFilter.FBool b)
        ; ( 2.0
          , Gen.map
              (Gen.of_list [ "1.0"; "2.0"; "true"; "false"; "" ])
              ~f:(fun s -> OpamFilter.FString s) )
        ; 3.0, gen_var
        ]
    in
    if depth = 0
    then gen_leaf
    else
      Gen.weighted_union
        [ 2.0, gen_leaf
        ; 2.0, Gen.map (gen_filter (depth - 1)) ~f:(fun x -> OpamFilter.FNot x)
        ; ( 3.0
          , let* a = gen_filter (depth - 1) in
            let+ b = gen_filter (depth - 1) in
            OpamFilter.FAnd (a, b) )
        ; ( 3.0
          , let* a = gen_filter (depth - 1) in
            let+ b = gen_filter (depth - 1) in
            OpamFilter.FOr (a, b) )
        ; ( 2.0
          , let* a = gen_leaf in
            let* op = Gen.of_list [ Dune_lang.Relop.Eq; Neq; Gte; Gt; Lte; Lt ] in
            let+ b = gen_leaf in
            OpamFilter.FOp (a, op, b) )
        ]
  ;;

  let gen_val =
    Gen.weighted_union
      [ 2.0, Gen.map Gen.bool ~f:(fun b -> OpamFilter.B b)
      ; ( 2.0
        , Gen.map
            (Gen.of_list [ "1.0"; "2.0"; "true"; "false"; "" ])
            ~f:(fun s -> OpamFilter.S s) )
      ; ( 1.0
        , Gen.of_list [ []; [ "x" ]; [ "x"; "y" ] ]
          |> Gen.map ~f:(fun l -> OpamFilter.L l) )
      ]
  ;;

  let gen_template_chunks =
    let chunk =
      Gen.of_list
        [ "hello "
        ; "%%"
        ; "%{a}%"
        ; "%{b}%"
        ; "%{c}%"
        ; "%{pkg1:v}%"
        ; "%{pkg2:v}%"
        ; "%{flag?yes:no}%"
        ; "/"
        ]
    in
    let* n = Gen.int_uniform_inclusive 0 6 in
    Gen.list_with_length ~length:n chunk
  ;;

  let quickcheck_generator =
    let* filter = gen_filter 3 in
    let* env_map =
      Gen.all
        (List.map var_specs ~f:(fun (v, pkg) ->
           let+ opt = Gen.option gen_val in
           Option.map opt ~f:(fun x -> v, pkg, x)))
      |> Gen.map ~f:List.filter_opt
    in
    let* flag_opt = Gen.option (Gen.map Gen.bool ~f:(fun b -> OpamFilter.B b)) in
    let env_map =
      match flag_opt with
      | None -> env_map
      | Some v -> ("flag", None, v) :: env_map
    in
    let+ template_chunks = gen_template_chunks in
    { filter; env_map; template_chunks }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { filter; env_map; template_chunks } ->
      Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) template_chunks
      |> Sequence.map ~f:(fun cs -> { filter; env_map; template_chunks = cs }))
  ;;
end

let%quick_test
    ("OpamFilter.partial_eval and expand_string ~partial:true agree with full evaluation"
     [@config quick_test_config])
  =
  fun ({ filter; env_map; template_chunks } : Filter_case.t) ->
  let template = String.concat ~sep:"" template_chunks in
  let lookup ~only_subset (v : OpamFilter.Full_variable.t) =
    let name = Dune_lang.Package_variable_name.to_string v.variable in
    let pkg =
      match v.scope with
      | Global | Self -> None
      | Package p -> Some (Dune_lang.Package_name.to_string p)
    in
    if
      only_subset
      && not (String.equal name "a" || Option.equal String.equal pkg (Some "pkg1"))
    then None
    else
      List.find_map env_map ~f:(fun (n, p, value) ->
        if String.equal n name && Option.equal String.equal p pkg
        then Some value
        else None)
  in
  let full_env = lookup ~only_subset:false in
  let partial_env = lookup ~only_subset:true in
  let direct_true = OpamFilter.eval_to_bool ~default:true full_env filter in
  let direct_false = OpamFilter.eval_to_bool ~default:false full_env filter in
  let simplified = OpamFilter.partial_eval partial_env filter in
  let after_true = OpamFilter.eval_to_bool ~default:true full_env simplified in
  let after_false = OpamFilter.eval_to_bool ~default:false full_env simplified in
  assert (Bool.equal direct_true after_true);
  assert (Bool.equal direct_false after_false);
  (* Two-stage expand_string (~partial:true then ~partial:false) matches direct expand_string *)
  let direct_str = OpamFilter.expand_string ~default:(fun _ -> "") full_env template in
  let partial_str = OpamFilter.expand_string ~partial:true partial_env template in
  let two_stage = OpamFilter.expand_string ~default:(fun _ -> "") full_env partial_str in
  assert (String.equal direct_str two_stage)
;;

(* === Dune_lang.Url === *)

module Url_case = struct
  type t = Url.t

  let sexp_of_t u = Sexp.Atom (Url.to_string u)

  let quickcheck_generator =
    let* backend = Gen.of_list [ `http; `git; `hg; `darcs; `rsync ] in
    let* transport =
      match backend with
      | `http -> Gen.of_list [ "http"; "https" ]
      | `git -> Gen.of_list [ "git"; "https"; "http"; "ssh"; "file" ]
      | `hg -> Gen.of_list [ "https"; "ssh" ]
      | `darcs -> Gen.of_list [ "https"; "ssh" ]
      | `rsync -> Gen.of_list [ "file"; "rsync"; "ssh" ]
    in
    let* path =
      Gen.of_list
        [ "github.com/ocaml/dune.git"
        ; "example.com/a/b.tar.gz"
        ; "/tmp/repo"
        ; "host.example.com/path/to/pkg"
        ; "user@host.example.com/repo.git"
        ]
    in
    let+ hash = Gen.option (Gen.of_list [ "main"; "v1.0.0"; "deadbeef"; "a/b" ]) in
    { Url.transport; path; hash; backend }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun u ->
      match u.Url.hash with
      | Some _ -> Sequence.singleton { u with hash = None }
      | None -> Sequence.empty)
  ;;
end

let%quick_test
    ("Dune_lang.Url to_string, of_string, base_url, basename, and handle_suffix"
     [@config quick_test_config])
  =
  fun (u : Url_case.t) ->
  let s = Url.to_string u in
  let u' = Url.of_string s in
  assert (Url.equal u u');
  assert (Int.equal (Url.hash u) (Url.hash u'));
  let base = Url.base_url u in
  let base_u = Url.of_string base in
  assert (Option.is_none base_u.hash);
  assert (String.equal base_u.path u.path);
  let bn = Url.basename u in
  assert (not (String.contains bn '/'));
  (* handle_suffix:true infers `git for .git URLs without explicit backend prefix *)
  let git_url = Url.parse ~handle_suffix:true "https://example.com/org/repo.git#main" in
  assert (Poly.equal git_url.backend `git);
  assert (Option.equal String.equal git_url.hash (Some "main"))
;;
