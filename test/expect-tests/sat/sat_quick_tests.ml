open Base
open Base_quickcheck.Export
module Gen = Base_quickcheck.Generator
module Shrink = Base_quickcheck.Shrinker

module S = Sat.Make (struct
    type t = int

    let pp i = Stdune.Pp.text (Int.to_string i)
  end)

let ( let* ) g f = Gen.bind g ~f
let ( let+ ) g f = Gen.map g ~f

let quick_test_config =
  { Base_quickcheck.Test.default_config with
    test_count = 3_000
  ; sizes = Sequence.cycle_list_exn (List.init 16 ~f:Fn.id)
  }
;;

module Literal = struct
  type t =
    { var : int
    ; positive : bool
    }
  [@@deriving sexp_of]
end

module Constraint = struct
  type t =
    | At_least_one of Literal.t list
    | Implies of Literal.t * Literal.t list
    | At_most_one of Literal.t list
    | At_most of int * Literal.t list
  [@@deriving sexp_of]
end

module Problem = struct
  type t =
    { n_vars : int
    ; constraints : Constraint.t list
    ; step_choices : int list
    }
  [@@deriving sexp_of]

  let gen_lit n_vars =
    let* var = Gen.int_uniform_inclusive 0 (n_vars - 1) in
    let+ positive = Gen.bool in
    { Literal.var; positive }
  ;;

  let dedup_lits lits =
    (* [at_most_one] and [at_most] reject duplicate literals. *)
    let seen = Hash_set.create (module Int) in
    List.filter lits ~f:(fun { Literal.var; positive } ->
      let key = (var * 2) + if positive then 1 else 0 in
      if Hash_set.mem seen key
      then false
      else (
        Hash_set.add seen key;
        true))
  ;;

  let gen_constraint n_vars =
    if n_vars = 0
    then Gen.return (Constraint.At_least_one [])
    else
      Gen.weighted_union
        [ ( 5.0
          , let* len =
              Gen.weighted_union [ 1.0, Gen.return 0; 6.0, Gen.int_uniform_inclusive 1 4 ]
            in
            let+ lits = Gen.list_with_length ~length:len (gen_lit n_vars) in
            Constraint.At_least_one lits )
        ; ( 3.0
          , let* lhs = gen_lit n_vars in
            let* len = Gen.int_uniform_inclusive 0 3 in
            let+ rhs = Gen.list_with_length ~length:len (gen_lit n_vars) in
            Constraint.Implies (lhs, rhs) )
        ; ( 2.0
          , let* len = Gen.int_uniform_inclusive 1 (Int.min 5 n_vars) in
            let+ lits = Gen.list_with_length ~length:len (gen_lit n_vars) in
            Constraint.At_most_one (dedup_lits lits) )
        ; ( 2.5
          , let* len = Gen.int_uniform_inclusive 1 (Int.min 5 n_vars) in
            let* lits = Gen.list_with_length ~length:len (gen_lit n_vars) in
            let lits = dedup_lits lits in
            let n_lits = List.length lits in
            let+ k = Gen.int_uniform_inclusive 0 (n_lits + 2) in
            Constraint.At_most (k, lits) )
        ]
  ;;

  let quickcheck_generator =
    let* n_vars =
      Gen.weighted_union [ 1.0, Gen.return 0; 9.0, Gen.int_uniform_inclusive 1 8 ]
    in
    let* n_constraints = Gen.int_uniform_inclusive 0 18 in
    let* constraints =
      Gen.list_with_length ~length:n_constraints (gen_constraint n_vars)
    in
    let+ step_choices = Gen.list_with_length ~length:16 (Gen.int_uniform_inclusive 0 2) in
    { n_vars; constraints; step_choices }
  ;;

  let quickcheck_shrinker =
    Shrink.create (fun { n_vars; constraints; step_choices } ->
      Shrink.shrink (quickcheck_shrinker_list Shrink.atomic) constraints
      |> Sequence.map ~f:(fun cs -> { n_vars; constraints = cs; step_choices }))
  ;;
end

let eval_lit_mask mask { Literal.var; positive } =
  let bit = (mask lsr var) land 1 = 1 in
  if positive then bit else not bit
;;

let eval_constraint_mask mask = function
  | Constraint.At_least_one lits -> List.exists lits ~f:(eval_lit_mask mask)
  | Implies (lhs, rhs) ->
    (not (eval_lit_mask mask lhs)) || List.exists rhs ~f:(eval_lit_mask mask)
  | At_most_one lits -> List.count lits ~f:(eval_lit_mask mask) <= 1
  | At_most (k, lits) -> List.count lits ~f:(eval_lit_mask mask) <= k
;;

let brute_force_sat { Problem.n_vars; constraints; step_choices = _ } =
  let limit = 1 lsl n_vars in
  let rec loop mask =
    mask < limit
    && (List.for_all constraints ~f:(eval_constraint_mask mask) || loop (mask + 1))
  in
  loop 0
;;

let build_sat { Problem.n_vars; constraints; step_choices = _ } =
  let sat = S.create () in
  let vars = Array.init n_vars ~f:(fun i -> S.add_variable sat i) in
  let lit_of { Literal.var; positive } =
    let l = vars.(var) in
    if positive then l else S.neg l
  in
  let amos = ref [] in
  List.iter constraints ~f:(function
    | Constraint.At_least_one lits -> S.at_least_one sat (List.map lits ~f:lit_of)
    | Implies (lhs, rhs) -> S.implies sat (lit_of lhs) (List.map rhs ~f:lit_of)
    | At_most_one lits ->
      let sl = List.map lits ~f:lit_of in
      let amo = S.at_most_one sat sl in
      amos := (amo, sl) :: !amos
    | At_most (k, lits) -> ignore (S.at_most sat k (List.map lits ~f:lit_of)));
  sat, vars, !amos
;;

let check_model { Problem.n_vars; constraints; step_choices = _ } vars amos =
  let mask = ref 0 in
  for i = 0 to n_vars - 1 do
    match S.lit_value vars.(i) with
    | True -> mask := !mask lor (1 lsl i)
    | False -> ()
    | Undecided -> assert false
  done;
  assert (List.for_all constraints ~f:(eval_constraint_mask !mask));
  List.iter amos ~f:(fun (amo, lits) ->
    let trues =
      List.filter lits ~f:(fun l ->
        match S.lit_value l with
        | True -> true
        | False | Undecided -> false)
    in
    match S.get_selected amo, trues with
    | None, [] -> ()
    | Some sel, [ only ] ->
      assert (Int.equal (S.get_user_data_for_lit sel) (S.get_user_data_for_lit only));
      assert (
        match S.lit_value sel with
        | True -> true
        | False | Undecided -> false)
    | _ -> assert false)
;;

let%quick_test
    ("Sat.run_solver is sound and complete vs brute force" [@config quick_test_config])
  =
  fun (problem : Problem.t) ->
  let expected = brute_force_sat problem in
  (* Default decider *)
  let sat1, vars1, amos1 = build_sat problem in
  let res1 = S.run_solver sat1 (fun () -> None) in
  assert (Bool.equal res1 expected);
  if res1 then check_model problem vars1 amos1;
  (* Custom decider using get_best_undecided + positive bias *)
  let sat2, vars2, amos2 = build_sat problem in
  let decider () =
    match List.find_map amos2 ~f:(fun (amo, _) -> S.get_best_undecided amo) with
    | Some _ as choice -> choice
    | None ->
      Array.find vars2 ~f:(fun v ->
        match S.lit_value v with
        | Undecided -> true
        | True | False -> false)
  in
  let res2 = S.run_solver sat2 decider in
  assert (Bool.equal res2 expected);
  if res2 then check_model problem vars2 amos2
;;

let%quick_test
    ("Sat step/choose loop exercises True/False/Any_false and backtrack levels"
     [@config quick_test_config])
  =
  fun (problem : Problem.t) ->
  let expected = brute_force_sat problem in
  let sat, vars, amos = build_sat problem in
  let choices = ref problem.step_choices in
  let next_mode () =
    match !choices with
    | [] -> 0
    | c :: rest ->
      choices := rest;
      c
  in
  let rec loop level =
    match S.step sat with
    | `Sat -> true
    | `Unsat -> false
    | `Backtrack nb_levels ->
      assert (nb_levels >= 1 && nb_levels <= level);
      loop (level - nb_levels)
    | `Decide ->
      let undecided =
        Array.find vars ~f:(fun v ->
          match S.lit_value v with
          | Undecided -> true
          | True | False -> false)
      in
      (match undecided, next_mode () with
       | Some v, 0 -> S.choose sat (`True v)
       | Some v, 1 -> S.choose sat (`True (S.neg v))
       | _ -> S.choose sat `Any_false);
      loop (level + 1)
  in
  let actual = loop 0 in
  assert (Bool.equal actual expected);
  if actual then check_model problem vars amos
;;
