open Stdune
open Memo.O
module Caml_lazy = Lazy
open Dune_tests_common
open Test_helpers.Make ()

(* CR-someday amokhov: We should split this humongous test file into smaller pieces. *)

let run_and_log_errors m =
  match Scheduler.run (Fiber.collect_errors (fun () -> Memo.run m)) with
  | Ok res -> res
  | Error exns ->
    List.iter exns ~f:(fun exn ->
      Format.printf "Error: %a@." Pp.to_fmt (Dyn.pp (Exn_with_backtrace.to_dyn exn)))
;;

(* the trivial dependencies are simply the identity function *)
let compdep x = Memo.return (x ^ x)

(* our two dependencies are called some and another *)
let mcompdep1 = string_fn_create "some" compdep
let mcompdep2 = string_fn_create "another" compdep

(* compute the dependencies once so they are present in the global hash table *)
let () =
  ignore (run_memo mcompdep1 "a" : string);
  ignore (run_memo mcompdep2 "a" : string)
;;

(* define a counter so we can track how often our computation has been run *)
let counter = ref 0

(* our computation increases the counter, adds the two dependencies, "some" and
   "another" and works by multiplying the input by two *)
let comp x =
  let+ a = Memo.return x >>= Memo.exec mcompdep1 >>= Memo.exec mcompdep2 in
  counter := !counter + 1;
  String.sub a ~pos:0 ~len:(String.length a |> min 3)
;;

let mcomp = string_fn_create "test" comp

(* running it the first time should increase the counter, running it again
   should not, but should still return the same result *)
let%expect_test _ =
  Format.printf "%d@." !counter;
  print_endline (run_memo mcomp "a");
  Format.printf "%d@." !counter;
  print_endline (run_memo mcomp "a");
  Format.printf "%d@." !counter;
  [%expect
    {|
    0
    aaa
    1
    aaa
    1
  |}]
;;

let print_deps memo input =
  let open Dyn in
  Memo.For_tests.get_deps memo input |> option (list (pair string Fun.id)) |> print_dyn
;;

let%expect_test _ =
  print_deps mcomp "a";
  [%expect
    {|
    Some [ ("some", "a"); ("another", "aa") ]
  |}]
;;

let%expect_test _ =
  (* running it on a new input should cause it to recompute the first time it is
     run *)
  print_endline (run_memo mcomp "hello");
  Format.printf "%d@." !counter;
  print_endline (run_memo mcomp "hello");
  Format.printf "%d@." !counter;
  [%expect
    {|
    hel
    2
    hel
    2
  |}]
;;

let%expect_test _ =
  (* updating the first dependency should require recomputation of mcomp 7 *)
  print_endline (run_memo mcompdep1 "testtest");
  print_endline (run_memo mcomp "hello");
  Format.printf "%d@." !counter;
  print_endline (run_memo mcomp "hello");
  Format.printf "%d@." !counter;
  [%expect
    {|
    testtesttesttest
    hel
    2
    hel
    2
  |}]
;;

let stack = ref []

let dump_stack v =
  let* s = Memo.get_call_stack () in
  stack := s;
  Memo.return v
;;

let mcompcycle =
  let mcompcycle = Fdecl.create Dyn.opaque in
  let compcycle x =
    let* x = Memo.return x >>= dump_stack in
    counter := !counter + 1;
    if !counter < 20
    then (x + 1) mod 3 |> Memo.exec (Fdecl.get mcompcycle)
    else failwith "cycle"
  in
  let fn = int_fn_create "cycle" compcycle ~cutoff:Int.equal in
  Fdecl.set mcompcycle fn;
  fn
;;

let%expect_test _ =
  counter := 0;
  try ignore (run_memo mcompcycle 5 : int) with
  | Memo.Cycle_error.E err ->
    let cycle =
      Memo.Cycle_error.get err
      |> List.filter_map
           ~f:(Memo.Stack_frame.as_instance_of ~of_:(Memo.Table.spec mcompcycle))
    in
    print (Pp.enumerate cycle ~f:(Pp.textf "%d"));
    print (Pp.textf "%d" !counter);
    !stack
    |> List.map ~f:(fun st ->
      let open Dyn in
      pair string Fun.id (Memo.Stack_frame.name st, Memo.Stack_frame.input st))
    |> Dyn.list Fun.id
    |> print_dyn;
    [%expect
      {|
      - 2
      - 1
      - 0
      4
      [ ("cycle", 2); ("cycle", 1); ("cycle", 0); ("cycle", 5) ]
    |}]
;;

let mfib =
  let mfib = Fdecl.create Dyn.opaque in
  let compfib x =
    let mfib = Memo.exec (Fdecl.get mfib) in
    counter := !counter + 1;
    if x <= 1
    then Memo.return x
    else
      let* r1 = mfib (x - 1) in
      let+ r2 = mfib (x - 2) in
      r1 + r2
  in
  let fn = int_fn_create "fib" compfib ~cutoff:Int.equal in
  Fdecl.set mfib fn;
  fn
;;

let%expect_test _ =
  Memo.Metrics.reset ();
  counter := 0;
  Format.printf "%d@." (run_memo mfib 2000);
  Format.printf "%d@." !counter;
  Format.printf "%d@." (run_memo mfib 1800);
  Format.printf "%d@." !counter;
  [%expect
    {|
    2406280077793834213
    2001
    3080005411477819488
    2001
  |}];
  print_metrics ();
  [%expect
    {|
      Memo graph: 0/0/0 nodes/edges/blocked (restore), 2001/3998/0 nodes/edges/blocked (compute)
      Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

let make_f name = Memo.create name ~cutoff:String.equal

let id =
  let f = make_f "id" ~input:(module String) Memo.return in
  Memo.exec f
;;

module Test_lazy (Lazy : sig
    type 'a t

    val create : (unit -> 'a Memo.t) -> 'a t
    val force : 'a t -> 'a Memo.t
  end) =
struct
  let lazy_memo =
    let f =
      Memo.create
        "lazy_memo"
        ~input:(module String)
        (fun s -> Memo.return (Lazy.create (fun () -> id ("lazy: " ^ s))))
    in
    Memo.exec f
  ;;

  let f1_def, f1 =
    let f =
      make_f
        "f1"
        ~input:(module String)
        (fun s ->
           let+ s = lazy_memo s >>= Lazy.force in
           "f1: " ^ s)
    in
    f, Memo.exec f
  ;;

  let f2_def, f2 =
    let f =
      make_f
        "f2"
        ~input:(module String)
        (fun s ->
           let+ s = lazy_memo s >>= Lazy.force in
           "f2: " ^ s)
    in
    f, Memo.exec f
  ;;

  let run () =
    run
      (let* x = f1 "foo" in
       let* y = f2 "foo" in
       Memo.return (x, y))
  ;;

  let deps () =
    let open Dyn in
    let conv = option (list (pair string Fun.id)) in
    pair
      conv
      conv
      (Memo.For_tests.get_deps f1_def "foo", Memo.For_tests.get_deps f2_def "foo")
  ;;
end

module Builtin_lazy = Test_lazy (struct
    type 'a t = 'a Memo.t Stdlib.Lazy.t

    let create = Stdlib.Lazy.from_fun
    let force = Stdlib.Lazy.force
  end)

let%expect_test _ =
  Builtin_lazy.run () |> Dyn.(pair string string) |> print_dyn;
  [%expect
    {|
    ("f1: lazy: foo", "f2: lazy: foo")
  |}]
;;

let%expect_test _ =
  (* This test used to demonstrate a bug due to a bad interaction between [lazy]
     and synchronous memoized functions. The dependency on [lazy] was only
     registered by one of the dependents below, which meant we couldn't safely
     use [lazy] together with [Memo].

     Now that [Memo] doesn't support memoization of synchronous functions
     anymore, we can freely mix [lazy] and [Memo]. *)
  Builtin_lazy.deps () |> print_dyn;
  [%expect
    {|
      (Some [ ("lazy_memo", "foo"); ("id", "lazy: foo") ],
       Some [ ("lazy_memo", "foo"); ("id", "lazy: foo") ])
    |}]
;;

module Memo_lazy = Test_lazy (struct
    include Memo.Lazy

    (* Here we hide the optional argument [cutoff] of [Memo.Lazy.create]. *)
    let create f = create ~name:"test-lazy" f
  end)

let%expect_test _ =
  Memo_lazy.run () |> Dyn.(pair string string) |> print_dyn;
  [%expect
    {|
    ("f1: lazy: foo", "f2: lazy: foo")
  |}]
;;

let%expect_test _ =
  Memo_lazy.deps () |> print_dyn;
  [%expect
    {|
    (Some [ ("lazy_memo", "foo"); ("test-lazy", ()) ],
     Some [ ("lazy_memo", "foo"); ("test-lazy", ()) ])
  |}]
;;

(* Tests for depending on the current run *)

let depends_on_run =
  Memo.create
    "foobar"
    ~input:(module Unit)
    ~cutoff:Unit.equal
    (fun () ->
       let+ (_ : Memo.Run.t) = Memo.current_run () in
       print_endline "running foobar")
;;

let%expect_test _ =
  run (Memo.exec depends_on_run ());
  run (Memo.exec depends_on_run ());
  print_endline "resetting memo";
  Memo.reset Memo.Invalidation.empty;
  run (Memo.exec depends_on_run ());
  [%expect
    {|
    running foobar
    resetting memo
    running foobar |}]
;;

(* Tests for Memo.Node *)

let%expect_test _ =
  let f x = Memo.return ("*" ^ x) in
  let memo = Memo.create "for-cell" ~input:(module String) ~cutoff:String.equal f in
  let cell = Memo.node memo "foobar" in
  print_endline (run (Memo.Node.read cell));
  print_endline (run (Memo.Node.read cell));
  [%expect
    {|
    *foobar
    *foobar |}]
;;

let%expect_test "fib linked list" =
  Memo.Metrics.reset ();
  let module Element = struct
    type t =
      { prev_cell : (int, t) Memo.Node.t
      ; value : int
      ; next_cell : (int, t) Memo.Node.t
      }
  end
  in
  let force cell : Element.t Memo.t = Memo.Node.read cell in
  let memo_fdecl = Fdecl.create Dyn.opaque in
  let compute_element x =
    let memo = Fdecl.get memo_fdecl in
    printf "computing %d\n" x;
    let prev_cell = Memo.node memo (x - 1) in
    let+ value =
      if x < 1
      then Memo.return 0
      else if x = 1
      then Memo.return 1
      else
        let* x = force prev_cell
        and* y = force prev_cell in
        let+ z = force y.prev_cell in
        x.value + z.value
    in
    { Element.next_cell = Memo.node memo (x + 1); prev_cell; value }
  in
  let memo = Memo.create "fib" ~input:(module Int) compute_element in
  Fdecl.set memo_fdecl memo;
  let fourth = run (Memo.exec memo 4) in
  printf "4th: %d\n" fourth.value;
  printf "next: %d\n" (run (force fourth.next_cell)).value;
  let seventh = run (Memo.exec memo 7) in
  printf "7th: %d\n" seventh.value;
  printf "prev: %d\n" (run (force seventh.prev_cell)).value;
  printf
    "prev: %d\n"
    (run
       (let* x = force seventh.prev_cell in
        force x.prev_cell))
      .value;
  [%expect
    {|
    computing 4
    computing 3
    computing 2
    computing 1
    computing 0
    4th: 3
    computing 5
    next: 5
    computing 7
    computing 6
    7th: 13
    prev: 8
    prev: 5
  |}];
  (* Note that duplicate dependencies are not filtered out. *)
  print_deps memo 5;
  [%expect {| Some [ ("fib", 4); ("fib", 4); ("fib", 3) ] |}];
  print_metrics ();
  [%expect
    {|
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 8/18/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

let%expect_test "error handling and memo" =
  let f =
    int_fn_create "f" ~cutoff:Int.equal (fun x ->
      printf "Calling f %d\n" x;
      if x = 42
      then failwith "42"
      else if x = 84
      then
        Memo.fork_and_join_unit (fun () -> failwith "left") (fun () -> failwith "right")
      else Memo.return x)
  in
  let test x = evaluate_and_print f x in
  test 20;
  test 20;
  test 42;
  test 42;
  test 84;
  test 84;
  [%expect
    {|
    Calling f 20
    f 20 = Ok 20
    f 20 = Ok 20
    Calling f 42
    f 42 = Error [ { exn = "Failure(\"42\")"; backtrace = "" } ]
    f 42 = Error [ { exn = "Failure(\"42\")"; backtrace = "" } ]
    Calling f 84
    f 84 = Error
             [ { exn = "Failure(\"left\")"; backtrace = "" }
             ; { exn = "Failure(\"right\")"; backtrace = "" }
             ]
    f 84 = Error
             [ { exn = "Failure(\"left\")"; backtrace = "" }
             ; { exn = "Failure(\"right\")"; backtrace = "" }
             ] |}]
;;

(* A test function counting runs. *)
let count_runs name =
  let counter = ref 0 in
  fun () ->
    printf "Started evaluating %s\n" name;
    incr counter;
    let result = !counter in
    let+ (_ : Memo.Run.t) = Memo.current_run () in
    printf "Evaluated %s: %d\n" name result;
    result
;;

(* A test function incrementing a given memo. *)
let increment which which_memo () =
  printf "Started evaluating %s\n" which;
  let+ input = Memo.exec which_memo () in
  let result = input + 1 in
  printf "Evaluated %s: %d\n" which result;
  result
;;

(* Create a memoization node with or without cutoff. *)
let create ~with_cutoff name f =
  let cutoff = Option.some_if with_cutoff Int.equal in
  Memo.create name ~input:(module Unit) ?cutoff f
;;

let%expect_test "diamond with non-uniform cutoff structure" =
  let base = create ~with_cutoff:true "base" (count_runs "base") in
  let length_of_base which () =
    printf "Started evaluating %s\n" which;
    let+ base = Memo.exec base () in
    let result = String.length (Int.to_string base) in
    printf "Evaluated %s: %d\n" which result;
    result
  in
  let no_cutoff = create ~with_cutoff:false "no_cutoff" (length_of_base "no_cutoff") in
  let yes_cutoff = create ~with_cutoff:true "yes_cutoff" (length_of_base "yes_cutoff") in
  let after_no_cutoff =
    create ~with_cutoff:true "after_no_cutoff" (increment "after_no_cutoff" no_cutoff)
  in
  let after_yes_cutoff =
    create ~with_cutoff:true "after_yes_cutoff" (increment "after_yes_cutoff" yes_cutoff)
  in
  let summit offset =
    printf "Started evaluating summit with offset %d\n" offset;
    let+ after_no_cutoff, after_yes_cutoff =
      let* x = Memo.exec after_no_cutoff () in
      let+ y = Memo.exec after_yes_cutoff () in
      x, y
    in
    let result = after_no_cutoff + after_yes_cutoff + offset in
    printf "Evaluated summit with offset %d: %d\n" offset result;
    result
  in
  let summit = Memo.create "summit" ~input:(module Int) summit in
  Memo.Metrics.reset ();
  evaluate_and_print summit 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating summit with offset 0
    Started evaluating after_no_cutoff
    Started evaluating no_cutoff
    Started evaluating base
    Evaluated base: 1
    Evaluated no_cutoff: 1
    Evaluated after_no_cutoff: 2
    Started evaluating after_yes_cutoff
    Started evaluating yes_cutoff
    Evaluated yes_cutoff: 1
    Evaluated after_yes_cutoff: 2
    Evaluated summit with offset 0: 4
    f 0 = Ok 4
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 6/7/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit 1;
  print_metrics ();
  [%expect
    {|
    Started evaluating summit with offset 1
    Evaluated summit with offset 1: 5
    f 1 = Ok 5
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 1/2/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print summit 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating base
    Evaluated base: 2
    Started evaluating after_no_cutoff
    Started evaluating no_cutoff
    Evaluated no_cutoff: 1
    Evaluated after_no_cutoff: 2
    Started evaluating yes_cutoff
    Evaluated yes_cutoff: 1
    f 0 = Ok 4
    Memo graph: 6/7/0 nodes/edges/blocked (restore), 5/4/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit 1;
  print_metrics ();
  [%expect
    {|
    f 1 = Ok 5
    Memo graph: 1/2/0 nodes/edges/blocked (restore), 0/0/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit 2;
  print_metrics ();
  [%expect
    {|
    Started evaluating summit with offset 2
    Evaluated summit with offset 2: 6
    f 2 = Ok 6
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 1/2/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

(* The test below sets up the following situation:

   - In the initial run, there are no dependency cycles.

   - In the second run, [base_or_summit] gets an additional dynamic dependency
     and eventually cycles back to itself.

   - In all subsequent runs, we are back to having no dependency cycles.

   The dependency chains in the new test have alternating cutoff/no-cutoff
   structure, to make sure that cycle detection can handle such cases. *)
let%expect_test "dynamic cycles with non-uniform cutoff structure" =
  let base = create ~with_cutoff:true "base" (count_runs "base") in
  let first_base_then_summit which ~summit_fdecl () =
    printf "Started evaluating %s\n" which;
    let* base = Memo.exec base () in
    match base with
    | 2 as input ->
      let summit = Fdecl.get summit_fdecl in
      printf "Cycling to summit from %s...\n" which;
      let+ result = Memo.exec summit input in
      printf "Miraculously evaluated %s: %d\n" which result;
      result
    | input ->
      printf "Evaluated %s: %d\n" which input;
      Memo.return input
  in
  let rec incrementing_chain ~end_with_cutoff ~from n =
    match n with
    | 0 -> from
    | _ ->
      let from =
        incrementing_chain ~end_with_cutoff:(not end_with_cutoff) ~from (n - 1)
      in
      let cutoff =
        match end_with_cutoff with
        | false -> "_no_cutoff"
        | true -> "_yes_cutoff"
      in
      let name = "incrementing_chain_" ^ Int.to_string n ^ cutoff in
      create ~with_cutoff:end_with_cutoff name (increment name from)
  in
  let incrementing_chain_plus_input ~end_with_cutoff ~from =
    let chain = incrementing_chain ~end_with_cutoff:(not end_with_cutoff) ~from 4 in
    let plus_input input =
      printf "Started evaluating the summit with input %d\n" input;
      let+ result = Memo.exec chain () in
      let result = result + input in
      printf "Evaluated the summit with input %d: %d\n" input result;
      result
    in
    let cutoff = Option.some_if end_with_cutoff Int.equal in
    Memo.create "incrementing_chain_plus_input" ~input:(module Int) ?cutoff plus_input
  in
  let summit_fdecl = Fdecl.create (fun _ -> Dyn.Opaque) in
  let cycle_creator_no_cutoff =
    create
      ~with_cutoff:false
      "cycle_creator_no_cutoff"
      (first_base_then_summit "cycle_creator_no_cutoff" ~summit_fdecl)
  in
  let summit_no_cutoff =
    incrementing_chain_plus_input ~end_with_cutoff:false ~from:cycle_creator_no_cutoff
  in
  Fdecl.set summit_fdecl summit_no_cutoff;
  let summit_fdecl = Fdecl.create (fun _ -> Dyn.Opaque) in
  let cycle_creator_yes_cutoff =
    create
      ~with_cutoff:true
      "cycle_creator_yes_cutoff"
      (first_base_then_summit "cycle_creator_yes_cutoff" ~summit_fdecl)
  in
  let summit_yes_cutoff =
    incrementing_chain_plus_input ~end_with_cutoff:true ~from:cycle_creator_yes_cutoff
  in
  Fdecl.set summit_fdecl summit_yes_cutoff;
  (* Calling [Memo.exec] and then not running the resulting [Fiber.t] used to
     bring the memoization framework into an inconsistent internal state, due to
     the eager execution of some internal side effects. That further manifested
     in deadlocks and reappearance of zombie computations. The problem has now
     been fixed and so the line below is just a no-op. *)
  Memo.Metrics.reset ();
  let (_ : int Memo.t) = Memo.exec cycle_creator_no_cutoff () in
  print_metrics ();
  [%expect
    {|
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 0/0/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_no_cutoff 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating the summit with input 0
    Started evaluating incrementing_chain_4_yes_cutoff
    Started evaluating incrementing_chain_3_no_cutoff
    Started evaluating incrementing_chain_2_yes_cutoff
    Started evaluating incrementing_chain_1_no_cutoff
    Started evaluating cycle_creator_no_cutoff
    Started evaluating base
    Evaluated base: 1
    Evaluated cycle_creator_no_cutoff: 1
    Evaluated incrementing_chain_1_no_cutoff: 2
    Evaluated incrementing_chain_2_yes_cutoff: 3
    Evaluated incrementing_chain_3_no_cutoff: 4
    Evaluated incrementing_chain_4_yes_cutoff: 5
    Evaluated the summit with input 0: 5
    f 0 = Ok 5
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 7/7/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_yes_cutoff 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating the summit with input 0
    Started evaluating incrementing_chain_4_no_cutoff
    Started evaluating incrementing_chain_3_yes_cutoff
    Started evaluating incrementing_chain_2_no_cutoff
    Started evaluating incrementing_chain_1_yes_cutoff
    Started evaluating cycle_creator_yes_cutoff
    Evaluated cycle_creator_yes_cutoff: 1
    Evaluated incrementing_chain_1_yes_cutoff: 2
    Evaluated incrementing_chain_2_no_cutoff: 3
    Evaluated incrementing_chain_3_yes_cutoff: 4
    Evaluated incrementing_chain_4_no_cutoff: 5
    Evaluated the summit with input 0: 5
    f 0 = Ok 5
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 6/6/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_no_cutoff 2;
  print_metrics ();
  [%expect
    {|
    Started evaluating the summit with input 2
    Evaluated the summit with input 2: 7
    f 2 = Ok 7
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 1/1/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_yes_cutoff 2;
  print_metrics ();
  [%expect
    {|
    Started evaluating the summit with input 2
    Evaluated the summit with input 2: 7
    f 2 = Ok 7
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 1/1/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print summit_no_cutoff 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating base
    Evaluated base: 2
    Started evaluating incrementing_chain_2_yes_cutoff
    Started evaluating incrementing_chain_1_no_cutoff
    Started evaluating cycle_creator_no_cutoff
    Cycling to summit from cycle_creator_no_cutoff...
    Started evaluating incrementing_chain_4_yes_cutoff
    Started evaluating incrementing_chain_3_no_cutoff
    Started evaluating the summit with input 0
    Dependency cycle detected:
    - ("incrementing_chain_plus_input", 2)
    - called by ("cycle_creator_no_cutoff", ())
    - called by ("incrementing_chain_1_no_cutoff", ())
    - called by ("incrementing_chain_2_yes_cutoff", ())
    - called by ("incrementing_chain_3_no_cutoff", ())
    - called by ("incrementing_chain_4_yes_cutoff", ())
    f 0 = Error
            [ { exn =
                  "Cycle_error.E\n\
                  \  [ (\"incrementing_chain_plus_input\", 2)\n\
                  \  ; (\"cycle_creator_no_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_1_no_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_2_yes_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_3_no_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_4_yes_cutoff\", ())\n\
                  \  ]"
              ; backtrace = ""
              }
            ]
    Memo graph: 8/8/1 nodes/edges/blocked (restore), 8/7/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 6/5/1 nodes/edges/paths
    |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_yes_cutoff 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating cycle_creator_yes_cutoff
    Cycling to summit from cycle_creator_yes_cutoff...
    Started evaluating incrementing_chain_1_yes_cutoff
    Started evaluating incrementing_chain_3_yes_cutoff
    Started evaluating incrementing_chain_2_no_cutoff
    Started evaluating the summit with input 0
    Started evaluating incrementing_chain_4_no_cutoff
    Dependency cycle detected:
    - ("incrementing_chain_plus_input", 2)
    - called by ("cycle_creator_yes_cutoff", ())
    - called by ("incrementing_chain_1_yes_cutoff", ())
    - called by ("incrementing_chain_2_no_cutoff", ())
    - called by ("incrementing_chain_3_yes_cutoff", ())
    - called by ("incrementing_chain_4_no_cutoff", ())
    f 0 = Error
            [ { exn =
                  "Cycle_error.E\n\
                  \  [ (\"incrementing_chain_plus_input\", 2)\n\
                  \  ; (\"cycle_creator_yes_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_1_yes_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_2_no_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_3_yes_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_4_no_cutoff\", ())\n\
                  \  ]"
              ; backtrace = ""
              }
            ]
    Memo graph: 7/7/1 nodes/edges/blocked (restore), 6/6/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 6/5/1 nodes/edges/paths
    |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_no_cutoff 2;
  print_metrics ();
  [%expect
    {|
    Dependency cycle detected:
    - ("cycle_creator_no_cutoff", ())
    - called by ("incrementing_chain_1_no_cutoff", ())
    - called by ("incrementing_chain_2_yes_cutoff", ())
    - called by ("incrementing_chain_3_no_cutoff", ())
    - called by ("incrementing_chain_4_yes_cutoff", ())
    - called by ("incrementing_chain_plus_input", 2)
    f 2 = Error
            [ { exn =
                  "Cycle_error.E\n\
                  \  [ (\"cycle_creator_no_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_1_no_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_2_yes_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_3_no_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_4_yes_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_plus_input\", 2)\n\
                  \  ]"
              ; backtrace = ""
              }
            ]
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 0/0/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
    |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_yes_cutoff 2;
  print_metrics ();
  [%expect
    {|
    Dependency cycle detected:
    - ("cycle_creator_yes_cutoff", ())
    - called by ("incrementing_chain_1_yes_cutoff", ())
    - called by ("incrementing_chain_2_no_cutoff", ())
    - called by ("incrementing_chain_3_yes_cutoff", ())
    - called by ("incrementing_chain_4_no_cutoff", ())
    - called by ("incrementing_chain_plus_input", 2)
    f 2 = Error
            [ { exn =
                  "Cycle_error.E\n\
                  \  [ (\"cycle_creator_yes_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_1_yes_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_2_no_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_3_yes_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_4_no_cutoff\", ())\n\
                  \  ; (\"incrementing_chain_plus_input\", 2)\n\
                  \  ]"
              ; backtrace = ""
              }
            ]
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 0/0/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
    |}];
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print summit_no_cutoff 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating incrementing_chain_2_yes_cutoff
    Started evaluating incrementing_chain_1_no_cutoff
    Started evaluating cycle_creator_no_cutoff
    Started evaluating base
    Evaluated base: 3
    Evaluated cycle_creator_no_cutoff: 3
    Evaluated incrementing_chain_1_no_cutoff: 4
    Evaluated incrementing_chain_2_yes_cutoff: 5
    Started evaluating incrementing_chain_4_yes_cutoff
    Started evaluating incrementing_chain_3_no_cutoff
    Evaluated incrementing_chain_3_no_cutoff: 6
    Evaluated incrementing_chain_4_yes_cutoff: 7
    Started evaluating the summit with input 0
    Evaluated the summit with input 0: 7
    f 0 = Ok 7
    Memo graph: 7/6/0 nodes/edges/blocked (restore), 8/7/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
    |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_yes_cutoff 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating cycle_creator_yes_cutoff
    Evaluated cycle_creator_yes_cutoff: 3
    Started evaluating incrementing_chain_1_yes_cutoff
    Evaluated incrementing_chain_1_yes_cutoff: 4
    Started evaluating incrementing_chain_3_yes_cutoff
    Started evaluating incrementing_chain_2_no_cutoff
    Evaluated incrementing_chain_2_no_cutoff: 5
    Evaluated incrementing_chain_3_yes_cutoff: 6
    Started evaluating the summit with input 0
    Started evaluating incrementing_chain_4_no_cutoff
    Evaluated incrementing_chain_4_no_cutoff: 7
    Evaluated the summit with input 0: 7
    f 0 = Ok 7
    Memo graph: 6/5/0 nodes/edges/blocked (restore), 6/6/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
    |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_no_cutoff 2;
  print_metrics ();
  [%expect
    {|
    Started evaluating the summit with input 2
    Evaluated the summit with input 2: 9
    f 2 = Ok 9
    Memo graph: 1/0/0 nodes/edges/blocked (restore), 1/1/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.Metrics.reset ();
  evaluate_and_print summit_yes_cutoff 2;
  print_metrics ();
  [%expect
    {|
    Started evaluating the summit with input 2
    Evaluated the summit with input 2: 9
    f 2 = Ok 9
    Memo graph: 1/0/0 nodes/edges/blocked (restore), 1/1/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

(* This test used to demonstrate possible deadlocks in Memo because it led to
   creating the same cycle twice in the cycle detection graph, which is not
   supported by our incremental cycle detection library. Since then we made some
   changes to Memo that make it impossible to create the same cycle twice,
   because the first cycle creation is cached. *)
(* CR-someday amokhov: Note that it may still be possible to trigger deadlocks
   in Memo by creating two different cycles in the same build run. It would be
   nice to add a test demonstrating this scenario. *)
let%expect_test "No deadlocks when creating the same cycle twice" =
  let fdecl_base = Fdecl.create (fun _ -> Dyn.Opaque) in
  let cycle_creator =
    create ~with_cutoff:true "cycle_creator" (fun () ->
      printf "Started evaluating cycle_creator\n";
      let base = Fdecl.get fdecl_base in
      let+ result =
        let+ bases =
          Memo.of_reproducible_fiber
            (Fiber.parallel_map [ (); () ] ~f:(fun () -> Memo.run (Memo.exec base ())))
        in
        match bases with
        | [ base1; base2 ] -> base1 + base2
        | _ -> assert false
      in
      printf "Miraculously evaluated cycle_creator: %d\n" result;
      result)
  in
  let base =
    create ~with_cutoff:true "base" (fun () ->
      printf "Started evaluating base\n";
      let+ result = Memo.exec cycle_creator () in
      printf "Miraculously evaluated base: %d\n" result;
      result)
  in
  Fdecl.set fdecl_base base;
  let middle =
    create ~with_cutoff:true "middle" (fun () ->
      printf "Started evaluating middle\n";
      let+ result = Memo.exec base () in
      printf "Miraculously evaluated middle: %d\n" result;
      result)
  in
  let summit =
    Memo.create
      "summit"
      ~input:(module Int)
      (fun offset ->
         printf "Started evaluating summit\n";
         let+ middle = Memo.exec middle () in
         let result = middle + offset in
         printf "Miraculously evaluated summit: %d\n" result;
         result)
  in
  evaluate_and_print summit 0;
  evaluate_and_print summit 1;
  [%expect
    {|
    Started evaluating summit
    Started evaluating middle
    Started evaluating base
    Started evaluating cycle_creator
    Dependency cycle detected:
    - ("cycle_creator", ())
    - called by ("base", ())
    f 0 = Error
            [ { exn = "Cycle_error.E [ (\"cycle_creator\", ()); (\"base\", ()) ]"
              ; backtrace = ""
              }
            ]
    Started evaluating summit
    Dependency cycle detected:
    - ("cycle_creator", ())
    - called by ("base", ())
    f 1 = Error
            [ { exn = "Cycle_error.E [ (\"cycle_creator\", ()); (\"base\", ()) ]"
              ; backtrace = ""
              }
            ]
  |}];
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print summit 0;
  evaluate_and_print summit 2;
  [%expect
    {|
    Started evaluating cycle_creator
    Started evaluating base
    Dependency cycle detected:
    - ("cycle_creator", ())
    - called by ("base", ())
    f 0 = Error
            [ { exn = "Cycle_error.E [ (\"cycle_creator\", ()); (\"base\", ()) ]"
              ; backtrace = ""
              }
            ]
    Started evaluating summit
    Dependency cycle detected:
    - ("cycle_creator", ())
    - called by ("base", ())
    f 2 = Error
            [ { exn = "Cycle_error.E [ (\"cycle_creator\", ()); (\"base\", ()) ]"
              ; backtrace = ""
              }
            ]
    |}]
;;

let%expect_test "cancelling a computing node wakes waiters" =
  let c_fdecl = Fdecl.create (fun _ -> Dyn.Opaque) in
  let a =
    create ~with_cutoff:true "A" (fun () ->
      printf "Started evaluating A\n";
      let* () = Memo.of_reproducible_fiber (Fiber.of_thunk Scheduler.yield) in
      let+ result = Memo.exec (Fdecl.get c_fdecl) () in
      printf "Miraculously evaluated A: %d\n" result;
      result)
  in
  let b =
    create ~with_cutoff:true "B" (fun () ->
      printf "Started evaluating B\n";
      let+ result = Memo.exec a () in
      printf "Miraculously evaluated B: %d\n" result;
      result)
  in
  let c =
    create ~with_cutoff:true "C" (fun () ->
      printf "Started evaluating C\n";
      let+ (_ : int), (_ : int) = Memo.fork_and_join (Memo.exec a) (Memo.exec b) in
      0)
  in
  Fdecl.set c_fdecl c;
  (match
     Scheduler.run
       (Fiber.collect_errors (fun () ->
          Fiber.fork_and_join
            (fun () -> Memo.run (Memo.exec a ()))
            (fun () -> Memo.run (Memo.exec b ()))))
   with
   | exception Test_scheduler.Never -> print_endline "Deadlock!"
   | Ok (_ : int * int) -> print_endline "Unexpected success"
   | Error errs ->
     List.iter errs ~f:(fun (e : Exn_with_backtrace.t) ->
       match e.exn with
       | Memo.Error.E err ->
         (match Memo.Error.get err with
          | Memo.Cycle_error.E error -> print_cycle_error error
          | exn -> print_endline (Printexc.to_string exn))
       | exn -> print_endline (Printexc.to_string exn)));
  [%expect
    {|
    Started evaluating A
    Started evaluating B
    Started evaluating C
    Dependency cycle detected:
    - ("C", ())
    - called by ("A", ())
    Dependency cycle detected:
    - ("C", ())
    - called by ("A", ())
    |}]
;;

let%expect_test "overlapping cycles with waiters can deadlock" =
  let outer_fdecl = Fdecl.create (fun _ -> Dyn.Opaque) in
  let inner_fdecl = Fdecl.create (fun _ -> Dyn.Opaque) in
  let join =
    create ~with_cutoff:true "join_repro" (fun () ->
      printf "Started evaluating join_repro\n";
      let* () = Memo.of_reproducible_fiber (Fiber.of_thunk Scheduler.yield) in
      let+ (_ : int), (_ : int) =
        Memo.fork_and_join
          (Memo.exec (Fdecl.get outer_fdecl))
          (Memo.exec (Fdecl.get inner_fdecl))
      in
      1)
  in
  let inner =
    create ~with_cutoff:true "inner_repro" (fun () ->
      printf "Started evaluating inner_repro\n";
      Memo.exec join ())
  in
  let outer =
    create ~with_cutoff:true "outer_repro" (fun () ->
      printf "Started evaluating outer_repro\n";
      Memo.exec inner ())
  in
  Fdecl.set outer_fdecl outer;
  Fdecl.set inner_fdecl inner;
  (match
     Scheduler.run
       (Fiber.collect_errors (fun () ->
          Fiber.fork_and_join
            (fun () -> Memo.run (Memo.exec outer ()))
            (fun () -> Memo.run (Memo.exec join ()))))
   with
   | exception Test_scheduler.Never -> print_endline "Deadlock!"
   | Ok (_ : int * int) -> print_endline "Unexpected success"
   | Error errs ->
     List.iter errs ~f:(fun (e : Exn_with_backtrace.t) ->
       match e.exn with
       | Memo.Error.E err ->
         (match Memo.Error.get err with
          | Memo.Cycle_error.E error -> print_cycle_error error
          | exn -> print_endline (Printexc.to_string exn))
       | exn -> print_endline (Printexc.to_string exn)));
  [%expect
    {|
    Started evaluating outer_repro
    Started evaluating inner_repro
    Started evaluating join_repro
    Dependency cycle detected:
    - ("join_repro", ())
    - called by ("inner_repro", ())
    - called by ("outer_repro", ())
    Dependency cycle detected:
    - ("inner_repro", ())
    - called by ("outer_repro", ())
    - called by ("join_repro", ())
    |}]
;;

let lazy_rec f =
  let fdecl = Fdecl.create (fun _ -> Dyn.Opaque) in
  let node = Memo.Lazy.create ~name:"cycle" (fun () -> f (Fdecl.get fdecl)) in
  Fdecl.set fdecl node;
  node
;;

let%expect_test "only the first cycle in a run is reported" =
  let cycle1 = lazy_rec (fun node -> Memo.Lazy.force node) in
  let cycle2 = lazy_rec (fun node -> Memo.Lazy.force node) in
  let both =
    Memo.Lazy.create ~name:"both" (fun () ->
      Memo.fork_and_join_unit
        (fun () -> Memo.Lazy.force cycle1)
        (fun () -> Memo.Lazy.force cycle2))
  in
  run_and_log_errors (Memo.Lazy.force both);
  (* [cycle1] and [cycle2] are two physically distinct cycles. Once we hit the first cycle
     in a run we stop adding edges to the cycle-detection graph (otherwise we risk
     violating its invariants), so both branches report the same first cycle and the two
     errors deduplicate into one. *)
  [%expect
    {|
    Error: { exn =
               "Memo.Error.E\n\
               \  { exn = \"Cycle_error.E [ (\\\"cycle\\\", ()) ]\"; stack = [ (\"both\", ()) ] }"
           ; backtrace = ""
           }
  |}]
;;

let%expect_test "Nested nodes with cutoff are recomputed optimally" =
  let counter = create ~with_cutoff:false "counter" (count_runs "counter") in
  let summit =
    Memo.create
      "summit"
      ~input:(module Int)
      (fun offset ->
         printf "Started evaluating summit\n";
         let middle =
           create ~with_cutoff:false "middle" (fun () ->
             printf "Started evaluating middle\n";
             let base =
               create ~with_cutoff:false "base" (fun () ->
                 printf "Started evaluating base\n";
                 let+ result = Memo.exec counter () in
                 printf "Evaluated middle: %d\n" result;
                 result)
             in
             let+ result = Memo.exec base () in
             printf "Evaluated middle: %d\n" result;
             result)
         in
         let+ middle = Memo.exec middle () in
         let result = middle + offset in
         printf "Evaluated summit: %d\n" result;
         result)
  in
  Memo.Metrics.reset ();
  evaluate_and_print summit 0;
  evaluate_and_print summit 1;
  print_metrics ();
  (* In the first run, everything is OK. *)
  [%expect
    {|
    Started evaluating summit
    Started evaluating middle
    Started evaluating base
    Started evaluating counter
    Evaluated counter: 1
    Evaluated middle: 1
    Evaluated middle: 1
    Evaluated summit: 1
    f 0 = Ok 1
    Started evaluating summit
    Started evaluating middle
    Started evaluating base
    Evaluated middle: 1
    Evaluated middle: 1
    Evaluated summit: 2
    f 1 = Ok 2
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 8/7/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print summit 0;
  evaluate_and_print summit 2;
  print_metrics ();
  (* In the second run, we don't recompute [base] three times as we did
     before. *)
  [%expect
    {|
    Started evaluating summit
    Started evaluating middle
    Started evaluating base
    Started evaluating counter
    Evaluated counter: 2
    Evaluated middle: 2
    Evaluated middle: 2
    Evaluated summit: 2
    f 0 = Ok 2
    Started evaluating summit
    Started evaluating middle
    Started evaluating base
    Evaluated middle: 2
    Evaluated middle: 2
    Evaluated summit: 4
    f 2 = Ok 4
    Memo graph: 4/4/0 nodes/edges/blocked (restore), 8/7/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

(* In addition to its direct purpose, this test also: (i) demonstrates what
   happens in the presence of non-determinism; and (ii) tests cell invalidation. *)
let%expect_test "Test that there are no phantom dependencies" =
  let counter = ref 0 in
  let const_8 =
    create ~with_cutoff:false "base" (fun () ->
      let result = 8 in
      printf "base = %d\n" result;
      Memo.return result)
  in
  let cell = Memo.node const_8 () in
  let summit =
    Memo.create
      "summit"
      ~input:(module Int)
      (fun offset ->
         printf "Started evaluating summit\n";
         let middle =
           create ~with_cutoff:false "middle" (fun () ->
             incr counter;
             match !counter with
             | 1 ->
               printf "*** middle depends on base ***\n";
               Memo.Node.read cell
             | _ ->
               printf "*** middle does not depend on base ***\n";
               Memo.return 0)
         in
         let+ middle = Memo.exec middle () in
         let result = middle + offset in
         printf "Evaluated summit: %d\n" result;
         result)
  in
  evaluate_and_print summit 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating summit
    *** middle depends on base ***
    base = 8
    Evaluated summit: 8
    f 0 = Ok 8
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 3/2/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print summit 0;
  print_metrics ();
  (* No recomputation is needed since the [cell] is up to date. *)
  [%expect
    {|
    f 0 = Ok 8
    Memo graph: 3/2/0 nodes/edges/blocked (restore), 0/0/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.reset (Memo.Node.invalidate ~reason:Test cell);
  evaluate_and_print summit 0;
  (* Note that we no longer depend on the [cell]. *)
  [%expect
    {|
    Started evaluating summit
    *** middle does not depend on base ***
    Evaluated summit: 0
    f 0 = Ok 0
  |}];
  Memo.reset (Memo.Node.invalidate ~reason:Test cell);
  evaluate_and_print summit 0;
  print_metrics ();
  (* [middle] is not recomputed, since it no longer depends on the [cell]. In the past,
     the [cell] remained as a "phantom dependency" causing unnecessary recomputations. *)
  [%expect
    {|
    f 0 = Ok 0
    Memo graph: 4/3/0 nodes/edges/blocked (restore), 2/1/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

let%expect_test "Abandoned node with no cutoff is recomputed" =
  let count_runs = count_runs "base" in
  let which_base = ref 0 in
  let base () =
    incr which_base;
    printf "Created base #%d\n" !which_base;
    create ~with_cutoff:false "base" count_runs
  in
  let last_created_base = ref None in
  let captured_base = ref None in
  let middle =
    Memo.create
      "middle"
      ~input:(module Unit)
      (fun () ->
         printf "Started evaluating middle\n";
         let base = base () in
         last_created_base := Some base;
         let+ result = Memo.exec base () in
         printf "Evaluated middle: %d\n" result;
         result)
  in
  let summit =
    Memo.create
      "summit"
      ~input:(module Int)
      (fun input ->
         printf "Started evaluating summit\n";
         let* middle = Memo.exec middle () in
         let+ result =
           match middle with
           | 1 ->
             printf "*** Captured last base ***\n";
             captured_base := !last_created_base;
             Memo.exec (Option.value_exn !captured_base) ()
           | 2 ->
             printf "*** Abandoned captured base ***\n";
             Memo.return input
           | _ ->
             printf "*** Recalled captured base ***\n";
             Memo.exec (Option.value_exn !captured_base) ()
         in
         printf "Evaluated summit: %d\n" result;
         result)
  in
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print summit 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating summit
    Started evaluating middle
    Created base #1
    Started evaluating base
    Evaluated base: 1
    Evaluated middle: 1
    *** Captured last base ***
    Evaluated summit: 1
    f 0 = Ok 1
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 4/4/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print summit 0;
  print_metrics ();
  [%expect
    {|
    Started evaluating summit
    Started evaluating middle
    Created base #2
    Started evaluating base
    Evaluated base: 2
    Evaluated middle: 2
    *** Abandoned captured base ***
    Evaluated summit: 0
    f 0 = Ok 0
    Memo graph: 3/3/0 nodes/edges/blocked (restore), 4/3/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  (* At this point, [captured_base] is a stale computation: [restore_from_cache]
     failed but [compute] never started. *)
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print summit 0;
  print_metrics ();
  (* We will now attempt to force [compute] of a stale computation but this is
     handled correctly by restarting the computation. Note that this causes an
     additional increment of the counter, thus leading to an inconsistent value
     of [base] observed by the [middle] (3) and [summit] (4) nodes. *)
  [%expect
    {|
    Started evaluating summit
    Started evaluating middle
    Created base #3
    Started evaluating base
    Evaluated base: 3
    Evaluated middle: 3
    *** Recalled captured base ***
    Started evaluating base
    Evaluated base: 4
    Evaluated summit: 4
    f 0 = Ok 4
    Memo graph: 3/3/0 nodes/edges/blocked (restore), 5/5/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

let print_exns f =
  let res =
    match Fiber.run ~iter:(fun () -> raise Exit) (run_collect_errors f) with
    | Ok _ -> assert false
    | Error exns -> Error (List.map exns ~f:(fun (e : Exn_with_backtrace.t) -> e.exn))
    | exception exn -> Error [ exn ]
  in
  let open Dyn in
  Format.printf "%a@." Pp.to_fmt (Dyn.pp (Result.to_dyn unit (list Exn.to_dyn) res))
;;

let%expect_test "error handling with diamonds" =
  Printexc.record_backtrace true;
  let f_impl = Fdecl.create Dyn.opaque in
  let f =
    int_fn_create "error-diamond: f" ~cutoff:Unit.equal (fun x -> Fdecl.get f_impl x)
  in
  Fdecl.set f_impl (fun x ->
    printf "Calling f %d\n" x;
    if x = 0
    then failwith "reached 0"
    else
      Memo.fork_and_join_unit
        (fun () -> Memo.exec f (x - 1))
        (fun () -> Memo.exec f (x - 1)));
  let test x = print_exns (fun () -> Memo.exec f x) in
  test 0;
  [%expect
    {|
    Calling f 0
    Error [ "Failure(\"reached 0\")" ]
  |}];
  test 1;
  [%expect
    {|
    Calling f 1
    Error [ "Failure(\"reached 0\")" ]
  |}];
  test 2;
  [%expect
    {|
    Calling f 2
    Error [ "Failure(\"reached 0\")" ]
  |}]
;;

let%expect_test "error handling and duplicate exceptions" =
  Printexc.record_backtrace true;
  let f_impl = Fdecl.create Dyn.opaque in
  let f =
    int_fn_create "test8: duplicate-exception: f" ~cutoff:Unit.equal (fun x ->
      Fdecl.get f_impl x)
  in
  let fail = int_fn_create "test8: fail" ~cutoff:Unit.equal (fun _x -> failwith "42") in
  let forward_fail =
    int_fn_create "test8: forward fail" ~cutoff:Unit.equal (fun x -> Memo.exec fail x)
  in
  let forward_fail2 =
    int_fn_create "test8: forward fail2" ~cutoff:Unit.equal (fun x -> Memo.exec fail x)
  in
  Fdecl.set f_impl (fun x ->
    printf "Calling f %d\n" x;
    match x with
    | 0 -> Memo.exec forward_fail x
    | 1 -> Memo.exec forward_fail2 x
    | _ ->
      Memo.fork_and_join_unit
        (fun () -> Memo.exec f (x - 1))
        (fun () -> Memo.exec f (x - 2)));
  let test x = print_exns (fun () -> Memo.exec f x) in
  test 2;
  [%expect
    {|
    Calling f 2
    Calling f 1
    Calling f 0
    Error [ "Failure(\"42\")" ]
  |}]
;;

let%expect_test "reproducible errors are cached" =
  Printexc.record_backtrace false;
  let f =
    Memo.create
      "area of a square"
      ~input:(module Int)
      (fun x ->
         printf "Started evaluating %d\n" x;
         if x < 0 then failwith (sprintf "Negative input %d" x);
         if x = 0 then raise (Memo.Non_reproducible (Failure "Zero input"));
         let res = x * x in
         printf "Evaluated %d: %d\n" x res;
         Memo.return res)
  in
  Memo.Metrics.reset ();
  evaluate_and_print f 5;
  evaluate_and_print f (-5);
  evaluate_and_print f 0;
  (* Note that the [Non_reproducible] wrapper has been removed. *)
  print_metrics ();
  [%expect
    {|
    Started evaluating 5
    Evaluated 5: 25
    f 5 = Ok 25
    Started evaluating -5
    f -5 = Error [ { exn = "Failure(\"Negative input -5\")"; backtrace = "" } ]
    Started evaluating 0
    f 0 = Error [ { exn = "Failure(\"Zero input\")"; backtrace = "" } ]
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 3/0/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.Metrics.reset ();
  evaluate_and_print f 5;
  evaluate_and_print f (-5);
  evaluate_and_print f 0;
  print_metrics ();
  (* Note that we do not see any "Started evaluating" messages because both [Ok]
     and [Error] results have been cached. *)
  [%expect
    {|
    f 5 = Ok 25
    f -5 = Error [ { exn = "Failure(\"Negative input -5\")"; backtrace = "" } ]
    f 0 = Error [ { exn = "Failure(\"Zero input\")"; backtrace = "" } ]
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 0/0/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print f 5;
  evaluate_and_print f (-5);
  evaluate_and_print f 0;
  print_metrics ();
  (* Here we re-execute only one computation: the one that corresponds to the
     non-reproducible error. *)
  [%expect
    {|
    f 5 = Ok 25
    f -5 = Error [ { exn = "Failure(\"Negative input -5\")"; backtrace = "" } ]
    Started evaluating 0
    f 0 = Error [ { exn = "Failure(\"Zero input\")"; backtrace = "" } ]
    Memo graph: 3/0/0 nodes/edges/blocked (restore), 1/0/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

let%expect_test "errors work with early cutoff" =
  let divide =
    let exception Input_too_large of Memo.Run.t in
    let first_run = Memo.Run.For_tests.current () in
    Printexc.register_printer (fun exn ->
      match exn with
      | Input_too_large run ->
        Some
          (sprintf
             "Input_too_large <%s run>"
             (if Memo.Run.For_tests.compare first_run run = Eq then "first" else "second"))
      | _ -> None);
    Memo.create
      "divide 100 by input"
      ~input:(module Int)
      ~cutoff:Int.equal
      (fun x ->
         let+ run = Memo.current_run () in
         printf "[divide] Started evaluating %d\n" x;
         if x > 100
         then
           (* This exception will be different in each run. *)
           raise (Input_too_large run);
         let res = 100 / x in
         printf "[divide] Evaluated %d: %d\n" x res;
         res)
  in
  let f =
    Memo.create
      "Negate"
      ~input:(module Int)
      (fun x ->
         printf "[negate] Started evaluating %d\n" x;
         let+ res = Memo.exec divide x >>| Stdlib.Int.neg in
         printf "[negate] Evaluated %d: %d\n" x res;
         res)
  in
  Memo.Metrics.reset ();
  evaluate_and_print f 0;
  evaluate_and_print f 20;
  evaluate_and_print f 200;
  print_metrics ();
  [%expect
    {|
    [negate] Started evaluating 0
    [divide] Started evaluating 0
    f 0 = Error [ { exn = "Division_by_zero"; backtrace = "" } ]
    [negate] Started evaluating 20
    [divide] Started evaluating 20
    [divide] Evaluated 20: 5
    [negate] Evaluated 20: -5
    f 20 = Ok -5
    [negate] Started evaluating 200
    [divide] Started evaluating 200
    f 200 = Error [ { exn = "Input_too_large <first run>"; backtrace = "" } ]
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 7/6/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.reset Memo.Invalidation.empty;
  evaluate_and_print f 0;
  evaluate_and_print f 20;
  evaluate_and_print f 200;
  print_metrics ();
  (* Here we reevaluate all calls to [divide] because they depend on the current
     run. Due to the early cutoff, we skip recomputing the outer [negate] for
     the inputs 0 (error) and 20 (success), because the results remain the same.
     However, we do attempt to re-evaluate [negate] for the input 200 because
     the result of [divide] does change: we get a fresh exception. *)
  [%expect
    {|
    [divide] Started evaluating 0
    f 0 = Error [ { exn = "Division_by_zero"; backtrace = "" } ]
    [divide] Started evaluating 20
    [divide] Evaluated 20: 5
    f 20 = Ok -5
    [divide] Started evaluating 200
    [negate] Started evaluating 200
    f 200 = Error [ { exn = "Input_too_large <second run>"; backtrace = "" } ]
    Memo graph: 6/6/0 nodes/edges/blocked (restore), 5/4/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

(* This test uses non-deterministic tasks to show that adding old dependency
   edges to the cycle detection graph can lead to spurious cycle errors, where a
   cycle is formed by a combination of old and new edges.

   In the first build run, A depends on B. In all later runs, B depends on A. *)
let%expect_test "Test that there are no spurious cycles" =
  let task_b_fdecl = Fdecl.create (fun _ -> Dyn.Opaque) in
  let task_a =
    let memory_a = ref 0 in
    Memo.create
      "A"
      ~input:(module Int)
      (fun _input ->
         printf "Started evaluating A\n";
         let+ result =
           match !memory_a with
           | 0 ->
             let+ b = Memo.exec (Fdecl.get task_b_fdecl) 0 in
             b + 1
           | _ -> Memo.return 0
         in
         incr memory_a;
         printf "A = %d\n" result;
         printf "Evaluated A\n";
         result)
  in
  let task_b =
    let memory_b = ref 0 in
    Memo.create
      "B"
      ~input:(module Int)
      ~cutoff:Int.equal
      (fun _input ->
         printf "Started evaluating B\n";
         let+ result =
           match !memory_b with
           | 0 -> Memo.return 0
           | _ ->
             let+ a = Memo.exec task_a 0 in
             a + 1
         in
         incr memory_b;
         printf "B = %d\n" result;
         printf "Evaluated B\n";
         result)
  in
  Fdecl.set task_b_fdecl task_b;
  Memo.Metrics.reset ();
  evaluate_and_print task_a 0;
  [%expect
    {|
    Started evaluating A
    Started evaluating B
    B = 0
    Evaluated B
    A = 1
    Evaluated A
    f 0 = Ok 1
  |}];
  evaluate_and_print task_b 0;
  [%expect {| f 0 = Ok 0 |}];
  print_metrics ();
  [%expect
    {|
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 2/1/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  Memo.reset (Memo.Node.invalidate ~reason:Test (Memo.node task_b 0));
  evaluate_and_print task_a 0;
  (* Note that here task B blows up with a cycle error when trying to restore
     its result from the cache. A doesn't need it and terminates correctly. *)
  [%expect
    {|
    Started evaluating B
    Started evaluating A
    A = 0
    Evaluated A
    f 0 = Ok 0
  |}];
  evaluate_and_print task_b 0;
  (* Now we get to see the spurious cycle. *)
  [%expect
    {|
    Dependency cycle detected:
    - ("A", 0)
    - called by ("B", 0)
    f 0 = Error
            [ { exn = "Cycle_error.E [ (\"A\", 0); (\"B\", 0) ]"
              ; backtrace = ""
              }
            ]
  |}]
;;

let%expect_test "Test Memo.clear_cache" =
  let add_one =
    Memo.create
      "Add 1"
      ~input:(module Int)
      (fun input ->
         let result = input + 1 in
         printf "Evaluated add_one(%d)\n" input;
         Memo.return result)
  in
  let add_two =
    Memo.create
      "Add 2"
      ~input:(module Int)
      (fun input ->
         let+ result = Memo.exec add_one input in
         printf "Evaluated add_two(%d)\n" input;
         result + 1)
  in
  Memo.Metrics.reset ();
  evaluate_and_print add_one 1;
  evaluate_and_print add_one 2;
  [%expect
    {|
    Evaluated add_one(1)
    f 1 = Ok 2
    Evaluated add_one(2)
    f 2 = Ok 3
  |}];
  evaluate_and_print add_two 1;
  evaluate_and_print add_two 2;
  [%expect
    {|
    Evaluated add_two(1)
    f 1 = Ok 3
    Evaluated add_two(2)
    f 2 = Ok 4
  |}];
  print_metrics ();
  [%expect
    {|
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 4/2/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  let invalidation = Memo.Invalidation.invalidate_table ~reason:Test add_one in
  Memo.reset invalidation;
  evaluate_and_print add_one 1;
  evaluate_and_print add_one 2;
  (* We recompute all [add_one] calls. *)
  [%expect
    {|
    Evaluated add_one(1)
    f 1 = Ok 2
    Evaluated add_one(2)
    f 2 = Ok 3
  |}];
  evaluate_and_print add_two 1;
  evaluate_and_print add_two 2;
  (* We recompute [add_two] calls because they depend on [add_one] calls. *)
  [%expect
    {|
    Evaluated add_two(1)
    f 1 = Ok 3
    Evaluated add_two(2)
    f 2 = Ok 4
  |}];
  print_metrics ();
  [%expect
    {|
    Memo graph: 2/2/0 nodes/edges/blocked (restore), 4/2/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

(* In the first run, the dependency structure is: A -> B -> C -> current run.

   In the second run, it's: A -> X -> B -> X, i.e. there is a dependency cycle.

   We force the computation of A and C in parallel, and make C yield, so that B
   gets blocked waiting for C to eventually complete. As a result, during the
   restore_from_cache phase in the second run, the cycle detection algorithm
   will add the path A -> B -> C to the DAG. Then, in the compute phase, B will
   get blocked on X, adding the path A -> X -> B -> X to the DAG, thus detecting
   the cycle. If the two phases are not cleanly separated, the second path might
   get cut down to just B -> X, missing the cycle and leading to a deadlock. *)
let%expect_test "restore_from_cache and compute phases are well-separated" =
  let task_c =
    Memo.create
      "C"
      ~input:(module Int)
      (fun input ->
         printf "Started evaluating C\n";
         let* () = Memo.of_reproducible_fiber (Fiber.of_thunk Scheduler.yield) in
         let+ (_ : Memo.Run.t) = Memo.current_run () in
         printf "Evaluated C\n";
         input + 1)
  in
  let task_x_fdecl = Fdecl.create (fun _ -> Dyn.Opaque) in
  let task_b =
    let memory_b = ref 0 in
    Memo.create
      "B"
      ~input:(module Int)
      (fun input ->
         printf "Started evaluating B\n";
         let+ result =
           match !memory_b with
           | 0 -> Memo.exec task_c input
           | _ -> Memo.exec (Fdecl.get task_x_fdecl) input
         in
         incr memory_b;
         printf "B = %d\n" result;
         printf "Evaluated B\n";
         result)
  in
  let task_a =
    let memory_a = ref 0 in
    Memo.create
      "A"
      ~input:(module Int)
      (fun input ->
         printf "Started evaluating A\n";
         let+ result =
           match !memory_a with
           | 0 -> Memo.exec task_b input
           | _ -> Memo.exec (Fdecl.get task_x_fdecl) input
         in
         incr memory_a;
         printf "A = %d\n" result;
         printf "Evaluated A\n";
         result)
  in
  let task_x =
    Memo.create
      "X"
      ~input:(module Int)
      (fun input ->
         printf "Started evaluating X\n";
         let+ result = Memo.exec task_b input in
         printf "Evaluated X\n";
         result)
  in
  Fdecl.set task_x_fdecl task_x;
  Memo.Metrics.reset ();
  let (_results : int * int) =
    Scheduler.run
      (Fiber.fork_and_join
         (fun () -> Memo.run (Memo.exec task_c 0))
         (fun () -> Memo.run (Memo.exec task_a 0)))
  in
  [%expect
    {|
    Started evaluating C
    Started evaluating A
    Started evaluating B
    Evaluated C
    B = 1
    Evaluated B
    A = 1
    Evaluated A
  |}];
  print_metrics ();
  [%expect
    {|
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 4/3/1 nodes/edges/blocked (compute)
    Memo cycle detection graph: 3/2/1 nodes/edges/paths |}];
  Memo.reset Memo.Invalidation.empty;
  (match
     Scheduler.run
       (Fiber.fork_and_join
          (fun () -> Memo.run (Memo.exec task_c 0))
          (fun () -> Memo.run (Memo.exec task_a 0)))
   with
   | (_result : int * int) -> ()
   | exception Test_scheduler.Never -> print_endline "Deadlock!"
   | exception (Memo.Error.E error as exn) ->
     (match Memo.Error.get error with
      | Memo.Cycle_error.E error -> print_cycle_error error
      | _ -> raise exn));
  [%expect
    {|
    Started evaluating C
    Started evaluating A
    Started evaluating X
    Started evaluating B
    Dependency cycle detected:
    - ("B", 0)
    - called by ("X", 0)
  |}]
;;

let%expect_test "Simple computation chain with a cutoff" =
  let f = Fdecl.create (fun _ -> Dyn.Opaque) in
  let f_impl =
    Memo.create
      "integers"
      ~cutoff:Int.equal
      ~input:(module Int)
      (fun x ->
         printf "Started evaluating f(%d)\n" x;
         let+ res =
           match x with
           | 0 -> Memo.return 0
           | n ->
             let+ prev = Memo.exec (Fdecl.get f) (n - 1) in
             prev + 1
         in
         printf "Evaluated f(%d) = %d\n" x res;
         res)
  in
  Fdecl.set f f_impl;
  let f = Fdecl.get f in
  Memo.Metrics.reset ();
  evaluate_and_print f 3;
  print_metrics ();
  [%expect
    {|
    Started evaluating f(3)
    Started evaluating f(2)
    Started evaluating f(1)
    Started evaluating f(0)
    Evaluated f(0) = 0
    Evaluated f(1) = 1
    Evaluated f(2) = 2
    Evaluated f(3) = 3
    f 3 = Ok 3
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 4/3/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}];
  let cell = Memo.node f 1 in
  Memo.reset (Memo.Node.invalidate ~reason:Test cell);
  evaluate_and_print f 3;
  print_metrics ();
  (* CR-someday amokhov: f(1) is recomputed because we've just invalidated it.
     Further recomputations are avoided thanks to the early cutoff. *)
  [%expect
    {|
    Started evaluating f(1)
    Evaluated f(1) = 1
    f 3 = Ok 3
    Memo graph: 3/2/0 nodes/edges/blocked (restore), 1/1/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
  |}]
;;

let%expect_test "loss of concurrency" =
  let cell name =
    Memo.lazy_node ~name:"concurrent-cell" ~cutoff:Unit.equal (fun () ->
      (* this hackery needed to observe concurrency *)
      Memo.of_reproducible_fiber
      @@ Fiber.of_thunk (fun () ->
        printfn "start %s" name;
        let open Fiber.O in
        let+ () = Scheduler.yield () in
        printfn "finish %s" name))
  in
  let a = cell "a" in
  let b = cell "b" in
  let c =
    Memo.lazy_node ~name:"c" (fun () ->
      Memo.fork_and_join (fun () -> Memo.Node.read a) (fun () -> Memo.Node.read b))
  in
  let read x = run @@ Memo.map ~f:ignore @@ Memo.Node.read x in
  (* First we evaluate everything. Note that [a] and [b] are evalauted concurrently *)
  read c;
  [%expect
    {|
    start a
    start b
    finish a
    finish b |}];
  (* Now we invalidate [a] and [b]. As a consequence [c] should be recomputed. *)
  Memo.reset
    (Memo.Invalidation.combine
       (Memo.Node.invalidate a ~reason:Test)
       (Memo.Node.invalidate b ~reason:Test));
  (* Now we recompute [c]. Because [c] recorded [a] and [b] as a parallel section (via
     [fork_and_join]), restoring [c] from the cache checks them concurrently, so the
     cutoff-driven recomputations of [a] and [b] also run concurrently. *)
  read c;
  [%expect
    {|
    start a
    start b
    finish a
    finish b
    |}]
;;

(* A memoized node that prints ["<name>+ "] when it starts computing, yields (so that
   nodes computing in parallel interleave observably in the output), then prints
   ["<name>- "] -- or ["<name>! "] and raises, when [fail] is set. Reading [var] makes the
   node depend on it, so invalidating [var] forces a recomputation; the [Unit.equal] cutoff
   means that recomputation produces the same value and so does not invalidate callers. *)
let yielding_node ?(fail = false) ~name () =
  let var = Memo.Var.Unit.create () in
  let table =
    Memo.create
      name
      ~input:(module Unit)
      ~cutoff:Unit.equal
      (fun () ->
         let* () = Memo.Var.Unit.read var in
         Memo.of_reproducible_fiber
         @@ Fiber.of_thunk (fun () ->
           let open Fiber.O in
           printf "%s+ " name;
           let+ () = Scheduler.yield () in
           if fail
           then (
             printf "%s! " name;
             raise_notrace (Failure name))
           else printf "%s- " name))
  in
  table, var
;;

let%expect_test "fork_and_join: parallel cutoff restore" =
  let a, a_var = yielding_node ~name:"a" () in
  let b, b_var = yielding_node ~name:"b" () in
  let top =
    Memo.lazy_node ~name:"top" (fun () ->
      printf "top* ";
      Memo.fork_and_join (fun () -> Memo.exec a ()) (fun () -> Memo.exec b ()))
  in
  let evaluate () = run (Memo.map ~f:ignore (Memo.Node.read top)) in
  printf "1st run: ";
  evaluate ();
  Memo.reset
    (Memo.Invalidation.combine
       (Memo.Var.Unit.invalidate a_var ~reason:Test)
       (Memo.Var.Unit.invalidate b_var ~reason:Test));
  printf "\n2nd run: ";
  evaluate ();
  printf "\n";
  (* On the 2nd run [top] is restored from the cache thanks to the cutoffs on [a] and [b]
     (note the absence of ["top* "]); because [top] recorded [a] and [b] as a parallel
     section, they are re-checked -- and hence recomputed -- concurrently (["a+ b+ a- b-"],
     not the sequential ["a+ a- b+ b-"]). *)
  [%expect
    {|
    1st run: top* a+ b+ a- b-
    2nd run: a+ b+ a- b-
    |}]
;;

let%expect_test "parallel_map: parallel cutoff restore" =
  let a, a_var = yielding_node ~name:"a" () in
  let b, b_var = yielding_node ~name:"b" () in
  let top =
    Memo.lazy_node ~name:"top" (fun () ->
      printf "top* ";
      Memo.parallel_map [ a; b ] ~f:(fun node -> Memo.exec node ()))
  in
  let evaluate () = run (Memo.map ~f:ignore (Memo.Node.read top)) in
  printf "1st run: ";
  evaluate ();
  Memo.reset
    (Memo.Invalidation.combine
       (Memo.Var.Unit.invalidate a_var ~reason:Test)
       (Memo.Var.Unit.invalidate b_var ~reason:Test));
  printf "\n2nd run: ";
  evaluate ();
  printf "\n";
  (* As above, but the parallel section is recorded by [parallel_map] rather than
     [fork_and_join]. *)
  [%expect
    {|
    1st run: top* a+ b+ a- b-
    2nd run: a+ b+ a- b-
    |}]
;;

let%expect_test "fork_and_join: a failing thread still lets its sibling run" =
  let a, _ = yielding_node ~name:"a" ~fail:true () in
  let b, _ = yielding_node ~name:"b" () in
  let top =
    Memo.lazy_node ~name:"top" (fun () ->
      Memo.fork_and_join (fun () -> Memo.exec a ()) (fun () -> Memo.exec b ()))
  in
  run_and_log_errors (Memo.map ~f:ignore (Memo.Node.read top));
  (* [a] raises, but [b] still runs to completion ([a+ b+ a! b-]) and the error from [a]
     propagates. *)
  [%expect
    {|
    a+ b+ a! b- Error: { exn =
               "Memo.Error.E { exn = \"Failure(\\\"a\\\")\"; stack = [ (\"a\", ()); (\"top\", ()) ] }"
           ; backtrace = ""
           }
    |}]
;;

let%expect_test "variables - print new" =
  let var = Memo.Var.create ~name:"foo" 200 in
  run (Memo.Var.read var) |> printfn "var: %d";
  [%expect {| var: 200 |}]
;;

let%expect_test "variables - invalidation" =
  let var = Memo.Var.create ~name:"foo" 200 in
  let run () = run (Memo.Var.read var) |> printfn "var: %d" in
  run ();
  [%expect {| var: 200 |}];
  let invalidation = Memo.Var.set var 400 in
  Memo.Invalidation.details_hum invalidation |> String.concat ~sep:"\n" |> print_endline;
  Memo.reset invalidation;
  run ();
  [%expect
    {|
    Variable foo changed
    var: 400 |}]
;;

let%expect_test "variables - cutoff" =
  let var = Memo.Var.create ~name:"foo" ~cutoff:(fun x y -> x mod 2 = y mod 2) 200 in
  let node = Memo.Var.read var |> Memo.map ~f:Fun.id in
  let set_invalidate_print_run value =
    let invalidation = Memo.Var.set var value in
    Memo.reset invalidation;
    node |> run |> printfn "var: %d"
  in
  set_invalidate_print_run 202;
  [%expect {| var: 200 |}];
  set_invalidate_print_run 203;
  [%expect {| var: 203 |}];
  set_invalidate_print_run 202;
  [%expect {| var: 202 |}]
;;

let%expect_test "Ensure that implicit output storage cell is not reused between runs" =
  let var = Memo.Var.create ~name:"var" () in
  let output =
    Memo.Implicit_output.add
      (module struct
        type t = string list

        let name = "foo"
        let union x y = x @ y
      end)
  in
  let test =
    Memo.Implicit_output.collect output (fun () ->
      let* () = Memo.Var.read var in
      Memo.Implicit_output.produce output [ "x" ])
  in
  let set_invalidate_print_run () =
    let invalidation = Memo.Var.set var () in
    Memo.reset invalidation;
    (let+ (), collected = test in
     (Dyn.option @@ Dyn.list Dyn.string) collected |> Dyn.to_string |> print_endline)
    |> run
  in
  set_invalidate_print_run ();
  [%expect {| Some [ "x" ] |}];
  set_invalidate_print_run ();
  [%expect {| Some [ "x" ] |}]
;;

let%expect_test "create_rec" =
  let calls = ref 0 in
  let fib =
    Memo.create_rec
      "fib"
      ~input:(module Int)
      (fun fib n ->
         incr calls;
         if n <= 1
         then Memo.return n
         else
           let* r1 = fib (n - 1) in
           let+ r2 = fib (n - 2) in
           r1 + r2)
  in
  Format.printf "fib 10 = %d@." (run_memo fib 10);
  (* Each input from 0 to 10 is computed exactly once thanks to memoization. *)
  Format.printf "calls = %d@." !calls;
  [%expect
    {|
    fib 10 = 55
    calls = 11
    |}];
  (* A second evaluation reuses the cached results: no extra calls. *)
  Format.printf "fib 10 = %d@." (run_memo fib 10);
  Format.printf "calls = %d@." !calls;
  [%expect
    {|
    fib 10 = 55
    calls = 11
    |}]
;;

let%expect_test "Invalidation.custom runs its action on reset" =
  let ran = ref 0 in
  let inv = Memo.Invalidation.custom ~reason:Test ~f:(fun () -> incr ran) in
  printf "before: %d\n" !ran;
  Memo.reset inv;
  printf "after: %d\n" !ran;
  [%expect
    {|
    before: 0
    after: 1
    |}]
;;

let%expect_test "Invalidation.to_reason_list deduplicates reasons" =
  let open Memo.Invalidation in
  let inv =
    combine
      (combine (custom ~reason:Test ~f:ignore) (custom ~reason:Test ~f:ignore))
      (custom ~reason:(Variable_changed "x") ~f:ignore)
  in
  printf "%d reasons\n" (List.length (to_reason_list inv));
  List.iter (details_hum ~max_elements:10 inv) ~f:print_endline;
  [%expect
    {|
    2 reasons
    Rebuild initiated by an internal testsuite
    Variable x changed
    |}]
;;

let%expect_test "reset_if_necessary" =
  let calls = ref 0 in
  let cell =
    Memo.lazy_node ~name:"cell" (fun () ->
      incr calls;
      Memo.return ())
  in
  let eval () = run (Memo.Node.read cell) in
  eval ();
  printf "calls = %d\n" !calls;
  [%expect {| calls = 1 |}];
  (* An empty invalidation is a no-op: the run is not advanced, so the cached value is
     reused and the computation does not run again. *)
  Memo.reset_if_necessary Memo.Invalidation.empty;
  eval ();
  printf "calls = %d\n" !calls;
  [%expect {| calls = 1 |}];
  (* A non-empty invalidation forces a reset, so the cell is recomputed. *)
  Memo.reset_if_necessary (Memo.Node.invalidate ~reason:Test cell);
  eval ();
  printf "calls = %d\n" !calls;
  [%expect {| calls = 2 |}]
;;

let%expect_test "reset_if_necessary retries non-reproducible errors" =
  let calls = ref 0 in
  let cell =
    Memo.lazy_node ~name:"cell" (fun () ->
      incr calls;
      raise (Memo.Non_reproducible (Failure "boom")))
  in
  run_and_log_errors (Memo.Node.read cell);
  printf "calls = %d\n" !calls;
  [%expect
    {|
    Error: { exn =
               "Memo.Error.E { exn = \"Failure(\\\"boom\\\")\"; stack = [ (\"cell\", ()) ] }"
           ; backtrace = ""
           }
    calls = 1
    |}];
  (* The invalidation is empty, but a non-reproducible error was produced in the current
     run, so [reset_if_necessary] still advances the run and the computation is retried
     instead of being served stale from the cache. *)
  Memo.reset_if_necessary Memo.Invalidation.empty;
  run_and_log_errors (Memo.Node.read cell);
  printf "calls = %d\n" !calls;
  [%expect
    {|
    Error: { exn =
               "Memo.Error.E { exn = \"Failure(\\\"boom\\\")\"; stack = [ (\"cell\", ()) ] }"
           ; backtrace = ""
           }
    calls = 2
    |}]
;;

let%expect_test "Var.Unit" =
  let var = Memo.Var.Unit.create () in
  let calls = ref 0 in
  let downstream =
    Memo.create
      "var-unit-downstream"
      ~input:(module Unit)
      (fun () ->
         incr calls;
         Memo.Var.Unit.read var)
  in
  let run_downstream () = run (Memo.exec downstream ()) in
  run_downstream ();
  Format.printf "calls = %d@." !calls;
  [%expect {| calls = 1 |}];
  (* Without invalidation the result is cached, so there is no recomputation. *)
  run_downstream ();
  Format.printf "calls = %d@." !calls;
  [%expect {| calls = 1 |}];
  (* Invalidating the unit variable forces the downstream computation to rerun. *)
  Memo.reset (Memo.Var.Unit.invalidate var ~reason:Test);
  run_downstream ();
  Format.printf "calls = %d@." !calls;
  [%expect {| calls = 2 |}]
;;

let%expect_test "Var: create and read" =
  let var = Memo.Var.create ~name:"foo" 200 in
  Printf.printf "var: %d\n" (run (Memo.Var.read var));
  [%expect {| var: 200 |}]
;;

let%expect_test "Var: invalidation" =
  let var = Memo.Var.create ~name:"foo" 200 in
  let show () = Printf.printf "var: %d\n" (run (Memo.Var.read var)) in
  show ();
  [%expect {| var: 200 |}];
  let invalidation = Memo.Var.set var 400 in
  print_endline (String.concat ~sep:"\n" (Memo.Invalidation.details_hum invalidation));
  Memo.reset invalidation;
  show ();
  [%expect
    {|
    Variable foo changed
    var: 400
    |}]
;;

let%expect_test "Var: cutoff" =
  let var = Memo.Var.create ~name:"foo" ~cutoff:(fun x y -> x mod 2 = y mod 2) 200 in
  let node = Memo.Var.read var |> Memo.map ~f:Fun.id in
  let set_invalidate_print_run value =
    Memo.reset (Memo.Var.set var value);
    Printf.printf "var: %d\n" (run node)
  in
  (* 202 has the same parity as 200, so the cutoff suppresses the change. *)
  set_invalidate_print_run 202;
  [%expect {| var: 200 |}];
  set_invalidate_print_run 203;
  [%expect {| var: 203 |}];
  set_invalidate_print_run 202;
  [%expect {| var: 202 |}]
;;

let%expect_test "on_event fires Live and Validated" =
  let events = ref [] in
  let f =
    Memo.create
      "ev"
      ~input:(module Int)
      ~on_event:(fun input (event : Memo.Event.t) ->
        let tag =
          match event with
          | Live -> "live"
          | Validated -> "validated"
        in
        events := Printf.sprintf "%d:%s" input tag :: !events)
      (fun n -> Memo.return (n * 2))
  in
  let print_events () =
    print_endline (String.concat ~sep:" " (List.rev !events));
    events := []
  in
  (* First evaluation computes the node: [Live] then [Validated]. *)
  ignore (run_memo f 1 : int);
  print_events ();
  [%expect {| 1:live 1:validated |}];
  (* Re-running in the same build run hits the cache: no event. *)
  ignore (run_memo f 1 : int);
  print_events ();
  [%expect {| |}];
  (* In a fresh run with unchanged dependencies the node is revalidated:
     [Live] (it became live again) then [Validated]. *)
  Memo.reset Memo.Invalidation.empty;
  ignore (run_memo f 1 : int);
  print_events ();
  [%expect {| 1:live 1:validated |}]
;;

let%expect_test "node_staged creates independent lazy nodes" =
  let calls = ref 0 in
  let module Input = struct
    type t = int

    let to_dyn = Repr.to_dyn Repr.int
  end
  in
  let create =
    Memo.node_staged
      ~name:"staged"
      ~input:(module Input)
      (fun input ->
         incr calls;
         Memo.return (input * 2))
    |> Staged.unstage
  in
  let first = create 1 in
  let second = create 1 in
  let third = create 2 in
  printf "calls before reading: %d\n" !calls;
  let show node = printf "value: %d\n" (run (Memo.Node.read node)) in
  List.iter [ first; second; third; first; second ] ~f:show;
  printf "calls: %d\n" !calls;
  [%expect
    {|
    calls before reading: 0
    value: 2
    value: 2
    value: 4
    value: 2
    value: 2
    calls: 3
    |}];
  Memo.reset (Memo.Node.invalidate ~reason:Test second);
  show first;
  printf "calls: %d\n" !calls;
  show second;
  printf "calls: %d\n" !calls;
  show third;
  printf "calls: %d\n" !calls;
  [%expect
    {|
    value: 2
    calls: 3
    value: 2
    calls: 4
    value: 4
    calls: 4
    |}]
;;

let%expect_test "push_stack_frame: zero restore nodes, errors, and restore-time cycles" =
  let desc s () = Pp.text s in
  let frame_descs frames =
    List.filter_map frames ~f:(fun frame ->
      Memo.Stack_frame.human_readable_description frame
      |> Option.map ~f:(fun pp -> Format.asprintf "%a" Pp.to_fmt pp))
  in
  let inner =
    Memo.create "psf-inner" ~input:(module Int) (fun n -> Memo.return (n + 1))
  in
  let outer =
    Memo.create
      "psf-outer"
      ~input:(module Int)
      (fun n ->
         Memo.push_stack_frame ~human_readable_description:(desc "frame-a") (fun () ->
           Memo.exec inner n))
  in
  Memo.Metrics.reset ();
  printf "outer 1 = %d\n" (run_memo outer 1);
  print_metrics ();
  Memo.reset Memo.Invalidation.empty;
  printf "outer 1 (zero rebuild) = %d\n" (run_memo outer 1);
  print_metrics ();
  [%expect
    {|
    outer 1 = 2
    Memo graph: 0/0/0 nodes/edges/blocked (restore), 2/1/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
    outer 1 (zero rebuild) = 2
    Memo graph: 2/1/0 nodes/edges/blocked (restore), 0/0/0 nodes/edges/blocked (compute)
    Memo cycle detection graph: 0/0/0 nodes/edges/paths
    |}];
  (* Restore-time cycle: node_a is Restoring, node_b switches to Computing and
     cycles back to node_a. Both custom stack frames must appear in the cycle. *)
  let cycle_enabled = Memo.Var.create false ~name:"psf-cycle-enabled" in
  let node_a_ref = ref None in
  let node_b =
    Memo.create
      "psf-b"
      ~input:(module Unit)
      (fun () ->
         let* enabled = Memo.Var.read cycle_enabled in
         if enabled
         then
           Memo.push_stack_frame ~human_readable_description:(desc "frame-b") (fun () ->
             Memo.exec (Option.value_exn !node_a_ref) ())
         else Memo.return 42)
  in
  let node_a =
    Memo.create
      "psf-a"
      ~input:(module Unit)
      (fun () ->
         Memo.push_stack_frame ~human_readable_description:(desc "frame-a") (fun () ->
           Memo.exec node_b ()))
  in
  node_a_ref := Some node_a;
  Memo.Metrics.reset ();
  printf "initial a = %d\n" (run_memo node_a ());
  Memo.Metrics.assert_invariants ();
  Memo.reset (Memo.Var.set cycle_enabled true);
  Memo.Metrics.reset ();
  (match
     try Ok (run_memo node_a ()) with
     | Memo.Error.E err -> Error (Memo.Error.get err)
     | Memo.Cycle_error.E _ as exn -> Error exn
   with
   | Ok _ -> assert false
   | Error (Memo.Cycle_error.E cycle) ->
     printf
       "cycle: %s\n"
       (String.concat ~sep:" -> " (frame_descs (Memo.Cycle_error.get cycle)))
   | Error exn -> raise exn);
  Memo.Metrics.assert_invariants ();
  [%expect
    {|
    initial a = 42
    cycle: frame-b -> frame-a
    |}];
  (* Non_reproducible exception raised inside push_stack_frame must still be
     treated as non-reproducible and preserve the custom frame on the stack. *)
  let attempts = ref 0 in
  let non_repro =
    Memo.create
      "psf-non-repro"
      ~input:(module Unit)
      (fun () ->
         Memo.push_stack_frame ~human_readable_description:(desc "frame-nr") (fun () ->
           incr attempts;
           if !attempts = 1
           then raise (Memo.Non_reproducible (Failure "transient"))
           else Memo.return "ok"))
  in
  (match
     try Ok (run (Memo.exec non_repro ())) with
     | Memo.Error.E err -> Error (Memo.Error.get err, frame_descs (Memo.Error.stack err))
   with
   | Ok _ -> assert false
   | Error (Failure msg, stack) ->
     printf "attempt 1 error=%s stack=[%s]\n" msg (String.concat ~sep:"; " stack)
   | Error (exn, _) -> raise exn);
  Memo.reset_if_necessary Memo.Invalidation.empty;
  printf "attempt 2 = %s\n" (run_memo non_repro ());
  [%expect
    {|
    attempt 1 error=transient stack=[frame-nr]
    attempt 2 = ok
    |}]
;;
