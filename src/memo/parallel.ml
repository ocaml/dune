open! Import

(* These mirror the parallel combinators in [Fiber], but while a Memo computation is running
   they record the dependencies discovered by independent parallel branches as a parallel
   section (via [Deps_collector]) rather than sequentially, so that
   [restore_from_cache] can later check those dependencies concurrently. When no computation
   is running (no active collector) they behave exactly like the [Fiber] versions.

   Combinators that are not overridden here (e.g. [both]) simply collect their
   dependencies sequentially, which is always correct -- overriding only adds the
   parallel-restore optimisation. *)

let call_or_reraise f x =
  match f x with
  | t -> t
  | exception exn -> Fiber.reraise_all [ Exn_with_backtrace.capture exn ]
;;

let fork_and_join x y =
  Deps_collector.run_parallel ~num_threads:2 (function
    | None -> Fiber.fork_and_join x y
    | Some { Deps_collector.run } ->
      Fiber.fork_and_join (fun () -> run ~f:x ()) (fun () -> run ~f:y ()))
;;

let fork_and_join_unit x y =
  Deps_collector.run_parallel ~num_threads:2 (function
    | None -> Fiber.fork_and_join_unit x y
    | Some { Deps_collector.run } ->
      Fiber.fork_and_join_unit (fun () -> run ~f:x ()) (fun () -> run ~f:y ()))
;;

let splice_map =
  let rec loop acc slots_rev pending_rev =
    match slots_rev with
    | [] -> acc
    | Some y :: slots_rev -> loop (y :: acc) slots_rev pending_rev
    | None :: slots_rev ->
      (match pending_rev with
       | [] -> Code_error.raise "Memo.Parallel.splice_map: length mismatch" []
       | y :: pending_rev -> loop (y :: acc) slots_rev pending_rev)
  in
  fun slots_rev pending -> loop [] slots_rev (List.rev pending)
;;

let parallel_map l ~f =
  match l with
  | [] -> Fiber.return []
  | [ value ] -> Fiber.map (f value) ~f:List.singleton
  | _ :: _ :: _ ->
    Fiber.of_thunk (fun () ->
      let rec scan_zero acc = function
        | [] -> Fiber.return (List.rev acc)
        | x :: rest ->
          let t = call_or_reraise f x in
          (match Fiber.peek_return t with
           | Some y -> scan_zero (y :: acc) rest
           | None -> scan_one acc t [] rest)
      and scan_one before_rev first after_rev = function
        | [] ->
          Fiber.map first ~f:(fun y ->
            List.rev_append before_rev (y :: List.rev after_rev))
        | x :: rest ->
          let t = call_or_reraise f x in
          (match Fiber.peek_return t with
           | Some y -> scan_one before_rev first (y :: after_rev) rest
           | None ->
             let rec collect slots_rev pending_rev pending_count = function
               | [] ->
                 let pending = List.rev pending_rev in
                 Fiber.map
                   (Deps_collector.run_parallel ~num_threads:pending_count (function
                      | None -> Fiber.all_concurrently pending
                      | Some { Deps_collector.run } ->
                        Fiber.parallel_map pending ~f:(fun fiber -> run ~f:Fun.id fiber)))
                   ~f:(splice_map slots_rev)
               | x :: rest ->
                 let t = call_or_reraise f x in
                 (match Fiber.peek_return t with
                  | Some _ as y -> collect (y :: slots_rev) pending_rev pending_count rest
                  | None ->
                    collect
                      (None :: slots_rev)
                      (t :: pending_rev)
                      (pending_count + 1)
                      rest)
             in
             let slots_rev =
               None
               :: (List.map after_rev ~f:Option.some
                   @ (None :: List.map before_rev ~f:Option.some))
             in
             collect slots_rev [ t; first ] 2 rest)
      in
      scan_zero [] l)
;;

let parallel_iter l ~f =
  match l with
  | [] -> Fiber.return ()
  | [ value ] -> f value
  | _ :: _ :: _ ->
    Fiber.of_thunk (fun () ->
      let rec collect acc count = function
        | [] ->
          let fibers = List.rev acc in
          Deps_collector.run_parallel ~num_threads:count (function
            | None -> Fiber.all_concurrently_unit fibers
            | Some { Deps_collector.run } ->
              Fiber.parallel_iter fibers ~f:(fun fiber -> run ~f:Fun.id fiber))
        | x :: rest ->
          let t = call_or_reraise f x in
          if Fiber.is_return t
          then collect acc count rest
          else collect (t :: acc) (count + 1) rest
      and scan_one first = function
        | [] -> first
        | x :: rest ->
          let t = call_or_reraise f x in
          if Fiber.is_return t then scan_one first rest else collect [ t; first ] 2 rest
      and scan_zero = function
        | [] -> Fiber.return ()
        | x :: rest ->
          let t = call_or_reraise f x in
          if Fiber.is_return t then scan_zero rest else scan_one t rest
      in
      scan_zero l)
;;

let parallel_iter_seq (seq : _ Seq.t) ~f =
  Fiber.of_thunk (fun () ->
    let rec scan_zero seq =
      match seq () with
      | Seq.Nil -> Fiber.return ()
      | Cons (x, rest) ->
        let t = call_or_reraise f x in
        if Fiber.is_return t then scan_zero rest else scan_one t rest
    and scan_one first seq =
      match seq () with
      | Seq.Nil -> first
      | Cons (x, rest) ->
        let t = call_or_reraise f x in
        if Fiber.is_return t
        then scan_one first rest
        else
          Deps_collector.run_parallel_dynamic (function
            | None ->
              Fiber.fork_and_join_unit
                (fun () -> first)
                (fun () ->
                   Fiber.fork_and_join_unit
                     (fun () -> t)
                     (fun () -> Fiber.parallel_iter_seq rest ~f))
            | Some { Deps_collector.run } ->
              Fiber.fork_and_join_unit
                (fun () -> run ~f:Fun.id first)
                (fun () ->
                   Fiber.fork_and_join_unit
                     (fun () -> run ~f:Fun.id t)
                     (fun () -> Fiber.parallel_iter_seq rest ~f:(fun x -> run ~f x))))
    in
    scan_zero seq)
;;

let all_concurrently l = parallel_map l ~f:Fun.id
let all_concurrently_unit l = parallel_iter l ~f:Fun.id

let splice_filter_map =
  let rec loop acc slots_rev pending_rev =
    match slots_rev, pending_rev with
    | [], [] -> acc
    | [], _ :: _ -> Code_error.raise "Memo.Parallel.splice_filter_map: length mismatch" []
    | Some y :: slots_rev, pending_rev -> loop (y :: acc) slots_rev pending_rev
    | None :: _, [] ->
      Code_error.raise "Memo.Parallel.splice_filter_map: length mismatch" []
    | None :: slots_rev, None :: pending_rev -> loop acc slots_rev pending_rev
    | None :: slots_rev, Some y :: pending_rev -> loop (y :: acc) slots_rev pending_rev
  in
  fun slots_rev pending -> loop [] slots_rev (List.rev pending)
;;

let parallel_filter_map l ~f =
  match l with
  | [] -> Fiber.return []
  | [ value ] ->
    Fiber.map (f value) ~f:(function
      | None -> []
      | Some y -> [ y ])
  | _ :: _ :: _ ->
    Fiber.of_thunk (fun () ->
      let rec scan_zero acc = function
        | [] -> Fiber.return (List.rev acc)
        | x :: rest ->
          let t = call_or_reraise f x in
          (match Fiber.peek_return t with
           | Some None -> scan_zero acc rest
           | Some (Some y) -> scan_zero (y :: acc) rest
           | None -> scan_one acc t [] rest)
      and scan_one before_rev first after_rev = function
        | [] ->
          Fiber.map first ~f:(fun y ->
            let after = List.rev after_rev in
            match y with
            | None -> List.rev_append before_rev after
            | Some y -> List.rev_append before_rev (y :: after))
        | x :: rest ->
          let t = call_or_reraise f x in
          (match Fiber.peek_return t with
           | Some None -> scan_one before_rev first after_rev rest
           | Some (Some y) -> scan_one before_rev first (y :: after_rev) rest
           | None ->
             let rec collect slots_rev pending_rev pending_count = function
               | [] ->
                 let pending = List.rev pending_rev in
                 Fiber.map
                   (Deps_collector.run_parallel ~num_threads:pending_count (function
                      | None -> Fiber.all_concurrently pending
                      | Some { Deps_collector.run } ->
                        Fiber.parallel_map pending ~f:(fun fiber -> run ~f:Fun.id fiber)))
                   ~f:(splice_filter_map slots_rev)
               | x :: rest ->
                 let t = call_or_reraise f x in
                 (match Fiber.peek_return t with
                  | Some None -> collect slots_rev pending_rev pending_count rest
                  | Some (Some _ as y) ->
                    collect (y :: slots_rev) pending_rev pending_count rest
                  | None ->
                    collect
                      (None :: slots_rev)
                      (t :: pending_rev)
                      (pending_count + 1)
                      rest)
             in
             let slots_rev =
               None
               :: (List.map after_rev ~f:Option.some
                   @ (None :: List.map before_rev ~f:Option.some))
             in
             collect slots_rev [ t; first ] 2 rest)
      in
      scan_zero [] l)
;;

type 'a filter_slot =
  | Keep of 'a
  | Pending of 'a

let splice_filter =
  let rec loop acc slots_rev pending_rev =
    match slots_rev, pending_rev with
    | [], [] -> acc
    | [], _ :: _ -> Code_error.raise "Memo.Parallel.splice_filter: length mismatch" []
    | Keep x :: slots_rev, pending_rev -> loop (x :: acc) slots_rev pending_rev
    | Pending _ :: _, [] ->
      Code_error.raise "Memo.Parallel.splice_filter: length mismatch" []
    | Pending x :: slots_rev, true :: pending_rev -> loop (x :: acc) slots_rev pending_rev
    | Pending _ :: slots_rev, false :: pending_rev -> loop acc slots_rev pending_rev
  in
  fun slots_rev pending -> loop [] slots_rev (List.rev pending)
;;

let parallel_filter l ~f =
  match l with
  | [] -> Fiber.return []
  | [ value ] -> Fiber.map (f value) ~f:(fun keep -> if keep then [ value ] else [])
  | _ :: _ :: _ ->
    Fiber.of_thunk (fun () ->
      let rec scan_zero acc = function
        | [] -> Fiber.return (List.rev acc)
        | x :: rest ->
          let t = call_or_reraise f x in
          (match Fiber.peek_return t with
           | Some false -> scan_zero acc rest
           | Some true -> scan_zero (x :: acc) rest
           | None -> scan_one acc x t [] rest)
      and scan_one before_rev first_x first after_rev = function
        | [] ->
          Fiber.map first ~f:(fun keep ->
            let after = List.rev after_rev in
            if keep
            then List.rev_append before_rev (first_x :: after)
            else List.rev_append before_rev after)
        | x :: rest ->
          let t = call_or_reraise f x in
          (match Fiber.peek_return t with
           | Some false -> scan_one before_rev first_x first after_rev rest
           | Some true -> scan_one before_rev first_x first (x :: after_rev) rest
           | None ->
             let rec collect slots_rev pending_rev pending_count = function
               | [] ->
                 let pending = List.rev pending_rev in
                 Fiber.map
                   (Deps_collector.run_parallel ~num_threads:pending_count (function
                      | None -> Fiber.all_concurrently pending
                      | Some { Deps_collector.run } ->
                        Fiber.parallel_map pending ~f:(fun fiber -> run ~f:Fun.id fiber)))
                   ~f:(splice_filter slots_rev)
               | x :: rest ->
                 let t = call_or_reraise f x in
                 (match Fiber.peek_return t with
                  | Some false -> collect slots_rev pending_rev pending_count rest
                  | Some true ->
                    collect (Keep x :: slots_rev) pending_rev pending_count rest
                  | None ->
                    collect
                      (Pending x :: slots_rev)
                      (t :: pending_rev)
                      (pending_count + 1)
                      rest)
             in
             let slots_rev =
               Pending x
               :: (List.map after_rev ~f:(fun y -> Keep y)
                   @ (Pending first_x :: List.map before_rev ~f:(fun y -> Keep y)))
             in
             collect slots_rev [ t; first ] 2 rest)
      in
      scan_zero [] l)
;;

let parallel_iter_set
      (type a s)
      (module S : Set.S with type elt = a and type t = s)
      (set : s)
      ~f
  =
  parallel_iter (S.to_list set) ~f
;;

let map_reduce l ~f ~empty ~combine =
  Deps_collector.run_parallel ~num_threads:(List.length l) (function
    | None -> Fiber.map_reduce l ~f ~empty ~combine
    | Some { Deps_collector.run } ->
      Fiber.map_reduce l ~f:(fun x -> run ~f x) ~empty ~combine)
;;

let map_reduce_seq seq ~f ~empty ~combine =
  Deps_collector.run_parallel_dynamic (function
    | None -> Fiber.map_reduce_seq seq ~f ~empty ~combine
    | Some { Deps_collector.run } ->
      Fiber.map_reduce_seq seq ~f:(fun x -> run ~f x) ~empty ~combine)
;;

let map_reduce_array arr ~f ~empty ~combine =
  Deps_collector.run_parallel ~num_threads:(Array.length arr) (function
    | None -> Fiber.map_reduce_array arr ~f ~empty ~combine
    | Some { Deps_collector.run } ->
      Fiber.map_reduce_array arr ~f:(fun x -> run ~f x) ~empty ~combine)
;;
