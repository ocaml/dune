open Stdune

type ('a, 'b) fork_and_join_state =
  | Nothing_yet
  | Got_a of 'a
  | Got_b of 'b

(* Fiber computations are explicit nodes. Callbacks supplied by callers remain functions,
   while the Fiber-created computation spine is interpreted by the scheduler. *)
type _ t =
  | Return_t : 'a -> 'a t
  | Map_t : 'a t * ('a -> 'b) -> 'b t
  | Map2_t : 'a t * ('a -> 'b) * ('b -> 'c) -> 'c t
  | Map3_t : 'a t * ('a -> 'b) * ('b -> 'c) * ('c -> 'd) -> 'd t
  | Bind_t : 'a t * ('a -> 'b t) -> 'b t
  | Bind_apply_t : 'a t * ('a -> 'b -> 'c t) * 'b -> 'c t
  | Bind_result_t :
      ('a, 'error) result t * ('a -> ('b, 'error) result t)
      -> ('b, 'error) result t
  | Thunk_t : (unit -> 'a t) -> 'a t
  | Thunk_apply_t : ('a -> 'b t) * 'a -> 'b t
  | With_error_handler_t : (unit -> 'a t) * (Exn_with_backtrace.t -> Nothing.t t) -> 'a t
  | Map_reduce_errors_t :
      (module Monoid with type t = 'a) * (Exn_with_backtrace.t -> 'a t) * (unit -> 'b t)
      -> ('b, 'a) result t
  | Collect_errors_t : (unit -> 'a t) -> ('a, Exn_with_backtrace.t list) result t
  | Finalize_t : (unit -> 'a t) * (unit -> unit t) -> 'a t
  | Finalize_now_t : (unit -> 'a t) * (unit -> unit) -> 'a t
  | Suspend_t : ('a k -> unit) -> 'a t
  | Reraise_all_t : Exn_with_backtrace.t list -> 'a t
  | Ivar_read_t : 'a ivar -> 'a t
  | Ivar_fill_t : 'a ivar * 'a -> unit t
  | Get_var_t : 'a Var_map.Key.t -> 'a t
  | Set_var_t : 'a Var_map.Key.t * 'a * (unit -> 'b t) -> 'b t
  | Update_var_t : 'a Var_map.Key.t * ('a -> 'a) * (unit -> 'b t) -> 'b t
  | Get_apply_map_t : 'a Var_map.Key.t * ('a -> 'b -> 'c) * 'b -> 'c t
  | Get_apply_map2_t : 'a Var_map.Key.t * ('a -> 'b -> 'c -> 'd) * 'b * 'c -> 'd t
  | Set_apply_t : 'a Var_map.Key.t * 'a * ('b -> 'c t) * 'b -> 'c t
  | Update_apply_t : 'a Var_map.Key.t * ('a -> 'a) * ('b -> 'c t) * 'b -> 'c t
  (* Pair internal operations with their state without allocating a closure. *)
  | Primitive_t : ('a -> 'b continuation -> eff) * 'a -> 'b t
  | Primitive2_t : ('a -> 'b -> 'c continuation -> eff) * 'a * 'b -> 'c t
  | Primitive4_t :
      ('a -> 'b -> 'c -> 'd -> 'e continuation -> eff) * 'a * 'b * 'c * 'd
      -> 'e t

(* Keep arbitrary callbacks as functions, but represent the frames introduced by common
   fiber combinators directly. *)
and 'a continuation =
  | Function : ('a -> eff) -> 'a continuation
  | Map : ('a -> 'b) * 'b continuation -> 'a continuation
  | Map2 : ('a -> 'b) * ('b -> 'c) * 'c continuation -> 'a continuation
  | Map3 : ('a -> 'b) * ('b -> 'c) * ('c -> 'd) * 'd continuation -> 'a continuation
  | Bind : ('a -> 'b t) * 'b continuation -> 'a continuation
  | Bind_result :
      ('a -> ('b, 'error) result t) * ('b, 'error) result continuation
      -> ('a, 'error) result continuation
  | Apply : ('a -> 'b -> 'c t) * 'b * 'c continuation -> 'a continuation
  | Apply_map : ('a -> 'b -> 'c) * 'b * 'c continuation -> 'a continuation
  | Apply_map2 : ('a -> 'b -> 'c -> 'd) * 'b * 'c * 'd continuation -> 'a continuation
  | Unwind_to : 'a continuation -> 'a continuation
  | Unwind_map_reduce_to : ('a, 'b) result continuation -> 'a continuation
  | Parallel_unit_complete : int ref * unit continuation -> unit continuation
  | Map_reduce_complete : 'a map_reduce_state -> 'a continuation
  | Array_map_complete : 'a array_map_state * int -> 'a continuation
  | Fork_join_left :
      ('a, 'b) fork_and_join_state ref * ('a * 'b) continuation
      -> 'a continuation
  | Fork_join_right :
      ('a, 'b) fork_and_join_state ref * ('a * 'b) continuation
      -> 'b continuation
  | Resume_many : unit k list * unit continuation -> unit continuation
  | Unreachable : Nothing.t continuation
  | Never_called : 'a continuation
  | Accumulate_error : ('result, 'errors) map_reduce_context' -> 'errors continuation
  | Collect_errors_complete :
      ('a, Exn_with_backtrace.t list) result continuation
      -> ('a, Exn_with_backtrace.t Appendable_list.t) result continuation
  | Finalize_body_complete :
      (unit -> unit t) * 'a continuation
      -> ('a, Exn_with_backtrace.t Appendable_list.t) result continuation
  | Finalize_now_complete :
      (unit -> unit) * 'a continuation
      -> ('a, Exn_with_backtrace.t Appendable_list.t) result continuation
  | Finalize_finally_complete :
      ('a, Exn_with_backtrace.t Appendable_list.t) result * 'a continuation
      -> (unit, Exn_with_backtrace.t Appendable_list.t) result continuation

and 'a map_reduce_state =
  { mutable current : 'a
  ; mutable running : int
  ; combine : 'a -> 'a -> 'a
  ; k : 'a continuation
  }

and 'a array_map_state =
  { results : 'a array ref
  ; len : int
  ; running : int ref
  ; k : 'a array continuation
  }

and eff =
  | Run : 'a t * 'a continuation -> eff
  | Read_ivar : 'a ivar * 'a continuation -> eff
  | Fill_ivar : 'a ivar * 'a * unit continuation -> eff
  | Suspend : ('a k -> unit) * 'a continuation -> eff
  | Resume : 'a k * 'a * unit continuation -> eff
  | Get_var : 'a Var_map.Key.t * 'a continuation -> eff
  | Set_var : 'a Var_map.Key.t * 'a * (unit -> 'b t) * 'b continuation -> eff
  | Update_var : 'a Var_map.Key.t * ('a -> 'a) * (unit -> 'b t) * 'b continuation -> eff
  | Set_var_apply : 'a Var_map.Key.t * 'a * ('b -> 'c t) * 'b * 'c continuation -> eff
  | Update_var_apply :
      'a Var_map.Key.t * ('a -> 'a) * ('b -> 'c t) * 'b * 'c continuation
      -> eff
  | With_error_handler :
      (Exn_with_backtrace.t -> Nothing.t t) * (unit -> 'a t) * 'a continuation
      -> eff
  | Unwind : 'a continuation * 'a -> eff
  | Map_reduce_errors :
      (module Monoid with type t = 'a)
      * (Exn_with_backtrace.t -> 'a t)
      * (unit -> 'b t)
      * ('b, 'a) result continuation
      -> eff
  | Run_collect_errors :
      (unit -> 'a t) * ('a, Exn_with_backtrace.t list) result continuation
      -> eff
  | Run_finalize : (unit -> 'a t) * (unit -> unit t) * 'a continuation -> eff
  | Run_finalize_now : (unit -> 'a t) * (unit -> unit) * 'a continuation -> eff
  | Run_finally :
      (unit -> unit t)
      * ('a, Exn_with_backtrace.t Appendable_list.t) result
      * 'a continuation
      -> eff
  | Unwind_map_reduce : 'a continuation * 'a -> eff
  | End_of_map_reduce_error_handler : (_, _) map_reduce_context' -> eff
  | End_of_fiber of unit
  | Never of unit
  (* Add a dummy unit argument to [End_of_fiber] and [Never] so that all
     constructors are boxed, which removes a branch in the pattern match. *)
  | Fork : eff * work -> eff
  | Reraise : Exn_with_backtrace.t -> eff
  | Reraise_all : Exn_with_backtrace.t list -> eff
  | Done of value

and work =
  | Function_work of (unit -> eff)
  | Nfork_work : 'a * 'a list * ('a -> eff) -> work
  | Nforki_work : int * 'a * 'a list * (int -> 'a -> eff) -> work
  | Nfork_seq_work : int ref * 'a * 'a Seq.t * ('a -> eff) -> work
  | Apply_thunk_work : (unit -> 'a t) * 'a continuation -> work
  | Parallel_iter_rest_work :
      int ref * unit continuation * 'a list * ('a -> unit t) * unit continuation
      -> work
  | Parallel_iter_seq_rest_work :
      int ref * unit continuation * 'a * 'a Seq.t * ('a -> unit t) * unit continuation
      -> work
  | Map_reduce_rest_work :
      'b map_reduce_state * 'b continuation * 'a list * ('a -> 'b t)
      -> work
  | Map_reduce_array_rest_work :
      'b map_reduce_state * 'b continuation * 'a array * int * int * ('a -> 'b t)
      -> work
  | Map_reduce_seq_rest_work :
      'b map_reduce_state * 'b continuation * 'a * 'a Seq.t * ('a -> 'b t)
      -> work

and 'a ivar = { mutable state : ('a, [ `Full | `Empty ]) ivar_state }

and ('a, _) ivar_state =
  | Full : 'a -> ('a, [> `Full ]) ivar_state
  | Empty : ('a, [> `Empty ]) ivar_state
  | Empty_with_readers :
      context * 'a continuation * ('a, [ `Empty ]) ivar_state
      -> ('a, [> `Empty ]) ivar_state

and value = ..

and context =
  { mutable parent : context
    (* Never mutated. [mutable] so that the [let rec] in [Scheduler.start], which
       makes the root context its own parent, doesn't build a cycle made only of
       immutable blocks. *)
  ; on_error : error_handler
  ; vars : Var_map.t
  ; map_reduce_context : map_reduce_context
  }

and error_handler =
  | Top_level_error
  | Handle_error of context * (Exn_with_backtrace.t -> Nothing.t t)
  | Collect_errors

and ('a, 'b) map_reduce_context' =
  { mutable ctx : context (* [mutable] for the same reason as [context.parent]. *)
  ; k : ('a, 'b) result continuation
  ; on_error : Exn_with_backtrace.t -> 'b t
  ; combine : 'b -> 'b -> 'b
  ; mutable ref_count : int
  ; mutable errors : 'b
  }

(* map_reduce_context *)
and map_reduce_context =
  | Map_reduce_context : (_, _) map_reduce_context' -> map_reduce_context
[@@unboxed]

and 'a k =
  { run : 'a continuation
  ; ctx : context
  }

let finalize_result body_result finally_result =
  match body_result, finally_result with
  | Ok x, Ok () -> Ok x
  | Error errors, Ok () | Ok _, Error errors -> Error errors
  | Error body_errors, Error finally_errors ->
    Error Appendable_list.(body_errors @ finally_errors)
;;

let finalize_now_result body_result finally =
  match finally () with
  | () -> body_result
  | exception exn ->
    let exn = Exn_with_backtrace.capture exn in
    let errors = Appendable_list.singleton exn in
    (match body_result with
     | Ok _ -> Error errors
     | Error body_errors -> Error Appendable_list.(body_errors @ errors))
;;

let rec continue : type a. a continuation -> a -> eff =
  fun k x ->
  match k with
  | Function f -> f x
  | Map (f, k) -> continue k (f x)
  | Map2 (f, g, k) -> continue k (g (f x))
  | Map3 (f, g, h, k) -> continue k (h (g (f x)))
  | Bind (f, k) -> Run (f x, k)
  | Bind_result (f, k) ->
    (match x with
     | Ok x -> Run (f x, k)
     | Error _ as error -> continue k error)
  | Apply (f, y, k) -> Run (f x y, k)
  | Apply_map (f, y, k) -> continue k (f x y)
  | Apply_map2 (f, y, z, k) -> continue k (f x y z)
  | Unwind_to k -> Unwind (k, x)
  | Unwind_map_reduce_to k -> Unwind_map_reduce (k, Ok x)
  | Parallel_unit_complete (running, k) ->
    decr running;
    if !running = 0 then continue k () else End_of_fiber ()
  | Map_reduce_complete state ->
    state.current <- state.combine state.current x;
    let running = state.running - 1 in
    state.running <- running;
    if running = 0 then continue state.k state.current else End_of_fiber ()
  | Array_map_complete (state, i) -> complete_array_map state i x
  | Fork_join_left (state, k) ->
    (match !state with
     | Nothing_yet ->
       state := Got_a x;
       End_of_fiber ()
     | Got_a _ -> Code_error.raise "Fiber.fork_and_join: left branch completed twice" []
     | Got_b b -> continue k (x, b))
  | Fork_join_right (state, k) ->
    (match !state with
     | Nothing_yet ->
       state := Got_b x;
       End_of_fiber ()
     | Got_a a -> continue k (a, x)
     | Got_b _ -> Code_error.raise "Fiber.fork_and_join: right branch completed twice" [])
  | Resume_many (suspended, k) ->
    (match suspended with
     | [] -> continue k ()
     | suspended :: rest -> Resume (suspended, (), Resume_many (rest, k)))
  | Unreachable -> Nothing.unreachable_code x
  | Never_called ->
    Code_error.raise "Fiber.Core.continue: Never_called continuation invoked" []
  | Accumulate_error map_reduce_context ->
    map_reduce_context.errors <- map_reduce_context.combine map_reduce_context.errors x;
    End_of_map_reduce_error_handler map_reduce_context
  | Collect_errors_complete k ->
    continue
      k
      (match x with
       | Ok x -> Ok x
       | Error errors -> Error (Appendable_list.to_list errors))
  | Finalize_body_complete (finally, k) -> Run_finally (finally, x, k)
  | Finalize_now_complete (finally, k) ->
    (match finalize_now_result x finally with
     | Ok x -> continue k x
     | Error errors -> Reraise_all (Appendable_list.to_list errors))
  | Finalize_finally_complete (body_result, k) ->
    (match finalize_result body_result x with
     | Ok x -> continue k x
     | Error errors -> Reraise_all (Appendable_list.to_list errors))

and complete_array_map : 'a. 'a array_map_state -> int -> 'a -> eff =
  fun state i x ->
  let { results; len; running; k } = state in
  let a =
    match !results with
    | [||] ->
      let a = Array.make len x in
      results := a;
      a
    | a ->
      a.(i) <- x;
      a
  in
  decr running;
  if !running = 0 then continue k a else End_of_fiber ()
;;

let return x = Return_t x

let[@inline] is_return = function
  | Return_t _ -> true
  | _ -> false
;;

let[@inline] peek_return = function
  | Return_t x -> Some x
  | _ -> None
;;

let bind t ~f = Bind_t (t, f)
let bind_apply t f x = Bind_apply_t (t, f, x)
let bind_result t ~f = Bind_result_t (t, f)

let[@inline] map t ~f =
  match t with
  | Map_t (t, g) -> Map2_t (t, g, f)
  | Map2_t (t, g, h) -> Map3_t (t, g, h, f)
  | t -> Map_t (t, f)
;;

let[@inline] ignore = function
  | Return_t _ -> Return_t ()
  | t -> map t ~f:ignore
;;

let with_error_handler f ~on_error = With_error_handler_t (f, on_error)
let map_reduce_errors m ~on_error f = Map_reduce_errors_t (m, on_error, f)
let suspend f = Suspend_t f
let end_of_fiber = End_of_fiber ()

let apply f x =
  try f x with
  | exn ->
    let exn = Exn_with_backtrace.capture exn in
    Reraise exn
;;

let apply2 f x y =
  try f x y with
  | exn ->
    let exn = Exn_with_backtrace.capture exn in
    Reraise exn
;;

let rec eval : type a. a t -> a continuation -> eff =
  fun t k ->
  match t with
  | Return_t x -> continue k x
  | Map_t (t, f) -> eval t (Map (f, k))
  | Map2_t (t, f, g) -> eval t (Map2 (f, g, k))
  | Map3_t (t, f, g, h) -> eval t (Map3 (f, g, h, k))
  | Bind_t (t, f) -> eval t (Bind (f, k))
  | Bind_apply_t (t, f, x) -> eval t (Apply (f, x, k))
  | Bind_result_t (t, f) -> eval t (Bind_result (f, k))
  | Thunk_t f -> eval (f ()) k
  | Thunk_apply_t (f, x) -> eval (f x) k
  | With_error_handler_t (f, on_error) -> With_error_handler (on_error, f, k)
  | Map_reduce_errors_t (m, on_error, f) -> Map_reduce_errors (m, on_error, f, k)
  | Collect_errors_t f -> Run_collect_errors (f, k)
  | Finalize_t (f, finally) -> Run_finalize (f, finally, k)
  | Finalize_now_t (f, finally) -> Run_finalize_now (f, finally, k)
  | Suspend_t f -> Suspend (f, k)
  | Reraise_all_t exns ->
    (match exns with
     | [] -> Never ()
     | [ exn ] -> Exn_with_backtrace.reraise exn
     | _ -> Reraise_all exns)
  | Ivar_read_t ivar ->
    (match ivar.state with
     | Full x -> continue k x
     | Empty_with_readers _ | Empty -> Read_ivar (ivar, k))
  | Ivar_fill_t (ivar, x) ->
    (match ivar.state with
     | Empty ->
       ivar.state <- Full x;
       continue k ()
     | Full _ | Empty_with_readers _ -> Fill_ivar (ivar, x, k))
  | Get_var_t key -> Get_var (key, k)
  | Set_var_t (key, value, f) -> Set_var (key, value, f, k)
  | Update_var_t (key, f, body) -> Update_var (key, f, body, k)
  | Get_apply_map_t (key, f, x) -> Get_var (key, Apply_map (f, x, k))
  | Get_apply_map2_t (key, f, x, y) -> Get_var (key, Apply_map2 (f, x, y, k))
  | Set_apply_t (key, value, f, x) -> Set_var_apply (key, value, f, x, k)
  | Update_apply_t (key, f, body, x) -> Update_var_apply (key, f, body, x, k)
  | Primitive_t (f, x) -> f x k
  | Primitive2_t (f, x, y) -> f x y k
  | Primitive4_t (f, w, x, y, z) -> f w x y z k
;;

let primitive f x = Primitive_t (f, x)
let primitive2 f x y = Primitive2_t (f, x, y)
let primitive4 f w x y z = Primitive4_t (f, w, x, y, z)

let eval_t t k =
  try eval t k with
  | exn -> Reraise (Exn_with_backtrace.capture exn)
;;

let apply_t f x k =
  try eval (f x) k with
  | exn -> Reraise (Exn_with_backtrace.capture exn)
;;

let rec nfork x l f =
  match l with
  | [] -> f x
  | y :: l ->
    (* Manually inline [fork] because the compiler is unfortunately
       not getting rid of the closures. *)
    (match apply f x with
     | End_of_fiber () -> nfork y l f
     | eff -> Fork (eff, Nfork_work (y, l, f)))
;;

let rec nforki_from i x l f =
  match l with
  | [] -> f i x
  | y :: l ->
    (match apply2 f i x with
     | End_of_fiber () -> nforki_from (i + 1) y l f
     | eff -> Fork (eff, Nforki_work (i + 1, y, l, f)))
;;

let rec nfork_seq left_over x (seq : _ Seq.t) f =
  match seq () with
  | Nil -> f x
  | Cons (y, seq) ->
    incr left_over;
    (match apply f x with
     | End_of_fiber () -> nfork_seq left_over y seq f
     | eff -> Fork (eff, Nfork_seq_work (left_over, y, seq, f)))
;;

let make_failed_map_reduce_state acc combine =
  let state = { current = acc; running = 2; combine; k = Never_called } in
  state, Map_reduce_complete state
;;

let rec run_map_reduce_rest state complete l f =
  match l with
  | [] ->
    let running = state.running - 1 in
    state.running <- running;
    if running = 0 then continue state.k state.current else End_of_fiber ()
  | x :: rest ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       (match rest with
        | [] -> Reraise exn
        | _ :: _ ->
          state.running <- state.running + 1;
          Fork (Reraise exn, Map_reduce_rest_work (state, complete, rest, f)))
     | Return_t v ->
       (match state.combine state.current v with
        | exception exn ->
          let exn = Exn_with_backtrace.capture exn in
          (match rest with
           | [] -> Reraise exn
           | _ :: _ ->
             state.running <- state.running + 1;
             Fork (Reraise exn, Map_reduce_rest_work (state, complete, rest, f)))
        | acc ->
          state.current <- acc;
          run_map_reduce_rest state complete rest f)
     | t ->
       (match rest with
        | [] -> eval_t t complete
        | _ :: _ ->
          state.running <- state.running + 1;
          (match eval_t t complete with
           | End_of_fiber () -> run_map_reduce_rest state complete rest f
           | eff -> Fork (eff, Map_reduce_rest_work (state, complete, rest, f)))))
;;

let rec run_map_reduce_array_rest state complete a i len f =
  if i = len
  then (
    let running = state.running - 1 in
    state.running <- running;
    if running = 0 then continue state.k state.current else End_of_fiber ())
  else (
    let next = i + 1 in
    match f a.(i) with
    | exception exn ->
      let exn = Exn_with_backtrace.capture exn in
      if next = len
      then Reraise exn
      else (
        state.running <- state.running + 1;
        Fork (Reraise exn, Map_reduce_array_rest_work (state, complete, a, next, len, f)))
    | Return_t v ->
      (match state.combine state.current v with
       | exception exn ->
         let exn = Exn_with_backtrace.capture exn in
         if next = len
         then Reraise exn
         else (
           state.running <- state.running + 1;
           Fork
             (Reraise exn, Map_reduce_array_rest_work (state, complete, a, next, len, f)))
       | acc ->
         state.current <- acc;
         run_map_reduce_array_rest state complete a next len f)
    | t ->
      if next = len
      then eval_t t complete
      else (
        state.running <- state.running + 1;
        match eval_t t complete with
        | End_of_fiber () -> run_map_reduce_array_rest state complete a next len f
        | eff -> Fork (eff, Map_reduce_array_rest_work (state, complete, a, next, len, f))))
;;

let rec run_map_reduce_seq_rest state complete x (seq : _ Seq.t) f =
  match seq () with
  | Nil ->
    (match f x with
     | exception exn -> Reraise (Exn_with_backtrace.capture exn)
     | Return_t v ->
       (match state.combine state.current v with
        | exception exn -> Reraise (Exn_with_backtrace.capture exn)
        | acc ->
          state.current <- acc;
          let running = state.running - 1 in
          state.running <- running;
          if running = 0 then continue state.k state.current else End_of_fiber ())
     | t -> eval_t t complete)
  | Cons (y, seq) ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       state.running <- state.running + 1;
       Fork (Reraise exn, Map_reduce_seq_rest_work (state, complete, y, seq, f))
     | Return_t v ->
       (match state.combine state.current v with
        | exception exn ->
          let exn = Exn_with_backtrace.capture exn in
          state.running <- state.running + 1;
          Fork (Reraise exn, Map_reduce_seq_rest_work (state, complete, y, seq, f))
        | acc ->
          state.current <- acc;
          run_map_reduce_seq_rest state complete y seq f)
     | t ->
       state.running <- state.running + 1;
       (match eval_t t complete with
        | End_of_fiber () -> run_map_reduce_seq_rest state complete y seq f
        | eff -> Fork (eff, Map_reduce_seq_rest_work (state, complete, y, seq, f))))
;;

let discard_unit_k : unit continuation = Function (fun () -> End_of_fiber ())

let rec run_parallel_iter_discard l f =
  match l with
  | [] -> End_of_fiber ()
  | x :: rest ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       (match rest with
        | [] -> Reraise exn
        | _ :: _ ->
          Fork (Reraise exn, Function_work (fun () -> run_parallel_iter_discard rest f)))
     | Return_t () -> run_parallel_iter_discard rest f
     | t ->
       (match rest with
        | [] -> eval_t t discard_unit_k
        | _ :: _ ->
          (match eval_t t discard_unit_k with
           | End_of_fiber () -> run_parallel_iter_discard rest f
           | eff -> Fork (eff, Function_work (fun () -> run_parallel_iter_discard rest f)))))
;;

let rec run_parallel_iter_rest left_over complete l f k =
  match l with
  | [] ->
    decr left_over;
    if !left_over = 0 then continue k () else End_of_fiber ()
  | x :: rest ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       (match rest with
        | [] -> Reraise exn
        | _ :: _ ->
          Fork (Reraise exn, Function_work (fun () -> run_parallel_iter_discard rest f)))
     | Return_t () -> run_parallel_iter_rest left_over complete rest f k
     | t ->
       (match rest with
        | [] -> eval_t t complete
        | _ :: _ ->
          incr left_over;
          (match eval_t t complete with
           | End_of_fiber () -> run_parallel_iter_rest left_over complete rest f k
           | eff -> Fork (eff, Parallel_iter_rest_work (left_over, complete, rest, f, k)))))
;;

let rec run_parallel_iter_seq_discard_elem x (seq : _ Seq.t) f =
  match seq () with
  | Nil ->
    (match f x with
     | exception exn -> Reraise (Exn_with_backtrace.capture exn)
     | Return_t () -> End_of_fiber ()
     | t -> eval_t t discard_unit_k)
  | Cons (y, seq) ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       Fork
         ( Reraise exn
         , Function_work (fun () -> run_parallel_iter_seq_discard_elem y seq f) )
     | Return_t () -> run_parallel_iter_seq_discard_elem y seq f
     | t ->
       (match eval_t t discard_unit_k with
        | End_of_fiber () -> run_parallel_iter_seq_discard_elem y seq f
        | eff ->
          Fork (eff, Function_work (fun () -> run_parallel_iter_seq_discard_elem y seq f))))
;;

let run_parallel_iter_seq_discard (seq : _ Seq.t) f =
  match seq () with
  | Nil -> End_of_fiber ()
  | Cons (x, seq) -> run_parallel_iter_seq_discard_elem x seq f
;;

let rec run_parallel_iter_seq_rest left_over complete x (seq : _ Seq.t) f k =
  match seq () with
  | Nil ->
    (match f x with
     | exception exn -> Reraise (Exn_with_backtrace.capture exn)
     | Return_t () ->
       decr left_over;
       if !left_over = 0 then continue k () else End_of_fiber ()
     | t -> eval_t t complete)
  | Cons (y, seq) ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       Fork
         ( Reraise exn
         , Function_work (fun () -> run_parallel_iter_seq_discard_elem y seq f) )
     | Return_t () -> run_parallel_iter_seq_rest left_over complete y seq f k
     | t ->
       incr left_over;
       (match eval_t t complete with
        | End_of_fiber () -> run_parallel_iter_seq_rest left_over complete y seq f k
        | eff ->
          Fork (eff, Parallel_iter_seq_rest_work (left_over, complete, y, seq, f, k))))
;;

let run_work = function
  | Function_work f -> f ()
  | Nfork_work (x, l, f) -> nfork x l f
  | Nforki_work (i, x, l, f) -> nforki_from i x l f
  | Nfork_seq_work (left_over, x, seq, f) -> nfork_seq left_over x seq f
  | Apply_thunk_work (f, k) -> apply_t f () k
  | Parallel_iter_rest_work (left_over, complete, l, f, k) ->
    run_parallel_iter_rest left_over complete l f k
  | Parallel_iter_seq_rest_work (left_over, complete, x, seq, f, k) ->
    run_parallel_iter_seq_rest left_over complete x seq f k
  | Map_reduce_rest_work (state, complete, l, f) -> run_map_reduce_rest state complete l f
  | Map_reduce_array_rest_work (state, complete, a, i, len, f) ->
    run_map_reduce_array_rest state complete a i len f
  | Map_reduce_seq_rest_work (state, complete, x, seq, f) ->
    run_map_reduce_seq_rest state complete x seq f
;;

let rec run_parallel_iter_seq (seq : _ Seq.t) f k =
  match seq () with
  | Nil -> continue k ()
  | Cons (x, seq) ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       Fork (Reraise exn, Function_work (fun () -> run_parallel_iter_seq_discard seq f))
     | Return_t () -> run_parallel_iter_seq seq f k
     | t ->
       (match seq () with
        | exception exn ->
          let exn = Exn_with_backtrace.capture exn in
          Fork (Reraise exn, Function_work (fun () -> eval_t t discard_unit_k))
        | Nil -> eval_t t k
        | Cons (y, seq) ->
          let left_over = ref 2 in
          let complete = Parallel_unit_complete (left_over, k) in
          (match eval_t t complete with
           | End_of_fiber () -> run_parallel_iter_seq (fun () -> Seq.Cons (y, seq)) f k
           | eff ->
             Fork (eff, Parallel_iter_seq_rest_work (left_over, complete, y, seq, f, k)))))
;;

let parallel_iter_seq seq ~f = primitive2 run_parallel_iter_seq seq f

let rec run_map_reduce_seq_loop_elem acc x (seq : _ Seq.t) f combine k =
  match f x with
  | exception exn ->
    let exn = Exn_with_backtrace.capture exn in
    (match seq () with
     | exception seq_exn ->
       let seq_exn = Exn_with_backtrace.capture seq_exn in
       Fork (Reraise exn, Function_work (fun () -> Reraise seq_exn))
     | Nil -> Reraise exn
     | Cons (y, seq) ->
       let state, complete = make_failed_map_reduce_state acc combine in
       Fork (Reraise exn, Map_reduce_seq_rest_work (state, complete, y, seq, f)))
  | Return_t v ->
    (match combine acc v with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       (match seq () with
        | exception seq_exn ->
          let seq_exn = Exn_with_backtrace.capture seq_exn in
          Fork (Reraise exn, Function_work (fun () -> Reraise seq_exn))
        | Nil -> Reraise exn
        | Cons (y, seq) ->
          let state, complete = make_failed_map_reduce_state acc combine in
          Fork (Reraise exn, Map_reduce_seq_rest_work (state, complete, y, seq, f)))
     | acc -> run_map_reduce_seq_loop acc seq f combine k)
  | t ->
    (match seq () with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       let _state, complete = make_failed_map_reduce_state acc combine in
       Fork (Reraise exn, Function_work (fun () -> eval_t t complete))
     | Nil -> eval_t t (Map ((fun v -> combine acc v), k))
     | Cons (y, seq) ->
       let state = { current = acc; running = 2; combine; k } in
       let complete = Map_reduce_complete state in
       (match eval_t t complete with
        | End_of_fiber () -> run_map_reduce_seq_loop_elem state.current y seq f combine k
        | eff -> Fork (eff, Map_reduce_seq_rest_work (state, complete, y, seq, f))))

and run_map_reduce_seq_loop acc (seq : _ Seq.t) f combine k =
  match seq () with
  | Nil -> continue k acc
  | Cons (x, seq) -> run_map_reduce_seq_loop_elem acc x seq f combine k
;;

let run_map_reduce_seq (seq : _ Seq.t) f empty combine k =
  match seq () with
  | Nil -> continue k empty
  | Cons (x, seq) ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       (match seq () with
        | exception seq_exn ->
          let seq_exn = Exn_with_backtrace.capture seq_exn in
          Fork (Reraise exn, Function_work (fun () -> Reraise seq_exn))
        | Nil -> Reraise exn
        | Cons (y, seq) ->
          let state, complete = make_failed_map_reduce_state empty combine in
          Fork (Reraise exn, Map_reduce_seq_rest_work (state, complete, y, seq, f)))
     | Return_t v ->
       (match seq () with
        | Nil -> continue k v
        | Cons (y, seq) ->
          (match combine empty v with
           | exception exn ->
             let exn = Exn_with_backtrace.capture exn in
             let state, complete = make_failed_map_reduce_state empty combine in
             Fork (Reraise exn, Map_reduce_seq_rest_work (state, complete, y, seq, f))
           | acc -> run_map_reduce_seq_loop_elem acc y seq f combine k))
     | t ->
       (match seq () with
        | exception exn ->
          let exn = Exn_with_backtrace.capture exn in
          let _state, complete = make_failed_map_reduce_state empty combine in
          Fork (Reraise exn, Function_work (fun () -> eval_t t complete))
        | Nil -> eval_t t k
        | Cons (y, seq) ->
          let state = { current = empty; running = 2; combine; k } in
          let complete = Map_reduce_complete state in
          (match eval_t t complete with
           | End_of_fiber () ->
             run_map_reduce_seq_loop_elem state.current y seq f combine k
           | eff -> Fork (eff, Map_reduce_seq_rest_work (state, complete, y, seq, f)))))
;;

let map_reduce_seq seq ~f ~empty ~combine =
  primitive4 run_map_reduce_seq seq f empty combine
;;

let rec run_map_reduce_array_loop acc a i len f combine k =
  if i = len
  then continue k acc
  else (
    let next = i + 1 in
    match f a.(i) with
    | exception exn ->
      let exn = Exn_with_backtrace.capture exn in
      if next = len
      then Reraise exn
      else (
        let state, complete = make_failed_map_reduce_state acc combine in
        Fork (Reraise exn, Map_reduce_array_rest_work (state, complete, a, next, len, f)))
    | Return_t v ->
      (match combine acc v with
       | exception exn ->
         let exn = Exn_with_backtrace.capture exn in
         if next = len
         then Reraise exn
         else (
           let state, complete = make_failed_map_reduce_state acc combine in
           Fork
             (Reraise exn, Map_reduce_array_rest_work (state, complete, a, next, len, f)))
       | acc -> run_map_reduce_array_loop acc a next len f combine k)
    | t ->
      if next = len
      then eval_t t (Map ((fun v -> combine acc v), k))
      else (
        let state = { current = acc; running = 2; combine; k } in
        let complete = Map_reduce_complete state in
        match eval_t t complete with
        | End_of_fiber () ->
          run_map_reduce_array_loop state.current a next len f combine k
        | eff -> Fork (eff, Map_reduce_array_rest_work (state, complete, a, next, len, f))))
;;

let run_map_reduce_array a f empty combine k =
  match Array.length a with
  | 0 -> continue k empty
  | 1 ->
    (match f a.(0) with
     | exception exn -> Reraise (Exn_with_backtrace.capture exn)
     | Return_t v -> continue k v
     | t -> eval_t t k)
  | len -> run_map_reduce_array_loop empty a 0 len f combine k
;;

let map_reduce_array a ~f ~empty ~combine =
  primitive4 run_map_reduce_array a f empty combine
;;

let rec run_map_reduce_loop acc l f combine k =
  match l with
  | [] -> continue k acc
  | x :: rest ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       (match rest with
        | [] -> Reraise exn
        | _ :: _ ->
          let state, complete = make_failed_map_reduce_state acc combine in
          Fork (Reraise exn, Map_reduce_rest_work (state, complete, rest, f)))
     | Return_t v ->
       (match combine acc v with
        | exception exn ->
          let exn = Exn_with_backtrace.capture exn in
          (match rest with
           | [] -> Reraise exn
           | _ :: _ ->
             let state, complete = make_failed_map_reduce_state acc combine in
             Fork (Reraise exn, Map_reduce_rest_work (state, complete, rest, f)))
        | acc -> run_map_reduce_loop acc rest f combine k)
     | t ->
       (match rest with
        | [] -> eval_t t (Map ((fun v -> combine acc v), k))
        | _ :: _ ->
          let state = { current = acc; running = 2; combine; k } in
          let complete = Map_reduce_complete state in
          (match eval_t t complete with
           | End_of_fiber () -> run_map_reduce_loop state.current rest f combine k
           | eff -> Fork (eff, Map_reduce_rest_work (state, complete, rest, f)))))
;;

let run_map_reduce l f empty combine k =
  match l with
  | [] -> continue k empty
  | [ x ] ->
    (match f x with
     | exception exn -> Reraise (Exn_with_backtrace.capture exn)
     | Return_t v -> continue k v
     | t -> eval_t t k)
  | _ :: _ -> run_map_reduce_loop empty l f combine k
;;

let map_reduce l ~f ~empty ~combine = primitive4 run_map_reduce l f empty combine

let run_fork_and_join fa fb k =
  match fa () with
  | exception exn ->
    let exn = Exn_with_backtrace.capture exn in
    Fork (Reraise exn, Apply_thunk_work (fb, Function (fun _ -> End_of_fiber ())))
  | Return_t a ->
    (match fb () with
     | exception exn -> Reraise (Exn_with_backtrace.capture exn)
     | Return_t b -> continue k (a, b)
     | tb -> eval_t tb (Map ((fun b -> a, b), k)))
  | ta ->
    let state = ref Nothing_yet in
    let ka = Fork_join_left (state, k) in
    (match eval_t ta ka with
     | End_of_fiber () ->
       (match !state with
        | Got_a a ->
          (match fb () with
           | exception exn -> Reraise (Exn_with_backtrace.capture exn)
           | Return_t b -> continue k (a, b)
           | tb -> eval_t tb (Map ((fun b -> a, b), k)))
        | Nothing_yet | Got_b _ -> apply_t fb () (Fork_join_right (state, k)))
     | eff -> Fork (eff, Apply_thunk_work (fb, Fork_join_right (state, k))))
;;

let fork_and_join fa fb = primitive2 run_fork_and_join fa fb

let run_fork_and_join_unit fa fb k =
  match fa () with
  | exception exn ->
    let exn = Exn_with_backtrace.capture exn in
    Fork (Reraise exn, Apply_thunk_work (fb, Function (fun _ -> End_of_fiber ())))
  | Return_t () -> apply_t fb () k
  | ta ->
    let state = ref Nothing_yet in
    let pair = Map (snd, k) in
    let ka = Fork_join_left (state, pair) in
    (match eval_t ta ka with
     | End_of_fiber () ->
       (match !state with
        | Got_a () -> apply_t fb () k
        | Nothing_yet | Got_b _ -> apply_t fb () (Fork_join_right (state, pair)))
     | eff -> Fork (eff, Apply_thunk_work (fb, Fork_join_right (state, pair))))
;;

let fork_and_join_unit fa fb = primitive2 run_fork_and_join_unit fa fb

let rec length_and_rev l len acc =
  match l with
  | [] -> len, acc
  | x :: l -> length_and_rev l (len + 1) (x :: acc)
;;

let length_and_rev l = length_and_rev l 0 []
let reraise_all l = Reraise_all_t l

module Ivar = struct
  type 'a t = 'a ivar

  let create () = { state = Empty }
  let read t = Ivar_read_t t
  let fill t x = Ivar_fill_t (t, x)

  let maybe_fill t x =
    Thunk_t
      (fun () ->
        match t.state with
        | Full _ -> Return_t ()
        | Empty | Empty_with_readers _ -> Ivar_fill_t (t, x))
  ;;

  let create_full a = { state = Full a }

  let peek t =
    match t.state with
    | Empty | Empty_with_readers _ -> None
    | Full x -> Some x
  ;;
end

module Var = struct
  let get (key : 'a Var_map.Key.t) : 'a t = Get_var_t key

  let set (key : 'a Var_map.Key.t) (value : 'a) (fiber : unit -> 'b t) : 'b t =
    Set_var_t (key, value, fiber)
  ;;

  let get_exn (key : 'a option Var_map.Key.t) : 'a t =
    map (get key) ~f:(function
      | None -> failwith "Fiber.Var.get_exn"
      | Some value -> value)
  ;;

  let update (key : 'a Var_map.Key.t) ~(f : 'a -> 'a) (fiber : unit -> 'b t) : 'b t =
    Update_var_t (key, f, fiber)
  ;;

  let get_apply_map (key : 'a Var_map.Key.t) (f : 'a -> 'b -> 'c) (x : 'b) : 'c t =
    Get_apply_map_t (key, f, x)
  ;;

  let get_apply_map2 (key : 'a Var_map.Key.t) (f : 'a -> 'b -> 'c -> 'd) (x : 'b) (y : 'c)
    : 'd t
    =
    Get_apply_map2_t (key, f, x, y)
  ;;

  let set_apply (key : 'a Var_map.Key.t) (value : 'a) (f : 'b -> 'c t) (x : 'b) : 'c t =
    Set_apply_t (key, value, f, x)
  ;;

  let update_apply (key : 'a Var_map.Key.t) ~(f : 'a -> 'a) (g : 'b -> 'c t) (x : 'b)
    : 'c t
    =
    Update_apply_t (key, f, g, x)
  ;;

  include Var_map.Key
end

let of_thunk f = Thunk_t f
let of_thunk_apply f x = Thunk_apply_t (f, x)

module O = struct
  let ( >>> ) a b =
    match a with
    | Return_t () -> b
    | a -> bind a ~f:(fun () -> b)
  ;;

  let ( >>= ) t f = bind t ~f
  let ( >>| ) t f = map t ~f
  let ( let+ ) = ( >>| )
  let ( let* ) = ( >>= )

  let ( and* ) a b =
    match a, b with
    | Return_t x, Return_t y -> Return_t (x, y)
    | Return_t x, b -> map b ~f:(fun y -> x, y)
    | a, Return_t y -> map a ~f:(fun x -> x, y)
    | a, b -> fork_and_join (fun () -> a) (fun () -> b)
  ;;

  let ( and+ ) = ( and* )
end

open O

let both a b =
  match a, b with
  | Return_t x, Return_t y -> Return_t (x, y)
  | Return_t x, b -> map b ~f:(fun y -> x, y)
  | a, Return_t y -> map a ~f:(fun x -> x, y)
  | a, b ->
    let* x = a in
    let* y = b in
    return (x, y)
;;

let rec run_sequential_map_loop acc l f k =
  match l with
  | [] -> continue k (List.rev acc)
  | x :: rest ->
    (match f x with
     | Return_t y -> run_sequential_map_loop (y :: acc) rest f k
     | t ->
       (match rest with
        | [] -> Run (t, Map ((fun y -> List.rev (y :: acc)), k))
        | _ :: _ ->
          Run
            ( t
            , Bind ((fun y -> Primitive4_t (run_sequential_map_cont, y, acc, rest, f)), k)
            )))

and run_sequential_map_cont y acc rest f k = run_sequential_map_loop (y :: acc) rest f k

let run_sequential_map l f k =
  match l with
  | [] -> continue k []
  | [ x ] ->
    (match f x with
     | Return_t y -> continue k [ y ]
     | t -> Run (t, Map ((fun y -> [ y ]), k)))
  | _ :: _ -> run_sequential_map_loop [] l f k
;;

let sequential_map l ~f =
  match l with
  | [] -> Return_t []
  | _ :: _ -> primitive2 run_sequential_map l f
;;

let rec run_sequential_iter l f k =
  match l with
  | [] -> continue k ()
  | x :: rest ->
    (match f x with
     | Return_t () -> run_sequential_iter rest f k
     | t ->
       (match rest with
        | [] -> Run (t, k)
        | _ :: _ -> Run (t, Bind ((fun () -> primitive2 run_sequential_iter rest f), k))))
;;

let sequential_iter l ~f =
  match l with
  | [] -> Return_t ()
  | _ :: _ -> primitive2 run_sequential_iter l f
;;

let rec run_parallel_iter l f k =
  match l with
  | [] -> continue k ()
  | x :: rest ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       (match rest with
        | [] -> Reraise exn
        | _ :: _ ->
          Fork (Reraise exn, Function_work (fun () -> run_parallel_iter_discard rest f)))
     | Return_t () -> run_parallel_iter rest f k
     | t ->
       (match rest with
        | [] -> eval_t t k
        | _ :: _ ->
          let left_over = ref 2 in
          let complete = Parallel_unit_complete (left_over, k) in
          (match eval_t t complete with
           | End_of_fiber () -> run_parallel_iter rest f k
           | eff -> Fork (eff, Parallel_iter_rest_work (left_over, complete, rest, f, k)))))
;;

let parallel_iter l ~f = primitive2 run_parallel_iter l f

let array_of_rev_prefix total_len prefix_len = function
  | [] -> [||]
  | x :: xs ->
    let a = Array.make total_len x in
    let rec fill i = function
      | [] -> a
      | y :: ys ->
        a.(i) <- y;
        fill (i - 1) ys
    in
    fill (prefix_len - 2) xs
;;

let discard_tail f y rest =
  let discard_k = Function (fun _ -> End_of_fiber ()) in
  let f' z =
    match f z with
    | exception exn -> Reraise (Exn_with_backtrace.capture exn)
    | Return_t _ -> End_of_fiber ()
    | t -> eval_t t discard_k
  in
  Nfork_work (y, rest, f')
;;

let run_parallel_array_tail n acc t y rest f k =
  let tail_running = List.length rest + 2 in
  let len = n + tail_running in
  let results = ref (array_of_rev_prefix len n acc) in
  let state = { results; len; running = ref tail_running; k } in
  let f' i x =
    match f x with
    | exception exn -> Reraise (Exn_with_backtrace.capture exn)
    | Return_t v -> complete_array_map state i v
    | t -> eval_t t (Array_map_complete (state, i))
  in
  match eval_t t (Array_map_complete (state, n)) with
  | End_of_fiber () -> nforki_from (n + 1) y rest f'
  | eff -> Fork (eff, Nforki_work (n + 1, y, rest, f'))
;;

let rec run_parallel_array_of_list_map_loop n acc l f k =
  match l with
  | [] -> continue k (array_of_rev_prefix n n acc)
  | x :: rest ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       (match rest with
        | [] -> Reraise exn
        | y :: rest -> Fork (Reraise exn, discard_tail f y rest))
     | Return_t v -> run_parallel_array_of_list_map_loop (n + 1) (v :: acc) rest f k
     | t ->
       (match rest with
        | [] ->
          eval_t t (Map ((fun v -> array_of_rev_prefix (n + 1) (n + 1) (v :: acc)), k))
        | y :: rest -> run_parallel_array_tail n acc t y rest f k))
;;

let run_parallel_array_of_list_map l f k =
  match l with
  | [] -> continue k [||]
  | [ x ] ->
    (match f x with
     | exception exn -> Reraise (Exn_with_backtrace.capture exn)
     | Return_t v -> continue k [| v |]
     | t -> eval_t t (Map ((fun v -> [| v |]), k)))
  | _ :: _ -> run_parallel_array_of_list_map_loop 0 [] l f k
;;

let parallel_array_of_list_map l ~f = primitive2 run_parallel_array_of_list_map l f

let rec run_parallel_map_loop n acc l f k =
  match l with
  | [] -> continue k (List.rev acc)
  | x :: rest ->
    (match f x with
     | exception exn ->
       let exn = Exn_with_backtrace.capture exn in
       (match rest with
        | [] -> Reraise exn
        | y :: rest -> Fork (Reraise exn, discard_tail f y rest))
     | Return_t v -> run_parallel_map_loop (n + 1) (v :: acc) rest f k
     | t ->
       (match rest with
        | [] -> eval_t t (Map ((fun v -> List.rev (v :: acc)), k))
        | y :: rest -> run_parallel_array_tail n acc t y rest f (Map (Array.to_list, k))))
;;

let run_parallel_map l f k =
  match l with
  | [] -> continue k []
  | [ x ] ->
    (match f x with
     | exception exn -> Reraise (Exn_with_backtrace.capture exn)
     | Return_t v -> continue k [ v ]
     | t -> eval_t t (Map ((fun v -> [ v ]), k)))
  | _ :: _ -> run_parallel_map_loop 0 [] l f k
;;

let parallel_map l ~f = primitive2 run_parallel_map l f
let all = sequential_map ~f:Fun.id
let all_concurrently = parallel_map ~f:Fun.id
let all_concurrently_unit l = parallel_iter l ~f:Fun.id

let rec run_sequential_iter_seq (seq : _ Seq.t) f k =
  match seq () with
  | Nil -> continue k ()
  | Cons (x, seq) ->
    (match f x with
     | Return_t () -> run_sequential_iter_seq seq f k
     | t -> Run (t, Bind ((fun () -> primitive2 run_sequential_iter_seq seq f), k)))
;;

let sequential_iter_seq seq ~f = primitive2 run_sequential_iter_seq seq f

module Make_parallel_map (S : sig
    type 'a t
    type key

    val empty : _ t
    val is_empty : _ t -> bool
    val to_list : 'a t -> (key * 'a) list
    val mapi : 'a t -> f:(key -> 'a -> 'b) -> 'b t
  end) =
struct
  let parallel_map t ~f =
    if S.is_empty t
    then return S.empty
    else
      let+ a = parallel_array_of_list_map (S.to_list t) ~f:(fun (k, v) -> f k v) in
      let pos = ref 0 in
      S.mapi t ~f:(fun _ _ ->
        let i = !pos in
        pos := i + 1;
        a.(i))
  ;;
end
[@@inline always]

let rec repeat_while : 'a. f:('a -> 'a option t) -> init:'a -> unit t =
  fun ~f ~init ->
  let* result = f init in
  match result with
  | None -> return ()
  | Some init -> repeat_while ~f ~init
;;

module Exns = Monoid.Appendable_list (Exn_with_backtrace)

let collect_error e = return (Appendable_list.singleton e)
let collect_errors f = Collect_errors_t f
let finalize f ~finally = Finalize_t (f, finally)
let finalize_now f ~finally = Finalize_now_t (f, finally)
