open Stdune
open Core
open Core.O

type waiting =
  { weight : int
  ; ivar : unit Ivar.t
  }

type t =
  { mutable size : int
  ; mutable running : int
  ; waiting : waiter Queue.t
  }

and slot =
  { throttle : t
  ; weight : int
  ; mutable state : state
  }

and state =
  | Released
  | Waiting of slot_waiter
  | Acquired

and waiter =
  | Anonymous of waiting
  | Slot of slot_waiter

and slot_waiter =
  { slot : slot
  ; ready : [ `Ok | `Cancelled ] Ivar.t
  }

let check_size ~op size =
  if size < 0 then Code_error.raise (op ^ ": negative size") [ "size", Dyn.int size ]
;;

let release_running t weight =
  if t.running < weight
  then
    Code_error.raise
      "Fiber.Throttle: running count underflow"
      [ "running", Dyn.int t.running; "weight", Dyn.int weight ];
  t.running <- t.running - weight
;;

let create size =
  check_size ~op:"Fiber.Throttle.create" size;
  { size; running = 0; waiting = Queue.create () }
;;

let size t = t.size
let running t = t.running

let rec restart t =
  if t.running >= t.size
  then return ()
  else (
    match Queue.pop t.waiting with
    | None -> return ()
    | Some (Slot waiter) when Ivar.peek waiter.ready = Some `Cancelled -> restart t
    | Some (Anonymous { weight; ivar }) ->
      t.running <- t.running + weight;
      let* () = Ivar.fill ivar () in
      restart t
    | Some (Slot waiter) ->
      (match waiter.slot.state with
       | Waiting _ -> waiter.slot.state <- Acquired
       | Released | Acquired ->
         Code_error.raise "Fiber.Throttle: waiter slot not in Waiting state" []);
      t.running <- t.running + waiter.slot.weight;
      let* () = Ivar.fill waiter.ready `Ok in
      restart t)
;;

let resize t n =
  check_size ~op:"Fiber.Throttle.resize" n;
  t.size <- n;
  restart t
;;

module Slot = struct
  type t = slot

  let create throttle ~size =
    check_size ~op:"Fiber.Throttle.Slot.create" size;
    { throttle; weight = min size throttle.size; state = Released }
  ;;

  let release t =
    let* () = return () in
    let state = t.state in
    t.state <- Released;
    match state with
    | Released -> return ()
    | Acquired ->
      release_running t.throttle t.weight;
      restart t.throttle
    | Waiting waiter ->
      let* () = Ivar.fill waiter.ready `Cancelled in
      restart t.throttle
  ;;

  let wait_for_slot ?cancellation t waiter =
    match cancellation with
    | None -> Ivar.read waiter.ready
    | Some cancel ->
      let+ res, outcome =
        Cancel.with_handler
          cancel
          ~on_cancel:(fun () -> release t)
          (fun () -> Ivar.read waiter.ready)
      in
      (match outcome with
       | Cancel.Cancelled () -> `Cancelled
       | Not_cancelled -> res)
  ;;

  let acquire ?cancellation t =
    let* () = return () in
    match t.state with
    | Acquired -> return `Ok
    | Waiting waiter ->
      (match cancellation with
       | Some cancel when Cancel.fired cancel ->
         let+ () = release t in
         `Cancelled
       | None | Some _ -> wait_for_slot ?cancellation t waiter)
    | Released ->
      (match cancellation with
       | Some cancel when Cancel.fired cancel -> return `Cancelled
       | None | Some _ ->
         let throttle = t.throttle in
         if Queue.is_empty throttle.waiting && throttle.running < throttle.size
         then (
           throttle.running <- throttle.running + t.weight;
           t.state <- Acquired;
           return `Ok)
         else (
           let waiter = { slot = t; ready = Ivar.create () } in
           t.state <- Waiting waiter;
           Queue.push throttle.waiting (Slot waiter);
           wait_for_slot ?cancellation t waiter))
  ;;
end

let run t ~size ~f =
  check_size ~op:"Fiber.Throttle.run" size;
  let weight = min size t.size in
  finalize
    ~finally:(fun () ->
      release_running t weight;
      restart t)
    (fun () ->
       if Queue.is_empty t.waiting && t.running < t.size
       then (
         t.running <- t.running + weight;
         f ())
       else (
         let ivar = Ivar.create () in
         Queue.push t.waiting (Anonymous { weight; ivar });
         let* () = Ivar.read ivar in
         f ()))
;;

let run_cancellable t ~size ~cancellation ~f =
  let* () = return () in
  if Cancel.fired cancellation
  then return `Cancelled
  else (
    let slot = Slot.create t ~size in
    Slot.acquire ~cancellation slot
    >>= function
    | `Cancelled -> return `Cancelled
    | `Ok ->
      finalize
        ~finally:(fun () -> Slot.release slot)
        (fun () ->
           if Cancel.fired cancellation
           then return `Cancelled
           else
             let+ res = f () in
             `Ok res))
;;
