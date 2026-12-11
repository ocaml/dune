open Import
module Svar = Fiber.Svar
module Id = Stdune.Id.Make ()

type job =
  { pid : Pid.t option
  ; description : unit Pp.t
  ; started_at : Time.t
  ; id : Id.t
  ; prog : string
  ; args : string list
  ; dir : string option
  ; targets : string list
  ; job_slots : int
  ; categories : string list
  }

type stop =
  { id : Id.t
  ; elapsed : Time.Span.t
  ; exit_code : int option
  }

type event =
  | Start of job
  | Stop of stop

let max_event_history = 256

type t =
  { stamp : int
  ; current : job Id.Map.t
  ; recent_events : (int * event) list
  ; recent_len : int
  }

let current t = t.current

let jobs =
  Svar.create { stamp = 0; current = Id.Map.empty; recent_events = []; recent_len = 0 }
;;

let update event =
  let open Fiber.O in
  let* () = Fiber.return () in
  let { current; stamp; recent_events; recent_len } = Svar.read jobs in
  let current =
    match event with
    | Start ({ id; _ } as job) ->
      if Id.Map.mem current id
      then Code_error.raise "running job started twice" [ "id", Id.to_dyn id ];
      Id.Map.set current id job
    | Stop { id; _ } ->
      if not (Id.Map.mem current id)
      then
        Code_error.raise
          "running job stopped before it was started"
          [ "id", Id.to_dyn id ];
      Id.Map.remove current id
  in
  let stamp = stamp + 1 in
  let recent_events = (stamp, event) :: recent_events in
  let recent_len = recent_len + 1 in
  let recent_events, recent_len =
    if recent_len > max_event_history * 2
    then (
      match List.truncate ~max_length:max_event_history recent_events with
      | `Truncated xs | `Not_truncated xs -> xs, max_event_history)
    else recent_events, recent_len
  in
  Svar.write jobs { current; stamp; recent_events; recent_len }
;;

let start id pid ~description ~started_at ~prog ~args ~dir ~targets ~job_slots ~categories
  =
  update
    (Start
       { pid
       ; description
       ; started_at
       ; id
       ; prog
       ; args
       ; dir
       ; targets
       ; job_slots
       ; categories
       })
;;

let stop id ~elapsed ~exit_code = update (Stop { id; elapsed; exit_code })

let equal x y =
  x.stamp = y.stamp
  && Id.Map.equal x.current y.current ~equal:(fun _ _ ->
    (* our job id's are unique *)
    true)
;;

let one_event_diff ~last ~now =
  if last.stamp + 1 = now.stamp
  then (
    match now.recent_events with
    | (stamp, event) :: _ when stamp = now.stamp -> Some event
    | _ -> None)
  else None
;;

let events_since ~last ~now =
  let delta = now.stamp - last.stamp in
  if delta < 0
  then None
  else if delta = 0
  then Some []
  else if delta > now.recent_len
  then None
  else (
    let rec take acc remaining = function
      | _ when remaining = 0 -> Some acc
      | (stamp, event) :: rest when stamp > last.stamp ->
        take (event :: acc) (remaining - 1) rest
      | _ -> None
    in
    take [] delta now.recent_events)
;;
