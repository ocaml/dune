open Stdune
open Core
open Core.O

(** State of a lazy computation. Note that for efficiency, we have a separate variant for
    successes ([Done]). We don't have one for errors since it doesn't seem worth it; we
    get those from the [Ivar] instead. *)
type 'a state =
  | (* Finished successfully *)
    Done of 'a
  | (* Might still be running *)
    Running of ('a, Exn_with_backtrace.t list) Result.t Ivar.t
  | (* Hasn't been forced yet *)
    Init of (unit -> 'a Core.t)

type 'a t = 'a state ref

let create f = ref (Init f)

let prep t =
  let v = Ivar.create () in
  t := Running v;
  v
;;

let execute t v f =
  let* r = collect_errors f in
  (match r with
   | Ok x -> t := Done x
   | Error _ -> ());
  Ivar.fill v r
;;

let read v =
  let* r = Ivar.read v in
  match r with
  | Ok x -> return x
  | Error exns ->
    (* Subsequent computations will always force the appendable list into a proper list
       and therefore not share this work. For now, this doesn't matter to us. *)
    reraise_all exns
;;

let force t =
  let* () = return () in
  match !t with
  | Done x -> return x
  | Running v -> read v
  | Init f ->
    let v = prep t in
    let* () = execute t v f in
    read v
;;
