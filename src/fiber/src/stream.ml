open Stdune
open Core
open Core.O

module In = struct
  (* Invariant: once [read] has returned [None], it always returns [None] *)
  type nonrec 'a t =
    { mutable read : unit -> 'a option t
    ; mutable reading : bool
    }

  let create_unchecked read = { read; reading = false }

  let create read =
    let t = { read; reading = false } in
    let read () =
      let+ x = read () in
      if Option.is_none x then t.read <- (fun () -> return None);
      x
    in
    t.read <- read;
    t
  ;;

  let lock t =
    if t.reading then Code_error.raise "Fiber.Stream.In: already reading" [];
    t.reading <- true
  ;;

  let unlock t = t.reading <- false

  let read t =
    lock t;
    let+ x = t.read () in
    unlock t;
    x
  ;;

  let of_list xs =
    let xs = ref xs in
    create_unchecked (fun () ->
      match !xs with
      | [] -> return None
      | x :: xs' ->
        xs := xs';
        return (Some x))
  ;;

  let run_parallel_iter t f k =
    let n = ref 1 in
    let done_ () =
      decr n;
      if !n = 0
      then (
        unlock t;
        continue k ())
      else end_of_fiber
    in
    let rec loop t =
      apply_t
        t.read
        ()
        (Function
           (function
             | None -> done_ ()
             | Some x ->
               incr n;
               (match apply_t f x (Function done_) with
                | End_of_fiber () -> loop t
                | eff -> Fork (eff, Function_work (fun () -> loop t)))))
    in
    lock t;
    loop t
  ;;

  let parallel_iter t ~f = primitive2 run_parallel_iter t f
end
