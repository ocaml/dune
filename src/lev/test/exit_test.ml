(* CR-soon Alizter: The program should exit. Destroying a loop closes the
   sockets of its wakeup pipe with [close] instead of [closesocket], so Winsock
   still lists their handles. At exit, [Unix] calls [WSACleanup], which operates
   on whatever reused these handles, and blocks if it has a pending read. *)

let child () =
  let pipes = List.init 50 (fun _ -> Unix.pipe ~cloexec:true ()) in
  for _ = 1 to 10 do
    let loop = Lev.Loop.create () in
    let async = Lev.Async.create (fun _ -> ()) in
    Lev.Async.start async loop;
    Lev.Loop.destroy loop
  done;
  (* The duplicates reuse the handles of the sockets *)
  let readers = List.map (fun (r, _) -> Unix.dup ~cloexec:true r) pipes in
  List.iter
    (fun r ->
       let read () = ignore (Unix.read r (Bytes.create 1) 0 1 : int) in
       ignore (Thread.create read () : Thread.t))
    readers;
  (* Let the threads reach their reads *)
  Unix.sleepf 0.2
;;

let parent () =
  let prog = Sys.executable_name in
  let pid =
    Unix.create_process prog [| prog; "child" |] Unix.stdin Unix.stdout Unix.stderr
  in
  let rec wait n =
    match Unix.waitpid [ WNOHANG ] pid with
    | 0, _ when n = 0 ->
      Unix.kill pid Sys.sigkill;
      print_endline "hung at exit"
    | 0, _ ->
      Unix.sleepf 0.1;
      wait (n - 1)
    | _, WEXITED 0 -> print_endline "exited"
    | _ -> print_endline "failed"
  in
  wait 100
;;

let () = if Array.length Sys.argv > 1 then child () else parent ()
