(* CR-soon Alizter: The program should not abort. Watching a socket allocates a
   CRT file descriptor, which closing the socket doesn't release. The select
   backend asserts that descriptors are below [FD_SETSIZE], which is 64, but
   Windows only limits the number of sockets passed to select. This makes a
   watch mode server crash after about 60 RPC connections. *)

let child () =
  let loop = Lev.Loop.create () in
  let received = ref 0 in
  for _ = 1 to 100 do
    let r, w = Unix.socketpair ~cloexec:true PF_UNIX SOCK_STREAM 0 in
    let io =
      Lev.Io.create
        (fun _ _ _ -> incr received)
        (Stdune.Fd.unsafe_of_unix_file_descr r)
        (Lev.Io.Event.Set.create ~read:true ())
    in
    Lev.Io.start io loop;
    ignore (Unix.write_substring w "x" 0 1 : int);
    ignore (Lev.Loop.run loop Once : [ `No_more_active_watchers | `Otherwise ]);
    Lev.Io.stop io loop;
    Lev.Io.destroy io;
    Unix.close r;
    Unix.close w
  done;
  Lev.Loop.destroy loop;
  Printf.printf "received %d events\n" !received
;;

let parent () =
  let prog = Sys.executable_name in
  let null = Unix.openfile "NUL" [ O_WRONLY; O_CLOEXEC ] 0 in
  let pid = Unix.create_process prog [| prog; "child" |] Unix.stdin Unix.stdout null in
  match Unix.waitpid [] pid with
  | _, WEXITED 0 -> print_endline "exited"
  | _ -> print_endline "aborted"
;;

let () = if Array.length Sys.argv > 1 then child () else parent ()
