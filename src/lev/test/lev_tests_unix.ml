open Stdune
open Printf
open Lev

let%expect_test "child" =
  let loop = Loop.default () in
  let stdin, stdin_w = Unix.pipe ~cloexec:true () in
  let stdout_r, stdout = Unix.pipe ~cloexec:true () in
  let stderr_r, stderr = Unix.pipe ~cloexec:true () in
  Unix.close stdin_w;
  Unix.close stdout_r;
  Unix.close stderr_r;
  let stdin = Fd.unsafe_of_unix_file_descr stdin in
  let stdout = Fd.unsafe_of_unix_file_descr stdout in
  let stderr = Fd.unsafe_of_unix_file_descr stderr in
  let prog =
    Bin.which ~path:(Env_path.path Env.initial) "sh" |> Option.value_exn |> Path.to_string
  in
  let pid =
    let args = Array.Immutable.of_list [ "-c"; "exit 42" ] in
    Spawn.spawn ~nice:None ~prog ~argv0:"sh" ~args ~stdin ~stdout ~stderr () |> Pid.to_int
  in
  let child =
    match Child.create with
    | Error `Unimplemented -> assert false
    | Ok create ->
      create
        (fun t ~pid:pid' status ->
           Child.stop t loop;
           (match status with
            | Unix.WEXITED i -> printf "exited with status %d\n" i
            | _ -> assert false);
           assert (pid = pid'))
        (Pid pid)
        Terminate
  in
  Child.start child loop;
  Loop.run_until_done loop;
  [%expect {| exited with status 42 |}]
;;

let%expect_test "read from pipe" =
  let r, w = Unix.pipe () in
  let r = Fd.unsafe_of_unix_file_descr r in
  let w = Fd.unsafe_of_unix_file_descr w in
  Fd.set_nonblock r;
  Fd.set_nonblock w;
  let loop = Loop.create () in
  let io_r =
    Io.create
      (fun io fd events ->
         let b = Bytes.make 1 '0' in
         match Unix.read (Fd.unsafe_to_unix_file_descr fd) b 0 1 with
         | exception Unix.Unix_error (EAGAIN, _, _) -> ()
         | s ->
           assert (Io.Event.Set.mem events Read);
           assert (s = 1);
           printf "read char %s\n" (Bytes.to_string b);
           Fd.close r;
           Io.stop io loop)
      r
      (Io.Event.Set.create ~read:true ())
  in
  let io_w =
    Io.create
      (fun io fd events ->
         assert (Io.Event.Set.mem events Write);
         ignore (Unix.write (Fd.unsafe_to_unix_file_descr fd) (Bytes.make 1 'c') 0 1);
         print_endline "written to pipe";
         Fd.close w;
         Io.stop io loop)
      w
      (Io.Event.Set.create ~write:true ())
  in
  Io.start io_r loop;
  Io.start io_w loop;
  ignore (Loop.run_until_done loop);
  [%expect
    {|
    written to pipe
    read char c |}]
;;

let%expect_test "read when write end closed" =
  let r, w = Unix.pipe ~cloexec:true () in
  Unix.close w;
  let r = Fd.unsafe_of_unix_file_descr r in
  Fd.set_nonblock r;
  let loop = Loop.create ~flags:(Loop.Flag.Set.singleton (Backend Select)) () in
  let io_r =
    Io.create
      (fun io fd _events ->
         let b = Bytes.make 1 '0' in
         match Unix.read (Fd.unsafe_to_unix_file_descr fd) b 0 1 with
         | exception Unix.Unix_error (EAGAIN, _, _) -> assert false
         | 0 ->
           Lev.Io.stop io loop;
           print_endline "read 0 bytes"
         | _ -> assert false)
      r
      (Io.Event.Set.create ~read:true ())
  in
  Io.start io_r loop;
  Loop.run_until_done loop;
  [%expect
    {|
    read 0 bytes
  |}]
;;

let%expect_test "watch a closed fd" =
  let r, w = Unix.pipe ~cloexec:true () in
  let r = Fd.unsafe_of_unix_file_descr r in
  Fd.set_nonblock r;
  let loop = Loop.create ~flags:(Loop.Flag.Set.singleton (Backend Select)) () in
  let io_r =
    Io.create
      (fun io fd _events ->
         let b = Bytes.make 1 '0' in
         match Unix.read (Fd.unsafe_to_unix_file_descr fd) b 0 1 with
         | exception Unix.Unix_error (EBADF, _, _) ->
           print_endline "received EBADF";
           Io.stop io loop
         | _ -> assert false)
      r
      (Io.Event.Set.create ~read:true ())
  in
  Io.start io_r loop;
  let check =
    Check.create (fun check ->
      printf "closing after start\n";
      Unix.close w;
      Fd.close r;
      Check.stop check loop)
  in
  Check.start check loop;
  (* XXX why doesn't [run_until_done] work here? *)
  ignore (Loop.run loop Nowait);
  ignore (Loop.run loop Nowait);
  Loop.run_until_done loop;
  [%expect
    {|
    closing after start
    received EBADF
  |}]
;;

let%expect_test "closed fd revents only contain Read and Write bits" =
  let r, w = Unix.pipe ~cloexec:true () in
  let r = Fd.unsafe_of_unix_file_descr r in
  Fd.set_nonblock r;
  let loop = Loop.create ~flags:(Loop.Flag.Set.singleton (Backend Select)) () in
  let expected = Io.Event.Set.create ~read:true ~write:true () in
  let io_r =
    Io.create
      (fun io _fd events ->
         if Io.Event.Set.equal events expected
         then print_endline "events match Read | Write"
         else print_endline "BUG: unexpected bits in Io.Event.Set.t";
         Io.stop io loop)
      r
      (Io.Event.Set.create ~read:true ())
  in
  Io.start io_r loop;
  let check =
    Check.create (fun check ->
      Unix.close w;
      Fd.close r;
      Check.stop check loop)
  in
  Check.start check loop;
  ignore (Loop.run loop Nowait);
  ignore (Loop.run loop Nowait);
  Loop.run_until_done loop;
  [%expect {| events match Read | Write |}]
;;

let%expect_test "write to closed reader" =
  let r, w = Unix.pipe ~cloexec:true () in
  let w = Fd.unsafe_of_unix_file_descr w in
  let loop = Loop.create ~flags:(Loop.Flag.Set.singleton (Backend Select)) () in
  let old_sigpipe = Sys.signal Sys.sigpipe Sys.Signal_ignore in
  Unix.close r;
  let io =
    Io.create
      (fun io fd _ ->
         let bytes = Bytes.of_string "foobar" in
         match
           Unix.single_write
             (Fd.unsafe_to_unix_file_descr fd)
             bytes
             0
             (Bytes.length bytes)
         with
         | exception Unix.Unix_error (Unix.EPIPE, _, _) ->
           print_endline "received epipe";
           Io.stop io loop
         | _ -> assert false)
      w
      (Io.Event.Set.create ~write:true ())
  in
  Io.start io loop;
  Loop.run_until_done loop;
  Sys.set_signal Sys.sigpipe old_sigpipe;
  [%expect {| received epipe |}]
;;

let%expect_test "modify io watcher and preserve watched fd" =
  let left, right = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let left = Fd.unsafe_of_unix_file_descr left in
  let right = Fd.unsafe_of_unix_file_descr right in
  Fd.set_nonblock left;
  Fd.set_nonblock right;
  let loop = Loop.create () in
  let io =
    Io.create
      (fun io fd events ->
         assert (Fd.equal fd left);
         assert (Fd.equal (Io.fd io) fd);
         assert (Io.Event.Set.mem events Write);
         print_endline "write";
         Io.stop io loop;
         Fd.close left;
         Fd.close right;
         Io.destroy io)
      left
      (Io.Event.Set.create ~read:true ())
  in
  let prepare =
    Prepare.create (fun prepare ->
      Io.stop io loop;
      Io.modify io (Io.Event.Set.create ~write:true ());
      Io.start io loop;
      Prepare.stop prepare loop;
      Prepare.destroy prepare)
  in
  Prepare.start prepare loop;
  Io.start io loop;
  Loop.run_until_done loop;
  [%expect {| write |}]
;;

let%expect_test "modify active io watcher is rejected" =
  let left, right = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let left = Fd.unsafe_of_unix_file_descr left in
  let right = Fd.unsafe_of_unix_file_descr right in
  Fd.set_nonblock left;
  Fd.set_nonblock right;
  let loop = Loop.create () in
  let io = Io.create (fun _ _ _ -> ()) left (Io.Event.Set.create ~read:true ()) in
  Io.start io loop;
  ignore (Loop.run loop Nowait);
  (match Io.modify io (Io.Event.Set.create ~write:true ()) with
   | () -> print_endline "BUG: Io.modify succeeded while active"
   | exception Invalid_argument _ -> print_endline "rejected active Io.modify");
  Io.stop io loop;
  Io.destroy io;
  Loop.destroy loop;
  Fd.close left;
  Fd.close right;
  [%expect {| rejected active Io.modify |}]
;;

let%expect_test "io rejects closed Fd.t on create and start" =
  let r, w = Unix.pipe ~cloexec:true () in
  let r = Fd.unsafe_of_unix_file_descr r in
  let w = Fd.unsafe_of_unix_file_descr w in
  let loop = Loop.create () in
  let events = Io.Event.Set.create ~read:true () in
  let io = Io.create (fun _ _ _ -> ()) r events in
  let hash_before = Stdlib.Hashtbl.hash io in
  let tbl = Stdlib.Hashtbl.create 4 in
  Stdlib.Hashtbl.add tbl io "kept";
  Fd.close r;
  assert (Stdlib.Hashtbl.hash io = hash_before);
  assert (Stdlib.Hashtbl.find tbl io = "kept");
  (match Io.create (fun _ _ _ -> ()) r events with
   | _ -> print_endline "UNEXPECTED SUCCESS"
   | exception Invalid_argument msg -> printf "create: %s\n" msg);
  (match Io.start io loop with
   | () -> print_endline "UNEXPECTED SUCCESS"
   | exception Invalid_argument msg -> printf "start: %s\n" msg);
  Io.destroy io;
  Loop.destroy loop;
  Fd.close w;
  [%expect
    {|
    create: Lev.Io.create: fd is closed
    start: Lev.Io.start: fd is closed |}]
;;

let%expect_test "child and embed start validation" =
  let loop = Loop.create () in
  (match Child.create with
   | Error `Unimplemented -> assert false
   | Ok create ->
     let child = create (fun _ ~pid:_ _ -> ()) Any Terminate in
     (match Child.start child loop with
      | () -> print_endline "UNEXPECTED SUCCESS"
      | exception Invalid_argument msg -> printf "child on non-default: %s\n" msg);
     Child.destroy child);
  let embeddable =
    Loop.create ~flags:(Loop.Flag.Set.of_backend_set (Backend.embeddable ())) ()
  in
  let embed = Embed.create Automatic embeddable in
  (match Embed.start embed embeddable with
   | () -> print_endline "UNEXPECTED SUCCESS"
   | exception Invalid_argument msg -> printf "self embed: %s\n" msg);
  Embed.destroy embed;
  Loop.destroy embeddable;
  Loop.destroy loop;
  [%expect
    {|
    child on non-default: Lev.Child.start: child watchers require the default loop
    self embed: Lev.Embed.start: cannot embed a loop in itself |}]
;;

let%expect_test "stat watcher reports updated file metadata" =
  let path = Stdlib.Filename.temp_file "lev-stat" ".txt" in
  let oc = open_out_bin path in
  output_string oc "a";
  close_out oc;
  let loop = Loop.create () in
  let timer =
    Timer.create ~after:(Time.Span.of_secs 0.01) (fun timer ->
      let oc = open_out_gen [ Open_wronly; Open_append ] 0o666 path in
      output_string oc "bc";
      close_out oc;
      Timer.stop timer loop;
      Timer.destroy timer)
  in
  let watcher =
    match Stat.create with
    | Error `Unimplemented -> assert false
    | Ok create ->
      create ~path (fun watcher ->
        let stat = Stat.stat watcher in
        printf "size = %d\n" stat.Unix.st_size;
        Stat.stop watcher loop;
        Stat.destroy watcher)
  in
  Gc.minor ();
  Gc.full_major ();
  Stat.start watcher loop;
  Timer.start timer loop;
  Loop.run_until_done loop;
  Sys.remove path;
  [%expect {| size = 3 |}]
;;

let%expect_test "stat create rejects path with null byte" =
  (match Stat.create with
   | Error `Unimplemented -> assert false
   | Ok create ->
     (match create ~path:"foo\000bar" ignore with
      | _ -> print_endline "UNEXPECTED SUCCESS"
      | exception Invalid_argument msg -> printf "stat null byte: %s\n" msg));
  [%expect {| stat null byte: Lev.Stat.create: path contains null byte |}]
;;

let%expect_test "embed rejects destroyed embedded loop" =
  let outer = Loop.create () in
  let inner =
    Loop.create ~flags:(Loop.Flag.Set.of_backend_set (Backend.embeddable ())) ()
  in
  let embed = Embed.create Automatic inner in
  Loop.destroy inner;
  (match Embed.start embed outer with
   | () -> print_endline "UNEXPECTED SUCCESS"
   | exception Invalid_argument msg -> printf "embed start: %s\n" msg);
  (match Embed.sweep embed outer with
   | () -> print_endline "UNEXPECTED SUCCESS"
   | exception Invalid_argument msg -> printf "embed sweep: %s\n" msg);
  Embed.destroy embed;
  Loop.destroy outer;
  [%expect
    {|
    embed start: Lev.Loop: loop has been destroyed
    embed sweep: Lev.Loop: loop has been destroyed |}]
;;

let%expect_test "automatic embed callback exception preserves loop depth" =
  let outer = Loop.create () in
  let inner =
    Loop.create ~flags:(Loop.Flag.Set.of_backend_set (Backend.embeddable ())) ()
  in
  let r, w = Unix.pipe ~cloexec:true () in
  let r = Fd.unsafe_of_unix_file_descr r in
  let w = Fd.unsafe_of_unix_file_descr w in
  let io =
    Io.create (fun _ _ _ -> failwith "inner boom") r (Io.Event.Set.create ~read:true ())
  in
  Io.start io inner;
  let embed = Embed.create Automatic inner in
  Embed.start embed outer;
  ignore (Unix.write_substring (Fd.unsafe_to_unix_file_descr w) "x" 0 1);
  (match Loop.run outer Once with
   | _ -> print_endline "UNEXPECTED SUCCESS"
   | exception Failure msg -> printf "caught: %s\n" msg);
  printf "depths = (%d, %d)\n" (Loop.depth outer) (Loop.depth inner);
  Embed.stop embed outer;
  Embed.destroy embed;
  Io.stop io inner;
  Io.destroy io;
  Fd.close r;
  Fd.close w;
  Loop.destroy inner;
  Loop.destroy outer;
  [%expect
    {|
    caught: inner boom
    depths = (0, 0) |}]
;;
