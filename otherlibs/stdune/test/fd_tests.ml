open Stdune

(* On Windows, file descriptors are wrappers around handles rather than
   integers. Their addresses can change, so hashes must not depend on them. *)

let%expect_test "file descriptor hashing is stable across minor collections" =
  (* Empty the minor heap before allocating the "file descriptor". *)
  Gc.minor ();
  Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0
  |> Fd.unsafe_of_unix_file_descr
  |> Exn.protectx ~finally:Fd.close ~f:(fun fd ->
    (* Check the hash before doing a minor collection. *)
    let hash_before = Fd.hash fd in
    (* On Windows this promotes and moves the custom descriptor block. *)
    Gc.minor ();
    (* Check the hash after the minor collection. *)
    let hash_after = Fd.hash fd in
    Printf.printf "hash stable: %b" (Int.equal hash_before hash_after));
  [%expect {| hash stable: true |}]
;;

let%expect_test "to_in_channel and to_out_channel" =
  let read, write = Spawn.safe_pipe () in
  let oc = Fd.to_out_channel write in
  output_string oc "hello\n";
  close_out oc;
  let ic = Fd.to_in_channel read in
  print_endline (input_line ic);
  close_in ic;
  [%expect {| hello |}]
;;

let%expect_test "channel conversion rejects closed descriptors" =
  let read, write = Spawn.safe_pipe () in
  Fd.close read;
  Fd.close write;
  let check f fd =
    match f fd with
    | _ -> print_endline "unexpected success"
    | exception Code_error.E e -> print_endline (Dyn.to_string (Code_error.to_dyn e))
  in
  check Fd.to_in_channel read;
  check Fd.to_out_channel write;
  [%expect
    {|
    ("Fd.to_in_channel: already closed", {})
    ("Fd.to_out_channel: already closed", {})
    |}]
;;

let%expect_test "Fd.close marks descriptor closed even when Unix.close fails" =
  let read, write = Spawn.safe_pipe () in
  Fd.close write;
  Unix.close (Fd.unsafe_to_unix_file_descr read);
  let close_raised () =
    match Fd.close read with
    | () -> false
    | exception Unix.Unix_error _ -> true
  in
  Printf.printf "first close raised: %b\n" (close_raised ());
  Printf.printf "is_closed: %b\n" (Fd.is_closed read);
  Printf.printf "second close raised: %b\n" (close_raised ());
  [%expect
    {|
    first close raised: true
    is_closed: true
    second close raised: false
    |}]
;;
