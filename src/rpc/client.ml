open Import
open Fiber.O

include
  Dune_rpc.Client.Make
    (Private.Fiber)
    (struct
      include Csexp_rpc.Session

      let write t packets =
        write t packets
        >>| function
        | Ok () -> ()
        | Error `Closed ->
          (* [Dune_rpc.V1.Client.Make]'s [Chan.write] returns [unit fiber], so
             we cannot return [`Closed] without breaking the public V1 type.
             The session is already closed, so let the reader observe EOF and
             terminate pending requests with [Connection_dead] instead of
             raising here (which would terminate them with [`Exn]). *)
          ()
      ;;
    end)

module Connection = struct
  type t = Csexp_rpc.Session.t

  let connect_sock sock = Csexp_rpc.Client.create sock |> Csexp_rpc.Client.connect

  let connect_error where exn =
    let head = Pp.textf "failed to connect to RPC server %s" (Where.to_string where) in
    match where, exn with
    | `Unix path, Unix.Unix_error (Unix.ECONNREFUSED, _, _) ->
      User_error.make
        ~hints:
          [ Pp.textf "The RPC server listening on %s may have exited unexpectedly." path ]
        [ head; Pp.text "Connection refused." ]
    | _, Unix.Unix_error (error, syscall, arg) ->
      User_error.make
        [ head; Unix_error.Detailed.pp (Unix_error.Detailed.create error ~syscall ~arg) ]
    | _, User_error.E msg ->
      User_error.make [ head; Pp.text (User_message.to_string msg) ]
    | _, exn -> User_error.make [ head; Exn.pp exn ]
  ;;

  let of_fd fd =
    match Csexp_rpc.Session.of_fd fd with
    | fd -> fd
    | exception exn ->
      User_error.raise [ Pp.text "failed to use RPC file descriptor"; Exn.pp exn ]
  ;;

  let connect where =
    match Where.to_socket where with
    | exception exn -> Fiber.return (Error (connect_error where exn))
    | sock ->
      connect_sock sock
      >>| (function
       | Ok s -> Ok s
       | Error { Exn_with_backtrace.exn; backtrace = _ } ->
         Error (connect_error where exn))
  ;;
end

let client ?handler ~private_menu connection init ~f =
  connect_with_menu ?handler ~private_menu connection init ~f
;;
