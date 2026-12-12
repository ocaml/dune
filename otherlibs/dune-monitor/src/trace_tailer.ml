open Import
open Lwt.Syntax

module Parser = struct
  let max_atom_size = 16 * 1024 * 1024

  type state =
    | Normal of Csexp.Parser.Stack.t
    | Reading_atom of
        { stack : Csexp.Parser.Stack.t
        ; buf : Bytes.t
        ; remaining : int
        }
    | Skipping_atom of
        { remaining : int
        ; skip_depth : int
        }
    | Skipping_sexp of { depth : int }

  type t =
    { mutable lexer : Csexp.Parser.Lexer.t
    ; mutable state : state
    }

  let create () =
    { lexer = Csexp.Parser.Lexer.create (); state = Normal Csexp.Parser.Stack.Empty }
  ;;

  let reset t =
    t.lexer <- Csexp.Parser.Lexer.create ();
    t.state <- Normal Csexp.Parser.Stack.Empty
  ;;

  let rec stack_depth acc = function
    | Csexp.Parser.Stack.Empty -> acc
    | Open rest -> stack_depth (acc + 1) rest
    | Sexp (_, rest) -> stack_depth acc rest
  ;;

  let finish_value events = function
    | Csexp.Parser.Stack.Sexp (sexp, Empty) ->
      Option.iter (Trace_event.of_sexp sexp) ~f:(fun ev -> events := ev :: !events);
      Normal Csexp.Parser.Stack.Empty
    | stack -> Normal stack
  ;;

  let feed t bytes ~pos ~len =
    let events = ref [] in
    let stop = pos + len in
    let reset_state () =
      t.lexer <- Csexp.Parser.Lexer.create ();
      Normal Csexp.Parser.Stack.Empty
    in
    let rec loop i state =
      if i >= stop
      then t.state <- state
      else (
        match state with
        | Reading_atom { stack; buf; remaining } ->
          let dst_pos = Bytes.length buf - remaining in
          let take = min remaining (stop - i) in
          Bytes.blit ~src:bytes ~src_pos:i ~dst:buf ~dst_pos ~len:take;
          let remaining = remaining - take in
          let state =
            if remaining = 0
            then
              finish_value
                events
                (Csexp.Parser.Stack.add_atom (Bytes.unsafe_to_string buf) stack)
            else Reading_atom { stack; buf; remaining }
          in
          loop (i + take) state
        | Skipping_atom { remaining; skip_depth } ->
          let take = min remaining (stop - i) in
          let remaining = remaining - take in
          let state =
            if remaining = 0
            then
              if skip_depth = 0
              then Normal Csexp.Parser.Stack.Empty
              else Skipping_sexp { depth = skip_depth }
            else Skipping_atom { remaining; skip_depth }
          in
          loop (i + take) state
        | Skipping_sexp { depth } ->
          let c = Bytes.get bytes i in
          let i = i + 1 in
          let state =
            match Csexp.Parser.Lexer.feed t.lexer c with
            | Await | Atom 0 -> state
            | Lparen -> Skipping_sexp { depth = depth + 1 }
            | Rparen ->
              if depth <= 1
              then Normal Csexp.Parser.Stack.Empty
              else Skipping_sexp { depth = depth - 1 }
            | Atom count -> Skipping_atom { remaining = count; skip_depth = depth }
            | exception Csexp.Parser.Parse_error _ -> reset_state ()
          in
          loop i state
        | Normal stack ->
          let c = Bytes.get bytes i in
          let i = i + 1 in
          (match Csexp.Parser.Lexer.feed t.lexer c with
           | Await -> loop i state
           | Lparen -> loop i (Normal (Csexp.Parser.Stack.open_paren stack))
           | Rparen ->
             let state =
               match Csexp.Parser.Stack.close_paren stack with
               | stack -> finish_value events stack
               | exception Csexp.Parser.Parse_error _ -> reset_state ()
             in
             loop i state
           | Atom count when count > max_atom_size ->
             loop
               i
               (Skipping_atom { remaining = count; skip_depth = stack_depth 0 stack })
           | Atom count when count <= stop - i ->
             let atom = Bytes.sub_string bytes ~pos:i ~len:count in
             let state = finish_value events (Csexp.Parser.Stack.add_atom atom stack) in
             loop (i + count) state
           | Atom count ->
             loop i (Reading_atom { stack; buf = Bytes.create count; remaining = count })
           | exception Csexp.Parser.Parse_error _ -> loop i (reset_state ())))
    in
    loop pos t.state;
    List.rev !events
  ;;
end

let poll_interval = Time.Span.of_secs 0.2

let stat_opt path =
  Lwt.catch
    (fun () -> Lwt.map Option.some (Lwt_unix.stat (Path.External.to_string path)))
    (function
      | Unix.Unix_error _ -> Lwt.return_none
      | exn -> Lwt.fail exn)
;;

let open_file path =
  Lwt.catch
    (fun () ->
       let* fd =
         Lwt_unix.openfile
           (Path.External.to_string path)
           [ Unix.O_RDONLY; Unix.O_NONBLOCK ]
           0
       in
       Lwt.catch
         (fun () ->
            let* st = Lwt_unix.fstat fd in
            if st.st_kind = Unix.S_REG
            then Lwt.return_some (fd, st.st_dev, st.st_ino)
            else
              let* () = Lwt_unix.close fd in
              Lwt.return_none)
         (fun exn ->
            let* () = Lwt_unix.close fd in
            match exn with
            | Unix.Unix_error _ -> Lwt.return_none
            | exn -> Lwt.fail exn))
    (function
      | Unix.Unix_error _ -> Lwt.return_none
      | exn -> Lwt.fail exn)
;;

let run ~path ~stop ~on_reset ~on_events =
  let stop_event = Lwt.no_cancel stop in
  let sleep_or_stop span =
    if Lwt.is_sleeping stop
    then Lwt.pick [ Lwt_unix.sleep (Time.Span.to_secs span); stop_event ]
    else Lwt.return_unit
  in
  let parser = Parser.create () in
  let buf = Bytes.create 16384 in
  let reset () =
    Parser.reset parser;
    on_reset ()
  in
  let rec tail_fd fd dev ino offset =
    if not (Lwt.is_sleeping stop)
    then Lwt.return `Stopped
    else
      let* n =
        Lwt.catch
          (fun () -> Lwt_unix.read fd buf 0 (Bytes.length buf))
          (function
            | Unix.Unix_error _ -> Lwt.return (-1)
            | exn -> Lwt.fail exn)
      in
      if n > 0
      then (
        let events = Parser.feed parser buf ~pos:0 ~len:n in
        if not (List.is_empty events) then on_events events;
        let* () = Lwt.pause () in
        tail_fd fd dev ino (offset + n))
      else if n < 0
      then Lwt.return `Read_error
      else
        let* () = sleep_or_stop poll_interval in
        if not (Lwt.is_sleeping stop)
        then Lwt.return `Stopped
        else
          let* path_stat = stat_opt path in
          let replaced =
            match path_stat with
            | None -> true
            | Some pst -> pst.st_dev <> dev || pst.st_ino <> ino || pst.st_size < offset
          in
          if replaced then Lwt.return `Replaced else tail_fd fd dev ino offset
  in
  let rec loop ~need_reset =
    if not (Lwt.is_sleeping stop)
    then Lwt.return_unit
    else
      let* opened = open_file path in
      match opened with
      | None ->
        let* () = sleep_or_stop poll_interval in
        loop ~need_reset
      | Some (fd, dev, ino) ->
        let* outcome =
          Lwt.finalize
            (fun () ->
               if need_reset && Lwt.is_sleeping stop then reset ();
               tail_fd fd dev ino 0)
            (fun () -> Lwt_unix.close fd)
        in
        (match outcome with
         | `Stopped -> Lwt.return_unit
         | (`Replaced | `Read_error) as reason ->
           if not (Lwt.is_sleeping stop)
           then Lwt.return_unit
           else (
             reset ();
             let* () =
               match reason with
               | `Replaced -> Lwt.return_unit
               | `Read_error -> sleep_or_stop poll_interval
             in
             loop ~need_reset:false))
  in
  loop ~need_reset:true
;;
