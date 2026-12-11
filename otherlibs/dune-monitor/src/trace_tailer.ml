open Import
open Lwt.Syntax

module Parser = struct
  let max_atom_size = 16 * 1024 * 1024

  type state =
    | Normal of
        { depth : int
        ; stack : Csexp.Parser.Stack.t
        }
    | Reading_atom of
        { depth : int
        ; stack : Csexp.Parser.Stack.t
        ; buf : Buffer.t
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
    { lexer = Csexp.Parser.Lexer.create ()
    ; state = Normal { depth = 0; stack = Csexp.Parser.Stack.Empty }
    }
  ;;

  let reset t =
    t.lexer <- Csexp.Parser.Lexer.create ();
    t.state <- Normal { depth = 0; stack = Csexp.Parser.Stack.Empty }
  ;;

  let finish_value t events ~depth ~stack =
    if depth = 0
    then (
      (match Csexp.Parser.Stack.to_list stack with
       | [ sexp ] ->
         Option.iter (Trace_event.of_sexp sexp) ~f:(fun ev -> events := ev :: !events)
       | _ -> ());
      t.state <- Normal { depth = 0; stack = Csexp.Parser.Stack.Empty })
    else t.state <- Normal { depth; stack }
  ;;

  let feed t bytes ~pos ~len =
    let events = ref [] in
    let i = ref pos in
    let stop = pos + len in
    while !i < stop do
      match t.state with
      | Reading_atom { depth; stack; buf; remaining } ->
        let take = min remaining (stop - !i) in
        Buffer.add_subbytes buf bytes !i take;
        i := !i + take;
        let remaining = remaining - take in
        if remaining = 0
        then (
          let atom = Buffer.contents buf in
          let stack = Csexp.Parser.Stack.add_atom atom stack in
          finish_value t events ~depth ~stack)
        else t.state <- Reading_atom { depth; stack; buf; remaining }
      | Skipping_atom { remaining; skip_depth } ->
        let take = min remaining (stop - !i) in
        i := !i + take;
        let remaining = remaining - take in
        if remaining = 0
        then
          t.state
          <- (if skip_depth = 0
              then Normal { depth = 0; stack = Csexp.Parser.Stack.Empty }
              else Skipping_sexp { depth = skip_depth })
        else t.state <- Skipping_atom { remaining; skip_depth }
      | Skipping_sexp { depth } ->
        let c = Bytes.get bytes !i in
        incr i;
        (match Csexp.Parser.Lexer.feed t.lexer c with
         | Await | Atom 0 -> ()
         | Lparen -> t.state <- Skipping_sexp { depth = depth + 1 }
         | Rparen ->
           t.state
           <- (if depth <= 1
               then Normal { depth = 0; stack = Csexp.Parser.Stack.Empty }
               else Skipping_sexp { depth = depth - 1 })
         | Atom count when count > 0 ->
           t.state <- Skipping_atom { remaining = count; skip_depth = depth }
         | Atom _ -> reset t
         | exception Csexp.Parser.Parse_error _ -> reset t)
      | Normal { depth; stack } ->
        let c = Bytes.get bytes !i in
        incr i;
        (match Csexp.Parser.Lexer.feed t.lexer c with
         | Await -> ()
         | Lparen ->
           t.state
           <- Normal { depth = depth + 1; stack = Csexp.Parser.Stack.open_paren stack }
         | Rparen ->
           if depth > 0
           then (
             let stack = Csexp.Parser.Stack.close_paren stack in
             finish_value t events ~depth:(depth - 1) ~stack)
           else reset t
         | Atom 0 ->
           let stack = Csexp.Parser.Stack.add_atom "" stack in
           finish_value t events ~depth ~stack
         | Atom count when count > 0 && count <= max_atom_size ->
           t.state
           <- Reading_atom
                { depth; stack; buf = Buffer.create (min count 4096); remaining = count }
         | Atom count when count > max_atom_size ->
           t.state <- Skipping_atom { remaining = count; skip_depth = depth }
         | Atom _ -> reset t
         | exception Csexp.Parser.Parse_error _ -> reset t)
    done;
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

let fstat_opt fd =
  Lwt.catch
    (fun () -> Lwt.map Option.some (Lwt_unix.fstat fd))
    (function
      | Unix.Unix_error _ -> Lwt.return_none
      | exn -> Lwt.fail exn)
;;

let open_file path =
  let* fd_opt =
    Lwt.catch
      (fun () ->
         let* fd =
           Lwt_unix.openfile
             (Path.External.to_string path)
             [ Unix.O_RDONLY; Unix.O_NONBLOCK ]
             0
         in
         Lwt.return_some fd)
      (function
        | Unix.Unix_error _ -> Lwt.return_none
        | exn -> Lwt.fail exn)
  in
  match fd_opt with
  | None -> Lwt.return_none
  | Some fd ->
    let* st_opt = fstat_opt fd in
    (match st_opt with
     | Some st when st.st_kind = Unix.S_REG -> Lwt.return_some (fd, st.st_dev, st.st_ino)
     | Some _ | None ->
       let* () = Lwt_unix.close fd in
       Lwt.return_none)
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
  let rec wait_for_file ~reset_done () =
    if not (Lwt.is_sleeping stop)
    then Lwt.return_unit
    else
      let* opened = open_file path in
      match opened with
      | None ->
        let* () = sleep_or_stop poll_interval in
        wait_for_file ~reset_done ()
      | Some (fd, dev, ino) ->
        if not reset_done
        then (
          Parser.reset parser;
          on_reset ());
        read_loop fd dev ino 0
  and read_loop fd dev ino offset =
    if not (Lwt.is_sleeping stop)
    then Lwt_unix.close fd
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
        read_loop fd dev ino (offset + n))
      else if n < 0
      then
        let* () = Lwt_unix.close fd in
        if not (Lwt.is_sleeping stop)
        then Lwt.return_unit
        else (
          Parser.reset parser;
          on_reset ();
          let* () = sleep_or_stop poll_interval in
          wait_for_file ~reset_done:true ())
      else
        let* () = sleep_or_stop poll_interval in
        if not (Lwt.is_sleeping stop)
        then Lwt_unix.close fd
        else
          let* path_stat = stat_opt path in
          let* fd_stat = fstat_opt fd in
          let replaced =
            match path_stat, fd_stat with
            | None, _ | _, None -> true
            | Some pst, Some fst ->
              fst.st_nlink = 0
              || pst.st_dev <> dev
              || pst.st_ino <> ino
              || pst.st_size < offset
          in
          if replaced
          then
            let* () = Lwt_unix.close fd in
            if not (Lwt.is_sleeping stop)
            then Lwt.return_unit
            else (
              Parser.reset parser;
              on_reset ();
              wait_for_file ~reset_done:true ())
          else read_loop fd dev ino offset
  in
  wait_for_file ~reset_done:false ()
;;
