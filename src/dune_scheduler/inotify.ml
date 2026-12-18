open Stdune

(** Calls to [add] are made by client threads, while raw events are processed on
    the watcher thread. [t.mutex] protects [watch_table], and [add] holds it
    across [Inotify.add_watch] and the following [watch_table] update so the
    watcher thread cannot process an event for the new watch before the table is
    populated.

    We still call [Inotify.add_watch] synchronously because:

    - we don't think it can block for a while
    - Inotify doesn't release the OCaml lock anyway *)

module Inotify = Ocaml_inotify.Inotify

module Event = struct
  type move =
    | Away of string
    | Into of string
    | Move of
        { src : string
        ; dst : string
        }

  type t =
    | Created of string
    | Unlinked of string
    | Modified of string
    | Moved of move
    | Queue_overflow

  let move_to_string m =
    match m with
    | Away s -> sprintf "%s -> Unknown" s
    | Into s -> sprintf "Unknown -> %s" s
    | Move { src; dst } -> sprintf "%s -> %s" src dst
  ;;

  let to_string t =
    match t with
    | Created s -> sprintf "created %s" s
    | Unlinked s -> sprintf "unlinked %s" s
    | Moved mv -> sprintf "moved %s" (move_to_string mv)
    | Modified s -> sprintf "modified %s" s
    | Queue_overflow -> "queue overflow"
  ;;
end

open Event

module Inotify_watch = struct
  type t = Inotify.watch

  let hash t = Int.hash (Inotify.int_of_watch t)
  let equal a b = Int.equal (Inotify.int_of_watch a) (Inotify.int_of_watch b)
  let to_dyn t = Int.to_dyn (Inotify.int_of_watch t)
end

type t =
  { fd : Fd.t
  ; mutex : Mutex.t
  ; watch_table : (Inotify_watch.t, String.Set.t) Table.t
  ; emit_events : Event.t list -> unit
  }

let select_events : Inotify.selector list =
  [ S_Create; S_Delete; S_Close_write; S_Move_self; S_Moved_from; S_Moved_to ]
;;

let add t path =
  Mutex.protect t.mutex (fun () ->
    let watch =
      Inotify.add_watch (Fd.unsafe_to_unix_file_descr t.fd) path select_events
    in
    (* A directory may be watched under several names, such as its path in
       the workspace and its absolute path. Inotify returns the same watch for
       all of them, and its events are reported under each name. *)
    let paths =
      Table.find t.watch_table watch |> Option.value ~default:String.Set.empty
    in
    Table.set t.watch_table watch (String.Set.add paths path))
;;

let process_raw_events t events =
  let ev_kinds =
    Mutex.protect t.mutex (fun () ->
      List.concat_map events ~f:(fun (watch, ev_kinds, trans_id, fn) ->
        if
          Inotify.int_of_watch watch = -1
          (* queue overflow event is always reported on watch -1 *)
        then
          List.filter_map ev_kinds ~f:(fun ev ->
            match ev with
            | Inotify.Q_overflow -> Some (ev, trans_id, "<overflow>")
            | _ -> None)
        else (
          match Table.find t.watch_table watch with
          | None ->
            Console.print
              [ Pp.verbatimf
                  "Events for an unknown watch (%d) [%s]\n"
                  (Inotify.int_of_watch watch)
                  (String.concat_map ev_kinds ~sep:", " ~f:Inotify.string_of_event_kind)
              ];
            []
          | Some paths ->
            List.concat_map (String.Set.to_list paths) ~f:(fun path ->
              let fn =
                match fn with
                | None -> path
                | Some fn -> Filename.concat path fn
              in
              List.map ev_kinds ~f:(fun ev -> ev, trans_id, fn)))))
  in
  let pending_mv, actions =
    List.fold_left
      ev_kinds
      ~init:(None, [])
      ~f:(fun (pending_mv, actions) ((kind : Inotify.event_kind), trans_id, fn) ->
        let add_pending lst =
          match pending_mv with
          | None -> lst
          | Some (_, fn) -> Moved (Away fn) :: lst
        in
        match kind with
        | Moved_from -> Some (trans_id, fn), add_pending actions
        | Moved_to ->
          (match pending_mv with
           | None -> None, Moved (Into fn) :: actions
           | Some (m_trans_id, m_fn) ->
             if m_trans_id = trans_id
             then None, Moved (Move { src = m_fn; dst = fn }) :: actions
             else None, Moved (Away m_fn) :: Moved (Into fn) :: actions)
        | Move_self -> Some (trans_id, fn), add_pending actions
        | Create -> None, Created fn :: add_pending actions
        | Delete -> None, Unlinked fn :: add_pending actions
        | Modify | Close_write -> None, Modified fn :: add_pending actions
        | Q_overflow -> None, Queue_overflow :: add_pending actions
        | Delete_self -> None, add_pending actions
        | Access | Attrib | Open | Ignored | Isdir | Unmount | Close_nowrite ->
          None, add_pending actions)
  in
  List.rev
    (match pending_mv with
     | None -> actions
     | Some (_, fn) -> Moved (Away fn) :: actions)
;;

let%expect_test "inotify move cookies are local to one batch" =
  (* Feed batches directly so the kernel cannot coalesce two reads. *)
  let watch = Inotify.watch_of_int 1 in
  let watch_table = Table.create (module Inotify_watch) 1 in
  Table.set watch_table watch (String.Set.singleton "");
  let t =
    { fd = Fd.unsafe_of_unix_file_descr Unix.stdin
    ; mutex = Mutex.create ()
    ; watch_table
    ; emit_events = ignore
    }
  in
  let process events =
    process_raw_events t events
    |> List.iter ~f:(fun event -> print_endline (Event.to_string event))
  in
  let from = watch, [ Inotify.Moved_from ], 1l, Some "a" in
  let into cookie = watch, [ Inotify.Moved_to ], cookie, Some "b" in
  process [ from; into 1l ];
  [%expect {| moved a -> b |}];
  process [ from; into 2l ];
  [%expect
    {|
    moved Unknown -> b
    moved a -> Unknown |}];
  process [ from ];
  process [ into 1l ];
  [%expect
    {|
    moved a -> Unknown
    moved Unknown -> b |}];
  let overflow = Inotify.watch_of_int (-1), [ Inotify.Q_overflow ], 0l, None in
  process [ from; overflow; into 1l; from; into 1l ];
  [%expect
    {|
    moved a -> Unknown
    queue overflow
    moved Unknown -> b
    moved a -> b |}]
;;

let%expect_test "inotify events are reported under every name of a watch" =
  let watch = Inotify.watch_of_int 1 in
  let watch_table = Table.create (module Inotify_watch) 1 in
  Table.set watch_table watch (String.Set.of_list [ "rel"; "/abs" ]);
  let t =
    { fd = Fd.unsafe_of_unix_file_descr Unix.stdin
    ; mutex = Mutex.create ()
    ; watch_table
    ; emit_events = ignore
    }
  in
  let process events =
    process_raw_events t events
    |> List.iter ~f:(fun event -> print_endline (Event.to_string event))
  in
  process [ watch, [ Inotify.Close_write ], 0l, Some "a" ];
  [%expect
    {|
    modified /abs/a
    modified rel/a
    |}];
  (* The names in a move may be paired up differently, but every old name is
     reported as gone and every new one as created. *)
  process
    [ watch, [ Inotify.Moved_from ], 1l, Some "a"
    ; watch, [ Inotify.Moved_to ], 1l, Some "b"
    ];
  [%expect
    {|
    moved /abs/a -> Unknown
    moved rel/a -> /abs/b
    moved Unknown -> rel/b
    |}]
;;

let pump_events t =
  let fd = Fd.unsafe_to_unix_file_descr t.fd in
  let (_ : Thread.t) =
    Thread0.spawn ~name:"file-watcher" (fun () ->
      while true do
        match UnixLabels.select ~read:[ fd ] ~write:[] ~except:[] ~timeout:(-1.) with
        | exception Unix.Unix_error (EINTR, _, _) -> ()
        | _, _, _ -> Inotify.read fd |> process_raw_events t |> t.emit_events
      done)
  in
  ()
;;

let create ~emit_events =
  let fd = Inotify.create () |> Fd.unsafe_of_unix_file_descr in
  let mutex = Mutex.create () in
  let watch_table = Table.create (module Inotify_watch) 10 in
  let t = { fd; mutex; watch_table; emit_events } in
  pump_events t;
  t
;;
