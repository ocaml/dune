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
    | Dir_moved of move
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
    | Moved move -> sprintf "moved %s" (move_to_string move)
    | Dir_moved move -> sprintf "moved directory %s" (move_to_string move)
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
  ; watch_table : (Inotify_watch.t, string) Table.t
  ; waiting : (string, String.Set.t) Table.t
    (** Map of directory we want to watch whose parent does not exist, indexed
        by the closest ancestor we are currently watching instead to notice
        their creation. *)
  ; emit_events : Event.t list -> unit
  }

(* We only ever watch directories. We detect changes to files through the
   [Close_write] event on their parent directory. *)
let select_events : Inotify.selector list =
  [ S_Onlydir; S_Create; S_Delete; S_Close_write; S_Move_self; S_Moved_from; S_Moved_to ]
;;

(** [watch_or_wait t path] watches [path] if it is an existing
    directory. Otherwise it watches its closest existing ancestor and remembers
    in [t.waiting] to reassess if some closer ancestor or [path] itself
    appears. Must be called with [t.mutex] held. *)
let watch_or_wait t path =
  let add_watch t path =
    match Inotify.add_watch (Fd.unsafe_to_unix_file_descr t.fd) path select_events with
    | watch ->
      (* XXX why are we just overwriting existing watches? *)
      Table.set t.watch_table watch path;
      true
    | exception Unix.Unix_error ((ENOENT | ENOTDIR), _, _) -> false
  in
  if not (add_watch t path)
  then (
    let rec watch_ancestor dir =
      let ancestor = Filename.dirname dir in
      if String.equal ancestor dir
      then None
      else if add_watch t ancestor
      then Some ancestor
      else watch_ancestor ancestor
    in
    match watch_ancestor path with
    | None -> ()
    | Some ancestor ->
      (* XXX there is a pathological case where some ancestor or [path] itself
         was created in the meantime, and we watch an obsolete ancestor.*)
      let waiting =
        Table.find t.waiting ancestor |> Option.value ~default:String.Set.empty
      in
      Table.set t.waiting ancestor (String.Set.add waiting path))
;;

let add t path = Mutex.protect t.mutex (fun () -> watch_or_wait t path)

(** [directory_created t ~parent name] are the directory waited-upon that exist now that
    the [name] directory was created in [parent].

    Must be called with [t.mutex] held. *)
let directory_created t ~parent name =
  let readdir dir =
    match Sys.readdir dir with
    | entries ->
      Array.to_list entries
      |> List.sort ~compare:String.compare
      |> List.map ~f:(Filename.concat dir)
    | exception Sys_error _ -> []
  in
  match Table.find t.waiting parent with
  | None -> []
  | Some waiting ->
    let woken =
      let woken, still_waiting =
        String.Set.partition waiting ~f:(fun path ->
          String.equal path name
          || String.starts_with ~prefix:(Filename.concat name "") path)
      in
      let () =
        if String.Set.is_empty still_waiting
        then Table.remove t.waiting parent
        else Table.set t.waiting parent waiting
      in
      woken
    in
    String.Set.to_list woken
    |> List.concat_map ~f:(fun path ->
      watch_or_wait t path;
      readdir path)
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
            | Inotify.Q_overflow -> Some (ev, trans_id, "<overflow>", false)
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
          | Some path ->
            let fn =
              match fn with
              | None -> path
              | Some fn -> Filename.concat path fn
            in
            (* [Move_self] concerns the watched path, which is a directory. *)
            let is_dir =
              List.exists ev_kinds ~f:(function
                | Inotify.Isdir | Move_self -> true
                | _ -> false)
            in
            List.concat_map ev_kinds ~f:(fun (ev : Inotify.event_kind) ->
              let created =
                match ev with
                | Create | Moved_to ->
                  directory_created t ~parent:path fn
                  |> List.map ~f:(fun path -> Inotify.Create, trans_id, path, false)
                | _ -> []
              in
              (ev, trans_id, fn, is_dir) :: created))))
  in
  let pending_mv, actions =
    List.fold_left
      ev_kinds
      ~init:(None, [])
      ~f:(fun (pending_mv, actions) ((kind : Inotify.event_kind), trans_id, fn, is_dir) ->
        let moved ~is_dir move = if is_dir then Dir_moved move else Moved move in
        let add_pending lst =
          match pending_mv with
          | None -> lst
          | Some (_, fn, is_dir) -> moved ~is_dir (Away fn) :: lst
        in
        match kind with
        | Moved_from -> Some (trans_id, fn, is_dir), add_pending actions
        | Moved_to ->
          (match pending_mv with
           | None -> None, moved ~is_dir (Into fn) :: actions
           | Some (m_trans_id, m_fn, m_is_dir) ->
             if m_trans_id = trans_id
             then None, moved ~is_dir (Move { src = m_fn; dst = fn }) :: actions
             else
               ( None
               , moved ~is_dir:m_is_dir (Away m_fn) :: moved ~is_dir (Into fn) :: actions
               ))
        | Move_self -> Some (trans_id, fn, is_dir), add_pending actions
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
     | Some (_, fn, is_dir) ->
       (if is_dir then Dir_moved (Away fn) else Moved (Away fn)) :: actions)
;;

let%expect_test "inotify move cookies are local to one batch" =
  (* Feed batches directly so the kernel cannot coalesce two reads. *)
  let watch = Inotify.watch_of_int 1 in
  let watch_table = Table.create (module Inotify_watch) 1 in
  Table.set watch_table watch "";
  let t =
    { emit_events = ignore
    ; fd = Fd.unsafe_of_unix_file_descr Unix.stdin
    ; mutex = Mutex.create ()
    ; waiting = Table.create (module String) 10
    ; watch_table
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
  let fd = Inotify.create () |> Fd.unsafe_of_unix_file_descr
  and mutex = Mutex.create ()
  and waiting = Table.create (module String) 10
  and watch_table = Table.create (module Inotify_watch) 10 in
  let t = { fd; mutex; watch_table; waiting; emit_events } in
  pump_events t;
  t
;;
