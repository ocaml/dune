open Stdune

type kind =
  | Created
  | Deleted
  | File_changed
  | Unknown
  | Subtree_changed

type sync =
  { id : int
  ; retries : int
  }

type t =
  [ `File of Path.t * kind
  | `Queue_overflow
  | `Sync of sync
  | `Watcher_terminated
  ]

let kind_to_trace_name = function
  | Created -> "create"
  | Deleted -> "delete"
  | File_changed -> "changed"
  | Unknown -> "unknown"
  | Subtree_changed -> "subtree-changed"
;;

let kind_repr =
  Repr.variant
    "file-watcher-event-kind"
    [ Repr.case0 "Created" ~test:(function
        | Created -> true
        | Deleted | File_changed | Unknown | Subtree_changed -> false)
    ; Repr.case0 "Deleted" ~test:(function
        | Deleted -> true
        | Created | File_changed | Unknown | Subtree_changed -> false)
    ; Repr.case0 "File_changed" ~test:(function
        | File_changed -> true
        | Created | Deleted | Unknown | Subtree_changed -> false)
    ; Repr.case0 "Unknown" ~test:(function
        | Unknown -> true
        | Created | Deleted | File_changed | Subtree_changed -> false)
    ; Repr.case0 "Subtree_changed" ~test:(function
        | Subtree_changed -> true
        | Created | Deleted | File_changed | Unknown -> false)
    ]
;;

let sync_repr =
  Repr.record
    "file-watcher-sync"
    [ Repr.field "id" Repr.int ~get:(fun { id; _ } -> id)
    ; Repr.field "retries" Repr.int ~get:(fun { retries; _ } -> retries)
    ]
;;

let to_event event =
  (* CR-soon rgrinberg: this timestamp is wrong *)
  let now = Time.now () in
  let name, args =
    match event with
    | `Queue_overflow -> "queue_overflow", []
    | `Sync { id; retries } ->
      "sync", [ "id", Event.Arg.int id; "retries", Event.Arg.int retries ]
    | `Watcher_terminated -> "watcher_terminated", []
    | `File (path, kind) -> kind_to_trace_name kind, [ "path", Event.Arg.path path ]
  in
  Event.Event.instant ~name ~args now File_watcher
;;

let file_arg (path, kind) =
  Event.Arg.record
    [ "path", Event.Arg.path path; "kind", Event.Arg.string (kind_to_trace_name kind) ]
  |> Event.Arg.list
;;

let debounce_extend ~files ~invalidation_empty =
  Event.Event.instant
    ~name:"debounce-extend"
    ~args:
      [ "files", Event.Arg.list (List.map files ~f:file_arg)
      ; "invalidation_empty", Event.Arg.bool invalidation_empty
      ]
    (Time.now ())
    Category.File_watcher
;;
