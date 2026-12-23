open Stdune
module Task_id = Id.Make ()

module Async_io = struct
  type watcher =
    { io : Lev.Io.t
    ; mutable events : Lev.Io.Event.Set.t
    }

  type 'a or_cancel = ('a, [ `Cancelled ]) result

  type timer_state =
    | Pending
    | Armed of Lev.Timer.t
    | Cancelling of Lev.Timer.t
    | Aborted
    | Done

  type task_status =
    | Waiting
    | Filled

  type resources =
    { loop : Lev.Loop.t
    ; wakeup : Lev.Async.t
    }

  type state =
    | Init of resources
    | Running of resources * Thread.t
    | Shutting_down of resources
    | Destroyed

  type t =
    { readers : (Fd.t, packed_task Queue.t) Table.t
    ; writers : (Fd.t, packed_task Queue.t) Table.t
    ; to_close : (Fd.t, unit Fiber.Ivar.t) Table.t
    ; mutex : Mutex.t
    ; scheduler_queue : Event.Queue.t
    ; watchers : (Fd.t, watcher) Table.t
    ; mutable ready_fds : (Fd.t * Lev.Io.Event.Set.t) list
    ; timers : (Task_id.t, timer) Table.t
    ; mutable ready_timers : timer list
    ; mutable state : state
    }

  and timer =
    { ivar : unit or_cancel Fiber.Ivar.t
    ; after : Time.Span.t
    ; deadline : Time.t
    ; select : t
    ; id : Task_id.t
    ; mutable state : timer_state
    }

  and 'a task =
    { ivar : 'a or_cancel Fiber.Ivar.t
    ; select : t
    ; what : [ `Read | `Write ]
    ; fds : Fd.t list
    ; id : Task_id.t
    ; mutable status : task_status
    }

  and packed_task = Task : 'a task * 'a -> packed_task
end

module Scheduler = struct
  type t =
    { job_throttle : Fiber.Throttle.t
    ; events : Event.Queue.t
    ; process_watcher : Process_watcher.t
    ; file_watcher : File_watcher.t option
    ; thread_pool : Thread_pool.t Lazy.t
    ; signal_watcher : Thread.t
    ; async_io : Async_io.t
    ; mutable preserved_child_processes : Pid.Set.t
    }

  let current : t option ref = ref None
  let t_opt () = !current

  let t () =
    Option.value_exn' !current ~message:"scheduler accessed before initialization"
  ;;
end
