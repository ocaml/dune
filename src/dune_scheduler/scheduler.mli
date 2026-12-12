(** Scheduling *)

open Import

module Config : sig
  type t =
    { concurrency : int
    ; print_ctrl_c_warning : bool
    ; watch_exclusions : string list
    }
end

module Run : sig
  type file_watcher =
    | Automatic
    | No_watcher

  val file_watcher_equal : file_watcher -> file_watcher -> bool

  exception Build_cancelled

  val go
    :  Config.t
    -> ?timeout:Time.Span.t
    -> ?file_watcher:file_watcher
    -> (unit -> 'a Fiber.t)
    -> 'a
end

(** [async f] runs [f] inside a background thread pool *)
val async : (unit -> 'a) -> ('a, Exn_with_backtrace.t) result Fiber.t

(** [async_exn f] runs [f] inside a background thread pool *)
val async_exn : (unit -> 'a) -> 'a Fiber.t

type t

(** Get the instance of the scheduler that runs the current fiber. *)
val t : unit -> t

(** [with_throttle ?cancellation throttle ~size ~f] runs [f] while holding
    [size] slots from [throttle]. If [cancellation] is fired before the slots
    are acquired, the queued acquisition is cancelled immediately and raises
    [Memo.Non_reproducible Run.Build_cancelled]. *)
val with_throttle
  :  ?cancellation:Fiber.Cancel.t
  -> Fiber.Throttle.t
  -> size:int
  -> f:(unit -> 'a Fiber.t)
  -> 'a Fiber.t

(** [with_job_slot ~job_slots f] waits until fewer than [-j <jobs>] slots are
    occupied, then calls [f] while accounting for [job_slots] slots. The total
    may exceed the concurrency limit until running jobs finish. If [cancellation]
    is fired before the job starts, the job is cancelled immediately. *)
val with_job_slot
  :  ?cancellation:Fiber.Cancel.t
  -> job_slots:int
  -> (unit -> 'a Fiber.t)
  -> 'a Fiber.t

module Job_slot : sig
  (** A process slot lent to dependency builds while requests are outstanding.
      Earlier replies may resume the process before the last request finishes;
      this is cooperative scheduling, not a strict bound on runnable processes. *)
  type t

  val create : job_slots:int -> t
  val with_ : t -> f:(unit -> 'a Fiber.t) -> 'a Fiber.t
  val run : t -> Fiber.Cancel.t -> (unit -> 'a Fiber.t) -> 'a Fiber.t
end

(** Wait for the following process to terminate. If [is_process_group_leader] is
    true, kill the entire process group instead of just the process in case of
    timeout. *)
val wait_for_process
  :  ?timeout:Time.Span.t
  -> is_process_group_leader:bool
  -> Pid.t
  -> Proc.Process_info.t Fiber.t

type termination_reason =
  | Normal
  | Cancel
  | Timeout

val wait_for_build_process
  :  ?cancellation:Fiber.Cancel.t
  -> ?timeout:Time.Span.t
  -> is_process_group_leader:bool
  -> Pid.t
  -> (Proc.Process_info.t * termination_reason) Fiber.t

(** Number of jobs currently running in the background *)
val running_jobs_count : t -> int

(** Current maximum number of concurrent jobs. *)
val concurrency : unit -> int

(** Change the maximum number of concurrent jobs at runtime. [n] must be at
    least 1. *)
val set_concurrency : int -> unit Fiber.t

(** Abort any on-going [Run.go], making it raise [Run.Shutdown_requested].

    To understand the exact effect of [shutdown], one needs to understand how
    fibers make progress. Fibers typically make progress by "waves". Each fiber
    runs for as long as it can until it can no longer make progress on its own.
    Typically, because it needs to wait for an external event.

    When no more fiber can progress, the scheduler waits for an external event.
    When it receives one event, it wakes up the corresponding [Fiber.Ivar.t]
    which triggers another wave of progress happens.

    When [shutdown] is called, the current wave of progress will continue its
    course until no more fiber can progress on its own. Then the scheduler will
    do a bit cleanup, such as killing with [SIGKILL] all running external
    processes and will then raise [Run.Shutdown_requested].

    Fibers that are suspended on a call such as [wait_for_process] by the time
    [shutdown] is called will effectively never restart. If a fiber calls
    [wait_for_process] or any other function from this module that needs an
    external event to make progress, it will get suspended and will never
    restart. *)
val shutdown : [ `Ok | `Failure ] -> unit

(** Terminate child processes that Dune adopted as a Linux subreaper. No-op on
    other platforms. Failures are reported as warnings and do not fail the
    current operation. *)
val cleanup_subreaper_child_processes : unit -> unit Fiber.t

(** Prevent subreaper cleanup from treating [pid] as an escaped action child. *)
val preserve_child_process : Pid.t -> unit

(** [sleep duration] waits for [duration] to elapse. *)
val sleep : Time.Span.t -> unit Fiber.t

val spawn_thread : name:string -> (unit -> unit) -> Thread.t
val flush_file_watcher : unit -> unit Fiber.t
val file_watcher : unit -> File_watcher.t option

(** [wait_until_idle ~cancellation] suspends until the fiber loop has no
    runnable fibers, no pending events, and no in-flight [async] thread-pool
    tasks. Returns [`Cancelled] immediately if [cancellation] fires first. *)
val wait_until_idle : cancellation:Fiber.Cancel.t -> [ `Idle | `Cancelled ] Fiber.t
