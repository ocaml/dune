include Core
module Cancel = Cancel
module Pool = Pool
module Stream = Stream
module Svar = Svar
module Throttle = Throttle
module Mutex = Mutex
module Scheduler = Scheduler
module Lazy = Lazy
module Trigger = Trigger

let run =
  let rec loop ~iter (s : _ Scheduler.step) =
    match s with
    | Done a -> a
    | Stalled w -> loop ~iter (Scheduler.advance w (iter ()))
  in
  fun t ~iter -> loop ~iter (Scheduler.start t)
;;

type fill = Scheduler.fill = Fill : 'a ivar * 'a -> fill

module Temp = Stdune.Temp.Monad (struct
    type nonrec 'a t = 'a t

    let protect ~f ~finally = finalize_now f ~finally
  end)

module Cache = Cache
