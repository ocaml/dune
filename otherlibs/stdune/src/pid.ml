type t = int

let to_dyn (t : t) : Dyn.t = Variant ("pid", [ Int t ])
let hash = Int.hash
let equal = Int.equal
let to_int t = t
let compare = Int.compare
let repr = Repr.int

let of_int_exn t =
  if t <= 0 then Code_error.raise "Pid.of_int_exn: non-positive pid" [ "pid", Dyn.int t ];
  t
;;

let conv =
  Conv.iso
    Conv.int
    (fun t ->
       if t > 0
       then t
       else
         Conv.error
           (Parse_error
              { message = "pid must be positive"
              ; payload = [ "pid", Sexp.Atom (Int.to_string t) ]
              }))
    to_int
;;

let me () = Unix.getpid ()

let signal pid where signal =
  let where =
    match where with
    | `Pid -> pid
    | `Group ->
      if Sys.win32
      then
        Code_error.raise "Pid.signal: process group signaling unsupported on Windows" [];
      -pid
  in
  match
    Unix.kill
      where
      (match signal with
       | `Null -> 0
       | `Signal s -> Signal.to_int s)
  with
  | () -> `Delivered
  | exception Unix.Unix_error (Unix.EPERM, _, _) -> `Not_allowed
  | exception Unix.Unix_error (Unix.ESRCH, _, _) -> `Dead
;;

let check pid where =
  match signal pid where `Null with
  | `Not_allowed | `Delivered -> `Alive
  | `Dead -> `Dead
;;

let kill pid where (signal' : Signal.t) =
  match signal pid where (`Signal signal') with
  | `Delivered -> `Delivered
  | `Dead -> `Dead
  | `Not_allowed ->
    (match where, Platform.OS.value with
     | `Group, Darwin ->
       (* On macOS, this error can be expected when signaling a process group:
          [kill(2)] returns [EPERM] if any group member could not be
          signaled. *)
       `Delivered
     | _ ->
       Code_error.raise
         "Not allowed to signal"
         [ "signal", Signal.to_dyn signal'; "pid", to_dyn pid ])
;;

let kill_exn pid where signal =
  match kill pid where signal with
  | `Delivered -> ()
  | `Dead ->
    Code_error.raise "Pid is dead" [ "signal", Signal.to_dyn signal; "pid", to_dyn pid ]
;;

module Set = Int.Set
