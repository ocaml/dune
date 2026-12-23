open Stdune

type t =
  { status_line : bool
  ; verbosity : Display.t
  }

let equal
      { status_line = a_status_line; verbosity = a_verbosity }
      { status_line = b_status_line; verbosity = b_verbosity }
  =
  Bool.equal a_status_line b_status_line && Display.equal a_verbosity b_verbosity
;;

let hash { status_line; verbosity } =
  let verbosity =
    match verbosity with
    | Display.Quiet -> 0
    | Short -> 1
    | Verbose -> 2
  in
  Tuple.T2.hash Bool.hash Int.hash (status_line, verbosity)
;;

let tui_removed_message =
  "The `tui` display mode has been removed. Use `dune monitor` instead."
;;

let progress = { status_line = true; verbosity = Quiet }
let verbose = { status_line = true; verbosity = Verbose }
let short = { status_line = true; verbosity = Short }
let quiet = { status_line = false; verbosity = Quiet }
let short_no_status = { status_line = false; verbosity = Short }

(* Even though [status_line] is true by default in most of these, the status
   line is actually not shown if the output is redirected to a file or a
   pipe. *)
let all = [ "progress", progress; "verbose", verbose; "short", short; "quiet", quiet ]

let repr =
  Repr.record
    "display"
    [ Repr.field "verbosity" (Repr.abstract Display.to_dyn) ~get:(fun t -> t.verbosity)
    ; Repr.field "status_line" Repr.bool ~get:(fun t -> t.status_line)
    ]
;;

let to_dyn = Repr.to_dyn repr

let console_backend { status_line; verbosity = _ } =
  match status_line with
  | false ->
    Terminal_signals.unblock ();
    Console.Backend.dumb
  | true ->
    (match Config.(get threaded_console) with
     | `Enabled ->
       Dune_threaded_console.progress ~frames_per_second:(Dune_util.frames_per_second ())
     | `Disabled ->
       Terminal_signals.unblock ();
       Console.Backend.progress)
;;
