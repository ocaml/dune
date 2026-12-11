open Stdune

let make_diag id msg : Dune_rpc.Private.Diagnostic.t =
  { targets = []
  ; id = Dune_rpc.Private.Diagnostic.Id.create id
  ; message = Pp.verbatim msg
  ; loc = None
  ; severity = Some Error
  ; promotion = []
  ; directory = None
  ; related = []
  }
;;

let make_job id pid desc : Dune_rpc.Private.Job.t =
  { id = Dune_rpc.Private.Job.Id.create id
  ; pid
  ; description = Pp.verbatim desc
  ; started_at = 10.0
  ; prog = None
  ; args = []
  ; dir = None
  ; targets = []
  ; job_slots = 1
  ; categories = []
  }
;;

let make_loc fname lnum : Lexbuf.Loc.t =
  let pos = { Lexing.pos_fname = fname; pos_lnum = lnum; pos_bol = 0; pos_cnum = 0 } in
  { Lexbuf.Loc.start = pos; stop = pos }
;;

let sample_server_info : Dune_rpc.Private.Server_info.t =
  { watch_mode = `Eager
  ; concurrency = 8
  ; auto_promote = false
  ; stop_on_first_error = false
  ; contexts = [ { name = "default"; profile = "dev" } ]
  ; clients = [ "monitor_cmd" ]
  }
;;

module In_progress = struct
  type t =
    { complete : int
    ; remaining : int
    ; failed : int
    ; running_jobs : int
    ; goals : int
    ; run : int option
    ; started_at : float option
    ; action_duration : float
    }

  let default =
    { complete = 0
    ; remaining = 0
    ; failed = 0
    ; running_jobs = 0
    ; goals = 0
    ; run = None
    ; started_at = None
    ; action_duration = 0.0
    }
  ;;

  let to_progress
        { complete
        ; remaining
        ; failed
        ; running_jobs
        ; goals
        ; run
        ; started_at
        ; action_duration
        }
    : Dune_rpc.Private.Progress.t
    =
    In_progress
      { complete
      ; remaining
      ; failed
      ; running_jobs
      ; goals
      ; run
      ; started_at
      ; action_duration
      }
  ;;
end

let sample_lwd lwd =
  let root = Lwd.observe lwd in
  Fun.protect
    ~finally:(fun () -> Lwd.quick_release root)
    (fun () -> Lwd.quick_sample root)
;;

let stabilize_ui renderer size root =
  let rec loop n =
    let ui = Lwd.quick_sample root in
    Nottui.Renderer.update renderer size ui;
    let img = Nottui.Renderer.image renderer in
    if Lwd.is_damaged root
    then if n >= 10 then failwith "stabilize_ui did not converge" else loop (n + 1)
    else img
  in
  loop 1
;;

let render_plain_rows ~size:(width, height) image =
  List.init height ~f:(fun row ->
    let buffer = Buffer.create (max 16 width) in
    Notty.Render.to_buffer buffer Notty.Cap.dumb (0, row) (width, 1) image;
    Buffer.contents buffer)
;;

let print_image ~size image =
  List.iter (render_plain_rows ~size image) ~f:(printfn "|%s|")
;;

let atom s = Csexp.Atom s
let list xs = Csexp.List xs
let kv k v = list [ atom k; atom v ]
let kv_list k vs = list [ atom k; list vs ]

let trace_sexp cat name ~ts fields =
  list (atom cat :: atom name :: atom (Int.to_string ts) :: fields)
;;

let trace_dur_sexp cat name ~ts ~dur_ns fields =
  list
    (atom cat
     :: atom name
     :: list [ atom (Int.to_string ts); atom (Int64.to_string dur_ns) ]
     :: fields)
;;

let build_start_sexp ~ts ~run_id fields =
  trace_sexp "build" "build-start" ~ts (kv "run_id" (Int.to_string run_id) :: fields)
;;

let build_finish_sexp ~ts ~dur_ns ~run_id fields =
  trace_dur_sexp
    "build"
    "build-finish"
    ~ts
    ~dur_ns
    (kv "run_id" (Int.to_string run_id) :: fields)
;;

let parse_trace_event sexp = Dune_monitor.Trace_event.of_sexp sexp |> Option.value_exn

let cache_event ~ts kind head =
  parse_trace_event (trace_sexp "cache" kind ~ts [ kv "head" head ])
;;

let promote_event ~ts ~how dst =
  let fields =
    [ kv "src" ("_build/default/" ^ dst); kv "dst" dst ]
    @
    match how with
    | None -> []
    | Some h -> [ kv "how" h ]
  in
  parse_trace_event (trace_sexp "promote" "promote" ~ts fields)
;;

let with_timeout secs msg p =
  Lwt.pick
    [ Lwt.protected p; Lwt.bind (Lwt_unix.sleep secs) (fun () -> Lwt.fail_with msg) ]
;;

let wait_or_timeout secs p =
  Lwt.pick
    [ Lwt.map Option.some (Lwt.protected p)
    ; Lwt.map (fun () -> None) (Lwt_unix.sleep secs)
    ]
;;

let with_temp_dir ~prefix f =
  let dir = Temp.create Dir ~prefix ~suffix:"" in
  Fun.protect
    ~finally:(fun () -> Temp.destroy Dir dir)
    (fun () -> f (Path.to_absolute_filename dir))
;;
