open Import

module Watcher_warning = struct
  type t =
    | Queue_overflow
    | Watcher_terminated

  let to_string = function
    | Queue_overflow -> "queue_overflow"
    | Watcher_terminated -> "watcher_terminated"
  ;;
end

module File_watcher = struct
  type t =
    | Warning of Watcher_warning.t
    | Event of
        { kind : string
        ; path : string option
        }
end

module Run_id = struct
  type t = int

  let of_int x = x
  let to_int x = x
  let equal = Int.equal
  let compare = Int.compare
end

module Exit_status = struct
  type t =
    | Ok
    | Exit_code of int
    | Error of string

  let is_ok = function
    | Ok -> true
    | Exit_code _ | Error _ -> false
  ;;
end

module Build_outcome = struct
  type t =
    | Success
    | Failure
    | Interrupted
    | Other of string

  let of_string = function
    | "success" -> Success
    | "failure" -> Failure
    | "interrupted" -> Interrupted
    | other -> Other other
  ;;

  let to_string = function
    | Success -> "success"
    | Failure -> "failure"
    | Interrupted -> "interrupted"
    | Other s -> s
  ;;
end

module Build_stats = struct
  type t =
    { outcome : Build_outcome.t option
    ; restart_duration : Time.Span.t option
    ; discovered : int option
    ; validated : int option
    ; failed : int option
    ; process_count : int option
    ; process_elapsed : Time.Span.t option
    ; memo_restore_nodes : int option
    ; memo_compute_nodes : int option
    }
end

module Byte_size = struct
  type t = int64

  let of_bytes n = if Int64.compare n 0L < 0 then None else Some n

  let of_words words =
    if words < 0
    then None
    else Some (Int64.mul (Int64.of_int words) (Int64.of_int (Sys.word_size / 8)))
  ;;

  let to_bytes t = t
  let to_string t = Bytes_unit.pp t
end

module Kind = struct
  type t =
    | Process_finish of
        { prog : string
        ; args : string list
        ; pid : Pid.t option
        ; dir : string option
        ; status : Exit_status.t
        ; categories : string list
        ; target_files : string list
        ; user_cpu : Time.Span.t option
        ; system_cpu : Time.Span.t option
        ; maxrss : int option
        ; stdout : string option
        ; stderr : string option
        }
    | Process_start of
        { prog : string
        ; args : string list
        ; pid : Pid.t option
        ; dir : string option
        ; categories : string list
        ; target_files : string list
        ; queued : Time.Span.t option
        ; job_slots : int option
        }
    | Sandbox of
        { op : string
        ; loc : string option
        ; dir : string option
        ; queued : Time.Span.t option
        }
    | Build_start of
        { run_id : Run_id.t option
        ; restart : bool
        ; maxrss : int option
        }
    | Build_restart of
        { run_id : Run_id.t option
        ; reasons : string list
        }
    | Build_finish of
        { run_id : Run_id.t option
        ; stats : Build_stats.t
        ; maxrss : int option
        }
    | File_watcher of File_watcher.t
    | Promote of
        { how : string option
        ; src : string option
        ; dst : string option
        }
    | Log of { message : string option }
    | Cache_hit of { head : string option }
    | Cache_miss of
        { target : string option
        ; reason : string option
        ; scope : [ `Shared | `Workspace_local ]
        }
    | Gc of
        { heap : Byte_size.t option
        ; major_collections : int option
        ; minor_collections : int option
        }
    | Cram of
        { test : string option
        ; command_count : int
        ; slowest_command : (string * Time.Span.t) option
        }
    | Pkg_fetch of
        { url : string option
        ; target : string option
        }
    | Config_init of
        { version : string option
        ; pid : Pid.t option
        ; root : string option
        ; argv : string list
        }
    | Config_exit
    | Generic of (string * string) list
end

type t =
  { cat : string
  ; name : string
  ; ts : Time.t
  ; dur : Time.Span.t option
  ; kind : Kind.t
  }

let find_field fields key =
  List.find_map fields ~f:(function
    | Csexp.List [ Atom k; v ] when String.equal k key -> Some v
    | _ -> None)
;;

let find_atom fields key =
  List.find_map fields ~f:(function
    | Csexp.List [ Atom k; Atom v ] when String.equal k key -> Some v
    | _ -> None)
;;

let find_int fields key = Option.bind (find_atom fields key) ~f:Int.of_string
let find_span fields key = Option.map (find_int fields key) ~f:Time.Span.of_ns

let find_bool fields key =
  match find_atom fields key with
  | Some "true" -> Some true
  | Some "false" -> Some false
  | _ -> None
;;

let find_record fields key =
  match find_field fields key with
  | Some (Csexp.List sub) -> Some sub
  | _ -> None
;;

let find_string_list fields key =
  match find_field fields key with
  | Some (Csexp.List xs) ->
    List.filter_map xs ~f:(function
      | Csexp.Atom s -> Some s
      | _ -> None)
  | _ -> []
;;

let parse_times = function
  | Csexp.Atom s -> Option.map (Int.of_string s) ~f:(fun ts -> Time.of_ns ts, None)
  | Csexp.List [ Atom ts; Atom dur ] ->
    (match Int.of_string ts, Int.of_string dur with
     | Some ts, Some dur -> Some (Time.of_ns ts, Some (Time.Span.of_ns dur))
     | _ -> None)
  | _ -> None
;;

let generic_fields fields =
  List.filter_map fields ~f:(function
    | Csexp.List [ Atom k; Atom v ] -> Some (k, v)
    | _ -> None)
;;

let max_output_bytes = 2048

let truncate_output s =
  if String.length s <= max_output_bytes
  then s
  else String.sub s ~pos:0 ~len:max_output_bytes ^ "\n... (truncated)"
;;

let find_rusage fields =
  match find_record fields "rusage" with
  | Some rusage_fields ->
    ( find_span rusage_fields "user_cpu_time"
    , find_span rusage_fields "system_cpu_time"
    , find_int rusage_fields "maxrss" )
  | None -> None, None, None
;;

let find_maxrss fields =
  let _, _, maxrss = find_rusage fields in
  maxrss
;;

let parse_cram_commands fields =
  match find_field fields "commands" with
  | Some (Csexp.List cmds) ->
    List.fold_left cmds ~init:(0, None) ~f:(fun (count, slowest) entry ->
      match entry with
      | Csexp.List cmd_fields ->
        let cmd = find_string_list cmd_fields "command" |> String.concat ~sep:" " in
        let real = find_span cmd_fields "real" in
        let slowest =
          match cmd, real with
          | "", _ | _, None -> slowest
          | cmd, Some span ->
            (match slowest with
             | None -> Some (cmd, span)
             | Some (_, prev_span) ->
               if Time.Span.to_ns span > Time.Span.to_ns prev_span
               then Some (cmd, span)
               else slowest)
        in
        count + 1, slowest
      | _ -> count, slowest)
  | _ -> 0, None
;;

let find_pid fields key =
  Option.bind (find_int fields key) ~f:(fun n ->
    if n > 0 then Some (Pid.of_int_exn n) else None)
;;

let parse_kind ~cat ~name fields =
  match cat, name with
  | "process", "finish" ->
    let prog = Option.value (find_atom fields "prog") ~default:"<unknown>" in
    let args = find_string_list fields "process_args" in
    let pid = find_pid fields "pid" in
    let dir = find_atom fields "dir" in
    let status =
      match find_atom fields "error" with
      | Some err -> Exit_status.Error err
      | None ->
        (match find_int fields "exit" with
         | None | Some 0 -> Exit_status.Ok
         | Some code -> Exit_status.Exit_code code)
    in
    let categories = find_string_list fields "categories" in
    let target_files = find_string_list fields "target_files" in
    let user_cpu, system_cpu, maxrss = find_rusage fields in
    let stdout = Option.map (find_atom fields "stdout") ~f:truncate_output in
    let stderr = Option.map (find_atom fields "stderr") ~f:truncate_output in
    Kind.Process_finish
      { prog
      ; args
      ; pid
      ; dir
      ; status
      ; categories
      ; target_files
      ; user_cpu
      ; system_cpu
      ; maxrss
      ; stdout
      ; stderr
      }
  | "process", "start" ->
    let prog = Option.value (find_atom fields "prog") ~default:"<unknown>" in
    let args = find_string_list fields "process_args" in
    let pid = find_pid fields "pid" in
    let dir = find_atom fields "dir" in
    let categories = find_string_list fields "categories" in
    let target_files = find_string_list fields "target_files" in
    let queued = find_span fields "queued" in
    let job_slots = find_int fields "job_slots" in
    Kind.Process_start
      { prog; args; pid; dir; categories; target_files; queued; job_slots }
  | "sandbox", op ->
    let loc = find_atom fields "loc" in
    let dir = find_atom fields "dir" in
    let queued = find_span fields "queued" in
    Kind.Sandbox { op; loc; dir; queued }
  | "build", "build-start" ->
    let run_id = Option.map (find_int fields "run_id") ~f:Run_id.of_int in
    let restart = Option.value (find_bool fields "restart") ~default:false in
    let maxrss = find_maxrss fields in
    Kind.Build_start { run_id; restart; maxrss }
  | "build", "build-restart" ->
    let run_id = Option.map (find_int fields "run_id") ~f:Run_id.of_int in
    let reasons = find_string_list fields "reasons" in
    Kind.Build_restart { run_id; reasons }
  | "build", "build-finish" ->
    let run_id = Option.map (find_int fields "run_id") ~f:Run_id.of_int in
    let outcome = Option.map (find_atom fields "outcome") ~f:Build_outcome.of_string in
    let restart_duration = find_span fields "restart_duration" in
    let maxrss = find_maxrss fields in
    let discovered, validated, failed =
      match find_record fields "rules" with
      | Some rule_fields ->
        ( find_int rule_fields "discovered"
        , find_int rule_fields "validated"
        , find_int rule_fields "failed" )
      | None -> None, None, None
    in
    let process_count, process_elapsed =
      match find_record fields "process_times" with
      | Some proc_fields ->
        find_int proc_fields "count", find_span proc_fields "elapsed_time"
      | None -> None, None
    in
    let memo_restore_nodes, memo_compute_nodes =
      match find_record fields "memo" with
      | Some memo_fields ->
        let restore =
          Option.bind (find_record memo_fields "restore") ~f:(fun f -> find_int f "nodes")
        in
        let compute =
          Option.bind (find_record memo_fields "compute") ~f:(fun f -> find_int f "nodes")
        in
        restore, compute
      | None -> None, None
    in
    let stats : Build_stats.t =
      { outcome
      ; restart_duration
      ; discovered
      ; validated
      ; failed
      ; process_count
      ; process_elapsed
      ; memo_restore_nodes
      ; memo_compute_nodes
      }
    in
    Kind.Build_finish { run_id; stats; maxrss }
  | "file_watcher", "queue_overflow" -> Kind.File_watcher (Warning Queue_overflow)
  | "file_watcher", "watcher_terminated" -> Kind.File_watcher (Warning Watcher_terminated)
  | "file_watcher", kind ->
    let path = find_atom fields "path" in
    Kind.File_watcher (Event { kind; path })
  | "promote", "promote" ->
    let how = find_atom fields "how" in
    let src = find_atom fields "src" in
    let dst = find_atom fields "dst" in
    Kind.Promote { how; src; dst }
  | "log", _ ->
    let message = find_atom fields "message" in
    Kind.Log { message }
  | "cache", "hit" ->
    let head = find_atom fields "head" in
    Kind.Cache_hit { head }
  | "cache", "miss" ->
    let target = find_atom fields "head" in
    let reason = find_atom fields "reason" in
    Kind.Cache_miss { target; reason; scope = `Shared }
  | "cache", "workspace_local_miss" ->
    let target = find_atom fields "target" in
    let reason = find_atom fields "reason" in
    Kind.Cache_miss { target; reason; scope = `Workspace_local }
  | "gc", "gc" ->
    let heap = Option.bind (find_int fields "heap_words") ~f:Byte_size.of_words in
    let major_collections = find_int fields "major_collections" in
    let minor_collections = find_int fields "minor_collections" in
    Kind.Gc { heap; major_collections; minor_collections }
  | "cram", "cram" ->
    let test = find_atom fields "test" in
    let command_count, slowest_command = parse_cram_commands fields in
    Kind.Cram { test; command_count; slowest_command }
  | "pkg", "fetch" ->
    let url = find_atom fields "url" in
    let target = find_atom fields "target" in
    Kind.Pkg_fetch { url; target }
  | "config", "init" ->
    let version = find_atom fields "version" in
    let pid = find_pid fields "pid" in
    let root = find_atom fields "root" in
    let argv = find_string_list fields "argv" in
    Kind.Config_init { version; pid; root; argv }
  | "config", "exit" when Option.is_none (find_atom fields "digest") -> Kind.Config_exit
  | _, _ -> Kind.Generic (generic_fields fields)
;;

let of_sexp (sexp : Csexp.t) =
  match sexp with
  | Csexp.List (Atom cat :: Atom name :: ts :: fields) ->
    Option.map (parse_times ts) ~f:(fun (ts, dur) ->
      let kind = parse_kind ~cat ~name fields in
      { cat; name; ts; dur; kind })
  | _ -> None
;;

let format_span span =
  let us = float_of_int (Time.Span.to_ns span) /. 1_000.0 in
  if us < 1_000.0
  then Printf.sprintf "%.0fus" us
  else (
    let ms = us /. 1_000.0 in
    if ms < 1_000.0
    then Printf.sprintf "%.1fms" ms
    else Printf.sprintf "%.2fs" (ms /. 1_000.0))
;;

let format_cmd prog args =
  let prog = Filename.basename prog in
  match args with
  | [] -> prog
  | args -> prog ^ " " ^ String.concat ~sep:" " args
;;

let summary { cat; name; dur; kind; _ } =
  let dur_str =
    match dur with
    | None -> ""
    | Some span -> " [" ^ format_span span ^ "]"
  in
  let detail =
    match kind with
    | Process_finish { prog; args; status; _ } ->
      let cmd = format_cmd prog args in
      let status_str =
        match status with
        | Ok -> ""
        | Exit_code code -> Printf.sprintf " (exit %d)" code
        | Error err -> Printf.sprintf " (%s)" err
      in
      cmd ^ status_str
    | Process_start { prog; args; pid; _ } ->
      let pid_str =
        match pid with
        | None -> ""
        | Some pid -> Printf.sprintf "pid=%d " (Pid.to_int pid)
      in
      pid_str ^ format_cmd prog args
    | Sandbox { op; loc; dir; _ } ->
      List.filter_opt [ Some op; loc; dir ] |> String.concat ~sep:" "
    | Build_start { run_id; _ } ->
      (match run_id with
       | Some id -> Printf.sprintf "run #%d" (Run_id.to_int id)
       | None -> "started")
    | Build_restart { run_id; reasons } ->
      let run_part =
        Option.map run_id ~f:(fun id -> Printf.sprintf "run #%d" (Run_id.to_int id))
      in
      let reason_part =
        match reasons with
        | [] -> None
        | rs -> Some (String.concat ~sep:", " rs)
      in
      List.filter_opt [ run_part; reason_part ] |> String.concat ~sep:" "
    | Build_finish { run_id; stats = { outcome; validated; failed; _ }; _ } ->
      let parts =
        List.filter_opt
          [ Option.map run_id ~f:(fun id -> Printf.sprintf "run #%d" (Run_id.to_int id))
          ; Option.map outcome ~f:Build_outcome.to_string
          ; Option.map validated ~f:(Printf.sprintf "validated=%d")
          ; Option.bind failed ~f:(fun n ->
              if n > 0 then Some (Printf.sprintf "failed=%d" n) else None)
          ]
      in
      String.concat ~sep:" " parts
    | File_watcher (Warning warn) -> "WARNING: " ^ Watcher_warning.to_string warn
    | File_watcher (Event { kind; path }) ->
      (match path with
       | Some p -> Printf.sprintf "%s %s" kind p
       | None -> kind)
    | Promote { how; src; dst } ->
      let target =
        match src, dst with
        | Some s, Some d -> Some (Printf.sprintf "%s -> %s" s d)
        | None, Some d -> Some d
        | Some s, None -> Some s
        | None, None -> None
      in
      List.filter_opt [ how; target ] |> String.concat ~sep:" "
    | Log { message } -> Option.value message ~default:""
    | Cache_hit { head } ->
      let parts = "hit" :: List.filter_opt [ head ] in
      String.concat ~sep:" " parts
    | Cache_miss { target; reason; scope = _ } ->
      let parts =
        "miss"
        :: List.filter_opt
             [ target; Option.map reason ~f:(fun r -> Printf.sprintf "(%s)" r) ]
      in
      String.concat ~sep:" " parts
    | Gc { heap; major_collections; minor_collections } ->
      let parts =
        List.filter_opt
          [ Option.map heap ~f:(fun h -> Printf.sprintf "heap=%s" (Byte_size.to_string h))
          ; Option.map major_collections ~f:(Printf.sprintf "major=%d")
          ; Option.map minor_collections ~f:(Printf.sprintf "minor=%d")
          ]
      in
      String.concat ~sep:" " parts
    | Cram { test; command_count; slowest_command } ->
      let parts =
        List.filter_opt
          [ test
          ; (if command_count > 0
             then
               Some
                 (Printf.sprintf
                    "(%d cmd%s)"
                    command_count
                    (if command_count = 1 then "" else "s"))
             else None)
          ; Option.map slowest_command ~f:(fun (cmd, span) ->
              Printf.sprintf "slowest=%s [%s]" cmd (format_span span))
          ]
      in
      String.concat ~sep:" " parts
    | Pkg_fetch { url; target } ->
      List.filter_opt [ url; Option.map target ~f:(fun t -> "-> " ^ t) ]
      |> String.concat ~sep:" "
    | Config_init { version; pid; root; argv = _ } ->
      List.filter_opt
        [ Option.map version ~f:(fun v -> "dune " ^ v)
        ; Option.map pid ~f:(fun p -> Printf.sprintf "pid=%d" (Pid.to_int p))
        ; root
        ]
      |> String.concat ~sep:" "
    | Config_exit -> "dune exited"
    | Generic fields ->
      let fields =
        match List.truncate ~max_length:4 fields with
        | `Truncated fields | `Not_truncated fields -> fields
      in
      fields
      |> List.map ~f:(fun (k, v) -> Printf.sprintf "%s=%s" k v)
      |> String.concat ~sep:" "
  in
  let header = Printf.sprintf "%s/%s%s" cat name dur_str in
  let line = if String.is_empty detail then header else header ^ " " ^ detail in
  Drawing.sanitize_string line
;;
