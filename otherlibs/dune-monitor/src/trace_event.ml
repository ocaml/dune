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

module Kind = struct
  type t =
    | Process_finish of
        { prog : string
        ; args : string list
        ; dir : string option
        ; exit_code : int
        ; error : string option
        }
    | Process_start of
        { prog : string
        ; args : string list
        ; pid : int option
        }
    | Build_start of
        { run_id : int option
        ; maxrss : int option
        }
    | Build_restart of
        { run_id : int option
        ; reasons : string list
        }
    | Build_finish of
        { run_id : int option
        ; outcome : string option
        ; validated : int option
        ; failed : int option
        ; maxrss : int option
        }
    | File_watcher of File_watcher.t
    | Promote of
        { how : string option
        ; src : string option
        ; dst : string option
        }
    | Log of { message : string option }
    | Cache of
        { hit : bool
        ; head : string option
        ; reason : string option
        }
    | Gc of
        { heap_words : int option
        ; major_collections : int option
        ; minor_collections : int option
        }
    | Config_exit
    | Generic of (string * string) list
end

type t =
  { cat : string
  ; name : string
  ; ts_ns : int64
  ; dur_ns : int64 option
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

let find_string_list fields key =
  match find_field fields key with
  | Some (Csexp.List xs) ->
    List.filter_map xs ~f:(function
      | Csexp.Atom s -> Some s
      | _ -> None)
  | _ -> []
;;

let parse_times = function
  | Csexp.Atom s -> Option.map (Int64.of_string_opt s) ~f:(fun ts -> ts, None)
  | Csexp.List [ Atom ts; Atom dur ] ->
    (match Int64.of_string_opt ts, Int64.of_string_opt dur with
     | Some ts, Some dur -> Some (ts, Some dur)
     | _ -> None)
  | _ -> None
;;

let generic_fields fields =
  List.filter_map fields ~f:(function
    | Csexp.List [ Atom k; Atom v ] -> Some (k, v)
    | _ -> None)
;;

let find_maxrss fields =
  match find_field fields "rusage" with
  | Some (Csexp.List rusage_fields) -> find_int rusage_fields "maxrss"
  | _ -> None
;;

let parse_kind ~cat ~name fields =
  match cat, name with
  | "process", "finish" ->
    let prog = Option.value (find_atom fields "prog") ~default:"<unknown>" in
    let args = find_string_list fields "process_args" in
    let dir = find_atom fields "dir" in
    let exit_code = Option.value (find_int fields "exit") ~default:0 in
    let error = find_atom fields "error" in
    Kind.Process_finish { prog; args; dir; exit_code; error }
  | "process", "start" ->
    let prog = Option.value (find_atom fields "prog") ~default:"<unknown>" in
    let args = find_string_list fields "process_args" in
    let pid = find_int fields "pid" in
    Kind.Process_start { prog; args; pid }
  | "build", "build-start" ->
    let run_id = find_int fields "run_id" in
    let maxrss = find_maxrss fields in
    Kind.Build_start { run_id; maxrss }
  | "build", "build-restart" ->
    let run_id = find_int fields "run_id" in
    let reasons = find_string_list fields "reasons" in
    Kind.Build_restart { run_id; reasons }
  | "build", "build-finish" ->
    let run_id = find_int fields "run_id" in
    let outcome = find_atom fields "outcome" in
    let maxrss = find_maxrss fields in
    let validated, failed =
      match find_field fields "rules" with
      | Some (Csexp.List rule_fields) ->
        find_int rule_fields "validated", find_int rule_fields "failed"
      | _ -> None, None
    in
    Kind.Build_finish { run_id; outcome; validated; failed; maxrss }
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
    Kind.Cache { hit = true; head; reason = None }
  | "cache", "miss" ->
    let head = find_atom fields "head" in
    let reason = find_atom fields "reason" in
    Kind.Cache { hit = false; head; reason }
  | "cache", "workspace_local_miss" ->
    let head = find_atom fields "target" in
    let reason = find_atom fields "reason" in
    Kind.Cache { hit = false; head; reason }
  | "gc", "gc" ->
    let heap_words = find_int fields "heap_words" in
    let major_collections = find_int fields "major_collections" in
    let minor_collections = find_int fields "minor_collections" in
    Kind.Gc { heap_words; major_collections; minor_collections }
  | "config", "exit" when Option.is_none (find_atom fields "digest") -> Kind.Config_exit
  | _, _ -> Kind.Generic (generic_fields fields)
;;

let of_sexp (sexp : Csexp.t) =
  match sexp with
  | Csexp.List (Atom cat :: Atom name :: ts :: fields) ->
    Option.map (parse_times ts) ~f:(fun (ts_ns, dur_ns) ->
      let kind = parse_kind ~cat ~name fields in
      { cat; name; ts_ns; dur_ns; kind })
  | _ -> None
;;

let format_duration_ns ns =
  let us = Int64.to_float ns /. 1_000.0 in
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

let summary { cat; name; dur_ns; kind; _ } =
  let dur_str =
    match dur_ns with
    | None -> ""
    | Some dur -> " [" ^ format_duration_ns dur ^ "]"
  in
  let detail =
    match kind with
    | Process_finish { prog; args; exit_code; error; _ } ->
      let cmd = format_cmd prog args in
      let status =
        match error with
        | Some err -> Printf.sprintf " (%s)" err
        | None when exit_code <> 0 -> Printf.sprintf " (exit %d)" exit_code
        | None -> ""
      in
      cmd ^ status
    | Process_start { prog; args; pid } ->
      let pid_str =
        match pid with
        | None -> ""
        | Some pid -> Printf.sprintf "pid=%d " pid
      in
      pid_str ^ format_cmd prog args
    | Build_start { run_id; _ } ->
      (match run_id with
       | Some id -> Printf.sprintf "run #%d" id
       | None -> "started")
    | Build_restart { run_id; reasons } ->
      let run_part = Option.map run_id ~f:(Printf.sprintf "run #%d") in
      let reason_part =
        match reasons with
        | [] -> None
        | rs -> Some (String.concat ~sep:", " rs)
      in
      List.filter_opt [ run_part; reason_part ] |> String.concat ~sep:" "
    | Build_finish { run_id; outcome; validated; failed; _ } ->
      let parts =
        List.filter_opt
          [ Option.map run_id ~f:(Printf.sprintf "run #%d")
          ; outcome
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
    | Cache { hit; head; reason } ->
      let status = if hit then "hit" else "miss" in
      let parts =
        status
        :: List.filter_opt
             [ head; Option.map reason ~f:(fun r -> Printf.sprintf "(%s)" r) ]
      in
      String.concat ~sep:" " parts
    | Gc { heap_words; major_collections; minor_collections } ->
      let parts =
        List.filter_opt
          [ Option.map heap_words ~f:(fun w ->
              let mb =
                float_of_int w *. float_of_int (Sys.word_size / 8) /. (1024.0 *. 1024.0)
              in
              Printf.sprintf "heap=%.1fMB" mb)
          ; Option.map major_collections ~f:(Printf.sprintf "major=%d")
          ; Option.map minor_collections ~f:(Printf.sprintf "minor=%d")
          ]
      in
      String.concat ~sep:" " parts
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
