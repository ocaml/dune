open Stdune
module Trace_event = Dune_monitor.Trace_event
module Trace_tailer = Dune_monitor.Trace_tailer

let kind_tag (ev : Trace_event.t) =
  match ev.kind with
  | Process_start _ -> "process_start"
  | Process_finish _ -> "process_finish"
  | Sandbox _ -> "sandbox"
  | Build_start _ -> "build_start"
  | Build_restart _ -> "build_restart"
  | Build_finish _ -> "build_finish"
  | File_watcher _ -> "file_watcher"
  | Promote _ -> "promote"
  | Log _ -> "log"
  | Cache_hit _ | Cache_miss _ -> "cache"
  | Gc _ -> "gc"
  | Cram _ -> "cram"
  | Pkg_fetch _ -> "pkg_fetch"
  | Config_init _ -> "config_init"
  | Config_exit -> "config_exit"
  | Generic _ -> "generic"
;;

let () =
  let path = Sys.argv.(1) in
  let data =
    match Io.String_path.read_file path with
    | Ok s -> s
    | Error exn -> raise exn
  in
  let parser = Trace_tailer.Parser.create () in
  let events =
    Trace_tailer.Parser.feed
      parser
      (Bytes.of_string data)
      ~pos:0
      ~len:(String.length data)
  in
  let kinds = List.map events ~f:kind_tag |> String.Set.of_list |> String.Set.to_list in
  List.iter kinds ~f:print_endline
;;
