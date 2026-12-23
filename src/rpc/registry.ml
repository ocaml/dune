open Import

type t =
  { root : string
  ; where : Dune_rpc.Where.t
  ; registry : [ `Watch | `Batch | `Skip ]
  ; mutable path : string option
  }

let create ~root ~where registry = { root; where; registry; path = None }

let cleanup t =
  match t.path with
  | None -> ()
  | Some path ->
    Fpath.unlink_no_err path;
    t.path <- None
;;

let normalize_root root =
  if Filename.is_relative root
  then
    Path.External.relative (Path.External.cwd ()) root
    |> Path.External.normalize
    |> Path.External.to_string
  else root
;;

let normalize_where = function
  | `Ip _ as where -> where
  | `Unix path ->
    `Unix
      (if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path)
;;

external windows_process_id : unit -> int = "dune_rpc_registry_windows_process_id"

let dune_entry t =
  let pid = if Sys.win32 then Pid.of_int_exn (windows_process_id ()) else Pid.me () in
  let where = normalize_where t.where in
  let root = normalize_root t.root in
  Dune_rpc.Registry.Dune.create ~where ~root ~pid
;;

let write_entry t ~path ~contents =
  let (_ : Fpath.mkdir_p_result) = Fpath.mkdir_p (Filename.dirname path) in
  Io.String_path.write_file_exn ~atomic:true path contents;
  Dune_trace.emit Rpc (fun () -> Dune_trace.Event.Rpc.registry_write ~path);
  t.path <- Some path;
  at_exit (fun () -> cleanup t)
;;

let register t =
  match t.registry with
  | `Skip -> ()
  | `Watch ->
    let registry_config = Dune_rpc.Registry.Config.create (Lazy.force Dune_util.xdg) in
    let (`Caller_should_write { Dune_rpc.Registry.File.path; contents }) =
      Dune_rpc.Registry.Config.register registry_config (dune_entry t)
    in
    write_entry t ~path ~contents
  | `Batch ->
    let registry_config = Dune_rpc.Registry.Config.create (Lazy.force Dune_util.xdg) in
    let (`Caller_should_write { Dune_rpc.Registry.File.path; contents }) =
      Dune_rpc.Registry.Config.register_batch registry_config (dune_entry t)
    in
    (try write_entry t ~path ~contents with
     | Unix.Unix_error _ | Sys_error _ -> ())
;;
