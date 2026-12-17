open Import
module Registry = Dune_rpc.Private.Registry

module Instance = struct
  module Mode = struct
    type t =
      | Watch
      | Batch

    let compare a b =
      match a, b with
      | Watch, Watch | Batch, Batch -> Ordering.Eq
      | Watch, Batch -> Ordering.Lt
      | Batch, Watch -> Ordering.Gt
    ;;

    let to_string = function
      | Watch -> "watch"
      | Batch -> "batch"
    ;;
  end

  type t =
    { root : Path.External.t
    ; pid : Pid.t
    ; where : Dune_rpc.V1.Where.t
    ; mode : Mode.t
    }
end

let where_is_live = function
  | `Ip _ -> true
  | `Unix path ->
    (try
       match (Unix.stat path).st_kind with
       | Unix.S_SOCK -> true
       | _ -> false
     with
     | Unix.Unix_error _ -> false)
;;

let resolve_root ~root_s ~where =
  if not (Filename.is_relative root_s)
  then Some (Path.External.of_string root_s)
  else (
    match where with
    | `Ip _ -> None
    | `Unix sock_path ->
      if Filename.is_relative sock_path
      then None
      else (
        let rpc_dir = Filename.dirname sock_path in
        let build_dir = Filename.dirname rpc_dir in
        let ws_root = Filename.dirname build_dir in
        if
          String.equal (Filename.basename rpc_dir) ".rpc"
          && not (Filename.is_relative ws_root)
        then Some (Path.External.of_string ws_root)
        else None))
;;

let instance_of_dune ~mode (dune : Registry.Dune.t) =
  let pid = Pid.of_int_exn (Registry.Dune.pid dune) in
  match Pid.check pid `Pid with
  | `Dead -> None
  | `Alive ->
    let root_s = Registry.Dune.root dune in
    let where = Registry.Dune.where dune in
    if not (where_is_live where)
    then None
    else
      Option.map (resolve_root ~root_s ~where) ~f:(fun root ->
        { Instance.root; pid; where; mode })
;;

let read_regular_file path =
  try
    match (Unix.stat path).st_kind with
    | Unix.S_REG ->
      (match Io.String_path.read_file path with
       | Ok contents -> Some contents
       | Error _ -> None)
    | _ -> None
  with
  | Unix.Unix_error _ | Sys_error _ -> None
;;

let parse_file ~mode path =
  match read_regular_file path with
  | None -> None
  | Some contents ->
    (try
       match Registry.Dune.of_file { path; contents } with
       | Ok dune -> instance_of_dune ~mode dune
       | Error _ -> None
     with
     | _ -> None)
;;

let discover_dir ~mode dir =
  let entries =
    try Sys.readdir dir |> Array.to_list with
    | Sys_error _ | Unix.Unix_error _ -> []
  in
  entries
  |> List.filter ~f:(fun fname -> not (String.starts_with ~prefix:".#" fname))
  |> List.filter_map ~f:(fun fname -> parse_file ~mode (Filename.concat dir fname))
;;

let discover ~env =
  let xdg = Xdg.create ~env () in
  let config = Registry.Config.create xdg in
  let watch = discover_dir ~mode:Watch (Registry.Config.watch_dir config) in
  let batch = discover_dir ~mode:Batch (Registry.Config.batch_dir config) in
  List.sort (watch @ batch) ~compare:(fun (a : Instance.t) (b : Instance.t) ->
    match Path.External.compare a.root b.root with
    | Eq ->
      (match Pid.compare a.pid b.pid with
       | Eq -> Instance.Mode.compare a.mode b.mode
       | ord -> ord)
    | ord -> ord)
;;
