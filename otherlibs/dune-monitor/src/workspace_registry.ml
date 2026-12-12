open Import
module Registry = Dune_rpc.Private.Registry

module Instance = struct
  type t =
    { root : Path.External.t
    ; pid : Pid.t
    ; where : Dune_rpc.V1.Where.t
    }

  let format_where = function
    | `Unix path -> path
    | `Ip (`Host host, `Port port) -> Printf.sprintf "%s:%d" host port
  ;;

  let format { root; pid; where } =
    Printf.sprintf
      "pid=%d root=%s  where=%s"
      (Pid.to_int pid)
      (Path.External.to_string root)
      (format_where where)
  ;;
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

let instance_of_dune (dune : Registry.Dune.t) =
  let pid = Pid.of_int_exn (Registry.Dune.pid dune) in
  match Pid.check pid `Pid with
  | `Dead -> None
  | `Alive ->
    let root_s = Registry.Dune.root dune in
    let where = Registry.Dune.where dune in
    if Filename.is_relative root_s || not (where_is_live where)
    then None
    else Some { Instance.root = Path.External.of_string root_s; pid; where }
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

let parse_file path =
  match read_regular_file path with
  | None -> None
  | Some contents ->
    (try
       match Registry.Dune.of_file { path; contents } with
       | Ok dune -> instance_of_dune dune
       | Error _ -> None
     with
     | _ -> None)
;;

let discover ~env =
  let xdg = Xdg.create ~env () in
  let config = Registry.Config.create xdg in
  let dir = Registry.Config.watch_dir config in
  let entries =
    try Sys.readdir dir |> Array.to_list with
    | Sys_error _ | Unix.Unix_error _ -> []
  in
  entries
  |> List.filter ~f:(fun fname -> not (String.starts_with ~prefix:".#" fname))
  |> List.filter_map ~f:(fun fname -> parse_file (Filename.concat dir fname))
  |> List.sort ~compare:(fun (a : Instance.t) (b : Instance.t) ->
    match Path.External.compare a.root b.root with
    | Eq -> Pid.compare a.pid b.pid
    | ord -> ord)
;;

let format_list = function
  | [] -> "No running Dune RPC instances found.\n"
  | instances -> (List.map instances ~f:Instance.format |> String.concat ~sep:"\n") ^ "\n"
;;
