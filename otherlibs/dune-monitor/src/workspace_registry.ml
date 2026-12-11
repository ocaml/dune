open Import
module Registry = Dune_rpc.V1.Registry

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

module Sync_fiber = struct
  type 'a t = 'a

  let return x = x
  let parallel_map xs ~f = List.map xs ~f

  module O = struct
    let ( let* ) x f = f x
    let ( let+ ) x f = f x
  end
end

module Sync_poll =
  Registry.Poll
    (Sync_fiber)
    (struct
      let scandir dir =
        try Ok (Sys.readdir dir |> Array.to_list) with
        | Sys_error _ -> Ok []
        | exn -> Error exn
      ;;

      let stat path =
        try
          let st = Unix.stat path in
          Ok (`Mtime st.st_mtime)
        with
        | exn -> Error exn
      ;;

      let read_file path = Io.String_path.read_file path
    end)

let is_alive pid =
  match Pid.check pid `Pid with
  | `Alive -> true
  | `Dead -> false
;;

let instance_of_dune (dune : Registry.Dune.t) =
  let raw_pid = Registry.Dune.pid dune in
  if raw_pid <= 0
  then None
  else (
    let pid = Pid.of_int_exn raw_pid in
    if not (is_alive pid)
    then None
    else (
      let root_s = Registry.Dune.root dune in
      if Filename.is_relative root_s
      then None
      else
        Some
          { Instance.root = Path.External.of_string root_s
          ; pid
          ; where = Registry.Dune.where dune
          }))
;;

let discover ~env =
  let xdg = Xdg.create ~env () in
  let config = Registry.Config.create xdg in
  let reg = Registry.create config in
  match Sync_poll.poll reg with
  | Error _ -> []
  | Ok _ ->
    Registry.current reg
    |> List.filter_map ~f:instance_of_dune
    |> List.sort ~compare:(fun (a : Instance.t) (b : Instance.t) ->
      match Path.External.compare a.root b.root with
      | Eq -> Pid.compare a.pid b.pid
      | ord -> ord)
;;

let format_list = function
  | [] -> "No running Dune RPC instances found.\n"
  | instances -> (List.map instances ~f:Instance.format |> String.concat ~sep:"\n") ^ "\n"
;;
