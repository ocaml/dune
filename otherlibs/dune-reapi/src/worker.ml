open Lwt.Syntax
module Client = Dune_rpc_lwt.V1.Private.Client
module Rpc = Dune_rpc.Private
module Remote = Rpc.Remote_action

type active_build =
  { mutable count : int
  ; tasks : (int, unit Lwt.t) Hashtbl.t
  ; mutable next_task_id : int
  ; drained : unit Lwt.t * unit Lwt.u
  }

type state =
  { active_builds : (int, active_build) Hashtbl.t
  ; mutable highest_cancelled_run_id : int option
  }

let create_state () =
  { active_builds = Hashtbl.create 8; highest_cancelled_run_id = None }
;;

let is_cancelled state run_id =
  match state.highest_cancelled_run_id with
  | None -> false
  | Some highest -> run_id <= highest
;;

let mark_cancelled state run_id =
  match state.highest_cancelled_run_id with
  | None -> state.highest_cancelled_run_id <- Some run_id
  | Some highest when run_id > highest -> state.highest_cancelled_run_id <- Some run_id
  | Some _ -> ()
;;

let exec_rule state client (req : Remote.Request.Exec_rule.t) =
  let run_id = req.run_id in
  if is_cancelled state run_id
  then Lwt.return Remote.Request.Exec_rule.Cancelled
  else (
    let active =
      match Hashtbl.find_opt state.active_builds run_id with
      | Some a ->
        a.count <- a.count + 1;
        a
      | None ->
        let a =
          { count = 1
          ; tasks = Hashtbl.create 16
          ; next_task_id = 0
          ; drained = Lwt.wait ()
          }
        in
        Hashtbl.add state.active_builds run_id a;
        a
    in
    let task_id = active.next_task_id in
    active.next_task_id <- task_id + 1;
    let finish () =
      Hashtbl.remove active.tasks task_id;
      if active.count > 1
      then active.count <- active.count - 1
      else (
        Hashtbl.remove state.active_builds run_id;
        let _, u = active.drained in
        if Lwt.is_sleeping (fst active.drained) then Lwt.wakeup_later u ());
      Lwt.return_unit
    in
    Lwt.finalize
      (fun () ->
         let task = Reapi_client.execute_rule client req in
         let handle = Lwt.map ignore task in
         Hashtbl.add active.tasks task_id handle;
         Lwt.catch
           (fun () -> task)
           (function
             | Lwt.Canceled -> Lwt.return Remote.Request.Exec_rule.Cancelled
             | exn ->
               Lwt.return (Remote.Request.Exec_rule.Failed (Printexc.to_string exn))))
      finish)
;;

let cancel_build
      state
      client
      ({ Remote.Request.Cancel_build.run_id } : Remote.Request.Cancel_build.t)
  =
  mark_cancelled state run_id;
  let to_cancel =
    Hashtbl.fold
      (fun id active acc -> if id <= run_id then active :: acc else acc)
      state.active_builds
      []
  in
  let* () =
    Lwt_list.iter_p
      (fun active ->
         let handles = Hashtbl.fold (fun _ h acc -> h :: acc) active.tasks [] in
         List.iter Lwt.cancel handles;
         fst active.drained)
      to_cancel
  in
  Reapi_client.clear_path_cache client;
  Lwt.return_unit
;;

let finish_build
      state
      client
      ({ Remote.Request.Finish_build.run_id } : Remote.Request.Finish_build.t)
  =
  let* () =
    match Hashtbl.find_opt state.active_builds run_id with
    | None -> Lwt.return_unit
    | Some active -> fst active.drained
  in
  Reapi_client.clear_path_cache client;
  Lwt.return_unit
;;

let run ~name ~rpc_fd ~client =
  let state = create_state () in
  let raw_fd = Stdune.Fd.unsafe_of_int rpc_fd in
  let raw_out_fd = Stdune.Fd.dup raw_fd in
  (* Use ~blocking:true so Lwt_unix configures O_NONBLOCK on the inherited
     socketpair FD instead of assuming it is already non-blocking. *)
  let in_fd =
    Lwt_unix.of_unix_file_descr
      ~blocking:true
      (Stdune.Fd.unsafe_to_unix_file_descr raw_fd)
  in
  let out_fd =
    Lwt_unix.of_unix_file_descr
      ~blocking:true
      (Stdune.Fd.unsafe_to_unix_file_descr raw_out_fd)
  in
  let ic = Lwt_io.of_fd ~buffer:(Lwt_bytes.create 65536) ~mode:Lwt_io.Input in_fd in
  let oc = Lwt_io.of_fd ~buffer:(Lwt_bytes.create 65536) ~mode:Lwt_io.Output out_fd in
  let chan = ic, oc in
  let private_menu : Client.proc list =
    [ Client.Request Remote.Decl.ready
    ; Handle_request (Remote.Decl.exec_rule, exec_rule state client)
    ; Handle_request (Remote.Decl.cancel_build, cancel_build state client)
    ; Handle_request (Remote.Decl.finish_build, finish_build state client)
    ]
  in
  let initialize =
    let id = Rpc.Id.make (Csexp.Atom name) in
    Rpc.Initialize.Request.create ~id
  in
  Client.connect_with_menu ~private_menu chan initialize ~f:(fun rpc_client ->
    let* req_res =
      Client.Versioned.prepare_request
        rpc_client
        (Rpc.Decl.Request.witness Remote.Decl.ready)
    in
    match req_res with
    | Error version_error ->
      Lwt.fail_with
        (Printf.sprintf
           "Dune server does not agree on remote-action RPC menu: %s"
           (Rpc.Version_error.message version_error))
    | Ok ready_req ->
      let* resp = Client.request rpc_client ready_req { Remote.Request.Ready.name } in
      (match resp with
       | Ok () -> Client.disconnected rpc_client
       | Error err ->
         Lwt.fail_with
           (Printf.sprintf
              "Failed to signal readiness to Dune: %s"
              (Rpc.Response.Error.message err))))
;;
