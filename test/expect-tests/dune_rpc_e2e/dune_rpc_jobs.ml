open Stdune
open Fiber.O
open Dune_rpc_e2e
module Client = Rpc.Client
module Dune_rpc = Dune_rpc.Private

include struct
  open Dune_rpc
  module Job = Job
end

let files = List.iter ~f:(fun (f, contents) -> Io.String_path.write_file_exn f contents)

let poll_exn client decl =
  let+ poll = Client.poll client decl in
  match poll with
  | Ok p -> p
  | Error e -> raise (Dune_rpc.Version_error.E e)
;;

let print_job_events ?(verbose = false) poll =
  let+ res = Client.Stream.next poll in
  let id_to_string id = Conv.to_sexp Job.Id.sexp id |> Sexp.to_string in
  match res with
  | None -> printfn "client: no more diagnostics"
  | Some job_event_list ->
    List.iter job_event_list ~f:(fun job_event ->
      match (job_event : Job.Event.t) with
      | Start job ->
        if verbose
        then
          printfn
            "Start %s %s prog=%b args=%d targets=%s slots=%d"
            (id_to_string job.id)
            (Format.asprintf "%a" Pp.to_fmt job.description)
            (Option.is_some job.prog)
            (List.length job.args)
            (String.concat ~sep:"," job.targets)
            job.job_slots
        else
          printfn
            "Start %s %s"
            (id_to_string job.id)
            (Format.asprintf "%a" Pp.to_fmt job.description)
      | Stop { id; elapsed; exit_code } ->
        if verbose
        then
          printfn
            "Stop %s has_elapsed=%b exit=%s"
            (id_to_string id)
            (Option.is_some elapsed)
            (Option.map exit_code ~f:Int.to_string |> Option.value ~default:"none")
        else printfn "Stop %s" (id_to_string id))
;;

let%expect_test "rpc jobs after rebuild" =
  let rec wait_for_running_file () =
    match Unix.stat "_build/default/running" with
    | _stat -> printfn "Background process is running, let's interrupt it..."
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
      Unix.sleepf 0.01;
      wait_for_running_file ()
  in
  ignore wait_for_running_file;
  let exec _pid =
    run_client (fun client ->
      let* () =
        Fiber.return
        @@ files
             [ "dune-project", "(lang dune 3.10)"
             ; ( "dune"
               , {|
                (rule
                 (target foo)
                 (deps bar)
                 (alias runtest)
                 (action
                  (progn
                   (write-file running "hello")
                   (system "sleep 100")
                   (write-file foo "foo"))))
                |}
               )
             ]
      in
      let* poll = poll_exn client Dune_rpc.Public.Sub.running_jobs in
      files [ "bar", "" ];
      wait_for_running_file ();
      let* () = print_job_events poll in
      files [ "bar", "more" ];
      wait_for_running_file ();
      let* () = print_job_events poll in
      Client.Stream.cancel poll)
  in
  run (fun () -> with_dune_watch ~watch_mode_args:[ "-w"; "@runtest" ] exec);
  [%expect
    {|
    Background process is running, let's interrupt it...
    Start 1 _build/default/foo
    Background process is running, let's interrupt it...
    Stop 1
    Start 2 _build/default/foo |}]
;;

let%expect_test "rpc jobs v2 metadata and finish timing" =
  let rec wait_for_file path =
    match Unix.stat path with
    | _stat -> ()
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
      Unix.sleepf 0.01;
      wait_for_file path
  in
  let exec _pid =
    run_client (fun client ->
      let* () =
        Fiber.return
        @@ files
             [ "dune-project", "(lang dune 3.10)"
             ; ( "dune"
               , {|
                (rule
                 (target foo)
                 (deps trigger)
                 (alias runtest)
                 (action
                  (system "touch started && while [ ! -f release ]; do sleep 0.02; done && echo done > foo")))
                |}
               )
             ]
      in
      let* poll = poll_exn client Dune_rpc.Public.Sub.running_jobs in
      files [ "trigger", "1" ];
      wait_for_file "_build/default/started";
      let* () = print_job_events ~verbose:true poll in
      files [ "_build/default/release", "go" ];
      wait_for_file "_build/default/foo";
      let* () = print_job_events ~verbose:true poll in
      Client.Stream.cancel poll)
  in
  run (fun () -> with_dune_watch ~watch_mode_args:[ "-w"; "@runtest" ] exec);
  [%expect
    {|
    Start 1 _build/default/foo prog=true args=2 targets=_build/default/foo slots=1
    Stop 1 has_elapsed=true exit=0 |}]
;;
