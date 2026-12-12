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

let print_job_events poll =
  let+ res = Client.Stream.next poll in
  let id_to_string id = Conv.to_sexp Job.Id.sexp id |> Sexp.to_string in
  match res with
  | None -> printfn "client: no more diagnostics"
  | Some job_event_list ->
    List.iter job_event_list ~f:(fun job_event ->
      match (job_event : Job.Event.t) with
      | Start job ->
        printfn
          "Start %s %s"
          (id_to_string job.id)
          (Format.asprintf "%a" Pp.to_fmt job.description)
      | Stop id -> printfn "Stop %s" (id_to_string id))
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

let%expect_test "rpc job_output returns live output for running job" =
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
                 (deps bar)
                 (alias runtest)
                 (action
                  (progn
                   (system "printf 'live-stdout\n'; printf 'live-stderr\n' >&2; touch ready; while [ ! -f done ]; do sleep 0.02; done")
                   (write-file foo "foo"))))
                |}
               )
             ]
      in
      let* poll = poll_exn client Dune_rpc.Public.Sub.running_jobs in
      let* job_output_req =
        let+ res =
          Client.Versioned.prepare_request client Dune_rpc.Public.Request.job_output
        in
        match res with
        | Ok req -> req
        | Error e -> raise (Dune_rpc.Version_error.E e)
      in
      let call_job_output ~id ~max_bytes =
        let+ res =
          Client.request
            client
            job_output_req
            { Dune_rpc.Job_output.Request.id; max_bytes }
        in
        match res with
        | Ok out -> out
        | Error e -> raise (Dune_rpc.Response.Error.E e)
      in
      files [ "bar", "" ];
      wait_for_file "_build/default/ready";
      let* events = Client.Stream.next poll in
      let job_id =
        match events with
        | Some [ Start job ] -> job.id
        | _ -> Code_error.raise "expected single Start event" []
      in
      let* live = call_job_output ~id:job_id ~max_bytes:4096 in
      (match live with
       | None -> printfn "live: none"
       | Some { stdout; stderr; stdout_truncated; stderr_truncated } ->
         printfn
           "live: stdout=%S (trunc=%b) stderr=%S (trunc=%b)"
           stdout
           stdout_truncated
           stderr
           stderr_truncated);
      let* tail = call_job_output ~id:job_id ~max_bytes:12 in
      (match tail with
       | None -> printfn "tail: none"
       | Some { stdout; stderr; stdout_truncated; stderr_truncated } ->
         printfn
           "tail: stdout=%S (trunc=%b) stderr=%S (trunc=%b)"
           stdout
           stdout_truncated
           stderr
           stderr_truncated);
      files [ "_build/default/done", "" ];
      let* stop_events = Client.Stream.next poll in
      (match stop_events with
       | Some [ Stop id ] when Job.Id.equal id job_id -> printfn "stopped"
       | _ -> printfn "unexpected stop");
      let* after = call_job_output ~id:job_id ~max_bytes:4096 in
      (match after with
       | None -> printfn "after stop: none"
       | Some _ -> printfn "after stop: unexpected some");
      Client.Stream.cancel poll)
  in
  run (fun () -> with_dune_watch ~watch_mode_args:[ "-w"; "@runtest" ] exec);
  [%expect
    {|
    live: stdout="live-stdout\nlive-stderr\n" (trunc=false) stderr="" (trunc=false)
    tail: stdout="live-stderr\n" (trunc=true) stderr="" (trunc=false)
    stopped
    after stop: none |}]
;;
