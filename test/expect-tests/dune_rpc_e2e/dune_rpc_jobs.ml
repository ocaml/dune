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
  let rec drain_until_start poll ~seen_stop ~seen_start =
    if seen_stop && seen_start
    then Fiber.return ()
    else
      let* res = Client.Stream.next poll in
      let id_to_string id = Conv.to_sexp Job.Id.sexp id |> Sexp.to_string in
      match res with
      | None ->
        printfn "client: no more diagnostics";
        Fiber.return ()
      | Some job_event_list ->
        let seen_stop, seen_start =
          List.fold_left
            job_event_list
            ~init:(seen_stop, seen_start)
            ~f:(fun (seen_stop, seen_start) (job_event : Job.Event.t) ->
              match job_event with
              | Start job ->
                printfn
                  "Start %s %s"
                  (id_to_string job.id)
                  (Format.asprintf "%a" Pp.to_fmt job.description);
                seen_stop, true
              | Stop id ->
                printfn "Stop %s" (id_to_string id);
                true, seen_start)
        in
        drain_until_start poll ~seen_stop ~seen_start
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
                   (system "touch running-$(cat bar); sleep 100")
                   (write-file foo "foo"))))
                |}
               )
             ]
      in
      let* poll = poll_exn client Dune_rpc.Public.Sub.running_jobs in
      files [ "bar", "1" ];
      let* () = wait_for_file "_build/default/running-1" in
      printfn "Background process is running, let's interrupt it...";
      let* () = print_job_events poll in
      files [ "bar", "2" ];
      let* () = wait_for_file "_build/default/running-2" in
      printfn "Background process is running, let's interrupt it...";
      let* () = drain_until_start poll ~seen_stop:false ~seen_start:false in
      Client.Stream.cancel poll)
  in
  run (fun () -> with_dune_watch ~watch_mode_args:[ "-w"; "@runtest" ] exec);
  [%expect
    {|
    Background process is running, let's interrupt it...
    Start 2 _build/default/foo
    Background process is running, let's interrupt it...
    Stop 2
    Start 3 _build/default/foo
    |}]
;;

let%expect_test "rpc job_output returns live output for running job" =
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
      let* () = wait_for_file "_build/default/ready" in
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
      let* tail = call_job_output ~id:job_id ~max_bytes:8 in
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
    live: stdout="live-stdout\n" (trunc=false) stderr="live-stderr\n" (trunc=false)
    tail: stdout="-stdout\n" (trunc=true) stderr="-stderr\n" (trunc=true)
    stopped
    after stop: none
    |}]
;;
