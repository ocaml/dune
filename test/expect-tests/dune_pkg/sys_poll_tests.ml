open Import
open Fiber.O
module Process = Dune_engine.Process

let parse lines =
  Dune_pkg.Sys_poll.parse_os_release lines
  |> List.iter ~f:(fun (key, value) -> Printf.printf "%s: %s\n" key value)
;;

let%expect_test "parsing os-release values" =
  parse [ "ID=debian"; "ID_LIKE=\"rhel\""; "VERSION_ID='2.18'"; "NAME=" ];
  [%expect
    {|
    ID: debian
    ID_LIKE: rhel
    VERSION_ID: 2.18
    NAME:
    |}]
;;

let%expect_test "sys_poll recovers after build cancellation" =
  if not (Config.is_initialized ()) then Config.init String.Map.empty;
  let sys_poll = Dune_pkg.Sys_poll.make ~path:(Env_path.path Env.initial) in
  let run_in_build ~cancelled =
    let* cancellation =
      let c = Fiber.Cancel.create () in
      let+ () = if cancelled then Fiber.Cancel.fire c else Fiber.return () in
      c
    in
    let build =
      Process.Build.create
        ~action_runner:None
        ~run_id:Dune_engine.Run_id.Batch
        ~cancellation
    in
    let+ res =
      Fiber.collect_errors (fun () ->
        Process.Build.with_ build (fun () ->
          Memo.run_with_error_handler
            ~handle_error_no_raise:(fun _ -> Fiber.return ())
            (fun () ->
               Memo.of_reproducible_fiber (Dune_pkg.Sys_poll.sys_ocaml_version sys_poll))))
    in
    match res with
    | Ok (Some _) -> print_endline "ok"
    | Ok None -> print_endline "none"
    | Error exns ->
      let is_cancelled (e : Exn_with_backtrace.t) =
        match e.exn with
        | Scheduler.Run.Build_cancelled
        | Memo.Non_reproducible Scheduler.Run.Build_cancelled -> true
        | Memo.Error.E err ->
          (match Memo.Error.get err with
           | Scheduler.Run.Build_cancelled -> true
           | _ -> false)
        | _ -> false
      in
      if List.exists exns ~f:is_cancelled
      then print_endline "cancelled"
      else
        List.iter exns ~f:(fun { Exn_with_backtrace.exn; _ } ->
          print_endline (Printexc.to_string exn))
  in
  Git_test_utils.run (fun () ->
    let* () = run_in_build ~cancelled:true in
    Memo.reset Memo.Invalidation.empty;
    run_in_build ~cancelled:false);
  [%expect
    {|
    cancelled
    cancelled
    |}]
;;
