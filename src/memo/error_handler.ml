open! Import
open Node

type scope =
  { handler : Exn_with_backtrace.t -> unit Fiber.t
  ; mutable reported : Exn_set.t
  }

let var : scope option Fiber.Var.t = Fiber.Var.create None
let is_set = Fiber.map (Fiber.Var.get var) ~f:Option.is_some

let report_error error =
  let open Fiber.O in
  Fiber.Var.get var
  >>= function
  | None -> Fiber.return ()
  | Some scope ->
    if Exn_set.mem scope.reported error
    then Fiber.return ()
    else (
      scope.reported <- Exn_set.add scope.reported error;
      let* stack = Call_stack.get_call_stack_without_state () in
      let error =
        Exn_with_backtrace.map error ~f:(fun exn ->
          List.fold_left stack ~init:exn ~f:(fun exn stack_frame ->
            Error.extend_stack exn ~stack_frame))
      in
      Fiber.map
        (Fiber.collect_errors (fun () -> scope.handler error))
        ~f:(function
          | Ok () -> ()
          | Error e ->
            (* Unfortunately, by re-raising an exception here we're violating some
               Memo invariants and causing more confusing exceptions, but
               hopefully this code_error will be a hint. *)
            Code_error.raise
              "Memo error handler raised an exception"
              [ "exns", Dyn.list Exn_with_backtrace.to_dyn e ]))
;;

let with_error_handler handler f =
  Fiber.of_thunk (fun () ->
    Fiber.bind (Fiber.Var.get var) ~f:(function
      | None ->
        Call_stack.reset_cycle_error_in_the_current_run ();
        Fiber.Var.set var (Some { handler; reported = Exn_set.empty }) f
      | Some _scope ->
        Code_error.raise
          "Memo.run_with_error_handler: an error handler is already installed"
          []))
;;
