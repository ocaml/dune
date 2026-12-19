module Scheduler = Dune_scheduler.Scheduler
module Sexp = Dune_rules_plugin.Sexp

module Plugin =
  Dune_rules_plugin.Make (Rpc.Private.Fiber) (Rpc.Csexp_rpc.Session) (Rpc.Client)

let shellcheck_fields =
  Sexp.Parser.parse_string
    ~fname:"shellcheck_rules.ml"
    ~mode:Many
    {|
(alias runtest)
(enabled_if %{bin-available:shellcheck})
(action (run %{bin:shellcheck} -s bash %{deps}))
|}
  |> List.map Sexp.Ast.remove_locs
;;

let rules = function
  | [] -> invalid_arg "Expected (plugin.shellcheck <script> ...)"
  | scripts ->
    [ Sexp.List
        (Sexp.atom "rule" :: List (Sexp.atom "deps" :: scripts) :: shellcheck_fields)
    ]
;;

let () =
  let where =
    match Rpc.Where.Where.get ~env:Sys.getenv_opt ~build_dir:"_build" with
    | Ok (Some where) -> where
    | Ok None -> invalid_arg "this program must be started by Dune"
    | Error exn -> raise exn
  in
  let config : Scheduler.Config.t =
    { concurrency = 1; print_ctrl_c_warning = false; watch_exclusions = [] }
  in
  try
    Scheduler.Run.go config ~file_watcher:No_watcher (fun () ->
      let open Fiber.O in
      let* conn =
        Rpc.Csexp_rpc.Client.create (Rpc.Where.to_socket where)
        |> Rpc.Csexp_rpc.Client.connect_exn
      in
      Plugin.run conn ~f:(fun args -> Fiber.return (rules args)))
  with
  | Dune_scheduler.Shutdown.E Requested -> ()
  | Dune_scheduler.Shutdown.E (Signal _) -> exit 130
  | Dune_scheduler.Shutdown.E (Failure | Timeout)
  | Dune_util.Report_error.Already_reported -> exit 1
;;
