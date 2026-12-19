open Stdune
module Scheduler = Dune_scheduler.Scheduler
module Sexp = Dune_rules_plugin.Sexp

module Plugin =
  Dune_rules_plugin.Make (Rpc.Private.Fiber) (Rpc.Csexp_rpc.Session) (Rpc.Client)

let atom = Sexp.atom
let list xs = Sexp.List xs

let parse_sexps str =
  Sexp.Parser.parse_string ~fname:"plugin/dune_rules/main.ml" ~mode:Many str
  |> List.map ~f:Sexp.Ast.remove_locs
;;

let parse_args decoder args =
  let ast = Sexp.Ast.List (Loc.none, List.map args ~f:(Sexp.Ast.add_loc ~loc:Loc.none)) in
  Sexp.Decoder.parse decoder Univ_map.empty ast
;;

let bash_n_fields =
  parse_sexps
    {|
(alias runtest)
(action (run %{bin:bash} -n %{deps}))
|}
;;

let shellcheck_fields =
  parse_sexps
    {|
(alias runtest)
(enabled_if %{bin-available:shellcheck})
(action (run %{bin:shellcheck} -s bash %{deps}))
|}
;;

let check_sh scripts =
  let scripts = Nonempty_list.to_list scripts in
  let bash_rules =
    List.map scripts ~f:(fun script ->
      list (atom "rule" :: list [ atom "deps"; atom script ] :: bash_n_fields))
  in
  let shellcheck_rule =
    list
      (atom "rule" :: list (atom "deps" :: List.map scripts ~f:atom) :: shellcheck_fields)
  in
  bash_rules @ [ shellcheck_rule ]
;;

let decode_command =
  let open Sexp.Decoder in
  sum
    [ ( "check-sh"
      , let+ scripts = repeat1 string in
        check_sh scripts )
    ]
;;

let rules args = parse_args decode_command args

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
