open Import

let subcommand ~prefix ~doc f =
  let info = Cmd.info ~doc prefix in
  Cmd.group info (List.map Dune_pkg.Dev_tool.all ~f)
;;

let which =
  subcommand
    ~prefix:"which"
    ~doc:"Command group for printing the path to wrapped tools."
    Tools_common.which_command
;;

let doc = "Command group for wrapped tools."
let info = Cmd.info ~doc "tools"

let group =
  Cmd.group
    info
    [ Tools_common.exec_command
    ; Tools_common.install_command
    ; which
    ; Tools_common.env_command
    ]
;;
