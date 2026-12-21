open Import

let doc = "Command group for wrapped tools."
let info = Cmd.info ~doc "tools"

let group =
  Cmd.group
    info
    [ Tools_common.exec_command
    ; Tools_common.install_command
    ; Tools_common.which_command
    ; Tools_common.env_command
    ]
;;
