open Import

let lock_dev_tools = Config.make_toggle ~name:"lock_dev_tool" ~default:Setup.lock_dev_tool

let portable_lock_dir =
  Config.make_toggle ~name:"portable_lock_dir" ~default:Setup.portable_lock_dir
;;
