open Import

let portable_lock_dir =
  Config.make_toggle ~name:"portable_lock_dir" ~default:Setup.portable_lock_dir
;;
