open Import
include Dune_pkg.Dev_tool

let install_path_base_dir_name = ".dev-tool"

let install_path_base () =
  Path.Build.L.relative
    Private_context.t.build_dir
    [ Dune_engine.Context_name.to_string Dune_engine.Context_name.default
    ; install_path_base_dir_name
    ]
;;

let universe_install_path name =
  Path.Build.relative (install_path_base ()) (Dune_pkg.Tool_name.to_string name)
;;

let sources_dir name = Path.Build.relative (universe_install_path name) ".fetch"
let installed_marker name = Path.Build.relative (universe_install_path name) ".installed"

let package_target_dir name package =
  Path.Build.L.relative
    (universe_install_path name)
    [ Package.Name.to_string package; "target" ]
;;

let package_exe_path name package exe =
  Path.Build.L.relative (package_target_dir name package) [ "bin"; Bin.add_exe exe ]
;;

let exe_path context t =
  let open Memo.O in
  let+ group, package = Lock_dir.tool_of_dev_tool context t in
  package_exe_path (Workspace.Tool_group.name group) package (exe_name t)
;;
