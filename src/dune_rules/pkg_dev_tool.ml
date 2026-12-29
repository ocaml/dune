open Import
include Dune_pkg.Dev_tool

let install_path_base_dir_name = ".dev-tool"

let install_path_base =
  lazy
    (let dev_tool_context_name = Dune_engine.Context_name.default in
     Path.Build.L.relative
       Private_context.t.build_dir
       [ Dune_engine.Context_name.to_string dev_tool_context_name
       ; install_path_base_dir_name
       ])
;;

let universe_install_path name =
  Path.Build.relative (Lazy.force install_path_base) (Dune_pkg.Tool_name.to_string name)
;;

let sources_dir name = Path.Build.relative (universe_install_path name) ".fetch"
let installed_marker name = Path.Build.relative (universe_install_path name) ".installed"

let package_target_dir name package =
  Path.Build.L.relative
    (universe_install_path name)
    [ Package.Name.to_string package; "target" ]
;;

let exe_path t =
  let open Memo.O in
  let+ group, package = Lock_dir.tool_of_executable (exe_name t) in
  Path.Build.L.relative
    (package_target_dir (Workspace.Tool_group.name group) package)
    (exe_path_components_within_package t)
;;
