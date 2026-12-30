module Loc = Dune_rules_plugin.Loc
module Path = Dune_rules_plugin.Path
module Sexp = Dune_rules_plugin.Sexp
module Query = Dune_rules_plugin.Query

let error = Dune_rules_plugin.error
let errorf = Dune_rules_plugin.errorf

module Chan = struct
  type t = Lwt_io.input_channel * Lwt_io.output_channel
end

module Plugin =
  Dune_rules_plugin.Make (Dune_rpc_lwt.V1.Private.Fiber) (Chan)
    (Dune_rpc_lwt.V1.Private.Client)

module Request = Plugin.Request

let run load_rules =
  let where = Dune_rules_plugin.where_from_env () in
  Lwt.Infix.(Dune_rpc_lwt.V1.connect_chan where >>= Plugin.run ~f:load_rules)
;;
