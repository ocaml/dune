open Types

module Request = struct
  type ('a, 'b) t = ('a, 'b) Decl.Caller.Request.t

  module Id = Id
  module Initialize = Initialize.Request

  let caller = Decl.Both.Request.caller
  let ping = caller Procedures.Public.ping
  let diagnostics = caller Procedures.Public.diagnostics
  let format = caller Procedures.Public.format
  let flush_file_watcher = caller Procedures.Public.flush_file_watcher
  let format_dune_file = caller Procedures.Public.format_dune_file
  let promote = caller Procedures.Public.promote
  let promote_many = caller Procedures.Public.promote_many
  let pending_promotions = caller Procedures.Public.pending_promotions
  let build_dir = caller Procedures.Public.build_dir
  let runtest = caller Procedures.Public.runtest
  let server_info = caller Procedures.Public.server_info
  let get_concurrency = caller Procedures.Public.get_concurrency
  let set_concurrency = caller Procedures.Public.set_concurrency
  let build = caller Procedures.Public.build
  let job_output = caller Procedures.Public.job_output

  module Action_plugin = struct
    module Build_deps = Procedures.Public.Action_plugin.Build_deps

    let initialize = caller Procedures.Public.Action_plugin.initialize
    let build_deps = caller Procedures.Public.Action_plugin.build_deps
  end
end

module Notification = struct
  type 'a t = 'a Decl.Caller.Notification.t

  let caller = Decl.Both.Notification.caller
  let shutdown = caller Procedures.Public.shutdown
  let cancel_request = caller Procedures.Public.cancel_request
end

module Sub = struct
  type 'a t = 'a Sub.t

  let diagnostic = Sub.of_procedure Procedures.Poll.diagnostic
  let progress = Sub.of_procedure Procedures.Poll.progress
  let running_jobs = Sub.of_procedure Procedures.Poll.running_jobs
end
