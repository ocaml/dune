open Types

module Request = struct
  type ('a, 'b) t = ('a, 'b) Decl.Request.witness

  module Id = Id
  module Initialize = Initialize.Request

  let ping = Procedures.Public.ping.decl
  let diagnostics = Procedures.Public.diagnostics.decl
  let format = Procedures.Public.format.decl
  let flush_file_watcher = Procedures.Public.flush_file_watcher.decl
  let format_dune_file = Procedures.Public.format_dune_file.decl
  let promote = Procedures.Public.promote.decl
  let promote_many = Procedures.Public.promote_many.decl
  let pending_promotions = Procedures.Public.pending_promotions.decl
  let build_dir = Procedures.Public.build_dir.decl
  let runtest = Procedures.Public.runtest.decl
  let server_info = Procedures.Public.server_info.decl
  let get_concurrency = Procedures.Public.get_concurrency.decl
  let set_concurrency = Procedures.Public.set_concurrency.decl
  let build = Procedures.Public.build.decl
  let job_output = Procedures.Public.job_output.decl

  module Action_plugin = struct
    module Build_deps = Procedures.Public.Action_plugin.Build_deps

    let initialize = Procedures.Public.Action_plugin.initialize.decl
    let build_deps = Procedures.Public.Action_plugin.build_deps.decl
  end
end

module Notification = struct
  type 'a t = 'a Decl.Notification.witness

  let shutdown = Procedures.Public.shutdown.decl
  let cancel_request = Procedures.Public.cancel_request.decl
end

module Sub = struct
  type 'a t = 'a Sub.t

  let diagnostic = Sub.of_procedure Procedures.Poll.diagnostic
  let progress = Sub.of_procedure Procedures.Poll.progress
  let running_jobs = Sub.of_procedure Procedures.Poll.running_jobs
end
