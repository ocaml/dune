open Private
module Response = Response
module Version_error = Version_error
module Call = Call
module Loc = Loc
module Target = Target
module Diagnostic = Diagnostic
module Pending_promotion = Pending_promotion
module Path = Path
module Progress = Progress
module Job = Job
module Server_info = Server_info
module Job_output = Job_output
module Message = Message
module Where = Where
module Registry = Registry
module Ansi_color = Ansi_color

module User_message = struct
  include User_message

  let loc ({ loc; _ } : t) = Stdune.Option.map loc ~f:Stdune.Loc.to_lexbuf_loc
  let paragraphs ({ paragraphs; _ } : t) = paragraphs
  let hints ({ hints; _ } : t) = hints
  let context ({ context; _ } : t) = context
  let dir ({ dir; _ } : t) = dir
  let pp = Stdune.User_message.pp
  let to_string = Stdune.User_message.to_string
end

module Compound_user_error = struct
  include Compound_user_error

  let main { main; _ } = main
  let related { related; _ } = related
  let severity { severity; _ } = severity
end

module Build_outcome_with_diagnostics = Build_outcome_with_diagnostics

module Files_to_promote = struct
  type t = Files_to_promote.t

  let all = Files_to_promote.All

  let these paths =
    Files_to_promote.These (Stdune.List.map paths ~f:Stdune.Path.Source.of_string)
  ;;
end

module Promote_targets = struct
  module Matching = Promote_targets.Matching

  type t = Promote_targets.t

  let create ~files ~matching = { Promote_targets.files; matching }
end

include Public
module Client_impl = Client

module Client = struct
  module type S = Client_impl.Public

  module Make = Client_impl.Make
end

module Action_plugin = Action_plugin
