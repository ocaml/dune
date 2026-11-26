include Stdune
include Dune_vcs
include Dune_util
include Dune_config_file

include struct
  open Dune_engine
  module Context_name = Context_name
  module Execution_parameters = Execution_parameters
  module Fs_memo = Fs_memo
  module Build_system = Build_system
  module Build_context = Build_context
  include No_io
end

module Compound_user_error = Dune_rpc.Private.Compound_user_error

include struct
  open Dune_lang
  module Profile = Profile
  module Stanza = Stanza
  module String_with_vars = String_with_vars
  module Pform = Pform
  module Glob = Glob
  module Value = Value
  module Package_version = Package_version
  module Package_info = Package_info
  module Package_dependency = Package_dependency
  module Package = Package
  module Dune_project = Dune_project
  module Ordered_set_lang = Ordered_set_lang
  module Blang = Blang
  module Relop = Relop
end
