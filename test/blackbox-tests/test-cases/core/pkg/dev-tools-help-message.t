Exercise printing the help messages for dev tools commands.

Disable the pagers, as the command line parser might use a pager from the users
system which will reformat the output if not specifically requesting `plain`
output.

  $ export PAGER=false
  $ export MANPAGER=false

Output the help text:

  $ dune tools exec --help=plain | sed '/OPTIONS/q'
  NAME
         dune-tools-exec - Run an executable provided by a tool group, locking
         and building it first if needed.
  
  SYNOPSIS
         dune tools exec [OPTION]… EXECUTABLE [ARGS]…
  
  ARGUMENTS
         ARGS
             Arguments passed to the executable. Pass flags after '--', such as
             'dune tools exec ocamlformat -- --help'.
  
         EXECUTABLE (required)
             The executable to run.
  
  OPTIONS
