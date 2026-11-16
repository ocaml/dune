Here we observe the documentation for the dune cache commands.

  $ dune cache --help=plain
  NAME
         dune-cache - Manage Dune's shared cache of build artifacts.
  
  SYNOPSIS
         dune cache COMMAND …
  
  DESCRIPTION
         Dune can share build artifacts between workspaces. We currently only
         support a few subcommands; however, we plan to provide more
         functionality soon.
  
  COMMANDS
         clear [OPTION]…
             Clear the Dune cache.
  
         size [--machine-readable] [OPTION]…
             Query the size of the Dune cache.
  
         trim [--size=BYTES] [--trimmed-size=BYTES] [OPTION]…
             Trim the Dune cache.
  
  COMMON OPTIONS
         --help[=FMT] (default=auto)
             Show this help in format FMT. The value FMT must be one of auto,
             pager, groff or plain. With auto, the format is pager or plain
             whenever the TERM env var is dumb or undefined.
  
         --version
             Show version information.
  
  EXIT STATUS
         dune cache exits with:
  
         0   on success.
  
         1   if an error happened.
  
         130 if it was interrupted by a signal.
  
  SEE ALSO
         dune(1)
  
Testing the output of `dune cache size --machine-readable`

  $ dune cache size --help=plain
  NAME
         dune-cache-size - Query the size of the Dune cache.
  
  SYNOPSIS
         dune cache size [--machine-readable] [OPTION]…
  
         Compute the total size of files in the Dune cache which are not
         hardlinked from any build directory and output it in a human-readable
         form.
  
  OPTIONS
         --machine-readable
             Outputs size as a plain number of bytes.
  
  COMMON OPTIONS
         --debug-backtraces
             Always print exception backtraces.
  
         --help[=FMT] (default=auto)
             Show this help in format FMT. The value FMT must be one of auto,
             pager, groff or plain. With auto, the format is pager or plain
             whenever the TERM env var is dumb or undefined.
  
         --version
             Show version information.
  
  EXIT STATUS
         dune cache size exits with:
  
         0   on success.
  
         1   if an error happened.
  
         130 if it was interrupted by a signal.
  
  SEE ALSO
         dune(1)
  

Testing the output of dune cache clear.

  $ dune cache clear --help=plain | grep -- '--debug-backtraces'
         --debug-backtraces

Commands that now expose the shared no-build backtrace flag:

  $ dune promote --help=plain | grep -- '--debug-backtraces'
         --debug-backtraces
  $ dune trace cat --help=plain | grep -- '--debug-backtraces'
         --debug-backtraces
  $ dune trace commands --help=plain | grep -- '--debug-backtraces'
         --debug-backtraces

Testing the output of dune cache trim.

  $ dune cache trim --help=plain
  NAME
         dune-cache-trim - Trim the Dune cache.
  
  SYNOPSIS
         dune cache trim [--size=BYTES] [--trimmed-size=BYTES] [OPTION]…
  
         Remove unused files from the Dune cache. A cached file is unused when
         no build directory hardlinks to it. Files still in use are kept, since
         removing them would not free any disk space.
  
         By default, all unused files are removed. To keep some of them, pass
         one of the following options. Both remove the least recently used
         files first and only count unused files.
  
         --size=BYTES
             How much to keep: remove unused files until at most BYTES of them
             remain.
  
         --trimmed-size=BYTES
             How much to remove: remove unused files until BYTES have been
             freed.
  
         In copy mode, build directories do not hardlink to the cache, so every
         cached file counts as unused.
  
  OPTIONS
         --size=BYTES
             Amount of unused files to keep in the cache. BYTES is the number
             of bytes followed by a unit. Byte units can be one of B, kB, KiB,
             MB, MiB, GB, GiB, TB or TiB.
  
         --trimmed-size=BYTES
             Amount of unused files to remove from the cache. BYTES is the same
             as for --size. Cannot be combined with --size.
  
  COMMON OPTIONS
         --debug-backtraces
             Always print exception backtraces.
  
         --help[=FMT] (default=auto)
             Show this help in format FMT. The value FMT must be one of auto,
             pager, groff or plain. With auto, the format is pager or plain
             whenever the TERM env var is dumb or undefined.
  
         --version
             Show version information.
  
  EXIT STATUS
         dune cache trim exits with:
  
         0   on success.
  
         1   if an error happened.
  
         130 if it was interrupted by a signal.
  
  EXAMPLES
         Removing all unused files from the Dune cache.
         
                    $ dune cache trim 
  
         Keeping at most 1 GB of unused files in the Dune cache.
         
                    $ dune cache trim --size=1GB 
  
         Freeing 2 GB of unused files from the Dune cache.
         
                    $ dune cache trim --trimmed-size=2GB 
  
         If the cache holds 3 GB of unused files, the last two commands both
         leave 1 GB of them.
  
  SEE ALSO
         dune(1)
  
