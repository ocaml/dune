When a locked package renames a header, the same watch server must resolve
%{pkg:...} against the new install cookie (the list of files the package
installed), not the one it read for the previous compile_commands.json.

  $ make_lockdir
  $ make_dune_project 3.26
  $ echo '(generate_compile_commands true)' >> dune-project
  $ touch stub.c

Have base install one header and ask for that same header in stub.c's flags:

  $ set_header() {
  >   make_lockpkg base <<EOF
  > (version 1)
  > (install
  >  (system "touch %{pkg-self:share}/$1"))
  > EOF
  >   cat >dune <<EOF
  > (foreign_library
  >  (archive_name stub)
  >  (language c)
  >  (flags -include %{pkg:base:share:$1}))
  > EOF
  > }

  $ show_include() {
  >   jq -r '.[].arguments[]' compile_commands.json | grep -A1 '^-include$'
  > }

Generating compile_commands.json expands -include without compiling stub.c.
This exercises lazy flag expansion: Dune collects dependencies without
building them, but %{pkg:...} still has to read the cookie to check the name.
Build base before each lookup so the cookie is already on disk.

Read the first cookie. Keep the server running for both lookups, waiting for
it to go idle after each build:

  $ set_header config-v1.h
  $ start_dune
  $ build_pkg base
  Success
  $ wait_for_watch_build_summary 1
  $ dune build compile_commands.json && show_include
  Success
  -include
  ../_private/default/.pkg/base/target/share/base/config-v1.h
  $ wait_for_watch_build_summary 2

Rename the header in both the install action and the flags. Flush the watcher
so the server sees both edits before rebuilding base. The cookie at the same
path should now list only config-v2.h:

  $ set_header config-v2.h
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build_pkg base
  Success
  $ wait_for_watch_build_summary 3
  $ show_pkg_cookie base | grep -o 'config-.*\.h'
  config-v2.h

If the server reuses the first lazy read, it rejects config-v2.h and
suggests config-v1.h instead:

  $ dune build compile_commands.json && show_include
  Success
  -include
  ../_private/default/.pkg/base/target/share/base/config-v2.h
  $ wait_for_watch_build_summary 4
  $ stop_dune_quiet
