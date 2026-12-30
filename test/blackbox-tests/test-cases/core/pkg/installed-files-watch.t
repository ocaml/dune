A watch server must notice when a locked package installs different files even
though the lock directory hasn't changed.

  $ mkdir -p dep project
  $ echo one > dep/first.txt
  $ cd project
  $ make_lockdir
  $ make_dune_project 3.26
  $ make_lockpkg foo <<EOF
  > (version 0.0.1)
  > (source
  >  (fetch
  >   (url file://$PWD/../dep)))
  > (install
  >  (system "cp *.txt %{pkg-self:share}"))
  > EOF

  $ use() {
  >   cat >dune <<EOF
  > (rule
  >  (with-stdout-to out
  >   (cat %{pkg:foo:share:$1})))
  > EOF
  > }

  $ use first.txt
  $ start_dune
  $ build out
  Success
  $ wait_for_watch_build_summary 1
  $ cat _build/default/out
  one

Change the contents of the installed file, keeping its name:

  $ echo two > ../dep/first.txt
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build out
  Success
  $ wait_for_watch_build_summary 2
  $ cat _build/default/out
  two

Install a file with another name instead:

  $ mv ../dep/first.txt ../dep/second.txt
  $ use second.txt
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build out
  Success
  $ wait_for_watch_build_summary 3
  $ cat _build/default/out
  two

  $ stop_dune_quiet
