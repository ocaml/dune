Count system probes when a command processes multiple lock directories.
The system OCaml version is independent of the selected lock directory.

  $ mkrepo
  $ mkpkg foo
  $ cat > dune-project <<EOF
  > (lang dune 3.21)
  > (package (name bar) (depends foo))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.21)
  > (pkg enabled)
  > (lock_dir (repositories mock))
  > (lock_dir (path alt.lock) (repositories mock))
  > (repository (name mock) (url "file://$PWD/mock-opam-repository"))
  > EOF

Count the ocamlc -vnum processes in the trace instead of overriding the version
directly:

  $ unset DUNE_CONFIG__SYS_OCAML_VERSION
  $ count_probes () {
  >   dune "$@" > output 2>&1 || { cat output; return 1; }
  >   dune trace cat | jq_dune -s '[ .[] | progMatching("ocamlc")
  >     | select(.process_args == ["-vnum"]) ] | length'
  > }

There is nothing to probe before the lock directories exist:

  $ count_probes pkg validate-lockdir --all
  0
  $ count_probes describe pkg list-locked-dependencies --all
  0

Create both lock directories and compare single-directory and --all queries:

  $ count_probes pkg lock --all
  1
  $ count_probes pkg print-solver-env --all
  1
  $ count_probes pkg outdated
  1
  $ count_probes pkg outdated --all
  2
  $ count_probes pkg validate-lockdir --all
  2
  $ count_probes describe pkg lock --all
  2
  $ count_probes describe pkg list-locked-dependencies --all
  2
