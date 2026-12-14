Stale-artifact cleanup should report non-ENOENT errors (such as EACCES) when
reading a build directory instead of silently skipping cleanup:

  $ make_dune_project 3.14
  $ mkdir sub
  $ cat > sub/dune <<EOF
  > (alias (name check))
  > EOF

  $ mkdir -p _build/default/sub
  $ touch _build/default/sub/stale
  $ chmod 000 _build/default/sub

  $ dune build @sub/check
  Error: Unable to read directory _build/default/sub
  Reason: opendir(_build/default/sub): Permission denied
  [1]

  $ chmod 755 _build/default/sub
  $ test -e _build/default/sub/stale && echo "stale artifact still present"
  stale artifact still present
