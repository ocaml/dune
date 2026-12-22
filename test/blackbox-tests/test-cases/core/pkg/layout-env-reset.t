The compiler's reset of CAML_LD_LIBRARY_PATH should discard the earlier
export from base, but not hide a later provider's installation. Like
ocamlfind, look for lib/findlib.conf relative to a stublibs entry. An
explicit prepend to MANPATH should still come before the managed path.

  $ make_lockdir
  $ make_lockpkg base <<'EOF'
  > (version 1)
  > (exported_env (+= CAML_LD_LIBRARY_PATH /base/stublibs))
  > EOF
  $ make_lockpkg compiler <<'EOF'
  > (version 1)
  > (depends base)
  > (exported_env (= CAML_LD_LIBRARY_PATH /compiler/stublibs))
  > EOF
  $ make_lockpkg provider <<'EOF'
  > (version 1)
  > (depends compiler)
  > (build
  >  (progn
  >   (write-file findlib.conf "found\n")
  >   (write-file provider.install "lib_root: [ \"findlib.conf\" ]")))
  > (exported_env (+= MANPATH /extra-man))
  > EOF
  $ make_lockpkg consumer <<'EOF'
  > (version 1)
  > (depends provider)
  > (build
  >  (system "\| first=${CAML_LD_LIBRARY_PATH%%:*}
  >          "\| prefix=${first%/lib/stublibs}
  >          "\| echo "${first##*/}"
  >          "\| echo "${CAML_LD_LIBRARY_PATH#*:}"
  >          "\| echo "${MANPATH%%:*}"
  >          "\| rest=${MANPATH#*:}
  >          "\| test "${rest%%:*}" = "$prefix/man" || exit 1
  >          "\| cat "$prefix/lib/findlib.conf"
  >  ))
  > EOF
  $ build_pkg consumer
  stublibs
  /compiler/stublibs
  /extra-man
  found
