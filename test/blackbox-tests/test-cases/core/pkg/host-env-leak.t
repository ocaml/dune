Verify that ambient host OCAMLPATH and CAML_LD_LIBRARY_PATH do not leak
into locked package build environments, whether the package has locked
dependencies or not.

  $ make_lockdir
  $ make_lockpkg dep <<'EOF'
  > (version 0.0.1)
  > EOF
  $ make_lockpkg with-dep <<'EOF'
  > (version 0.0.1)
  > (depends dep)
  > (build
  >  (system "\| case ":$OCAMLPATH:" in *:/host/ocamlpath:*) echo "with-dep:ocamlpath=leaked" ;; *) echo "with-dep:ocamlpath=isolated" ;; esac
  >          "\| case ":$CAML_LD_LIBRARY_PATH:" in *:/host/stublibs:*) echo "with-dep:stublibs=leaked" ;; *) echo "with-dep:stublibs=isolated" ;; esac
  >  ))
  > EOF
  $ make_lockpkg no-deps <<'EOF'
  > (version 0.0.1)
  > (build
  >  (system "\| case ":$OCAMLPATH:" in *:/host/ocamlpath:*) echo "no-deps:ocamlpath=leaked" ;; *) echo "no-deps:ocamlpath=isolated" ;; esac
  >          "\| case ":$CAML_LD_LIBRARY_PATH:" in *:/host/stublibs:*) echo "no-deps:stublibs=leaked" ;; *) echo "no-deps:stublibs=isolated" ;; esac
  >  ))
  > EOF

  $ OCAMLPATH=/host/ocamlpath CAML_LD_LIBRARY_PATH=/host/stublibs build_pkg with-dep
  with-dep:ocamlpath=isolated
  with-dep:stublibs=isolated

  $ OCAMLPATH=/host/ocamlpath CAML_LD_LIBRARY_PATH=/host/stublibs build_pkg no-deps
  no-deps:ocamlpath=isolated
  no-deps:stublibs=isolated
