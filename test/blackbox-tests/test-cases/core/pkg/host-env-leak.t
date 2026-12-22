When a locked package has at least one locked dependency, Pkg.build_env
sets OCAMLPATH and CAML_LD_LIBRARY_PATH, replacing the ambient host
environment. When a locked package has no locked dependencies, Pkg.build_env
is empty and the ambient host OCAMLPATH and CAML_LD_LIBRARY_PATH leak into
the package's build environment.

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
  no-deps:ocamlpath=leaked
  no-deps:stublibs=leaked
