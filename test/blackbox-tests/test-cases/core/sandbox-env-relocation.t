Demonstrate that build-dir paths in Action.Full.props.env are not relocated
into the sandbox:
1. (deps (package ...)) install-layout env vars (PATH, OCAMLPATH,
CAML_LD_LIBRARY_PATH) point outside the sandbox even though the layout files
are staged into it.
2. (env (_ (binaries ...))) local_bin_dirs in PATH point outside the sandbox.
3. dune-site DUNE_DIR_LOCATIONS points to the unsandboxed install-layout dir.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using dune_site 0.1)
  > (package
  >  (name mypkg)
  >  (sites (share data)))
  > EOF

  $ cat > mytool.sh <<'EOF'
  > #!/bin/sh
  > echo "ran-mytool"
  > EOF
  $ chmod +x mytool.sh

  $ cat > pkgbin.sh <<'EOF'
  > #!/bin/sh
  > echo "ran-pkgbin"
  > EOF
  $ chmod +x pkgbin.sh

  $ echo "site-data" > data.txt

  $ cat > dune <<'EOF'
  > (env
  >  (_
  >   (binaries (./mytool.sh as mytool))))
  > 
  > (install
  >  (package mypkg)
  >  (section bin)
  >  (files (pkgbin.sh as pkgbin)))
  > 
  > (install
  >  (package mypkg)
  >  (section (site (mypkg data)))
  >  (files data.txt))
  > 
  > (rule
  >  (target out)
  >  (deps (package mypkg) %{bin:mytool} (sandbox always))
  >  (action
  >   (with-stdout-to %{target}
  >    (bash "\| echo "PWD=$PWD"
  >          "\| echo "mytool=$(command -v mytool)"
  >          "\| echo "pkgbin=$(command -v pkgbin)"
  >          "\| echo "OCAMLPATH_HEAD=${OCAMLPATH%%:*}"
  >          "\| echo "CAML_LD_LIBRARY_PATH_HEAD=${CAML_LD_LIBRARY_PATH%%:*}"
  >          "\| echo "DUNE_DIR_LOCATIONS=$DUNE_DIR_LOCATIONS"
  >          "\| echo "staged-mytool=$(test -e .bin/mytool && echo yes || echo no)"
  >          "\| echo "staged-pkgbin=$(test -e ../_private/default/.packages/*/bin/pkgbin && echo yes || echo no)"
  >    ))))
  > EOF

  $ dune build out
  $ cat _build/default/out | dune_cmd subst "$PWD" '$PWD' | dune_cmd subst '[0-9a-f]{32}' '$DIGEST'
  PWD=$PWD/_build/.sandbox/$DIGEST/default
  mytool=$PWD/_build/default/.bin/mytool
  pkgbin=$PWD/_build/_private/default/.packages/$DIGEST/bin/pkgbin
  OCAMLPATH_HEAD=$PWD/_build/_private/default/.packages/$DIGEST/lib
  CAML_LD_LIBRARY_PATH_HEAD=$PWD/_build/_private/default/.packages/$DIGEST/lib/stublibs
  DUNE_DIR_LOCATIONS=mypkg:share:$PWD/_build/_private/default/.packages/$DIGEST/share/mypkg
  staged-mytool=yes
  staged-pkgbin=yes
