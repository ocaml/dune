A locked package depends on a workspace package and uses (withenv ...) to
extend OCAMLPATH and PATH in its build action. Updating those variables with
(withenv ...) must preserve the workspace install layout entries.

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (package (name myws))
  > EOF

  $ mkdir src
  $ cat > src/dune <<EOF
  > (library (public_name myws) (modules myws))
  > (executable (name ws_tool) (public_name ws-tool) (package myws) (modules ws_tool))
  > EOF
  $ cat > src/myws.ml <<EOF
  > let x = 1
  > EOF
  $ cat > src/ws_tool.ml <<EOF
  > let () = print_endline "from ws-tool"
  > EOF

  $ make_lockdir
  $ make_lockpkg mylock <<'EOF'
  > (version 0.0.1)
  > (depends myws)
  > (build
  >  (withenv
  >   ((+= OCAMLPATH /extra/lib)
  >    (+= PATH /extra/bin))
  >   (system "\| echo "ocamlpath_first=${OCAMLPATH%%:*}"
  >           "\| rest=${OCAMLPATH#*:}
  >           "\| echo "has_myws_meta=$(test -f "${rest%%:*}/myws/META" && echo yes || echo no)"
  >           "\| echo "$PATH" | tr ':' '\n' | grep -E '^(/extra/bin|.*/.packages/.*/bin)$' | head -n 2 | sed 's|.*/.packages/.*/bin|ws-layout-bin|'
  >           "\| ws-tool 2>/dev/null || echo "ws-tool missing"
  >   )))
  > EOF

  $ build_pkg mylock
  ocamlpath_first=/extra/lib
  has_myws_meta=yes
  /extra/bin
  ws-layout-bin
  from ws-tool
