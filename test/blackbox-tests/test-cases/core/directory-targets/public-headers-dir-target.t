`public_headers` referencing a file inside a directory target should install
the directory target consistently even after promotion or under
`include_subdirs`.

Case 1: promoted directory target

  $ mkdir promoted && cd promoted
  $ make_dune_project_with_package 3.24 mypkg
  $ cat > dune <<'EOF'
  > (library
  >  (public_name mypkg)
  >  (public_headers gen/a.h))
  > 
  > (rule
  >  (targets (dir gen))
  >  (mode promote)
  >  (action (bash "mkdir gen && echo a > gen/a.h && echo b > gen/b.h")))
  > EOF

  $ dune build mypkg.install
  $ grep 'gen' _build/default/mypkg.install
    "_build/install/default/lib/mypkg/gen/a.h" {"gen/a.h"}
    "_build/install/default/lib/mypkg/gen/b.h" {"gen/b.h"}

After promotion, `gen/` exists in the source tree, so `DB.get ~dir:gen` returns
`Source_only` instead of `Generated`. Rebuilding should still find the
directory target `gen` rather than changing the install set:

  $ dune build mypkg.install
  $ grep 'gen' _build/default/mypkg.install
    "_build/install/default/lib/mypkg/gen/a.h" {"gen/a.h"}
    "_build/install/default/lib/mypkg/gen/b.h" {"gen/b.h"}

Case 2: directory target inside an `include_subdirs` group

  $ cd .. && mkdir grouped && cd grouped
  $ make_dune_project_with_package 3.24 mypkg
  $ mkdir sub
  $ cat > dune <<'EOF'
  > (include_subdirs unqualified)
  > (library
  >  (public_name mypkg)
  >  (public_headers sub/gen/a.h))
  > EOF
  $ cat > sub/dune <<'EOF'
  > (rule
  >  (targets (dir gen))
  >  (action (bash "mkdir gen && echo a > gen/a.h && echo b > gen/b.h")))
  > EOF

  $ dune build mypkg.install
  $ grep 'gen' _build/default/mypkg.install
    "_build/install/default/lib/mypkg/sub/gen/a.h" {"sub/gen/a.h"}
    "_build/install/default/lib/mypkg/sub/gen/b.h" {"sub/gen/b.h"}
