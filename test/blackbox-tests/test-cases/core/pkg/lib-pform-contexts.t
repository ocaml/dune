%{lib:...} and %{libexec:...} name a file under the install prefix of the
library they resolve: %{lib} in the rule's context, %{libexec} in its host
context. This holds for a workspace library and for a library of a locked
package mounted in the build. Before (lang dune 3.14), a program run by
name is the binary under the install prefix of the host context.

  $ make_lockdir
  $ make_named_package_project main 3.26 foo
  $ cat >>dune-project <<'EOF'
  > (package (name wlib) (allow_empty))
  > EOF
  $ cat >dune-workspace <<'EOF'
  > (lang dune 3.25)
  > (pkg enabled)
  > (context (default (name host)))
  > (context (default (name target) (host host)))
  > EOF

Both libraries install a file recording the context it was built in, and both
packages install a binary.

  $ mkdir wlib
  $ cat >wlib/dune <<'EOF'
  > (library (public_name wlib))
  > (rule (with-stdout-to ctx.txt (echo %{context_name})))
  > (install (section lib) (package wlib) (files ctx.txt))
  > (rule (target wtool) (action (system "printf '#!/bin/sh\\necho $0\\n' > wtool; chmod +x wtool")))
  > (install (section bin) (package wlib) (files wtool))
  > EOF
  $ mkdir _foo
  $ cat >_foo/dune-project <<'EOF'
  > (lang dune 3.25)
  > (package (name foo))
  > EOF
  $ cat >_foo/dune <<'EOF'
  > (library (public_name foo))
  > (rule (with-stdout-to ctx.txt (echo %{context_name})))
  > (install (section lib) (files ctx.txt))
  > (rule (target footool) (action (system "printf '#!/bin/sh\\necho $0\\n' > footool; chmod +x footool")))
  > (install (section bin) (files footool))
  > EOF
  $ make_dune_source_lockpkg native foo "$PWD/_foo"

  $ cat >dune <<'EOF'
  > (rule
  >  (alias show)
  >  (action
  >   (progn
  >    (echo "lib wlib: %{lib:wlib:ctx.txt}\n")
  >    (cat %{lib:wlib:ctx.txt})
  >    (echo "\n")
  >    (echo "libexec wlib: %{libexec:wlib:ctx.txt}\n")
  >    (cat %{libexec:wlib:ctx.txt})
  >    (echo "\n")
  >    (echo "lib foo: %{lib:foo:ctx.txt}\n")
  >    (cat %{lib:foo:ctx.txt})
  >    (echo "\n")
  >    (echo "libexec foo: %{libexec:foo:ctx.txt}\n")
  >    (cat %{libexec:foo:ctx.txt})
  >    (echo "\n"))))
  > EOF
  $ mkdir old
  $ echo '(lang dune 3.13)' > old/dune-project
  $ cat >old/dune <<'EOF'
  > (rule
  >  (alias run-by-name)
  >  (action
  >   (progn
  >    (run wtool)
  >    (run footool))))
  > EOF

  $ dune build @_build/target/show 2>&1 | censor
  lib wlib: ../install/target/lib/wlib/ctx.txt
  target
  libexec wlib: ../install/host/lib/wlib/ctx.txt
  host
  lib foo: ../_private/target/.packages/$DIGEST/lib/foo/ctx.txt
  target
  libexec foo: ../_private/host/.packages/$DIGEST/lib/foo/ctx.txt
  host
  $ dune build @_build/host/show 2>&1 | censor
  lib wlib: ../install/host/lib/wlib/ctx.txt
  host
  libexec wlib: ../install/host/lib/wlib/ctx.txt
  host
  lib foo: ../_private/host/.packages/$DIGEST/lib/foo/ctx.txt
  host
  libexec foo: ../_private/host/.packages/$DIGEST/lib/foo/ctx.txt
  host
  $ dune build @_build/target/old/run-by-name 2>&1 | censor
  ../../install/host/bin/wtool
  ../../_private/host/.packages/$DIGEST/bin/footool
  $ dune build @_build/host/old/run-by-name 2>&1 | censor
  ../../install/host/bin/wtool
  ../../_private/host/.packages/$DIGEST/bin/footool
