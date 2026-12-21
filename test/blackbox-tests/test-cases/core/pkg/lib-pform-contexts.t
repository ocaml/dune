%{lib:...} and %{libexec:...} name a file under the install prefix of the
library they resolve: %{lib} in the rule's context, %{libexec} in its host
context. This holds for a workspace library and for a library of a locked
package built by a nested dune in its default context. Before (lang dune 3.14),
a program run by name is the binary under the install prefix of the host context.

  $ make_lockdir
  $ make_named_package_project main 3.26 foo
  $ make_lockpkg foo <<EOF
  > (version 0.0.1)
  > (source (copy "$PWD/_foo"))
  > (dune)
  > EOF
  $ echo '(package (name wlib) (allow_empty))' >> dune-project
  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.25)
  > (context (default (name host)))
  > (context (default (name target) (host host)))
  > EOF
  $ echo '(pkg enabled)' >> dune-workspace

Both libraries install a file recording the context it was built in, and both
packages install a binary.

  $ make_dir_with_dune wlib <<'EOF'
  > (library (public_name wlib))
  > (rule (with-stdout-to ctx.txt (echo %{context_name})))
  > (install (section lib) (package wlib) (files ctx.txt))
  > (rule (target wtool) (action (system "printf '#!/bin/sh\\necho $0\\n' > wtool; chmod +x wtool")))
  > (install (section bin) (package wlib) (files wtool))
  > EOF
  $ make_dir_with_dune _foo <<'EOF'
  > (library (public_name foo))
  > (rule (with-stdout-to ctx.txt (echo %{context_name})))
  > (install (section lib) (files ctx.txt))
  > (rule (target footool) (action (system "printf '#!/bin/sh\\necho $0\\n' > footool; chmod +x footool")))
  > (install (section bin) (files footool))
  > EOF
  $ (cd _foo && make_dune_project_with_package 3.25 foo)

Look up both libraries from the workspace.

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
  $ make_dir_with_dune old <<'EOF'
  > (rule
  >  (alias run-by-name)
  >  (action
  >   (progn
  >    (run wtool)
  >    (run footool))))
  > EOF
  $ (cd old && make_dune_project 3.13)

  $ dune build @_build/target/show 2>&1 | censor
  lib wlib: ../install/target/lib/wlib/ctx.txt
  target
  libexec wlib: ../install/host/lib/wlib/ctx.txt
  host
  lib foo: ../_private/target/.pkg/foo/target/lib/foo/ctx.txt
  default
  libexec foo: ../_private/host/.pkg/foo/target/lib/foo/ctx.txt
  default
  $ dune build @_build/host/show 2>&1 | censor
  lib wlib: ../install/host/lib/wlib/ctx.txt
  host
  libexec wlib: ../install/host/lib/wlib/ctx.txt
  host
  lib foo: ../_private/host/.pkg/foo/target/lib/foo/ctx.txt
  default
  libexec foo: ../_private/host/.pkg/foo/target/lib/foo/ctx.txt
  default
  $ dune build @_build/target/old/run-by-name 2>&1 | censor
  ../../install/host/bin/wtool
  ../../_private/host/.pkg/foo/target/bin/footool
  $ dune build @_build/host/old/run-by-name 2>&1 | censor
  ../../install/host/bin/wtool
  ../../_private/host/.pkg/foo/target/bin/footool
