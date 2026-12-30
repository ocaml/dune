%{lib:...} and %{libexec:...} name a file under the install prefix of the
library they resolve: %{lib} in the rule's context, %{libexec} in its host
context. This holds for a workspace library and for a library of a locked
package mounted in the build. Before (lang dune 3.14), a program run by
name is the binary under the install prefix of the host context.

  $ make_mounted_foo _foo
  $ echo '(package (name wlib) (allow_empty))' >> dune-project
  $ make_host_target_workspace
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

A locked package reading a workspace dependency must see the file from
its own context, even when both contexts use the same lockdir.

  $ make_lockpkg consumer <<'EOF'
  > (version 0.0.1)
  > (depends wlib)
  > (install (run cp %{pkg:wlib:lib}/ctx.txt %{prefix}/result))
  > EOF
  $ dune build _build/{host,target}/.pkg/consumer/_install
  $ cat _build/host/.pkg/consumer/_install/result
  host
  $ cat _build/target/.pkg/consumer/_install/result
  target

The same holds for a natively mounted package.

  $ echo '(depends wlib)' >> dune.lock/foo.pkg
  $ cat >> _foo/dune <<'EOF'
  > (rule (target result) (action (copy %{lib:wlib:ctx.txt} %{target})))
  > EOF
  $ dune build _build/host/.pkg/foo/result _build/target/.pkg/foo/result
  $ cat _build/host/.pkg/foo/result
  host
  $ cat _build/target/.pkg/foo/result
  target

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
