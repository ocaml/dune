Test that %{pkg:...} in regular rules introduces a dependency on the
lock-file package.

  $ make_lockdir

On Windows, stripping the suffix from a binary named .exe would leave an
empty name. This must not break looking up the package's files or building its
dependents.

  $ make_lockpkg lockpkg <<'EOF'
  > (version 0.0.1)
  > (install
  >  (progn
  >   (run mkdir -p %{pkg-self:share} %{pkg-self:bin})
  >   (run touch %{pkg-self:bin}/.exe)
  >   (system "echo lock-data > %{pkg-self:share}/data.txt")))
  > EOF

  $ make_dune_project 3.26

The rule depends on the lock-file package cookie and the resolved file:

  $ cat >dune <<EOF
  > (rule
  >  (target output)
  >  (action (with-stdout-to %{target} (echo %{pkg:lockpkg:share:data.txt}))))
  > EOF

CR-someday alizter: inspecting the rule requires a prior build because
Install_cookie.load_exn runs eagerly during dep evaluation.

  $ dune build _build/default/output 2>&1

  $ prefix="$(get_build_pkg_dir lockpkg)/target/"
  $ dune rules --format=json _build/default/output |
  >   jq_dune -r --arg prefix "$prefix" '.[] | ruleDepFilePaths | ltrimstr($prefix)'
  cookie
  share/lockpkg/data.txt

Requesting a file that doesn't exist in the lock-file package is rejected:

  $ cat >dune <<EOF
  > (rule
  >  (alias test-missing)
  >  (action (echo "%{pkg:lockpkg:share:missing.txt}\n")))
  > EOF

  $ dune build @test-missing 2>&1
  File "dune", line 3, characters 16-48:
  3 |  (action (echo "%{pkg:lockpkg:share:missing.txt}\n")))
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: File missing.txt not found in section share of package lockpkg
  [1]

A dependent of the package can be built:

  $ make_lockpkg dependent <<'EOF'
  > (version 0.0.1)
  > (depends lockpkg)
  > (build
  >  (run echo built))
  > EOF

  $ build_pkg dependent
  built
