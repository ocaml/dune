Test that %{pkg:...} in regular rules introduces a dependency on the
lock-file package.

  $ make_lockdir

  $ make_lockpkg lockpkg <<'EOF'
  > (version 0.0.1)
  > (install
  >  (progn
  >   (run mkdir -p %{pkg-self:share})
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

  $ prefix="$(get_build_pkg_dir lockpkg)/_install/"
  $ dune rules --format=json _build/default/output |
  >   jq_dune -r --arg prefix "$prefix" '.[] | ruleDepFilePaths | ltrimstr($prefix)'
  cookie
  share/lockpkg/data.txt

An action using a file of a package reruns when the package installs an
unrelated file:

  $ make_changing() {
  >   make_lockpkg changing <<EOF
  > (version 0.0.1)
  > (install
  >  (progn
  >   (run mkdir -p %{pkg-self:share})
  >   (system "echo $1 > %{pkg-self:share}/data.txt")
  >   (system "echo $1 > %{pkg-self:share}/$2")))
  > EOF
  > }

  $ cat >dune <<EOF
  > (rule
  >  (target output)
  >  (action
  >   (with-stdout-to %{target} (run cat %{pkg:changing:share:data.txt}))))
  > EOF

  $ build_output() {
  >   dune build ./output && cat _build/default/output
  >   dune trace cat | jq -r '
  >     select(.cat == "process" and .name == "start")
  >     | select(.args.prog | endswith("/cat"))
  >     | "ran"
  >   '
  > }

  $ make_changing one other
  $ build_output
  one
  ran

  $ make_changing one unrelated
  $ build_output
  one
  ran

It also reruns when the file itself changes:

  $ make_changing two unrelated
  $ build_output
  two
  ran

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
