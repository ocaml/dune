A patch that leads a recipe can be guarded by a variable of a dependency.
Some of these are only known once the dependency is built: here conf defines
them in its .config file. Such a patch is left to the recipe.

  $ make_conf() {
  >   make_lockpkg conf <<EOF
  > (version 1.0)
  > (build
  >  (system "\| cat >conf.config <<EOF
  >          "\| opam-version: "2.0"
  >          "\| variables {
  >          "\|   $1
  >          "\| }
  >          "\| EOF
  >  ))
  > EOF
  > }
  $ make_foo() {
  >   make_lockpkg foo <<EOF
  > (version 1.0)
  > (depends conf)
  > (source (copy $PWD/_source))
  > (build
  >  (progn
  >   (when $1 (patch update.patch))
  >   $2))
  > EOF
  > }
  $ make_patch() {
  >   make_lockpkg_file foo update.patch <<'EOF'
  > --- a/foo.ml
  > +++ b/foo.ml
  > @@ -1 +1 @@
  > -let message = "original"
  > +let message = "patched"
  > EOF
  > }

The package has a dune project. A condition known only once conf is built
leaves the patch to the recipe, so foo is built by its recipe, which fails.

  $ mkdir _native
  $ cd _native
  $ make_foo_consumer && mkdir _source
  $ (cd _source && make_dune_project_with_package 3.25 foo)
  $ echo '(library (public_name foo))' > _source/dune
  $ echo 'let message = "original"' > _source/foo.ml
  $ make_patch
  $ run() {
  >   dune build main.exe && _build/default/main.exe
  > }

  $ make_conf 'feature: true'
  $ make_foo '%{pkg:conf:feature}' '(run false)'
  $ run
  File "dune.lock/foo.pkg", line 7, characters 7-12:
  7 |   (run false)))
             ^^^^^
  Error: Logs for package foo
  
  [1]
  $ make_foo '(and %{pkg:conf:installed} %{pkg:conf:feature})' '(run false)'
  $ run
  File "dune.lock/foo.pkg", line 7, characters 7-12:
  7 |   (run false)))
             ^^^^^
  Error: Logs for package foo
  
  [1]
  $ make_foo '(or_absorb_undefined_var %{pkg:absent:foo} %{pkg:conf:feature})' '(run false)'
  $ run
  File "dune.lock/foo.pkg", line 7, characters 7-12:
  7 |   (run false)))
             ^^^^^
  Error: Logs for package foo
  
  [1]
  $ make_foo '(= (catch_undefined_var %{pkg:conf:feature} true) true)' '(run false)'
  $ run
  File "dune.lock/foo.pkg", line 7, characters 7-12:
  7 |   (run false)))
             ^^^^^
  Error: Logs for package foo
  
  [1]

Variables known from the lock directory alone keep foo native.

  $ make_foo '%{pkg:conf:installed}' '(run false)'
  $ run
  patched
  $ make_foo '%{pkg:absent:installed}' '(run false)'
  $ run
  original
  $ make_foo '(and_absorb_undefined_var %{pkg:conf:feature} %{pkg:absent:installed})' '(run false)'
  $ run
  original
  $ make_foo '(or_absorb_undefined_var %{pkg:absent:foo} %{pkg:conf:feature} %{pkg:conf:installed})' '(run false)'
  $ run
  patched

Versions are metadata too: conf's recipe must not run, and a false condition
must not read its missing patch.

  $ make_lockpkg conf <<'EOF'
  > (version 1.0)
  > (build (run false))
  > EOF
  $ make_foo '(and (= %{pkg:conf:version} 1.0) (= %{pkg-self:version} 1.0))' \
  >   '(when (= %{pkg-self:version} 9.0) (patch missing.patch)) (run false)'
  $ run
  patched
  $ cd ..

The package has no dune project and is built by its recipe.

  $ mkdir _opaque
  $ cd _opaque
  $ make_lockdir
  $ make_package_project 3.26 foo
  $ mkdir _source
  $ echo 'let message = "original"' > _source/foo.ml
  $ make_patch
  $ recipe='(progn (run cat foo.ml) (run mkdir -p %{prefix}))'

  $ make_conf 'feature: true'
  $ make_foo '%{pkg:conf:feature}' "$recipe"
  $ build_pkg foo
  let message = "patched"
  $ make_conf 'feature: false'
  $ build_pkg foo
  let message = "original"
  $ make_conf 'feature: true'
  $ make_foo '(= %{pkg:conf:feature} true)' "$recipe"
  $ build_pkg foo
  let message = "patched"
  $ make_conf 'feature: false'
  $ make_foo '(not %{pkg:conf:feature})' "$recipe"
  $ build_pkg foo
  let message = "patched"

The translation of the opam filter {?conf:feature & conf:feature}, with the
variable defined and then not.

  $ defined='(and_absorb_undefined_var (not (has_undefined_var %{pkg:conf:feature})) %{pkg:conf:feature})'
  $ make_conf 'feature: true'
  $ make_foo "$defined" "$recipe"
  $ build_pkg foo
  let message = "patched"
  $ make_conf 'other: true'
  $ build_pkg foo
  let message = "original"

An undefined variable is absorbed when another operand decides the condition,
and a condition can fall back on true when its variable is undefined:

  $ make_foo '(or_absorb_undefined_var %{pkg:absent:foo} %{pkg:conf:feature})' "$recipe"
  $ make_conf 'feature: true'
  $ build_pkg foo
  let message = "patched"
  $ make_conf 'feature: false'
  $ build_pkg foo
  File "dune.lock/foo.pkg", line 6, characters 33-50:
  6 |   (when (or_absorb_undefined_var %{pkg:absent:foo} %{pkg:conf:feature}) (patch update.patch))
                                       ^^^^^^^^^^^^^^^^^
  Error: Undefined package variable "foo"
  [1]
  $ make_foo '(= (catch_undefined_var %{pkg:conf:feature} true) true)' "$recipe"
  $ build_pkg foo
  let message = "original"
  $ make_conf 'other: true'
  $ build_pkg foo
  let message = "patched"

A .config file can redefine a variable that the lock directory also gives.
The lock directory's version is used.

  $ make_conf 'version: "9.9"'
  $ make_foo '(= %{pkg:conf:version} 9.9)' "$recipe"
  $ build_pkg foo
  let message = "original"
  $ cd ..

A locked package that is only a transitive dependency is not read from the
lock directory: the patch is left to the recipe, which sees every dependency
in the closure.

  $ mkdir _transitive
  $ cd _transitive
  $ make_lockdir
  $ make_package_project 3.26 foo
  $ mkdir _source
  $ echo 'let message = "original"' > _source/foo.ml
  $ make_patch
  $ make_lockpkg trans <<'EOF'
  > (version 1.0)
  > EOF
  $ make_lockpkg conf <<'EOF'
  > (version 1.0)
  > (depends trans)
  > EOF
  $ make_foo '%{pkg:trans:installed}' "$recipe"
  $ build_pkg foo
  let message = "patched"
  $ make_foo '(= %{pkg:trans:version} 1.0)' "(progn (run echo version) $recipe)"
  $ build_pkg foo
  version
  let message = "patched"
  $ cd ..

A workspace package that is only a transitive dependency, through conf, is
left to the recipe too.

  $ mkdir _workspace
  $ cd _workspace
  $ make_lockdir
  $ cat > dune-project <<'EOF2'
  > (lang dune 3.26)
  > (package (name x) (allow_empty) (depends foo))
  > (package (name ws) (version 4.2) (allow_empty))
  > EOF2
  $ mkdir _source
  $ echo 'let message = "original"' > _source/foo.ml
  $ make_patch
  $ make_lockpkg conf <<'EOF2'
  > (version 1.0)
  > (depends ws)
  > EOF2
  $ make_foo '%{pkg:ws:installed}' "$recipe"
  $ build_pkg foo
  let message = "patched"
  $ make_foo '(= %{pkg:ws:version} 4.2)' "(progn (run echo version) $recipe)"
  $ build_pkg foo
  version
  let message = "patched"
