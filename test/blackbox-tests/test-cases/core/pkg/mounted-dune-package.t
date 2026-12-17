An eligible locked Dune project builds in the current graph. The recorded
opaque recipe must not run, and the fetched inputs must not own the artifact
root.

  $ make_foo_consumer
  $ mkdir _foo
  $ (cd _foo && make_dune_project_with_package 3.25 foo)
  $ echo '(version 2.0)' >> _foo/dune-project
  $ cat > _foo/dune <<'EOF'
  > (library (public_name foo))
  > (install (section share_root) (files (foo.el as emacs/site-lisp/foo.el)))
  > (install (section lib_root) (files (META.shim as foo_top/META)))
  > EOF
  $ touch _foo/foo.el _foo/META.shim
  $ echo 'let message = "native"' > _foo/foo.ml
  $ echo unselected > _foo/unused.txt
  $ lock_native() {
  >   make_lockpkg "$1" <<EOF
  > (version 1.0)
  > (source (copy "$2"))
  > (build (run false))
  > EOF
  > }
  $ lock_native foo "$PWD/_foo"

  $ dune build main.exe
  $ _build/default/main.exe
  native
  $ test -f _build/default/.pkg/foo/.foo.objs/native/foo.cmx
  $ test ! -e _build/default/.pkg/foo/unused.txt

Native installation uses the shared materializer, with metadata describing the
lock version rather than the authored version or an opaque recipe output.

  $ dune build @pkg-install
  $ grep '^version' _build/default/.pkg/foo/META.foo
  version = "1.0"
  $ test -L _build/_private/default/.packages/*/lib/foo/META

An opaque recipe consumes the native package through the shared layout. Its
installed library retains the native provider when resolving its requirements.

  $ make_lockpkg opaque <<'EOF'
  > (version 1.0)
  > (depends foo)
  > (build
  >  (progn
  >   (write-file opaque.ml "let message = Foo.message")
  >   (run ocamlc -I %{pkg:foo:lib} -a -o opaque.cma opaque.ml)
  >   (run ocamlopt -I %{pkg:foo:lib} -a -o opaque.cmxa opaque.ml)
  >   (write-file META "requires = \"foo\"\narchive(byte) = \"opaque.cma\"\narchive(native) = \"opaque.cmxa\"\n")
  >   (write-file opaque.install "lib: [ \"META\" \"opaque.cmi\" \"opaque.cma\" \"opaque.cmx\" \"opaque.cmxa\" \"opaque.a\" ]")))
  > EOF
  $ make_named_package_project main 3.26 opaque
  $ echo '(executable (name main) (libraries opaque))' > dune
  $ echo 'let () = print_endline Opaque.message' > main.ml
  $ dune build main.exe
  $ _build/default/main.exe
  native

A source update to the native library is observed through its opaque consumer.

  $ echo 'let message = "native/false"' > _foo/foo.ml

A second native project can consume that opaque library without searching an
unrelated provider. Its actions use the mounted project root.

  $ printf '(version 1.0)\n(build (run false))\n' > dune.lock/unrelated.pkg
  $ mkdir _bar
  $ (cd _bar && make_dune_project_with_package 3.25 bar)
  $ cat > _bar/dune <<'EOF'
  > (library (public_name bar) (libraries opaque))
  > (rule
  >  (target generated.ml)
  >  (action
  >   (with-stdout-to %{target}
  >    (run sh -c "test \"$DUNE_PROJECT_ROOT\" = \"$PWD\" && echo 'let suffix = \"/bar\"'"))))
  > EOF
  $ echo 'let message = Opaque.message ^ Generated.suffix' > _bar/bar.ml
  $ lock_native bar "$PWD/_bar"
  $ echo '(depends opaque)' >> dune.lock/bar.pkg
  $ make_named_package_project main 3.26 bar
  $ echo '(executable (name main) (libraries bar))' > dune
  $ echo 'let () = print_endline Bar.message' > main.ml
  $ dune build main.exe
  $ _build/default/main.exe
  native/false/bar

An unused mounted package with a malformed project must not prevent building
another package. Requesting the broken package should report its own error,
without falling back to its otherwise successful recipe.

  $ mkdir _broken
  $ printf '(lang dune 3.25)\n(broken-project)\n' > _broken/dune-project
  $ echo '(library (public_name broken))' > _broken/dune
  $ make_lockpkg broken <<EOF
  > (version 1.0)
  > (source (copy $PWD/_broken))
  > (build (echo opaque-fallback-must-not-run))
  > EOF

  $ dune build main.exe
  $ dune build _build/default/.pkg/broken/broken.cma
  File "_build/default/.pkg/broken/dune-project", line 2, characters 1-15:
  Error: Unknown field "broken-project"
  [1]

Dune-file decoding errors are deferred as well; the cases below observe one.

  $ (cd _broken && make_dune_project_with_package 3.25 broken)
  $ echo '(broken-stanza)' > _broken/dune
  $ dune build main.exe

A missing library in a workspace package is reported as missing. A dune
package only defines libraries named after it, so the unrelated native package
that fails to load is not consulted. Remove the unrelated failing opaque
sentinel just for this miss.

  $ mv dune.lock/unrelated.pkg unrelated.pkg
  $ make_named_package_project main 3.26 foo
  $ cat > dune <<'EOF'
  > (executable (name main) (libraries absent))
  > (rule
  >  (target absent-available)
  >  (action (write-file %{target} %{lib-available:absent})))
  > EOF
  $ dune build absent-available
  $ cat _build/default/absent-available
  false
  $ dune build main.exe
  File "dune", line 1, characters 35-41:
  1 | (executable (name main) (libraries absent))
                                         ^^^^^^
  Error: Library "absent" not found.
  -> required by _build/default/.main.eobjs/native/dune__exe__Main.cmx
  -> required by _build/default/main.exe
  [1]
  $ mv unrelated.pkg dune.lock/unrelated.pkg

A library lookup in a consumer of the failed package reports that package's
error rather than claiming its library does not exist. Asking whether the
library is available does too.

  $ make_dune_project 3.26
  $ echo '(package (name main) (dir .) (depends broken))' >> dune-project
  $ cat > dune <<'EOF'
  > (executable (name main) (libraries broken))
  > (rule
  >  (target available)
  >  (action (write-file %{target} %{lib-available:broken})))
  > EOF
  $ dune build available
  File "_build/default/.pkg/broken/dune", line 1, characters 1-14:
  Error: Unknown constructor broken-stanza
  [1]
  $ dune build main.exe
  File "_build/default/.pkg/broken/dune", line 1, characters 1-14:
  Error: Unknown constructor broken-stanza
  [1]

Fixing the input makes the package build natively, without running its recipe.

  $ echo '(library (public_name broken))' > _broken/dune
  $ echo 'let message = "repaired"' > _broken/broken.ml
  $ echo 'let () = print_endline Broken.message' > main.ml
  $ dune build main.exe
  $ _build/default/main.exe
  repaired

Watch mode preserves the boundary when a previously valid input becomes invalid,
and the package loads again when the input is repaired.

  $ start_dune
  $ build main.exe
  Success
  $ printf '(lang dune 3.25)\n(broken-project)\n' > _broken/dune-project
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build _build/default/.pkg/foo/foo.cma
  Success
  $ build main.exe
  Failure
  [1]
  $ printf '(lang dune 3.25)\n(package (name broken))\n' > _broken/dune-project
  $ with_timeout dune rpc flush-file-watcher --wait
  $ build main.exe
  Success
  $ stop_dune_quiet

Restore the prototype's mounted library-file regression. Like ppxlib's source
generators, a rule reads a source file from another library in its own package
through %{lib:...}. This must not require installing the whole package.

  $ mkdir lib-pform
  $ cd lib-pform
  $ make_foo_consumer
  $ mkdir -p _foo/src _foo/support
  $ (cd _foo && make_dune_project_with_package 3.25 foo)
  $ cat > _foo/src/dune <<'EOF'
  > (library (public_name foo))
  > (rule
  >  (target from_lib.ml)
  >  (action (copy %{lib:foo.support:support.ml} %{target})))
  > (rule (target unrelated) (action (run false)))
  > (install (section share) (files unrelated))
  > EOF
  $ echo 'let message = From_lib.message' > _foo/src/foo.ml
  $ echo '(library (name support) (public_name foo.support))' >_foo/support/dune
  $ echo 'let message = "mounted library file"' > _foo/support/support.ml
  $ make_dune_source_lockpkg native foo "$PWD/_foo"

The file resolves to its mounted producer, without demanding unrelated install
entries or the opaque recipe.

  $ dune build main.exe
  $ _build/default/main.exe
  mounted library file

Editing the source invalidates the generated file and its consumer.

  $ echo 'let message = "updated library file"' > _foo/support/support.ml
  $ dune build main.exe
  $ _build/default/main.exe
  updated library file

The package's generated metadata lists the sub-library, which lives in a
subdirectory and is only known by its local name there. A findlib consumer of
the installed package, such as the nested dune of dune's own bootstrap rule,
reads it from this file.

  $ dune build _build/default/.pkg/foo/foo.dune-package _build/default/.pkg/foo/META.foo
  $ grep '^ (name foo' _build/default/.pkg/foo/foo.dune-package
   (name foo)
   (name foo.support)
  $ grep 'package "support"' _build/default/.pkg/foo/META.foo
  package "support" (

Generated installation metadata uses the same rules as an ordinary workspace.
Neither a generated opam file nor an odoc configuration requires an opaque build.

  $ mkdir ../install-metadata
  $ cd ../install-metadata
  $ make_dune_project 3.26
  $ mkdir _foo
  $ cat > _foo/dune-project <<'EOF'
  > (lang dune 2.0)
  > (name foo)
  > (version 1.0)
  > (generate_opam_files true)
  > (package (name foo) (depends (doc-helper :with-doc)))
  > EOF
  $ echo '(install (section share) (files data))' > _foo/dune
  $ echo payload > _foo/data
  $ cp -R _foo _workspace
  $ (cd _workspace && dune build --only-packages foo \
  >   foo.opam foo.odoc-config.sexp)
  $ cat _workspace/_build/default/foo.odoc-config.sexp
  (packages doc-helper)
  $ make_lockdir
  $ lock_native foo "$PWD/_foo"
  $ cat > dune <<'EOF'
  > (rule (target opam) (action (copy %{pkg:foo:lib:opam} %{target})))
  > (rule
  >  (target odoc-config)
  >  (action (copy %{pkg:foo:doc:odoc-config.sexp} %{target})))
  > EOF
  $ dune build opam odoc-config
  $ cmp _workspace/_build/default/foo.opam _build/default/opam
  $ cat _build/default/odoc-config
  (packages doc-helper)
  $ test ! -e .pkg
  $ dune build --profile release opam
  $ cmp _workspace/_build/default/foo.opam _build/default/opam

The opam-directory layout must also generate the file installed in dev profile,
including when its visible source copy already exists.

  $ sed '1s/2\.0/3.25/' _workspace/dune-project > _foo/dune-project
  $ echo '(opam_file_location inside_opam_directory)' >> _foo/dune-project
  $ mkdir _foo/opam _workspace/opam
  $ echo 'opam-version: "2.0"' > _foo/opam/foo.opam
  $ cp _foo/dune-project _workspace/dune-project
  $ mv _workspace/foo.opam _workspace/opam/foo.opam
  $ (cd _workspace && dune build --only-packages foo \
  >   opam/foo.opam.generated foo.odoc-config.sexp)
  $ dune build opam
  $ cmp _workspace/_build/default/opam/foo.opam.generated _build/default/opam
  $ test ! -e .pkg

Release builds use an existing source opam file, as in the workspace. Without
one, the ordinary fallback still generates the installed file.

  $ dune build --profile release opam
  $ cat _build/default/opam
  opam-version: "2.0"
  $ rm _foo/opam/foo.opam
  $ rmdir _foo/opam
  $ dune build --profile release opam
  $ cmp _workspace/_build/default/opam/foo.opam.generated _build/default/opam
  $ test ! -e .pkg

Compare the test alias for an exclusive directory standalone, installed from
its mount, and nested in another workspace.

  $ sed 's/(depends/(dir sub) (depends/' _workspace/dune-project > _foo/dune-project
  $ mkdir _foo/sub _nested
  $ mv _foo/dune _foo/data _foo/sub
  $ cp -R _foo _nested/proj
  $ dune build opam
  $ (cd _foo && dune build opam/foo.opam.generated)
  $ (cd _nested && make_dune_project 3.26 && dune build proj/opam/foo.opam.generated)
  $ grep -ho '"@runtest[^"]*"' _foo/_build/default/opam/foo.opam.generated \
  >   _build/default/opam _nested/_build/default/proj/opam/foo.opam.generated
  "@runtest/sub"
  "@runtest/.pkg/foo/sub"
  "@runtest/proj/sub"
