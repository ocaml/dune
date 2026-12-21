Test that installed binaries are visible in dependent packages

  $ make_lockdir
  $ make_lockpkg test <<EOF
  > (version 0.0.1)
  > (build
  >  (system "\| echo "#!/bin/sh\necho from test package" > foo;
  >          "\| chmod +x foo;
  >          "\| touch libxxx lib_rootxxx;
  >          "\| cat >test.install <<EOF
  >          "\| bin: [ "foo" ]
  >          "\| lib: [ "libxxx" ]
  >          "\| lib_root: [ "lib_rootxxx" ]
  >          "\| share_root: [ "lib_rootxxx" ]
  >          "\| EOF
  >  ))
  > EOF

  $ make_lockpkg usetest <<EOF
  > (version 0.0.1)
  > (depends test)
  > (build
  >  (progn
  >   (run foo)
  >   (run mkdir -p %{prefix})))
  > EOF

  $ build_pkg usetest
  from test package

  $ show_pkg_targets test
  
  /bin
  /bin/foo
  /cookie
  /lib
  /lib/lib_rootxxx
  /lib/test
  /lib/test/libxxx
  /share
  /share/lib_rootxxx
  $ show_pkg_cookie test
  { files =
      [ (LIB, [ In_build_dir "default/.pkg/test/_install/lib/test/libxxx" ])
      ; (LIB_ROOT,
         [ In_build_dir "default/.pkg/test/_install/lib/lib_rootxxx" ])
      ; (BIN, [ In_build_dir "default/.pkg/test/_install/bin/foo" ])
      ; (SHARE_ROOT,
         [ In_build_dir "default/.pkg/test/_install/share/lib_rootxxx" ])
      ]
  ; variables = []
  }

It should also be visible in a workspace package that declares the dependency:

  $ make_dune_project 3.26
  $ echo '(package (name consumer) (allow_empty) (dir .) (depends test))' >> dune-project

  $ cat >dune <<EOF
  > (rule
  >  (with-stdout-to testout (run %{bin:foo})))
  > EOF

  $ dune build ./testout && cat _build/default/testout
  from test package

Two packages install the same command. A package that depends on both, while
neither depends on the other, cannot be built, whatever the order of its
dependencies: neither provider takes precedence.

  $ export DUNE_CACHE=disabled
  $ make_lockpkg other <<'EOF'
  > (version 1)
  > EOF
  $ make_lockpkg_file other foo <<'EOF'
  > #!/bin/sh
  > echo from other package
  > EOF
  $ echo 'bin: [ "foo" ]' > dune.lock/other.files/other.install
  $ middle() {
  >   make_lockpkg middle <<EOF
  > (version 1)
  > (depends $1 $2)
  > EOF
  > }
  $ make_lockpkg usetest <<'EOF'
  > (version 1)
  > (depends middle)
  > (install (system "echo selecting; foo > %{prefix}/selected"))
  > EOF
  $ middle test other
  $ target=$(get_build_pkg_dir usetest)/_install
  $ dune build "$target"
  Error: "other" and "test" both install "foo" to section bin.
  Neither package depends on the other, so neither takes precedence, and this
  section has no per-package subdirectory to keep their files apart.
  -> required by _build/default/.pkg/middle/_install/cookie
  -> required by _build/default/.pkg/usetest/_install
  Hint: Rename one of the install entries.
  [1]
  $ middle other test
  $ dune build "$target" 2>&1 | head -1
  Error: "other" and "test" both install "foo" to section bin.
  [1]
  $ fresh=_fresh/${target#_build/}
  $ dune build --build-dir _fresh "$fresh" 2>&1 | head -1
  Error: "other" and "test" both install "foo" to section bin.
  [1]

Once [other] depends on [test], its [foo] shadows that of [test], as on a PATH
listing a package before its dependencies. Incremental and fresh builds agree.

  $ echo '(depends test)' >> dune.lock/other.pkg
  $ dune build "$target" 2>&1 | head -1
  selecting
  $ fresh=_fresh_edge/${target#_build/}
  $ dune build --build-dir _fresh_edge "$fresh" 2>&1 | head -1
  selecting
  $ cat "$target/selected" "$fresh/selected"
  from other package
  from other package

Swapping the dependencies of [middle] back changes neither build.

  $ middle test other
  $ dune build "$target" 2>&1 | head -1
  $ fresh=_fresh_swap/${target#_build/}
  $ dune build --build-dir _fresh_swap "$fresh" 2>&1 | head -1
  selecting
  $ cat "$target/selected" "$fresh/selected"
  from other package
  from other package

Both installations are inputs. An unused directory on the inherited PATH is not.

  $ a=$(get_build_pkg_dir test)/_install/bin/foo
  $ b=$(get_build_pkg_dir other)/_install/bin/foo
  $ dune rules --format=json "$target" | jq_dune -c --arg a "$a" --arg b "$b" '
  >   .[] | {providers: (ruleHasDepFile($a) and ruleHasDepFile($b)),
  >          path: (.deps | index({Env: "PATH"}) != null)}'
  {"providers":true,"path":false}
  $ mkdir ambient-bin
  $ PATH="$PWD/ambient-bin:$PATH" dune build "$target" 2>&1 | head -1
