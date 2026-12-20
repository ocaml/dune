Compare the version of a locked executable to the workspace's Git tag.

  $ make_lockdir
  $ make_named_package_project main 3.26 foo dune-build-info
  $ git init --quiet
  $ git commit --quiet --allow-empty -m init
  $ git tag -a v3.0 -m v3.0

The locked build ignores the test's OCAMLPATH. Give it a package that
installs the existing dune-build-info library without rebuilding it.

  $ info=$(ocamlfind query dune-build-info)
  $ make_lockpkg dune-build-info <<EOF
  > (version 0.0.1)
  > (install (run cp -RL "$info" %{lib}))
  > EOF

  $ mkdir _foo
  $ (cd _foo && make_named_package_project foo 3.25 dune-build-info)
  $ echo '(version 2.0)' >> _foo/dune-project
  $ cat > _foo/dune <<'EOF'
  > (executable (public_name foo) (libraries dune-build-info))
  > EOF
  $ cat > _foo/foo.ml <<'EOF'
  > let () =
  >   match Build_info.V1.version () with
  >   | None -> print_endline "no version"
  >   | Some v -> print_endline (Build_info.V1.Version.to_string v)
  > EOF
  $ make_lockpkg foo <<EOF
  > (version 1.0)
  > (depends dune-build-info)
  > (source (copy "$PWD/_foo"))
  > (dune)
  > EOF

The same program in the workspace gets the Git tag on promotion. The nested
build of the locked executable uses its own project's version.

  $ cp _foo/foo.ml main.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (public_name main)
  >  (libraries dune-build-info)
  >  (promote (until-clean)))
  > EOF
  $ dune build main.exe
  $ ./main.exe
  v3.0
  $ build_pkg foo
  $ $pkg_root/foo/target/bin/foo
  2.0

Remove the source version and check whether source watermarks are expanded.

  $ (cd _foo && make_named_package_project foo 3.25 dune-build-info)
  $ echo 'let () = print_endline "%%VERSION%%"' >> _foo/foo.ml
  $ build_pkg foo
  $ $pkg_root/foo/target/bin/foo
  no version
  %%VERSION%%
