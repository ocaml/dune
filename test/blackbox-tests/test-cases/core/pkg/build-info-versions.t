A public executable in a mounted package reports the lock version, not the
version authored in its dune-project or the workspace's Git tag.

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
  > (build (run false))
  > EOF

The same program in the workspace gets the Git tag on promotion. The mounted
executable already has its lock version before any artifact substitution.

  $ cp _foo/foo.ml main.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (public_name main)
  >  (libraries dune-build-info)
  >  (promote (until-clean)))
  > EOF
  $ dune build main.exe _build/default/.pkg/foo/foo.exe
  $ ./main.exe
  v3.0
  $ _build/default/.pkg/foo/foo.exe
  1.0

The lock version also applies when the source declares no version. Building
from the mount does not run dune subst on source watermarks.

  $ (cd _foo && make_named_package_project foo 3.25 dune-build-info)
  $ echo 'let () = print_endline "%%VERSION%%"' >> _foo/foo.ml
  $ dune build _build/default/.pkg/foo/foo.exe
  $ _build/default/.pkg/foo/foo.exe
  1.0
  %%VERSION%%
