Locked packages that nothing asks for are neither fetched nor loaded, so they
cannot fail an unrelated build.

  $ make_lockdir
  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (package (name use-unfetchable) (dir use-unfetchable) (allow_empty)
  >  (depends unfetchable))
  > EOF
  $ echo '(rule (with-stdout-to x (echo built)))' > dune

A package that builds and one whose source does not exist.

  $ mkdir _good
  $ (cd _good && make_dune_project_with_package 3.25 good)
  $ echo '(library (public_name good))' > _good/dune
  $ make_lockpkg good <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/_good))
  > EOF
  $ make_lockpkg unfetchable <<EOF
  > (version 1.0)
  > (source (copy $PWD/_absent))
  > (build (run false))
  > EOF

The unrelated target builds and no package is fetched.

  $ dune build ./x
  $ cat _build/default/x
  built
  $ test ! -d _build/_fetch

Asking for the unfetchable package fails. The error should say what asked for
the package; currently there is no "required by" chain.

  $ make_dir_with_dune use-unfetchable <<'EOF'
  > (rule
  >  (alias demand)
  >  (deps (package unfetchable))
  >  (action (echo unreachable)))
  > EOF
  $ dune build @use-unfetchable/demand 2>&1 | dune_cmd subst "$PWD" PWD \
  > | dune_cmd delete ' *\^\^*$' | sed 's/characters [0-9-]*/characters X/'
  File "dune.lock/unfetchable.pkg", line 2, characters X:
  2 | (source (copy PWD/_absent))
  Error:
  PWD/_absent
  does not exist
  [1]

Installing a workspace library asks for its own directory of the install
tree. A locked package that cannot be fetched is not asked for.

  $ echo '(package (name ws) (dir ws))' >> dune-project
  $ mkdir ws
  $ echo '(library (public_name ws))' > ws/dune
  $ make_lockpkg remote <<EOF
  > (version 1.0)
  > (source (fetch (url "http://0.0.0.0:1")))
  > EOF
  $ dune build _build/install/default/lib/ws/META
  $ test ! -d _build/_fetch

