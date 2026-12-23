Here we test how workspace files modify the environment when building a package in and out
of --release mode.

  $ cat > dune-project <<EOF
  > (lang dune 3.11)
  > (package
  >  (name foo))
  > EOF

  $ cat > dune <<EOF
  > (rule
  >  (action
  >   (with-outputs-to foo.out
  >    (echo %{env:FOO_VAR=default}))))
  > (install
  >  (files foo.out)
  >  (section share)
  >  (package foo))
  > EOF

Without a workspace file we get the default value.
  $ dune build @install
  $ cat _build/install/default/share/foo/foo.out 
  default

With a workspace file present, we get the value of FOO_VAR set in the workspace file.

  $ cat > dune-workspace <<EOF
  > (lang dune 3.11)
  > (env
  >  (_
  >   (env-vars
  >    (FOO_VAR workspace))))
  > EOF

  $ dune build @install
  $ cat _build/install/default/share/foo/foo.out 
  workspace
 
In --release mode the current behaviour is not to ignore the dune-workspace value.

  $ dune build @install --release
  $ cat _build/install/default/share/foo/foo.out
  workspace

In -p mode the entire workspace file is ignored, including its contexts.

  $ cat >> dune-workspace <<EOF
  > (context (default (name one)))
  > (context (default (name another)))
  > EOF
  $ dune build @install -p foo --build-dir _build-p
  $ cat _build-p/install/default/share/foo/foo.out
  default
  $ test ! -e _build-p/one
  $ test ! -e _build-p/another

The --ignore-workspace flag has the same effect without implying the other -p
options.

  $ dune build @install --ignore-workspace --build-dir _build-ignore
  $ cat _build-ignore/install/default/share/foo/foo.out
  default
  $ test ! -e _build-ignore/one
  $ test ! -e _build-ignore/another

The workspace selection options are mutually exclusive.

  $ dune build --workspace dune-workspace --ignore-workspace
  Usage: dune build [--help] [OPTION]… [TARGET]…
  dune: Cannot use --workspace and --ignore-workspace simultaneously
  [1]

Since -p implies --ignore-workspace, it also conflicts with --workspace.

  $ dune build -p foo --workspace dune-workspace
  Usage: dune build [--help] [OPTION]… [TARGET]…
  dune: Cannot use --workspace and --ignore-workspace simultaneously
  [1]
