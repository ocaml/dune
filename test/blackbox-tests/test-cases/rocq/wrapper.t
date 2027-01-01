A Rocq wrapper receives the actual Rocq executable as its first argument,
followed by the regular Rocq arguments. Configuration queries bypass the
wrapper.

  $ make_rocq_project 3.26 0.14

  $ cat > foo.v <<'EOF'
  > Definition foo := 0.
  > EOF

The wrapper logs to stderr, which Dune prints for successful actions, so that
the sandboxed `doc` command can be observed too.

  $ cat > wrapper.sh <<'EOF'
  > #!/bin/sh
  > echo "wrapper: $(basename "$1") $2" >&2
  > exec "$@"
  > EOF
  $ chmod +x wrapper.sh

  $ cat > dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper ./wrapper.sh))))
  > 
  > (rocq.theory
  >  (name basic))
  > EOF

  $ dune build foo.vo
  wrapper: rocq dep
  wrapper: rocq compile

  $ dune build @doc
  wrapper: rocq doc

  $ dune printenv --field rocq_wrapper .
  (rocq_wrapper (wrapper.sh))

Editing the wrapper reruns the commands that use it.

  $ cat > wrapper.sh <<'EOF'
  > #!/bin/sh
  > echo "edited wrapper: $(basename "$1") $2" >&2
  > exec "$@"
  > EOF

  $ dune build foo.vo
  edited wrapper: rocq dep
  edited wrapper: rocq compile

  $ cat > wrapper.sh <<'EOF'
  > #!/bin/sh
  > echo "wrapper: $(basename "$1") $2" >&2
  > exec "$@"
  > EOF

The `dune rocq top` command also goes through the wrapper.

  $ dune rocq top --toplevel=echo foo.v | cut -d' ' -f1
  wrapper: rocq dep
  wrapper: echo -topfile
  -topfile

The wrapper path is relative to the directory of the env stanza setting it, and
it is inherited through intermediate env stanzas. An empty value disables an
inherited wrapper.

  $ mkdir -p a/b c
  $ cat > a/dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (flags :standard -w -notation-overridden))))
  > EOF
  $ cat > a/b/dune <<'EOF'
  > (rocq.theory
  >  (name b))
  > EOF
  $ cat > a/b/bar.v <<'EOF'
  > Definition bar := 0.
  > EOF
  $ cat > c/dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper ""))))
  > 
  > (rocq.theory
  >  (name c))
  > EOF
  $ cat > c/baz.v <<'EOF'
  > Definition baz := 0.
  > EOF

  $ dune build a/b/bar.vo
  wrapper: rocq dep
  wrapper: rocq compile

  $ dune build c/baz.vo
  $ dune printenv --field rocq_wrapper c
  (rocq_wrapper ())

The wrapper can be given by a variable that expands to nothing.

  $ cat > c/dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper %{env:ROCQ_WRAPPER=}))))
  > 
  > (rocq.theory
  >  (name c))
  > EOF

  $ dune build c/baz.vo
  $ ROCQ_WRAPPER=../wrapper.sh dune build c/baz.vo
  wrapper: rocq dep
  wrapper: rocq compile

Programs without a directory separator are looked up like the programs of run
actions, among the binaries of the workspace and in PATH.

  $ mkdir bin
  $ cat > bin/path-wrapper <<'EOF'
  > #!/bin/sh
  > echo "path wrapper: $(basename "$1") $2" >&2
  > exec "$@"
  > EOF
  $ chmod +x bin/path-wrapper
  $ cat > c/dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper path-wrapper))))
  > 
  > (rocq.theory
  >  (name c))
  > EOF

  $ PATH="$PWD/bin:$PATH" dune build c/baz.vo
  path wrapper: rocq dep
  path wrapper: rocq compile

  $ cat > c/dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper %{bin:ws-wrapper}))))
  > 
  > (rocq.theory
  >  (name c))
  > EOF
  $ cat > c/ws-wrapper <<'EOF'
  > #!/bin/sh
  > echo "workspace wrapper: $(basename "$1") $2" >&2
  > exec "$@"
  > EOF
  $ chmod +x c/ws-wrapper
  $ cat >> c/dune <<'EOF'
  > 
  > (install
  >  (section bin)
  >  (package c)
  >  (files ws-wrapper))
  > EOF
  $ cat >> dune-project <<'EOF'
  > (package (name c))
  > EOF

  $ dune build c/baz.vo
  workspace wrapper: rocq dep
  workspace wrapper: rocq compile

Errors in resolving the wrapper are reported at the wrapper field.

  $ cat > c/dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper missing-wrapper))))
  > 
  > (rocq.theory
  >  (name c))
  > EOF

  $ dune build c/baz.vo
  File "c/dune", line 4, characters 12-27:
  4 |    (wrapper missing-wrapper))))
                  ^^^^^^^^^^^^^^^
  Error: Program missing-wrapper not found in the tree or in PATH
   (context: default)
  [1]

The wrapper is a single program: extra arguments are not supported.

  $ cat > c/dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper env FOO=1))))
  > EOF

  $ dune build c/baz.vo
  File "c/dune", line 4, characters 16-21:
  4 |    (wrapper env FOO=1))))
                      ^^^^^
  Error: Too many arguments for "wrapper"
  [1]

  $ rm -r c

The wrapper can be set in the workspace file.

  $ mkdir ws
  $ cd ws
  $ make_rocq_project 3.26 0.14
  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.26)
  > (env
  >  (_
  >   (rocq
  >    (wrapper ./wrapper.sh))))
  > EOF
  $ cp ../wrapper.sh ../foo.v .
  $ cat > dune <<'EOF'
  > (rocq.theory
  >  (name ws))
  > EOF
  $ dune build foo.vo
  wrapper: rocq dep
  wrapper: rocq compile
  $ cd ..
  $ rm -r ws

The `rocq` executable is passed to the wrapper as a path that can be run, even
when it is in the directory where the command is run.

  $ mkdir rocq-in-workspace
  $ cd rocq-in-workspace
  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using rocq 0.14)
  > (package (name p))
  > EOF
  $ cat > rocq <<EOF
  > #!/bin/sh
  > exec $(command -v rocq) "\$@"
  > EOF
  $ chmod +x rocq
  $ cat > raw-wrapper.sh <<'EOF'
  > #!/bin/sh
  > echo "wrapper: $1 $2" >&2
  > exec "$@"
  > EOF
  $ chmod +x raw-wrapper.sh
  $ cat > dune <<'EOF'
  > (install
  >  (section bin)
  >  (package p)
  >  (files rocq))
  > 
  > (env
  >  (_
  >   (rocq
  >    (wrapper ./raw-wrapper.sh))))
  > EOF
  $ mkdir th
  $ cp ../foo.v th/
  $ cat > th/dune <<'EOF'
  > (rocq.theory
  >  (name th))
  > EOF
  $ dune build th/foo.vo
  wrapper: ../rocq dep
  wrapper: ./rocq compile
  $ cd ..
  $ rm -r rocq-in-workspace

Rules for .mlg files go through the wrapper.

  $ cat > syntax.mlg <<'EOF'
  > {
  > let x = 0
  > }
  > EOF
  $ cat >> dune <<'EOF'
  > 
  > (rocq.pp
  >  (modules syntax))
  > EOF

  $ dune build syntax.ml
  wrapper: rocq pp-mlg

They only depend on the wrapper setting, not on the other Rocq env settings.

  $ cat > dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (flags (:include flags.sexp))
  >    (rocqdoc_flags (:include missing.sexp)))))
  > 
  > (rocq.pp
  >  (modules syntax))
  > 
  > (rule
  >  (target flags.sexp)
  >  (deps syntax.ml)
  >  (action (write-file %{target} "(-q)")))
  > EOF

  $ dune build syntax.ml

A wrapper must not write to stdout: the output of `rocq dep` is parsed by Dune.

  $ cat > dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper ./stdout-wrapper.sh))))
  > 
  > (rocq.theory
  >  (name basic))
  > EOF
  $ cat > stdout-wrapper.sh <<'EOF'
  > #!/bin/sh
  > echo "wrapping $2"
  > exec "$@"
  > EOF
  $ chmod +x stdout-wrapper.sh

  $ dune build foo.vo 2>&1 | head -n 6
  Error: Invalid output from rocq dep in _build/default/.basic.theory.d:
  wrapping dep
  -> required by _build/default/foo.vo
  Hint: If a Rocq wrapper is configured, make sure that it does not write to
  its standard output.
  [1]

The wrapper field is only available since Dune 3.26.

  $ make_rocq_project 3.25 0.14
  $ cat > dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper ./wrapper.sh))))
  > EOF

  $ dune build foo.vo
  File "dune", line 4, characters 3-25:
  4 |    (wrapper ./wrapper.sh))))
         ^^^^^^^^^^^^^^^^^^^^^^
  Error: 'wrapper' is only available since version 3.26 of the dune language.
  Please update your dune-project file to have (lang dune 3.26).
  [1]

The wrapper can be a binary provided by a locked package.

  $ mkdir locked
  $ cd locked
  $ make_lockdir
  $ make_lockpkg provider <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "\| cat > locked-wrapper <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo "locked wrapper: $(basename "$1") $2" >&2
  >           "\| EOI
  >   )
  >   (system "chmod +x locked-wrapper")
  >   (system "echo 'bin: [ \"locked-wrapper\" ]' > provider.install")))
  > EOF
  $ make_rocq_project 3.26 0.14
  $ cp ../foo.v .
  $ cat > dune <<'EOF'
  > (env
  >  (_
  >   (rocq
  >    (wrapper %{bin:locked-wrapper}))))
  > 
  > (rocq.theory
  >  (name locked))
  > EOF

With a lock directory, OCAMLPATH only contains the locked packages, so a Rocq
installed outside of it may not find its own OCaml packages. The wrapper hence
does not run Rocq, and we only build the output of `rocq dep`.

  $ dune build .locked.theory.d
  locked wrapper: rocq dep
