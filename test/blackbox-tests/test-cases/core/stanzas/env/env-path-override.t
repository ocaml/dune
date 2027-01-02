Set PATH in a directory whose parent adds a program with the `binaries` field.

  $ make_dune_project 3.25
  $ mkdir child alt
  $ cat > dune <<EOF
  > (env (_ (binaries (parent.sh as prog))))
  > EOF
  $ cat > parent.sh <<EOF
  > #!/bin/sh
  > echo parent
  > EOF
  $ cat > alt/prog <<EOF
  > #!/bin/sh
  > echo alt
  > EOF
  $ chmod +x parent.sh alt/prog
  $ cat > child/env.inc <<EOF
  > (env (_ (env-vars (PATH "$PWD/alt:$PATH"))))
  > EOF
  $ cat > child/dune <<EOF
  > (include env.inc)
  > (rule
  >  (alias prog)
  >  (deps %{bin:prog})
  >  (action (system prog)))
  > EOF

The PATH of the child replaces the one of the parent, including its binaries:

  $ dune build @child/prog
  alt

Adding an unrelated binary in the child must not put the parent's prog
back on PATH.

  $ cat > child/env.inc <<EOF
  > (env
  >  (_
  >   (env-vars (PATH "$PWD/alt:$PATH"))
  >   (binaries (../parent.sh as other))))
  > EOF
  $ dune build @child/prog --build-dir _fresh
  alt
