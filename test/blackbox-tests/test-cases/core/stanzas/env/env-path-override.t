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
  $ cat > child/dune <<EOF
  > (env (_ (env-vars (PATH "$PWD/alt:$PATH"))))
  > (rule
  >  (alias prog)
  >  (deps %{bin:prog})
  >  (action (system prog)))
  > EOF

BUG: the program of the parent comes before those in the PATH of the child:

  $ dune build @child/prog
  parent
