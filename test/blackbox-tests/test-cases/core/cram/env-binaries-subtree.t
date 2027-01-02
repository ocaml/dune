A Cram test inherits its binary dependency from a parent stanza. Running
that binary in the child before the parent changes its binding must not
leave the test running the old program.

  $ make_dune_project 3.25
  $ mkdir child
  $ printf '#!/usr/bin/env bash\necho old\n' > old.sh
  $ printf '#!/usr/bin/env bash\necho new\n' > new.sh
  $ chmod +x old.sh new.sh
  $ echo '(env (_ (binaries (old.sh as prog))))' > dune
  $ cat > child/dune <<'EOF'
  > (env (_ (binaries (../old.sh as other))))
  > (rule (alias run) (action (run prog)))
  > EOF
  $ dune build @child/run
  old

  $ cat > dune <<'EOF'
  > (env (_ (binaries (new.sh as prog))))
  > (cram (applies_to :whole_subtree) (deps %{bin:prog}))
  > EOF
  $ cat > child/test.t <<'EOF'
  >   $ prog
  >   new
  > EOF
  $ dune runtest child/test.t
