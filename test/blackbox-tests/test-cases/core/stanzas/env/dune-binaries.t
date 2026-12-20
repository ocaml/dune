Adds custom binaries through the `env` stanza.

  $ make_dune_project 3.21

  $ cat >dune <<EOF
  > (env
  >  (_
  >   (binaries (test.sh as foobar))
  >   (flags :standard)))
  > 
  > (rule
  >  (target message.txt)
  >  (action (with-stdout-to %{target} (run foobar))))
  > EOF

  $ cat >test.sh <<EOF
  > #!/bin/sh
  > 
  > echo "This is only a test."
  > EOF

  $ chmod +x test.sh

  $ dune build ./message.txt

Once the binary has been built, a sandboxed rule cannot use it without declaring
a dependency because PATH points into the sandbox's .bin directory.

  $ cat >> dune <<'EOF'
  > (rule
  >  (target sandboxed.txt)
  >  (deps (sandbox always))
  >  (action
  >   (with-stdout-to %{target}
  >    (system
  >     "pwd && test ! -e .bin/foobar && command -v foobar && foobar"))))
  > EOF
  $ dune build sandboxed.txt
  File "dune", lines 9-15, characters 0-172:
   9 | (rule
  10 |  (target sandboxed.txt)
  11 |  (deps (sandbox always))
  12 |  (action
  13 |   (with-stdout-to %{target}
  14 |    (system
  15 |     "pwd && test ! -e .bin/foobar && command -v foobar && foobar"))))
  Command exited with code 1.
  [1]
