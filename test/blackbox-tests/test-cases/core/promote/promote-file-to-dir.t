Demonstrate issue https://github.com/ocaml/dune/issues/7383 with changing
a file for promotion from a file to a directory whilst in the staging area.
This caused Dune to get confused and stuck.

Create a cram test:

  $ make_dune_project 3.8

  $ cat > my_cram.t << EOF
  >   $ echo hello
  > EOF

Run the cram test, should fail and file should be staged for promotion

  $ dune build @runtest
  File "my_cram.t", line 1, characters 0-0:
  --- my_cram.t
  +++ my_cram.t.corrected
  @@ -1 +1,2 @@
     $ echo hello
  +  hello
  [1]

Change cram test to a directory cram test

  $ rm my_cram.t
  $ mkdir my_cram.t
  $ cat > my_cram.t/run.t << EOF
  >   $ echo hello
  > EOF

Run the cram test, should fail and file should be promoted

  $ dune build @runtest 2>&1 | sed -E 's#/.*.sandbox/[^/]+#/.sandbox/$SANDBOX#g'
  File "my_cram.t/run.t", line 1, characters 0-0:
  --- my_cram.t/run.t
  +++ my_cram.t/run.t.corrected
  @@ -1 +1,2 @@
     $ echo hello
  +  hello
  [1]

We can promote:

  $ dune promote
  Promoting _build/default/my_cram.t/run.t.corrected to my_cram.t/run.t.

  $ [ -f my_cram.t/run.t ] && echo promted to a file
  promted to a file

Also test replacing a staged file with a nested subdirectory (e.g. a -> a/b/c):

  $ cat > dune <<'EOF'
  > (rule
  >  (alias nested)
  >  (deps (sandbox always))
  >  (action
  >   (progn
  >    (write-file a.expected new)
  >    (diff? a a.expected))))
  > EOF
  $ dune build @nested
  File "a", line 1, characters 0-0:
  --- a
  +++ a.expected
  @@ -0,0 +1 @@
  +new
  \ No newline at end of file
  [1]

Now replace `a` with a nested path `a/b/c`:

  $ mkdir -p a/b
  $ cat > dune <<'EOF'
  > (rule
  >  (alias nested)
  >  (deps (sandbox always))
  >  (action
  >   (progn
  >    (run mkdir -p a/b)
  >    (write-file a/b/c.expected new)
  >    (diff? a/b/c a/b/c.expected))))
  > EOF
  $ dune build @nested
  File "a/b/c", line 1, characters 0-0:
  --- a/b/c
  +++ a/b/c.expected
  @@ -0,0 +1 @@
  +new
  \ No newline at end of file
  [1]
  $ dune promote a/b/c
  Promoting _build/default/a/b/c.expected to a/b/c.
  $ cat a/b/c; echo
  new
