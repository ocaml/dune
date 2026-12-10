Demonstrate dune's system for enabling/disabling warnings

  $ make_dune_project 1.5

  $ cat >dune <<EOF
  > (library
  >  (name foo)
  >  (no_keep_locs))
  > EOF

  $ dune build
  File "dune", line 3, characters 1-15:
  3 |  (no_keep_locs))
       ^^^^^^^^^^^^^^
  Warning: no_keep_locs is a no-op. Please delete it.
  Hint: To disable this warning, add the following to your dune-project file:
  (warnings (no_keep_locs disabled))

Now we demonstrate how this warning can be deleted:

  $ cat >dune-project <<EOF
  > (lang dune 3.11)
  > (warnings
  >  (no_keep_locs disabled))
  > EOF

  $ dune build

A duplicate env stanza is reported before the queued no_keep_locs diagnostic.

  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (env)
  > (env)
  > (library (name foo) (no_keep_locs))
  > EOF
  $ dune build
  File "dune", line 2, characters 0-5:
  2 | (env)
      ^^^^^
  Error: The 'env' stanza cannot appear more than once
  [1]
