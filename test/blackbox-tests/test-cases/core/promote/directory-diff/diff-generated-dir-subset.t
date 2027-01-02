`(diff ...)` when the first argument is a subset (subdirectory or single file)
inside a generated directory target.

  $ make_dune_project 3.24

Subdirectory inside a generated directory target (matching):

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir a))
  >  (action
  >   (bash
  >    "\| mkdir -p a/sub
  >    "\| echo v1 > a/sub/x
  >   )))
  > 
  > (rule
  >  (targets (dir b))
  >  (action
  >   (bash
  >    "\| mkdir b
  >    "\| echo v1 > b/x
  >   )))
  > 
  > (rule
  >  (alias runtest)
  >  (action (diff a/sub b)))
  > EOF

  $ dune build @runtest

Subdirectory inside a generated directory target (differing):

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir a))
  >  (action
  >   (bash
  >    "\| mkdir -p a/sub
  >    "\| echo v1 > a/sub/x
  >   )))
  > 
  > (rule
  >  (targets (dir b))
  >  (action
  >   (bash
  >    "\| mkdir b
  >    "\| echo v2 > b/x
  >   )))
  > 
  > (rule
  >  (alias runtest)
  >  (action (diff a/sub b)))
  > EOF

  $ dune build @runtest
  File "a/sub/x", line 1, characters 0-0:
  --- a/sub/x
  +++ b/x
  @@ -1 +1 @@
  -v1
  +v2
  [1]

Single file inside a generated directory target (matching):

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir a))
  >  (action
  >   (bash
  >    "\| mkdir -p a/sub
  >    "\| echo v1 > a/sub/x
  >   )))
  > 
  > (rule
  >  (target b_file)
  >  (action (write-file %{target} "v1\n")))
  > 
  > (rule
  >  (alias runtest)
  >  (action (diff a/sub/x b_file)))
  > EOF

  $ dune build @runtest

Single file inside a generated directory target (differing):

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir a))
  >  (action
  >   (bash
  >    "\| mkdir -p a/sub
  >    "\| echo v1 > a/sub/x
  >   )))
  > 
  > (rule
  >  (target b_file)
  >  (action (write-file %{target} "v2\n")))
  > 
  > (rule
  >  (alias runtest)
  >  (action (diff a/sub/x b_file)))
  > EOF

  $ dune build @runtest
  File "a/sub/x", line 1, characters 0-0:
  --- a/sub/x
  +++ b_file
  @@ -1 +1 @@
  -v1
  +v2
  [1]

Promoted directory target after removing a previously promoted subdirectory.

CR: `source_tree_if_directory` walks `Source_tree` for `p/sub` and adds a
dependency on the stale promoted `p/sub/x`, causing the build to fail instead
of diffing against an absent `p/sub`:

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir p))
  >  (mode promote)
  >  (action
  >   (bash
  >    "\| mkdir -p p/sub
  >    "\| echo v1 > p/sub/x
  >   )))
  > EOF

  $ dune build p

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir p))
  >  (mode promote)
  >  (action
  >   (bash
  >    "\| mkdir -p p/other
  >    "\| echo v2 > p/other/y
  >   )))
  > 
  > (rule
  >  (targets (dir b))
  >  (action
  >   (bash
  >    "\| mkdir b
  >    "\| echo v2 > b/x
  >   )))
  > 
  > (rule
  >  (alias runtest)
  >  (action (diff p/sub b)))
  > EOF

  $ dune build @runtest
  File "dune", lines 1-8, characters 0-114:
  1 | (rule
  2 |  (targets (dir p))
  3 |  (mode promote)
  4 |  (action
  5 |   (bash
  6 |    "\| mkdir -p p/other
  7 |    "\| echo v2 > p/other/y
  8 |   )))
  Error: This rule defines a directory target "p" that matches the requested
  path "p/sub/x" but the rule's action didn't produce it
  -> required by alias runtest in dune:18
  [1]
