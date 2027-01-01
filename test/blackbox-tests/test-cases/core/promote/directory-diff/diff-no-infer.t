`(no-infer (diff a b))` must not infer dependencies on `a` when `a` is a
generated directory target (including when `a` is the rule's own target).

  $ make_dune_project 3.24

Case 1: `(no-infer (diff a b))` inside the rule that produces `(dir a)` must
not introduce a dependency cycle:

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir b))
  >  (action (bash "mkdir b && echo v1 > b/x")))
  > 
  > (rule
  >  (targets (dir a))
  >  (deps b)
  >  (action
  >   (progn
  >    (bash "mkdir a && echo v1 > a/x")
  >    (no-infer (diff a b)))))
  > EOF

  $ dune build a
  $ cat _build/default/a/x
  v1

Case 2: `(no-infer (diff a b))` in a separate rule must not infer a dependency
on generated directory target `a`:

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir a))
  >  (action (bash "echo building-a; mkdir a && echo v1 > a/x")))
  > 
  > (rule
  >  (targets (dir b))
  >  (action (bash "mkdir b && echo v1 > b/x")))
  > 
  > (rule
  >  (alias runtest)
  >  (deps b)
  >  (action (no-infer (diff a b))))
  > EOF

  $ dune build @runtest
  File "a/x", line 1, characters 0-0:
  --- a/x
  +++ b/x
  @@ -0,0 +1 @@
  +v1
  [1]

Case 3: `(no-infer (diff src_dir b))` with a source directory `src_dir` must
not stage `src_dir` into the sandbox when it is not listed in `(deps ...)`:

  $ mkdir src_dir
  $ echo v1 > src_dir/x
  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir b))
  >  (action (bash "mkdir b && echo v1 > b/x")))
  > 
  > (rule
  >  (alias src)
  >  (deps (sandbox always) b)
  >  (action (no-infer (diff src_dir b))))
  > EOF

  $ dune build @src
  File "src_dir/x", line 1, characters 0-0:
  --- src_dir/x
  +++ b/x
  @@ -0,0 +1 @@
  +v1
  [1]
