`(diff a b)` does not depend on `a` when `a` is a generated directory target
because `Build_system.file_exists` ignores `by_directory_targets`.

  $ make_dune_project 3.24

  $ cat > dune <<'EOF'
  > (rule
  >  (targets (dir a))
  >  (action
  >   (bash
  >    "\| mkdir a
  >    "\| echo v1 > a/x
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
  >  (action (diff a b)))
  > EOF

CR: Both `a` and `b` produce identical `x`, yet `(diff a b)` fails because `a`
is never built or staged into the sandbox:

  $ dune build @runtest
  File "a/x", line 1, characters 0-0:
  --- a/x
  +++ b/x
  @@ -0,0 +1 @@
  +v1
  [1]
