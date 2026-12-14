  $ echo '(lang dune 2.0)' > dune-project
  $ echo file-contents > text-file

It's OK if there's no correction:

  $ cat > dune <<EOF
  > (rule
  >  (alias no_correction)
  >  (deps)
  >  (action (progn (diff? text-file text-file-corrected))))
  > EOF
  $ dune build @no_correction

Dependency on the first argument of diff? is automatically added
and dune correctly complains

  $ cat > dune <<EOF
  > (rule (alias correction1)
  >  (deps)
  >  (action
  >   (progn (bash "> text-file-corrected echo corrected-contents-1")
  >   (diff? text-file text-file-corrected))))
  > EOF

  $ dune build @correction1
  File "text-file", line 1, characters 0-0:
  --- text-file
  +++ text-file-corrected
  @@ -1 +1 @@
  -file-contents
  +corrected-contents-1
  [1]

Promotion works fine:

  $ dune promote
  Promoting _build/default/text-file-corrected to text-file.
  $ cat text-file
  corrected-contents-1
  $ echo file-contents > text-file

When correction is no longer produced, dune no longer complains.
(relies on stale artifact deletion, it seems)

  $ cat > dune <<EOF
  > (rule (alias correction1)
  >  (deps text-file)
  >  (action
  >   (progn 
  >   (diff? text-file text-file-corrected))))
  > EOF
  $ echo new-contents > text-file
  $ dune build @correction1

Promotion should work when sandboxing is used:

  $ cat > dune <<EOF
  > (rule
  >  (alias correction1)
  >  (deps)
  >  (action
  >   (progn
  >    (bash "echo another-correction > text-file-corrected")
  >    (diff? text-file text-file-corrected))))
  > EOF

  $ dune build @correction1 --sandbox copy
  File "text-file", line 1, characters 0-0:
  --- text-file
  +++ text-file-corrected
  @@ -1 +1 @@
  -new-contents
  +another-correction
  [1]

  $ dune promote
  Promoting _build/default/text-file-corrected to text-file.

Dependency on the second argument of diff? is *not* automatically added.
This is fine because we think of it as an intermediate file rather than dep.

  $ cat > dune <<EOF
  > (rule
  >  (alias correction1)
  >  (deps)
  >  (action
  >   (progn
  >   (diff? text-file text-file-corrected))))
  > EOF

  $ > text-file-corrected echo corrected-contents-1

  $ dune build @correction1
  File "dune", lines 1-6, characters 0-95:
  1 | (rule
  2 |  (alias correction1)
  3 |  (deps)
  4 |  (action
  5 |   (progn
  6 |   (diff? text-file text-file-corrected))))
  Error: Optional diff action cannot consume text-file-corrected in an
  unsandboxed rule because it is a source file.
  Hint: Use (diff ...) instead of (diff? ...), or enable sandboxing.
  [1]

Unsandboxed optional diffs also reject the file after it has been built:

  $ dune build text-file-corrected
  $ dune build @correction1
  File "dune", lines 1-6, characters 0-95:
  1 | (rule
  2 |  (alias correction1)
  3 |  (deps)
  4 |  (action
  5 |   (progn
  6 |   (diff? text-file text-file-corrected))))
  Error: Optional diff action cannot consume text-file-corrected in an
  unsandboxed rule because it is a source file.
  Hint: Use (diff ...) instead of (diff? ...), or enable sandboxing.
  [1]

  $ rm -r _build

  $ dune build text-file-corrected
  $ dune build @correction1
  File "dune", lines 1-6, characters 0-95:
  1 | (rule
  2 |  (alias correction1)
  3 |  (deps)
  4 |  (action
  5 |   (progn
  6 |   (diff? text-file text-file-corrected))))
  Error: Optional diff action cannot consume text-file-corrected in an
  unsandboxed rule because it is a source file.
  Hint: Use (diff ...) instead of (diff? ...), or enable sandboxing.
  [1]

Sandboxing helps since dune will sandbox all actions:

  $ dune build text-file-corrected
  $ dune build @correction1 --sandbox copy
