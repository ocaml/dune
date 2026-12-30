`dune fmt` promotes the formatted files even with --disable-promotion. See
#5946.

  $ make_dune_project 3.0

  $ cat > dune << EOF
  > (rule (write-file a b))
  > EOF

  $ dune fmt --disable-promotion
  File "dune", line 1, characters 0-0:
  --- dune
  +++ dune.corrected
  @@ -1 +1,2 @@
  -(rule (write-file a b))
  +(rule
  + (write-file a b))
  Promoting _build/default/dune.corrected to dune.
  [1]

  $ cat dune
  (rule
   (write-file a b))
