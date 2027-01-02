`dune fmt` formats by promotion, so it does not accept --disable-promotion.
See #5946.

  $ make_dune_project 3.0

  $ cat > dune << EOF
  > (rule (write-file a b))
  > EOF

  $ dune fmt --disable-promotion
  Usage: dune fmt [--help] [OPTION]…
  dune: unknown option '--disable-promotion'
  [1]

  $ cat dune
  (rule (write-file a b))

--preview prints the changes without applying them:

  $ dune fmt --preview
  File "dune", line 1, characters 0-0:
  --- dune
  +++ dune.corrected
  @@ -1 +1,2 @@
  -(rule (write-file a b))
  +(rule
  + (write-file a b))
  [1]

  $ cat dune
  (rule (write-file a b))
