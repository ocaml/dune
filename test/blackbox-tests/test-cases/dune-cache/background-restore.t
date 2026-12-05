Restoring the targets of rules from the shared cache, with the restore in
background threads (DUNE_CONFIG__BACKGROUND_CACHE_RESTORE=enabled) and
without. Both must give the same files, permissions and cache hits.

  $ export DUNE_CACHE=enabled
  $ export DUNE_CACHE_STORAGE_MODE=copy
  $ export DUNE_CACHE_ROOT=$PWD/cache
  $ umask 022

  $ make_dune_project 3.0

Many rules writing into one directory, an executable, and a target that is
a file now but may be a directory in a stale build directory.

  $ mkdir many
  $ for i in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32; do
  >   echo "(rule (with-stdout-to f$i (echo \"content $i\n\")))" >> many/dune
  > done
  $ cat > dune <<'EOD'
  > (rule
  >  (target tool)
  >  (action
  >   (bash "echo '#!/bin/sh' > tool; chmod +x tool")))
  > (rule
  >  (target d)
  >  (action
  >   (with-stdout-to d (echo "a file\n"))))
  > (rule
  >  (alias all-many)
  >  (deps (glob_files many/f*))
  >  (action (system "echo done")))
  > EOD
  $ dune build ./tool ./d @all-many
  done

  $ check () {
  >   rm -rf _build
  >   mkdir -p _build/default/d/sub
  >   echo stale > _build/default/d/sub/x
  >   DUNE_TRACE=cache DUNE_CONFIG__BACKGROUND_CACHE_RESTORE=$1 dune build ./tool ./d @all-many
  >   echo "exec bit: $(dune_cmd stat permissions _build/default/tool)"
  >   cat _build/default/d
  >   cat _build/default/many/f1 _build/default/many/f32
  >   ls _build/default/many | wc -l | tr -d " "
  >   dune trace cat | jq -s '[ .[] | select(.cat == "cache" and .args.reason? == "not found in cache") ] | length'
  >   dune trace cat | jq -s '[ .[] | select(.cat == "cache" and .name == "hit") ] | length > 33'
  >   dune trace cat | jq -s '[ .[] | select(.cat == "cache" and .name == "hit" and .args.background == true) ] | length > 33'
  > }

  $ check disabled
  exec bit: 555
  a file
  content 1
  content 32
  32
  0
  true
  false

  $ check enabled
  exec bit: 555
  a file
  content 1
  content 32
  32
  0
  true
  true
