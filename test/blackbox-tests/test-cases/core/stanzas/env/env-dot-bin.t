A project can explicitly include a source directory named .bin. Running an
inherited binary there should not require a second .bin inside it.

  $ make_dune_project 3.25
  $ printf '#!/usr/bin/env bash\necho "$1"\n' > tool.sh
  $ chmod +x tool.sh
  $ cat > dune <<'EOF'
  > (dirs :standard .bin)
  > (env (_ (binaries (tool.sh as tool))))
  > EOF
  $ mkdir .bin
  $ cat > .bin/dune <<'EOF'
  > (env (_ (binaries (../tool.sh as other))))
  > (rule (with-stdout-to result (run tool ok)))
  > EOF
  $ dune build .bin/result
  $ cat _build/default/.bin/result
  ok
