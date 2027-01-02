An inherited tool can generate the rules for a child's .bin directory
without depending on those same rules.

  $ make_dune_project 3.25
  $ printf '#!/usr/bin/env bash\necho "(rule (write-file result ok))"\n' > tool.sh
  $ chmod +x tool.sh
  $ echo '(env (_ (binaries (tool.sh as tool))))' > dune
  $ mkdir -p child/.bin
  $ cat > child/dune <<'EOF'
  > (dirs :standard .bin)
  > (env (_ (binaries (../tool.sh as other))))
  > (rule
  >  (deps %{bin:tool})
  >  (action (with-stdout-to rules.inc (system tool))))
  > EOF
  $ echo '(dynamic_include ../rules.inc)' > child/.bin/dune
  $ dune build child/.bin/result
  $ cat _build/default/child/.bin/result
  ok
