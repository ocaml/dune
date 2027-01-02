Moving a binary binding to a parent directory should give the same result
in incremental and fresh builds.

  $ make_dune_project 3.25
  $ mkdir -p child/sub
  $ printf '#!/usr/bin/env bash\necho parent\n' > parent.sh
  $ printf '#!/usr/bin/env bash\necho child\n' > child/child.sh
  $ chmod +x parent.sh child/child.sh
  $ echo '(env (_ (binaries (child.sh as prog) (missing.sh as other))))' > child/dune
  $ cat > child/sub/dune <<'EOF'
  > (rule
  >  (alias prog)
  >  (deps %{bin:prog})
  >  (action (system prog)))
  > EOF
  $ dune build @child/prog
  child

Keep another binding in the child so its .bin stays first on PATH. Building
prog should not require the unrelated missing script.

  $ echo '(env (_ (binaries (parent.sh as prog))))' > dune
  $ echo '(env (_ (binaries (missing.sh as other))))' > child/dune

CR: The incremental build still runs the old child program.

  $ dune build @child/prog
  child
  $ dune build @child/prog --build-dir _fresh
  parent
