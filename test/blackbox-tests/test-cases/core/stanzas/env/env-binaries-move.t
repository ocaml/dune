Move a binary to the parent while keeping the child's .bin directory on PATH.

  $ make_dune_project 3.25
  $ mkdir child
  $ printf '#!/bin/bash\necho parent\n' > parent.sh
  $ printf '#!/bin/bash\necho child\n' > child/child.sh
  $ printf '#!/bin/bash\necho other\n' > child/other.sh
  $ chmod +x parent.sh child/*.sh
  $ cat > child/dune <<END
  > (env (_ (binaries (other.sh as other) (child.sh as prog))))
  > (rule
  >  (alias prog)
  >  (deps %{bin:prog})
  >  (action (system prog)))
  > END
  $ dune build @child/prog
  child

  $ echo '(env (_ (binaries (parent.sh as prog))))' > dune
  $ cat > child/dune <<END
  > (env (_ (binaries (other.sh as other))))
  > (rule
  >  (alias prog)
  >  (deps %{bin:prog})
  >  (action (system prog)))
  > END
  $ dune build @child/prog
  parent
  $ test ! -e _build/default/child/.bin/prog
  $ dune build @child/prog --build-dir _fresh
  parent
