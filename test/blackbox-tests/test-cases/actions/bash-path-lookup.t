Test how Dune's PATH lookup (`Stdune.Bin.which`, used by `(bash ...)`) handles
non-executable files, directories, symlinks, and non-regular files earlier in
PATH.

  $ make_dune_project 3.22
  $ cat > dune <<'EOF'
  > (rule
  >  (alias run)
  >  (action (bash "echo ok")))
  > EOF

1. A non-executable file earlier in PATH should be skipped in favor of the real
bash later in PATH:

  $ mkdir shadow
  $ printf '#!/bin/sh\necho shadowed\n' > shadow/bash
  $ chmod 0644 shadow/bash
  $ PATH="$PWD/shadow:$PATH" dune build @run
  Error:
  execve($TESTCASE_ROOT/shadow/bash): Permission denied
  -> required by alias run in dune:1
  [1]
  $ rm -rf _build shadow

2. A symlink to a non-executable file earlier in PATH should be skipped:

  $ mkdir shadow
  $ printf '#!/bin/sh\necho shadowed\n' > shadow/target
  $ chmod 0644 shadow/target
  $ ln -s target shadow/bash
  $ PATH="$PWD/shadow:$PATH" dune build @run
  Error:
  execve($TESTCASE_ROOT/shadow/bash): Permission denied
  -> required by alias run in dune:1
  [1]
  $ rm -rf _build shadow

3. An executable FIFO (non-regular file) earlier in PATH should be skipped:

  $ mkdir shadow
  $ mkfifo -m 0755 shadow/bash
  $ PATH="$PWD/shadow:$PATH" dune build @run
  Error:
  execve($TESTCASE_ROOT/shadow/bash): Permission denied
  -> required by alias run in dune:1
  [1]
  $ rm -rf _build shadow

4. An executable directory earlier in PATH is skipped:

  $ mkdir -p shadow/bash
  $ chmod 0755 shadow/bash
  $ PATH="$PWD/shadow:$PATH" dune build @run
  ok
  $ rm -rf _build shadow

5. A broken symlink earlier in PATH is skipped:

  $ mkdir shadow
  $ ln -s nonexistent shadow/bash
  $ PATH="$PWD/shadow:$PATH" dune build @run
  ok
  $ rm -rf _build shadow

6. A symlink to an executable script earlier in PATH is selected:

  $ mkdir shadow
  $ cat > shadow/real-bash <<'EOF'
  > #!/bin/sh
  > echo from-symlink
  > EOF
  $ chmod 0755 shadow/real-bash
  $ ln -s real-bash shadow/bash
  $ PATH="$PWD/shadow:$PATH" dune build @run
  from-symlink
  $ rm -rf _build shadow
