A workspace root with a lowercase drive letter should accept an absolute
source path with the normalized uppercase drive letter.

  $ mkdir project
  $ (cd project && make_dune_project 3.25)
  $ echo '(executable (name foo))' > project/dune
  $ echo 'let x = 42' > project/foo.ml

  $ root=$(cygpath -w "$PWD/project" | sed 's/^./\l&/')
  $ file=$(cygpath -w "$PWD/project/foo.ml" | sed 's/^./\u&/')
  $ dune describe pp --no-print-directory --root "$root" "$file"
  let x = 42
