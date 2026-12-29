The vendored SHA header compiles as strict ISO C, where `asm` is not a keyword.
OCaml passes `-std:c11` to clang-cl, which then has no `asm` keyword either.

  $ cat > strict.c <<'EOF'
  > #include "bitfn.h"
  > EOF
  $ cc -std=c11 -fsyntax-only -I "$INSIDE_DUNE/vendor/sha" strict.c 2> errors
  [1]
