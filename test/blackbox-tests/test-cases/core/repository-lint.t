Repository-wide lint rules for unstable test output. The output of each search
is an explicit baseline, not an invitation to add entries. New output should
normally be removed rather than accepted with `dune promote`.

OCaml exception backtraces and assertion failures can contain source locations.
These locations change as the implementation moves. Tests should censor them
unless the location itself is essential to the behavior under test.

  $ cd "$INSIDE_DUNE"
  $ rg --hidden --no-heading --with-filename --no-line-number \
  >   -g '!.jj/**' -g '!**/.cram.*' \
  >   -g '!test/blackbox-tests/test-cases/core/repository-lint.t' \
  >   '(Fatal error: exception (File "[^"]+", line [0-9]+, characters [0-9]+-[0-9]+|Assert_failure\("[^"]+",[[:space:]]*[0-9]+,[[:space:]]*[0-9]+\))|((Raised|Re-raised) at |Raised by primitive operation at |Called from ).*in file "[^"]+", line [0-9]+|^[[:space:]]+"[^"]+", line [0-9]+, characters [0-9]+-[0-9]+)' \
  > | LC_ALL=C sort
  doc/howto/use-multiple-build-contexts.md:Fatal error: exception Assert_failure("tsan_check.ml", 19, 2)
  test/blackbox-tests/test-cases/core/inline-tests/generate-runner-sandboxing.t:  Fatal error: exception File ".mylib.inline-tests/main.ml-gen", line 2, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/core/inline-tests/generate-runner-sandboxing.t:  Fatal error: exception File ".mylib.inline-tests/main.ml-gen", line 2, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/core/inline-tests/simple.t:  Fatal error: exception File ".foo_simple.inline-tests/main.ml-gen", line 1, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/core/inline-tests/simple.t:  Fatal error: exception File ".foo_simple.inline-tests/main.ml-gen", line 1, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/core/inline-tests/simple.t:  Fatal error: exception File ".foo_simple.inline-tests/main.ml-gen", line 1, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/core/inline-tests/simple.t:  Fatal error: exception File ".foo_simple.inline-tests/main.ml-gen", line 1, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/core/runtest/runtest-cmd-inline-tests.t:  Fatal error: exception File ".mylib.inline-tests/main.ml-gen", line 2, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/core/runtest/runtest-cmd-inline-tests.t:  Fatal error: exception File ".mylib.inline-tests/main.ml-gen", line 2, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/core/runtest/runtest-cmd-inline-tests.t:  Fatal error: exception File ".mylib.inline-tests/main.ml-gen", line 2, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/core/runtest/runtest-cmd-inline-tests.t:  Fatal error: exception File ".mylib.inline-tests/main.ml-gen", line 2, characters 40-46: Assertion failed
  test/blackbox-tests/test-cases/jsoo/runtest-cmd-inline-tests.t:  Fatal error: exception File "jsoo_lib.ml", line 5, characters 8-14: Assertion failed

Short display on `dune build` and `dune exec` is intended for humans and
exposes unstable details of build scheduling and command rendering. Tests
should inspect traces or rules instead. Do not add another use unless short
display itself is under test.

  $ rg --hidden --no-heading --with-filename --no-line-number \
  >   -g '!.jj/**' -g '!**/.cram.*' \
  >   -g '!test/blackbox-tests/test-cases/core/repository-lint.t' \
  >   'dune (build|exec).*--display(?:[ =])short' \
  > | LC_ALL=C sort
  .github/workflows/multi-repo-build.yml:        default: 'dune build --display short'
  .github/workflows/multi-repo-build.yml:        description: 'Main command to run (default: "dune build --display short")'
  test/blackbox-tests/test-cases/core/actions/with-exit-codes.t:  $ dune build --display=short --root . @a
  test/blackbox-tests/test-cases/core/actions/with-exit-codes.t:  $ dune build --display=short --root . @b
  test/blackbox-tests/test-cases/core/actions/with-exit-codes.t:  $ dune build --display=short --root . @c
  test/blackbox-tests/test-cases/core/actions/with-exit-codes.t:  $ dune build --display=short --root . @d
  test/blackbox-tests/test-cases/core/actions/with-nested-exit-codes.t:  $ dune build --display=short --root . @f
  test/blackbox-tests/test-cases/core/actions/with-nested-exit-codes.t:  $ dune build --display=short --root . @f2
  test/blackbox-tests/test-cases/core/actions/with-nested-exit-codes.t:  $ dune build --display=short --root . @f3
  test/blackbox-tests/test-cases/core/actions/with-nested-exit-codes.t:  $ dune build --display=short --root . @f4
  test/blackbox-tests/test-cases/core/actions/with-nested-exit-codes.t:  $ dune build --display=short --root . @f5
  test/blackbox-tests/test-cases/core/alias/all-alias/install-alias.t/run.t:  $ dune build --display short @all
  test/blackbox-tests/test-cases/core/alias/all-alias/private-lib.t/run.t:  $ dune build --display short @all 2>&1 | grep bar.cma
  test/blackbox-tests/test-cases/core/cram/git-diff-fail.t:  $ bash -c 'set -o pipefail; dune build --always-show-command-line --root=. --diff-command="exit 1; echo" --display=short @runtest 2>&1 | grep -v "(cd"' 
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short --always-show-command-line
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short --always-show-command-line
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short --always-show-command-line
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short --always-show-command-line
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short --always-show-command-line
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short --always-show-command-line
  test/blackbox-tests/test-cases/core/display.t:  $ dune clean; dune build --display short --always-show-command-line
  test/blackbox-tests/test-cases/core/lib-available.t/run.t:  $ dune build @runtest --display short --debug-dependency-path 2>&1 | sed "s/ cmd /  sh /"
  test/blackbox-tests/test-cases/core/pkg/autolock-detects-changes.t:  $ dune exec --display short bar 2>&1 | grep "Building"
  test/blackbox-tests/test-cases/core/pkg/autolock-detects-changes.t:  $ dune exec --display short bar 2>&1 | grep "Building"
  test/blackbox-tests/test-cases/core/pkg/autolock-detects-changes.t:  $ dune exec --display short bar 2>&1 | grep "Building" || echo "no rebuilds"
  test/blackbox-tests/test-cases/core/pkg/build-progress.t:  $ dune build @pkg-install --display short
  test/blackbox-tests/test-cases/core/pkg/pkg-lock-then-autolock.t:  $ dune exec --display short bar 2>&1 | grep "Building"
  test/blackbox-tests/test-cases/core/pkg/pkg-lock-then-autolock.t:  $ dune exec --display short bar 2>&1 | grep "Building" || echo "no rebuilds"
  test/blackbox-tests/test-cases/core/select-field/select-validation.t:  $ dune build --display=short
  test/blackbox-tests/test-cases/jsoo/without_implem.t/run.t:  $ dune build --display=short main.bc.js
  test/blackbox-tests/test-cases/jsoo/without_implem.t/run.t:  $ dune build --display=short main.bc.js
  test/blackbox-tests/test-cases/rocq/base-unsound.t/run.t:  $ dune build --display short --profile unsound --debug-dependency-path @all
  test/blackbox-tests/test-cases/rocq/base.t/run.t:  $ dune build --display short --debug-dependency-path @all --always-show-command-line
  test/blackbox-tests/test-cases/rocq/compose-installed-corelib.t/run.t:  $ dune build test.vo --display=short --always-show-command-line
  test/blackbox-tests/test-cases/rocq/compose-installed-rebuild.t/run.t:  $ dune build --root A --display=short
  test/blackbox-tests/test-cases/rocq/coqdep-on-rebuild.t/run.t:  $ dune build --display short --debug-dependency-path
  test/blackbox-tests/test-cases/rocq/coqdep-on-rebuild.t/run.t:  $ dune build --display short --debug-dependency-path
  test/blackbox-tests/test-cases/rocq/no-rebuild-on-dep-change.t:  $ dune build --display=short
  test/blackbox-tests/test-cases/rocq/no-stdlib.t/run.t:  $ dune build --display=short bar.vo
  test/blackbox-tests/test-cases/rocq/no-stdlib.t/run.t:  $ dune build --display=short foo.vo
  test/blackbox-tests/test-cases/rocq/per_file_flags.t/run.t:  $ dune build --display short @all
  test/blackbox-tests/test-cases/rocq/public-dep-on-private.t/run.t:  $ dune build --display short --debug-dependency-path
  test/blackbox-tests/test-cases/rocq/rec-module.t/run.t:  $ dune build --display short --debug-dependency-path @all
  test/blackbox-tests/test-cases/rocq/rocq-native/base-unsound.t/run.t:  $ dune build --display short --profile unsound --debug-dependency-path @all
  test/blackbox-tests/test-cases/rocq/rocq-native/base.t/run.t:  $ dune build --display short --debug-dependency-path @all --always-show-command-line
  test/blackbox-tests/test-cases/rocq/rocq-native/compose-installed-corelib.t/run.t:  $ dune build test.vo --display=short --always-show-command-line
  test/blackbox-tests/test-cases/rocq/rocq-native/compose-installed-rebuild.t/run.t:  $ dune build --root A --display=short
  test/blackbox-tests/test-cases/rocq/rocq-native/coqdep-on-rebuild.t/run.t:  $ dune build --display short --debug-dependency-path
  test/blackbox-tests/test-cases/rocq/rocq-native/coqdep-on-rebuild.t/run.t:  $ dune build --display short --debug-dependency-path
  test/blackbox-tests/test-cases/rocq/rocq-native/native-compose.t/run.t:  $ dune build --profile=release --display short --debug-dependency-path @all
  test/blackbox-tests/test-cases/rocq/rocq-native/native-single.t/run.t:  $ dune build --profile=release --display short --debug-dependency-path @all
  test/blackbox-tests/test-cases/rocq/rocq-native/no-stdlib.t/run.t:  $ dune build --display=short bar.vo
  test/blackbox-tests/test-cases/rocq/rocq-native/no-stdlib.t/run.t:  $ dune build --display=short foo.vo
  test/blackbox-tests/test-cases/rocq/rocq-native/per_file_flags.t/run.t:  $ dune build --display short @all
  test/blackbox-tests/test-cases/rocq/rocq-native/public-dep-on-private.t/run.t:  $ dune build --display short --debug-dependency-path
  test/blackbox-tests/test-cases/rocq/rocq-native/rec-module.t/run.t:  $ dune build --display short --debug-dependency-path @all
  test/blackbox-tests/test-cases/rocq/vos-build.t/run.t:  $ dune build --display short --debug-dependency-path @all
  test/blackbox-tests/test-cases/rocq/vos-build.t/run.t:  $ dune build --display short --debug-dependency-path @all
  test/blackbox-tests/test-cases/rocq/vos-build.t/run.t:  $ dune build --display short bar.vos
  test/blackbox-tests/test-cases/rocq/vos-build.t/run.t:  $ dune build --display short foo.vos


Blackbox tests go in test/blackbox-tests/test-cases/core. Every other entry of
test-cases is the directory of an external project's tests (a shard).

  $ ls test/blackbox-tests/test-cases
  cinaps
  core
  ctypes
  dune
  jsoo
  mdx
  melange
  menhir
  odoc
  opam
  oxcaml
  rocq
  utop
  wasmoo

Every directory in otherlibs belongs to exactly one test shard, even if it
has no cram tests. Expand the otherlibs-core-tests alias from otherlibs/dune when
reading the root shard definitions.

  $ aliases=$TMPDIR/aliases
  $ awk 'FNR == NR {
  >        if ($1 == "(subdir" && $3 == "(include" && $4 == "../otherlibs-core-tests.inc))")
  >          dirs[++n] = $2
  >        next
  >      }
  >      /^ \(name / { shard = ($2 == "runtest-core)" ? "core" : "shard") }
  >      /\(alias_rec otherlibs\/otherlibs-core-tests\)/ {
  >        for (i = 1; i <= n; i++) print shard, "otherlibs/" dirs[i]
  >      }
  >      /\(alias_rec .*\/runtest\)/ {
  >        sub(/.*\(alias_rec /, ""); sub(/\/runtest.*/, ""); print shard, $0
  >      }' RS='' otherlibs/dune RS='\n' dune-file > "$aliases"
  $ printf '%s\n' otherlibs/*/ | sed 's,/$,,' | LC_ALL=C sort > "$TMPDIR/dirs"
  $ awk '$2 ~ /^otherlibs\/[^/]+$/ { print $2 }' "$aliases" | LC_ALL=C sort \
  >   | diff -u "$TMPDIR/dirs" -

Ordinary root @runtest-<shard> aliases and the direct keys of
nix/test-deps.nix's shards must match in both directions. core, rocq and
rocq-native have bespoke shells; oxcaml uses the ox shell instead. Read the
keys using the file's indentation, without needing Nix to run this lint.
Keep duplicates visible rather than silently deduplicating either list.

  $ awk '/^ \(name runtest-/ {
  >        sub(/^runtest-/, "", $2); sub(/\).*/, "", $2)
  >        if ($2 !~ /^(core|rocq|rocq-native|oxcaml)$/) print $2
  >      }' dune-file | LC_ALL=C sort > "$TMPDIR/runtest-shards"
  $ awk '/^  shards = /,/^  };$/ {
  >        if ($0 ~ /^    [a-zA-Z0-9_-]+ =/) print $1
  >      }' nix/test-deps.nix | LC_ALL=C sort > "$TMPDIR/nix-shards"
  $ uniq -d "$TMPDIR/runtest-shards"
  $ uniq -d "$TMPDIR/nix-shards"
  $ diff -u "$TMPDIR/runtest-shards" "$TMPDIR/nix-shards"

The development dependency on OCamlFormat must match the project configuration.

  $ version=$(awk -F= '$1 == "version" {print $2}' .ocamlformat)
  $ grep '"ocamlformat"' opam/dune.opam.template | grep -Fq " = \"$version\""

Every cram test is part of either @runtest-core or a shard.

  $ find . -name '.cram.*' -prune -o -name '*.t' -print -prune \
  >   | sed 's,^\./,,' | while read -r t; do
  >   in=$(awk -v t="$t" 'index(t, $2 "/") == 1 { print $1 }' "$aliases" \
  >     | sort -u)
  >   [ "$in" = core ] || [ "$in" = shard ] || echo "$t:" $in
  > done
