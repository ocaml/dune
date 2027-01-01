# AGENTS.md

This file provides guidance to AI agents (Claude Code, Codex, etc) when working
with the Dune codebase.

## Workflow & Commits

- Every commit must pass `$ ./dune.exe build @check @fmt` together with the
  relevant tests: `@runtest-core` for core changes, plus any affected
  `@runtest-<shard>` (or `@runtest` when all shard tools are available). For
  documentation-only changes (including `AGENTS.md`), run
  `$ ./dune.exe build @check @fmt` and skip tests. Changes to code, tests, or
  build configuration always require running tests.

- In a `jj` repo, orient yourself using `$ jj show` and `$ jj log`. Are you
  working off the right commit? Is it correct to modify the current commit?

- Before writing large changes, estimate the scope of the change, understand
  how it will interact with other features, and plan a testing strategy to
  verify it.

- Push back against user requirements before working on large changes. Ask for
  clarifying questions.

### Commit Hygiene

- Unless otherwise stated, prefer to create commits for every logical change
  that you make. When in a `jj` repo, detected by the presence of `.jj/`, use
  `jj` to create commits. Commits should come with a brief description of the
  change.

- Start long commit messages with a short TL;DR, and use visual cues (tables,
  lists, before/after comparisons) when appropriate to make them easy to scan.

- Keep diffs readable: put pure code moves, reordering, or mechanical refactors
  in their own commits before introducing behavioral changes so that the actual
  change aligns cleanly in the diff.

- Before fixing a bug, demonstrate it first in a test in a separate commit
  preceding the fix. Because Dune uses cram and expect tests, the reproduction
  commit should record the current buggy behavior as the expected output so the
  test suite still passes; the fix commit then updates the expected output to
  the fixed behavior.

### Submitting Pull Requests

- Start long pull request descriptions with a short TL;DR, and use visual cues
  (tables, lists, before/after comparisons) when appropriate.
- When a changelog entry is needed, add a fragment by following
  `doc/changes/AGENTS.md`.
- Before submitting, confirm that every applicable step in
  `.github/pull_request_template.md` has been followed. Then remove the template
  boilerplate, including its checklist, from the final pull request description.

## Building & Testing

```bash
./dune.exe build @check           # Quick build (recommended for development)
./dune.exe build @install         # Full build
./dune.exe build @runtest-core    # Core tests (no shard tools needed)
./dune.exe build @runtest-<shard> # Single shard (see dune-file)
./dune.exe runtest dir/           # Run tests in a specific directory
./dune.exe runtest dir/test.t     # Run a specific cram test (or build @test.t)
./dune.exe runtest                # Run all enabled tests (slow)
./dune.exe fmt                    # Auto-format code (run before committing)
./dune.exe promote                # Accept test output changes
make dev                          # Full build (bootstraps if needed)
```

`./dune.exe` runs `_boot/dune.exe` (do not invoke a system `dune` from `PATH`).
If `_boot/dune.exe` is missing, run `make dev` to create it; there is no need
to ask. If it is too old to build the current sources, run `make bootstrap`. It
is not rebuilt when sources change, so to try out your changes by hand, run
`make dev` and use `_build/install/default/bin/dune`. Cram tests already invoke
the built `dune`.

**Writing Tests:** Prefer adding tests for every change, and prefer cram tests
for any user-facing fix or behavior change so the user-visible effect is
demonstrated end to end. Unit/expect tests (`test/expect-tests/`,
`test/unit-tests/`) are appropriate when a cram test is not practical or when
testing general-purpose or library code (such as `stdune`). For general-purpose
functions, property testing with `ppx_quick_test` (`let%quick_test`) is
recommended.

**Test Layout:** Place new blackbox cram tests in
`test/blackbox-tests/test-cases/core/`, unless they require an external
project's tools, in which case place them in that shard's sibling directory
(e.g., `jsoo`, `melange`, `menhir`, `rocq`). `repository-lint.t` enforces this.

**Test Hygiene:** Cram tests in `test/blackbox-tests/test-cases/` run with
`bash` (`(shell bash)` is configured for the subtree); prefer `bash` and avoid
`sh` everywhere (and use `dune_cmd` for portable helpers). Do not use
`--display short` in new tests—inspect build traces (`dune trace cat | jq`) or
rules instead. Censor unstable digests and exception backtraces (e.g., with
`censor`). `repository-lint.t` enforces the `--display short` and backtrace
baselines.

**Output Handling:** Dune is generally silent when building and only outputs
errors. Avoid truncating output from `./dune.exe build` and
`./dune.exe runtest`. If `./dune.exe runtest` gives too much output, run
something of smaller scope instead.

**Test Promotion:** Update expected output with `./dune.exe promote <file>`,
without asking, when your change is meant to cause the diff. If you cannot
explain a diff by your change, do not promote it or edit the expected output to
match, even to get a requested test passing: find the bug, or report the
failure.

**Flaky Tests:** Flaky tests do not belong in the test suite. If you encounter
a test that appears to be flaky, point it out and suggest disabling it rather
than ignoring it or silently retrying around it.

**Experimentation:** Create cram tests (`.t` files) to experiment with how
things work. Don't run commands manually - run them through `./dune.exe runtest`
to capture and verify behavior.

**Printf Debugging:** When confused about behavior, use `Stdune.Console` (in
scope as `Console` when `Stdune` or `Import` is opened):
```ocaml
Console.printf "something: %s" (Something.to_dyn something |> Dyn.to_string);
```
This output will appear in cram test diffs, making it easy to observe values.

**Trace Inspection:** Use `dune trace cat | jq` to inspect build traces. See
`doc/hacking.rst` for details on using jq with traces in cram tests.

## Benchmarking & Profiling

- **Use `--release` or `--profile=bench`:** Never benchmark with the default
  `dev` profile—it passes `-opaque` and disables cross-module inlining,
  producing much slower code. Build Dune with `--release` (e.g.
  `./dune.exe build --release @install` and benchmark
  `_build/install/default/bin/dune`) or `--profile=bench` (which also enables
  the microbenchmark executables in `bench/micro/`).
- **Instruction Counts:** Prefer deterministic instruction counts over noisy
  wall-clock times when comparing changes—use `perf` (e.g. `perf stat`) on x86
  and QEMU instruction counting on ARM.
- **Allocation Profiler:** Dune has a built-in allocation profiler exposed as
  the `alloc` trace category. Enable it with `DUNE_TRACE=+alloc` (optionally
  configured via `DUNE_TRACE_ALLOC="rate=...,stack=...,top=..."`) and inspect
  results with `dune trace cat | jq 'select(.cat == "alloc")'`.
- **Benchmarks in `bench/`:** Microbenchmarks live in `bench/micro/` (`dune`,
  `memo`, `thread_pool`, `digest`, `fiber`, `path`) and run with
  `--profile=bench` via `./bench/micro/runner.sh <name>`. End-to-end and
  synthetic benchmarks also live in `bench/` (see `doc/hacking.rst`).

## Code & Design Guidelines

Refer to `doc/hacking.rst` for detailed style and design conventions, and to
`doc/dev/prompts/review-check.md` for the code review checklist.

- Guard user-visible syntax and behavior changes with `Dune_lang.Syntax.since`
  (or an extension syntax); see `doc/hacking.rst`.
- Avoid introducing callbacks, optional arguments, and general ways of
  indirection. Write code that is as direct as possible. If it can't be done,
  explain why not. Propose ways to re-arrange the code so that things can be
  done without indirection.
- Keep interfaces minimal: do not leave dead `.mli` exports, and inline
  one-use helpers unless they clearly improve readability.
- Keep prose, docs, and changelog entries within 80 columns; let
  `./dune.exe fmt` handle OCaml formatting (`.ocamlformat`).
- Only add comments for complex algorithms or when explicitly requested.
- Don't disable warnings or tests unless prompted.
- Every `.ml` file needs a corresponding `.mli` (except type-only files).
- Use `Code_error.raise` instead of `assert false` (and avoid other unreachable
  code).
- Qualify record construction: `{ Module.field = value }` (do not use
  `Module.{ field = value }`).
- Avoid qualifying record fields on access (`record.Module.field`): prefer
  unqualified destructuring or projection with a type annotation, and avoid
  wildcard `; _` where exhaustive matching is desired.
- Do not write `to_dyn` functions by hand (this supersedes the older `to_dyn`
  example in `doc/hacking.rst`). Write `Repr.t` values and derive `to_dyn` with
  `Repr.to_dyn`.

## Hard Constraints

- NEVER proactively create documentation files (`*.md`) or README files.
- NEVER run `./dune.exe clean` or `make clean`.
- NEVER pass `--force` to `./dune.exe` (or destructive `--force` flags to
  `git`/`jj`).
- NEVER run multiple `./dune.exe` invocations in parallel in the same
  workspace.
- NEVER delete `_build/.lock` (wait for any running dune invocation to finish
  instead).
