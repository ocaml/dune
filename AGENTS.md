# AGENTS.md

This file provides guidance to AI agents (Claude Code, Codex, etc) when working with
the Dune codebase.

## General Rules

- Every commit must pass the following check `$ dune build @check @fmt @runtest`.
  For documentation-only changes (including `AGENTS.md`), run
  `$ dune build @check @fmt` and skip the full test suite (`@runtest`).
  Changes to code, tests, or build configuration still require all three checks.
  Commits that introduce a failing test should also pass this check even if the
  test introduces failure

- Unless otherwise stated, prefer to create commits for every logical change
  that you make. When in a `jj` repo, detected by the presence of `.jj/`, use
  the `jj` tool create commits. Commits should come with a brief description of
  the change.

- In a `jj` repo, orient yourself using `$ jj show` and `$ jj log`. Are you
  working off the right commit? Is it correct to modify the current commit?

- Before fixing a bug, demonstrate it first in a test. A fix should ideally
  flip the output of an existing test from failure to success.

- Before writing large changes, try to estimate the scope of the change you
  intend to make. Attempt to understand how  will the change interact with
  other features, what will be the testing strategy to make sure the test is
  correctly implemented.

- Push back against user requirements before working on large changes. Ask for
  clarifying questions.

- Avoid introducing callbacks, optional arguments, and general ways of
  indirection. Write code that is as direct as possible. If it can't be done,
  explain why not. Propose ways to re-arrange the code so that things can be done
  without indirection.

## Submitting Pull Requests

- Keep regression tests in a separate commit or change from the corresponding
  fix, with the test change preceding the fix.
- When a changelog entry is needed, add a fragment by following
  `doc/changes/AGENTS.md`.
- Before submitting, confirm that every applicable step in
  `.github/pull_request_template.md` has been followed. Then remove the template
  boilerplate, including its checklist, from the final pull request description.

## Quick Reference

**Most Common Commands:**
```bash
dune build @check          # Quick build (recommended for development)
dune runtest dir/           # Run tests in specific directory
dune fmt                   # Auto-format code (always run before committing)
dune promote               # Accept test output changes
make dev                   # Full build (bootstraps automatically if needed)
```

Note: `dune` refers to `./dune.exe`, which runs `_boot/dune.exe`. If that is
missing, run `make dev` to create it; there is no need to ask. If it is too old
to build the current sources, run `make bootstrap`. It is not rebuilt when
sources change, so to try out your changes by hand, run `make dev` and use
`_build/install/default/bin/dune`. Cram tests already use the built dune.

## Project Overview

Dune is a self-hosting OCaml build system that uses itself to build itself.

**Key Concepts:**
- **Cram Tests**: `.t` files containing shell commands and expected outputs
- **Test Promotion**: Accepting new test outputs when behavior changes
- **Self-hosting**: Dune builds itself using a previously built version

## Architecture

**Directory Structure:**
- `bench` - performance benchmarks
- `bin` - dune's command line interface
- `boot` - bootstrap mechanism for building dune itself
- `doc` - user documentation
- `doc/dev` - developer documentation (specs, design notes, review guidance)
- `otherlibs` - public libraries (dune-configurator, dune-build-info, etc.)
- `src` - the majority of the source code
  - `src/dune_rules` - build rule generation (main logic)
  - `src/dune_engine` - incremental build engine
  - `src/dune_lang` - configuration file parser
  - `src/dune_pkg` - package management
  - `src/fiber` - async/concurrency library
  - `src/stdune` - dune's standard library
- `test` - dune's test suite (`.t` files are cram tests)
- `vendor` - 3rd party code pulled into dune

## Development Workflow

Refer to `doc/hacking.rst` for granular instructions on developing Dune. In
particular, always write code according to the guidelines and style described
in the hacking document.

### Build Commands
```bash
dune build @check          # Quick build (recommended for development)
dune build @install        # Full build
dune fmt                   # Auto-format code (always run before committing)
```

### Test Commands
```bash
dune runtest dir/           # Run tests in specific directory
dune runtest dir/test.t     # Run specific .t test (cram test)
dune runtest                # Run all tests (567+ tests, very slow)
```

**Output Handling:** Dune is generally silent when building and only outputs
errors. Avoid truncating output from `dune build` and `dune runtest`. If
`dune runtest` gives too much output, run something of smaller scope instead.

**Test Promotion:** Update expected output with `dune promote <file>`, without
asking, when your change is meant to cause the diff. If you cannot explain a
diff by your change, do not promote it or edit the expected output to match,
even to get a requested test passing: find the bug, or report the failure.

**Experimentation:** Create cram tests (`.t` files) to experiment with how
things work. Don't run commands manually - run them through `dune runtest` to
capture and verify behavior.

**Printf Debugging:** When confused about behavior, use `Console`
(commonly aliased as `Console`) for debugging:
```ocaml
Console.printf "something: %s" (Something.to_dyn something |> Dyn.to_string);
```
This output will appear in cram test diffs, making it easy to observe values.

**Trace Inspection:** Use `dune trace cat | jq` to inspect build traces. See
`doc/hacking.rst` for details on using jq with traces in cram tests.

### Development Guidelines
- Always verify changes build with `dune build @check`
- Run `dune fmt` to ensure code formatting (requires ocamlformat)
- Keep lines under 80 characters
- Only add comments for complex algorithms or when explicitly requested
- Don't disable warnings or tests unless prompted
- Use pattern-matching and functional programming idioms
- Avoid `assert false` and other unreachable code

## Code Conventions

### OCaml Patterns
- Every `.ml` file needs corresponding `.mli` (except type-only files)
- Use `Code_error.raise` instead of `assert false` for better error messages
- Qualify record construction: `{ Module.field = value }`
- Prefer destructuring over projection: `let { Module.field; _ } = record` not
  `record.Module.field`
- Do not write `to_dyn` functions. Write `Repr.t` values and use those to
  construct `to_dyn`.

## Critical Constraints

**NEVER do these things:**
- NEVER create files unless absolutely necessary
- NEVER proactively create documentation files (*.md) or README files
- NEVER run `dune clean`
- NEVER use the `--force` argument
- NEVER run dune in parallel
- NEVER delete the dune lock file

**ALWAYS do these things:**
- ALWAYS prefer editing existing files over creating new ones
