# Coordination

## Direction and order

Keep the mounting model. The mechanisms are in place: demand-driven
loading (S7), one package graph per context (S11), and one dependency
closure shared by visibility, eligibility and materialisation. What
remains is decisions, a few follow-ups, and submission. Pending semantics
are Ali's decisions, not cleanup permissions. The measure of the stack is
the absolute size of `jj diff --from main --stat` (Ali, 2026-11-17):
deliver the decided functionality in the fewest changed lines, simplicity
next.

1. Ali settles the "Pending decisions"; each one unblocks a bounded change.
2. Open S-items, as Ali picks them: S16 path follow-ups, S19b/S19 test
   decisions. S8 waits for a real case; S10 is post-merge.
3. Validation and submission (the remaining gate): revision-specific
   evidence, the final full run, platform checks.

S13's layout cosmetics and per-file patch stage 3 are not work streams on
this path. S5/S6 record constraints; do not repeat their closed removal
experiments without new evidence.

Review goal (#16995): no hidden stanza or engine change without a
demonstrated need; promotion permission belongs to rules. Preserve
behaviour unless Ali explicitly agrees otherwise.

## The stack

From the bottom:
- `oxlulwnq`: a local duplicate of ocaml/dune#16747 ("refactor(engine):
  remove source-copying rules", rgrinberg, `083b1650`) rebased onto main
  (Ali's choice, 2026-11-29). See S6 for the watchpoint.
- Five commits for main, to be submitted separately and independently
  (none has a changelog fragment yet):
  - `tkkpyvkx`/`mkpovypq`: rules running a locked compiler's tools depend
    on its installation (`pkg/compiler-runtime-dependency.t`).
  - `skpwyxsr`/`zqqqsqwt`: reject a package directory outside its project
    (`package-dir-outside-project.t`). PR note: main only rejects a
    directory outside the workspace.
  - `nrwurxsr`: drop `pkg/bin-narrowing/duplicate-workspace.t`;
    `deps-bin-pform.t` covers it.
- `rpptuopt` "prototype: flatten package builds into a single build
  graph": the whole prototype, one commit. Change ids of the commits
  squashed into it no longer exist; say "in `rpptuopt`".
- Commits between `rpptuopt` and `kmrtpxwr`: integrated work awaiting
  Ali's squash (`jj log`).
- `kmrtpxwr`: DESC only, at the tip. Bookmarks
  `prototype/flatten-dune-v2` (the PR #16995 branch) and
  `prototype/flatten-dune-v3` are on it. The branch contains `oxlulwnq`
  (#16747) and the five main commits; ask Ali before pushing.

Base: main `277a0bf0` (#17531). Toolchain compilers are gone from main
(#17132, #17531). Rudi's ocaml/dune#17493 is carried as local copies
`ypqszour`/`ulwtyyxn` (own change ids): drop them when #17493 merges;
never push or rebase Rudi's branch. Ali rebases onto new `main`; recheck
the actual base for revision-specific validation and size comparisons.
Measure the prototype's size against `nrwurxsr`, not `main@upstream`.
`_boot` must be bootstrapped after 2026-12-07 (#17491 `.gitignore`
filtering). Formatting needs OCamlformat 0.30.0 (#17266).

Side branches on `rpptuopt`, not integrated (owners rebase before
integrating):
- `otvsqylu`/`xzvtkoqr` (N2b, jsoo back to main's compiler identity):
  see "jsoo".
- `prlwxuou`: fresh-process `.js` digest test, see "jsoo".
- `vovulkvo`/`sxusotxx`: mounted `doc-new` mld test and fix, parked (S16).
- `ymmnmxzt` and single-fix commits B `lttwmrmu`, E `ptzpyptk`, F
  `qokwnylp`: perf, deferred, kept up to date (see "Possible future
  optimisations").
- `oqxykkpu` (on main, `/tmp/dune-t38/ws`, not pushed): "fix(install):
  reject destinations escaping or targeting the install prefix root"
  (T3.8). Its test is in main (#17431). Ready for Ali to open as a PR;
  rename `doc/changes/fixed/99999.md` to the PR number.

Notes the history doesn't carry:
- A mounted file backed by a source path (relative local pin) goes through
  #16747's copy table, since rules may not depend on source paths
  (`pkg/local-source-relative-watch.t`).
- Removing partitions changed two behaviours to watch: `Scope.DB.of_dir`
  lost its workspace fallback (believed dead); an unlocked `.pkg/<p>` path
  gets the workspace root project's execution parameters.
- The only new module is `src/source/source_tree_file.ml`, needed below
  `Source_tree` by `Source.Dune_file` and `Include_stanza`.
- Rebase conflict point with main's `.gitignore` support (#17469):
  `source_tree.ml` keeps the stack's `Source_tree_file.Dir` handling;
  `extend_gitignore` takes a `Source_tree_file.Dir.t` (workspace dirs use
  main's memo; mounted dirs read `.gitignore` through
  `Source_tree_file.File.read`, gated on the project's `gitignore`
  setting).

Old history: on `origin` at `prototype/flatten-dune-v3-history`
(`4098c409`, base `b315a5a2`), including the symmetric discovery spike
(`d6dc0f3f`, also `spike/symmetric-library-discovery`). Do not fetch
these refs into this repo: their change IDs overlap the current stack.
Use a separate clone. Older history is at the local `stack-history`
bookmark.

`PLAN.md` lives in the prototype commit and in plan-only commits above
it. Do not squash plan edits into code commits. Remove the plan (and
DESC) from the submission diff.

Traps:
- Fetch targets are flat: `_build/_fetch/url-<digest>-dir` and
  `checksum-<sum>-dir` (#16945); use `Fetch_rules.make_target ~kind`
  (`Kind.t`, `File | Dir`).
- `Lock_dir.source_kind` returns a result. Choosing the local backing is
  deferred to source demand; a missing path must not fail metadata lookup.
- `pkg/patch.t` counts three links to a dependency's file where main
  counts two: the install layout exposes the file a second time in the
  sandbox.
- `Sys_vars.solver_env` spawns processes: when touching dependency
  lookups, run `watching/` too.

## Swarm workflow

- Edit claims/decisions in the main workspace's `/home/ali/dune3/PLAN.md`.
  Claim a bounded task beside its item before starting; record workspace
  path and base revision there.
- Code/tests go in separate jj workspaces under `/tmp`, never `~`.
  Copy existing `_boot/`; use private build dirs. Ask before bootstrap.
  Do not commit an outdated private copy of this plan.
- Dune runs freely in your own `/tmp` workspace (Ali, 2026-11-17). Only
  commands in the shared `/home/ali/dune3` workspace are serialized:
  reserve/release that slot here. In private workspaces use
  `env -u DUNE_SOURCE_ROOT ./dune.exe ...` so the check does not run in
  the shared tree. Before committing, run `build @check @fmt`; code/test
  changes also need affected focused tests. No full suite or expectation
  promotion without explicit approval.
- Tests precede fixes in separate logical commits.
- The stack is one prototype commit: new work goes in commits between
  `rpptuopt` and the tip (e.g. `jj rebase -r '<your-revset>'
  --insert-before 'dune3@'`), which Ali squashes. Verify with
  `jj log`/`jj status`, resolve conflicts and validate integration.
- After owned commands stop, `jj workspace forget <name>` from another
  workspace and remove only your temporary directory. Never delete others'
  workspaces/shared data or lock files to bypass contention.
- Report integrated hashes, checks and gaps; update this shared plan.
  Use `jj log PLAN.md` to find the local plan-only change, then
  `jj squash --into <plan-change> PLAN.md`.
- A rewrite of the stack leaves other workspaces stale. `jj workspace
  update-stale` discards edits made since the last snapshot: copy
  changed files (this plan included) aside first, then restore them.
- This file lists open work only; nothing here may repeat `jj log`.
  When a task is done, in the same plan commit delete your claim and the
  finished task or checkbox (and any audit item it came from). Leave no
  record of it. If a later task needs a decision, a trap or something
  deliberately left undone, put that one note beside the task that needs
  it. Commit ids, check logs, workspace paths and narrative belong in
  commit messages.

## Claims

None active.

## Pending decisions (Ali)

- Install cookie duplicate entries: PR #17510 open (package management,
  no changelog). After it reaches the base, drop the stack's duplicate
  filter in `pkg_rules.ml` (`install-file-run` v2).
- S19b's "needs Ali" list: see that section.
- See "Undecided simplifications" below. None is approved for work.

Deferred by Ali (do not start):
- (2026-11-26) The "required by" chain of a demanded package that fails
  to fetch or load (`unused-locked-packages.t` lines 32-49,
  `unavailable-package-source.t`; also a load error reached through a
  consumer: `(libraries broken)`, a `%{pkg:..}` pform). Notes for when it
  is taken up: the memo preparing a locked package
  (`Pkg_rules.find_locked`) has no description, which is why a fetch
  failure's chain stops at the fetch target; an error located in a file
  under `_build` gets no chain from the reporter at all, as on main;
  `(libraries p)` drops the consumer frame for fetch/load errors
  (`scope.ml` `mounted_libs`/`opaque_libs`) where pforms and
  `(deps (package p))` keep it. `source-with-directory-symlink.t` is the
  control that already prints a chain.
- (2026-11-26) `Package_mask` by-id precompute (~20 lines); it conflicts
  with the build-path message decision.
- (2026-11-24) The profile of a mounted package. It builds with the
  workspace context's profile, `dev` by default, where its recipe
  (`dune build -p`) would use `release`. There is no per-project profile
  loading and no requirement for one yet.
- `@ocaml-index` in mounts (2026-12-07): a future feature, indexing
  package builds. Today `other_indexes_deps` makes a stanza's
  `cctx.ocaml-index` depend on the index of every `Lib.Local` library it
  requires, mounted ones included, so the workspace index builds mount
  indexes nobody reads and `pkg/ocaml-index-private-lib-gh10985.t` fails
  in `.pkg/mypkg/.test_lib.objs`. Workspace merlin configs never list
  mount indexes; find-references from inside a mount returns
  non-existent `$ROOT/.pkg/...` paths. Candidate fix: other-package
  libraries depend on their `*.cmt`/`*.cmti` instead of their index
  (gh10985 then matches main); dropping the edge outright loses
  occurrences when only the `.cmti` is built, so add an mli-only
  regression test first.
- Overlapping portable platforms (pre-existing): workspace filters pick
  the first recorded platform matching the host while locked branches
  match the raw host. Test generic Linux plus Debian/Linux in both
  orders; the fix selects one solution consistently, not merging extra
  host fields.
- (2026-11-25) S16.F4: compiler-emitted `File "..."` paths are relative
  to `_build/<ctx>`, so for a mounted source they cannot be opened from
  the workspace root. A generated workspace source has the same problem
  on main. Fix it, if at all, on main with a test for generated sources
  in general; no mount-specific rewriting.
- (2026-11-26) A native package's exported env (`setenv`) under its
  unused prefix: not work for this stack.
- Later, with moving all dependency lookups onto the package universe:
  (C') `immediate_dependencies` keeping selected depopts would let
  `package_closure` share `describe pkg`'s step, but makes `--transitive`
  follow depopts while `Immediate` does not.
- Not handled (Ali): depopt cycles are the solver's job;
  `--only-packages` with pkg is unsupported.

## Deferred: mount stage 3, per-file patch rules (needs Ali to reopen)

Keep whole-tree source preparation on the submission path. A prepared
directory is needed for modified sources, OCaml-syntax dune files and
rule plugins; see S8. A recipe still runs in a writable sandbox copy of
its mount, with leading patches already applied.

Per-file patching needs an origin manifest used by every derived backing
path and in-memory patching of dune files read during rule generation.
`Dune_patch.parse_patches` can supply the per-file operations, but does
not remove that structural cost. OCaml-syntax dune files still need a
real directory, so this would retain two preparation implementations.

Do not restore `Dune_patch.File_patch` or start the manifest work without
Ali reopening the design for a demonstrated need.

## Deferred: directory-symlink support (needs Ali)

Preserve main's local package behaviour: file links are copied, while
source directory links are not traversed. Supporting directory links
requires approval; it is not a backing-compatibility fix.

Local backing uses `Path.Outside_build_dir.t` (workspace-relative or
external); fetched and prepared trees use `Path.Build.t`. Retain the
typed split and existing watcher keys instead of localizing aliases
inside `Fs_memo`. Keep logical mounts distinct from physical backing.

## Decisions in force (Ali)

- The compiler dependency (dev meeting, 2026-11-25) is on main under the
  stack (`mkpovypq`). Dependencies stay at package level; no PATH fix,
  and no other binary implies its package. Not covered: tools started
  indirectly (`(system ..)`, `ocamlfind`), and OCaml-syntax dune files.
  A sandboxed rule links the whole compiler installation; not measured.
- For a mounted package a missing source is reported before its
  dependencies are built (`pkg/build-single-package.t`).
- Exported environment (2026-11-25): the prototype follows main and
  claims nothing of its own. A package build replaces ambient variables
  with those of its dependencies and extends PATH only. The semantics are
  under discussion on main; take whatever main decides.
- Package cycles (2026-11-25): not looked for when locking. A cycle
  through a workspace package is reported when building
  (`pkg/pin-stanza/cycle.t`).
- Two locked packages installing the same file (2026-11-24): an error
  for whatever depends on both, for now. Picking one, as main does,
  would make the order of `depends` matter (`pkg/installed-binary.t`).
- Action PATH (2026-11-24): a locked package is in an action's PATH only
  when the action depends on it (`(deps (package p))`). Declaring it in
  the owning package's `depends` does not add it, and `(system x)` does
  not find an undeclared provider that happens to be built. Main's
  behaviour since #17023 (`pkg/bin-narrowing/`).
- Locked packages stay mounted in the workspace context (2026-11-24).
  A sibling context per workspace context was considered and dropped.
  Do not re-propose.
- Dependency closures (2026-12-04): binary visibility is main's (owner
  plus immediate dependencies; no transitive `%{bin}` or `(package a)`
  widening). Library eligibility of opaque packages stays transitive:
  `owner_db` hides undeclared opaque packages, using
  `Pkg_rules.package_closure` (`:with-test` only at the owner's first
  hop; cycle error). Keep `owner_db`'s owner self-exclusion
  (`findlib-meta-optional-directory.t` hangs without it). No `Package_db`
  alias for the closure until something uses it; no cutoff.
- Minimisation choices (2026-11-17): main restored for V-P-E5 and P4;
  T5, D3 and the `load` move taken; N4 dropped. Kept as the stack has
  them, do not re-propose: P3 (lazy per-package mld work), R8
  (per-context memo), `bin/target.ml` `~contexts`, V-L-E5 (wasm reads
  `wasm_of_ocaml`'s version), U-E7, M9, A11 (main PR, not the stack), V5
  (grows the diff).
- Conditional patches (B4, 2026-11-17): conditional evaluation alone
  must not switch a native package to opaque. Keep native support and
  evaluate conditions as early as their inputs permit, following the
  `enabled_if` precedent. Simplify variable expansion/dependency
  plumbing, not by dropping conditional support. Preserve preparation
  ordering and demand-driven loading; see S8.
- Path model: `dune_lang` names a directory by its place in a build
  context, a `Path.Local.t` relative to the context root; a mount is
  under the reserved `.pkg/<name>`. It never says where the files are.
  No `Path.Source.t` for a mounted directory, no `Source_path`.
  Build path: `Path.Build.append_local <ctx build dir> dir`; reverse:
  `Dune_project.dir_in_context`. Mounted?
  `Pkg_rules.package_of_artifact_path` (build path) or
  `package_of_dir_in_context`. Path for a message:
  `Pkg_rules.source_location` in the rules, `Dune_project.display_path`
  in `dune_lang` (the source tree supplies the display root).
  `Path.Source.of_local` on a project-model directory only where the
  project is known to be in the workspace (`bin/`, the upgrader, after a
  mount check).
- Errors about a mounted directory print its build path.
- `copy_files`: a mounted glob cannot leave its package;
  `(only_sources)` chooses the source tree over the build directory, in
  a mount as in the workspace.
- Library visibility (2026-11-17): workspace and native mounted public
  libraries use ordinary Dune visibility for every requester. Opaque
  providers use self plus declared transitive dependencies; an unscoped
  requester keeps its unrestricted opaque candidate set. Private-library
  boundaries, provider-specific dependency scopes and opaque-parent self
  exclusion remain. Native discovery must not build an opaque recipe.
  Opaque fallback retains its reverse-workspace dependency checks. This
  does not change binary lookup or the `%{lib-available}` error decision.
  Known gaps: T21, a build-state-dependent shell lookup (in
  `bin-narrowing/ambient-path-fallback.t`'s warm case, main's text,
  `%{bin:mybin}` prints "from system" but `(system mybin)` prints "from
  lockdir" once an explicit dependency has built the provider); under
  `-p a` a locked package depending on a masked
  workspace package may not be flagged; a `(package p)` stanza in an
  unscoped directory uses `p`'s scope for libraries and the directory's
  for binaries. The `(dir ..)` compiler-tool gap also exists on main and
  can be fixed there separately.
- Library order (2026-11-14): workspace public libraries, the locked
  package named like the library (native or eligible opaque), compiler
  libraries, then the remaining eligible opaque scan
  (`pkg/library-lookup-order.t`). A miss can build every eligible opaque
  provider; keep discovery separate from permission to build. A native
  package is never scanned for another name. In a locked context the
  installed-library parent uses only the compiler-reported stdlib, not
  project OCAMLPATH imported through an absolute OCAMLFIND_CONF. Compiler
  priority for binaries is unchanged.
- Locked packages may depend on workspace packages (the `dune_pkg`
  changes, about 500 lines plus tests): stays bundled in this change.
  Dune's own lock needs it (`dune-configurator`, `dune-build-info`,
  `xdg` are required by locked packages). Do not split or re-audit.
- Single user context. Mounts at `_build/<ctx>/.pkg/<name>` are
  ordinary directories, never directory targets.
- Nothing under a mount is promoted, and the rules say so; the engine
  knows nothing about mounts (2026-11-13; mechanism 2026-12-04, after
  rgrinberg's PR review and the 2026-11-11 dev meeting). A promote-mode
  rule in a mounted directory is generated without promotion
  (`Super_context.make_rule`); mounted rules mark every `Diff`
  `promote = false`, force `corrections = Ignore`
  (`Pkg_rules.disable_promotion_in_package`), and a mounted rule
  requesting `(sandbox patch_back_source_tree)` fails when built.
  Mismatches still fail. Mounted cram rules are not generated.
  Rejected, do not re-propose: an engine promotion flag (per-action or in
  `Execution_parameters`); keeping `Promote` in a mount and having the
  engine skip target promotion. Known difference kept: a mounted
  `(promote (only ..))` rule hides a source that conflicts with an
  unpromoted target, which main reports. Known gaps: rules not made
  through `Super_context` (none builds a diff or asks for corrections
  today), and a workspace rule diffing a file under
  `_build/<ctx>/.pkg/..`. Separate/empty contexts are out of scope.
- Binary lookup (2026-11-13, amended 2026-11-25 and 2026-12-06): the
  regular lookup, as on main. A directory owned by a package (a mount,
  or `(dir ..)`) searches that package's immediate dependencies, an
  action's `(deps (package ..))` and the compiler's packages, and builds
  no other opaque package. A directory with no owning package (ordinary
  projects: `(run <PATH prog>)`, `%{bin:..}`, `@fmt`, `@doc`,
  `@ocaml-index`) searches the whole lock directory, as on main: every
  locked package is then built (`pkg/cram-path-into-build-dir.t`). So a
  locked package that fails to build natively breaks any build that does
  such a lookup; dune's own `doc/dev/releases/dune` does one, which is
  why its lock needs the Menhir patch (S14). The rule lives in
  `Pkg_rules.lock_dir_binaries`. The context-wide C compiler probe
  (`Cc_flags`) has no directory and searches the compiler's packages
  only: searching everything there is a dependency cycle once an opaque
  package depends on a native one with C stubs
  (`pkg/mounted-source-lookups.t`).
  Follow-up PR, not this stack: scope by the stanza's package as `-p`
  attributes it (`Expander.visible_packages`,
  `Artifacts_db.native_bins`), as library lookup does.
  `Super_context.resolve_command_line_program` still adds every locked
  package for `dune exec prog` from an owned directory.
- The workspace install directory `_build/install/<ctx>` holds workspace
  packages only (2026-11-24). A locked package has no install file or
  install alias. Its installed files are reached through a targeted
  layout (`Install_layout`), which is what `(package p)`,
  `%{lib:p:file}` and old-style binary lookup use. Contributing locked
  packages to the workspace install directory is a possible later
  addition, not a requirement.
- Load errors are raised on demand where the package is asked for
  (2026-11-24); nothing catches or stores them.
- Every locked package with a source is mounted. Modified sources use
  one sandboxed rule outside the mount and per-file copies into it. A
  recipe runs in a sandbox copy of its mount, without the leading
  patches preparation already applied. A recipe that transforms its
  source further (a substitution, a later patch) keeps the package off
  dune rules.
- Native eligibility (R1, 2026-12-08): a locked package not kept opaque
  by its recipe is native iff its source root's `dune-project` declares
  it (package stanzas or root `.opam` files) and it is enabled; the
  lock's `ocaml` compiler package is always opaque. Rejected: R4/recipe-based narrowing
  (opaque builds are substantially slower), R1'. Empty root dune files
  and nested newer-lang projects: `pkg/mounted-eligibility.t`. Gap for
  the compiler work, not this stack: the lock's `ocaml` field never names
  `ocaml-compiler` (5.3+ build package); safe today because its tarball
  root declares no package.
- `reaches_workspace` (2026-12-08): keep the filter (dropping it turns
  library misses in unowned code into cycles); the rule is documented.
  Revisit its semantics later.
- Workspace install dependencies (2026-12-08): the lock is the truth.
  The install view (with-test/doc/dev-setup off) only filters the
  lock-view edges; no re-resolution, no validation check. Accepted
  corner: an `.opam` `or` whose first branch is dev-filtered.
  Follow-up (lock view, not this change): a `(b :post)` dependency of a
  workspace package locks without `b`, then fails with "Package b is
  missing"; check main.
- Workspace depopts (2026-12-08): filters are evaluated in the install
  env; a failed version constraint keeps the edge, as on main.
- Mounting model (2026-11-13): one mount per locked package, masked to
  that package; nothing special for vendored packages. See S14.
- Workspace/lockdir checks run at rule generation, not `Lock_dir.get`.
- Keep, do not re-audit: mount-required Shared_locks (private locks
  without a default context), jsoo Config/runtime keys, cinaps/mdx
  mounted listing, the workspace load in `Dune_load` below `Pkg_rules`.
  Partitions were removed on 2026-12-04; do not reintroduce them. jsoo's
  digest-keyed global table is a later redesign candidate.
- `action_project_root` is a `Path.Local.t` (the engine appends it to
  the context root). Sandbox dependency linking is back to main;
  reproduce renewed directory-overlap failures before changing it.
- No `doc/` changes in the prototype itself, except its changelog
  fragment (`doc/changes/added/16995.md`). The `dune-project` `depends`
  move stays separate. Compile-commands is main's rule.
- The pkg test projects are bumped to Dune 3.26 (main's `make_lockdir`
  writes 3.26 default qualifiers); needed, not avoidable by a helper.

# Open work

## Follow-ups (unclaimed)

- `Expander.artifacts` can drop its `Memo.t` (see C27 under S10 for the
  `Action_expander` side).
- `Dune_patch` replacing read-only files would remove the need for a
  writable copy.
- `dune_file.ml` (decode-time vendored warnings via
  `Pkg_rules.project_vendored_warnings`): check for the same data-only
  divergence from main that was fixed for `vendored_warnings`.
- #16977, once rebased onto the stack, needs the mount-root guard in
  `gen_rules.ml` (its alias setup and `.dune` arm).
- A `pkg/` test for `deprecated_library_name` in native and opaque mounts
  (behaviour already correct).
- Decide first whether a mount's scopes passing `owner_libs None` to
  `Rocq_scope.make` is intended (`scope.ml`).
- Not worth a commit alone (only if a further caller appears): a `Path.t`
  form of `Pkg_rules.source_location` for the three hand-written matches
  in `merlin.ml`, `ml_sources.ml`, `lib_info.ml`.

### jsoo

- In progress (Ali's dune7 session, handoff
  `/tmp/handoff-jsoo-two-compiler.md`): main's two-compiler fix as its
  own main PR (with `jsoo/compiler-identity.t`; candidate regression test
  `/tmp/jsoo-repros/rv-mount-env.t`), then evaluate N2b
  (`otvsqylu`/`xzvtkoqr`, jsoo identity back to main). N2b alone makes
  main's two-compiler bug reachable through package-scoped binary
  visibility.
- A fresh process requesting a digested `.js/<cfg>@<digest>/` target
  fails ("Unknown JavaScript compiler identity"; the digest table is
  process-global). Test `prlwxuou`; parked until N2b is settled.
- Suspected, unreproduced follow-up: a builtin (`threads`, `dynlink`)
  that an opaque library resolves in its own package's findlib DB gets
  `Lib_info.package = None` (`Findlib.create_for_package
  ~stdlib_package:None`), possibly leaving its `.js` archive without a
  rule.

Until N2b is settled keep
`mounted-dune-package.t`'s scoped JS compiler-selection checks and
`jsoo/compiler-identity.t`'s per-directory `(env (binaries))` checks:
compiler selection, separate archives, shapes and shared runtimes, and
host-tool selection (T24).

### Upstream: OCaml-syntax dune files in locked packages (Rudi: replace)

Each is re-evaluated (spawning `ocaml`) on every invocation for mounted
packages (S8 known limitation). In dune's own lock, a null build runs 10:
all four sources can become plain dune files; no rule plugin or new dune
feature needed (Fable investigations 2026-12-07, verified by building).
- `lwt_react` 1.2.0 (lwt 5.6.0 tarball), 6 files: each only splices
  `(preprocess (pps bisect_ppx))` when `BISECT_ENABLE=yes`. Upstream lwt
  made them plain in 5.9.2 (`3142c9e`). Ask for a new `lwt_react`
  release from a current tarball; interim: opam-repository patch or
  repoint its url (constraints unchecked).
- `js_of_ocaml`/`js_of_ocaml-compiler` `tools/version/dune` (evaluated
  twice, shared source): runs `git describe`; inside any git repo a
  release becomes `6.5.0+6.5.0` (seen in Ali's tree), and an
  unsubstituted git pin would bake the user's repo hash. Replacement:
  rules gated on `%{version:js_of_ocaml-compiler}` (release: no git;
  dev: `git describe` under `(deps (universe))`), plus a `gen.ml` tweak
  so releases print the plain version; no lang bump. Upstream PR.
  Dune side: a mount with no `(version)` still runs git (supply the
  lock's version to `%{version:..}` or hide VCS from mounts).
- `camlp-streams` 5.0.1, root `dune`: reads only `ocaml_version`;
  `enabled_if` rules and no `(modules)` reproduce it at lang 2.7.
  dra27's PR #8 (2022, open) also changes behaviour; offer a
  behaviour-preserving PR or ask to split; needs a release.
- `stdlib-shims` 0.3.0, `src/dune`: reads only `ocaml_version`; plain
  form needs `(lang dune 1.4)` plus `pervasives.ml.in`/`stdlib.ml.in`
  (old-OCaml branches simulated, not built). Upstream dormant since 2021;
  likely an opam-repository patch.

### For main, not this stack

- T3.5 `@doc-new` builds a locked opaque package nothing in the
  workspace depends on (`odoc_new.ml` covers every findlib package via
  `Context.findlib_paths`). Check main; pinned (not endorsed) by
  `pkg/workspace-dep-library-listing.t`.
- T3.6 `Lib.DB.all ?recursive` is unused; remove it (`owner_db`'s `all`
  lacks the reverse-workspace guard and would run under it).
- T3.7 `sandbox-actions/landlock-policy.t` uses a 0.05s cram timeout;
  flaky under load and then replayed from the cache. Raise it.
- T3.8: `oqxykkpu`, see "The stack".
- A `bin` destination with even one `..` (`(x as ../x)`, inside the
  prefix) fails as "path outside the workspace: ../x from ." with no
  location (`artifacts_db.ml`); site destinations with `..` are rejected
  by `Dst.prepend_local` (`install_entry_with_site.ml`) even when they
  stay inside the prefix.
- `Dune_project.make_exclusive_dir_packages`: the "already defined"
  error has its two format arguments swapped (predates the stack).
- Candidate issue (found by two reviewers, not run on main):
  `dune pkg validate-lockdir` and `describe pkg
  list-locked-dependencies` reject a lock where `foo` is locked only as a
  workspace package's depopt ("not among the transitive dependencies of
  any local package"): `all_non_local_dependencies_of_local_packages`
  uses concrete deps, ignoring depopts.
- `Lib.DB.with_parent` keeps `instantiate` closed over the parentless
  database, so libraries it instantiates resolve deps without the parent
  scope (the stack has main's text; only the utop dev-tool lock dir
  reaches it, untested).
- `validate-lockdir` picks the platform via
  `solver_env_from_system_and_context` while the build uses
  `Lock_dir.Sys_vars.solver_env`, so a `(solver_env (os ..))` override
  can make validation reject a lock that builds locally.
- (Low) melange tests `install-qualified.t` and
  `dune-package-source-path.t` grep `path`, which matches checkout paths
  containing "path".
- The two-compiler jsoo fix (see "jsoo").
- Not pursued (Ali, 2026-12-08): an install-dir test helper for the
  `target`->`_install` renames; it reduces churn but hides the path in the
  tests.

## Engine

### S5. Necessary engine support (retained constraints)

`.pkg` is in `internal_dirs`, and every internal dir is generated
without calling the context root's rule generator (`is_internal_dir` in
`load_rules.ml`; `build_only_sub_dirs` is gone): loading the locked
compiler must not first load workspace root rules that need that
compiler to evaluate their OCaml-syntax dune file.

The engine finds mounted sources itself (Ali's choice, 2026-11-29)
through `Build_config.Source_tree` (`find_dir : Path.Build.t`,
replacing main's `Path.Source.t` lookup, and `Dir.files`). dune_rules'
`Source_tree` keeps main's `find_dir : Path.Source.t` and calls the
build-path lookup `find_build_dir`; `main.ml` adapts it to the engine's
`find_dir`. Listing a source directory in `Build_system` is a
`Code_error`: rules only see the workspace through `_build`. An opaque package's mount is
not a source directory. Mounted files still get the engine's
source-versus-rule arbitration. Keep `directory_target_contents_opt`.
Folding source directories into build-only directories would reject
valid directory targets over mounted source directories.

Do not repeat the `print_diff.ml` E4 experiment without a new
requirement. Promotion in mounts: see "Decisions in force".

### S6. Source-copy compatibility with ocaml/dune#16747

Watchpoint (2026-12-06): #16747's head is still `083b1650` (updated
2026-11-22). When Rudi pushes a new version, fetch `rgrinberg` and
replace `oxlulwnq` with it. This is a rebase watchpoint, not a new
removal investigation.

The copy table takes any origin (`Source_file_copy of Path.t`,
`Source_tree.Dir.files`). An origin outside `_build` (workspace file or
local pin) is tracked by `Fs_memo` (`track_source_file_copy` takes any
`Path.Outside_build_dir.t`, commit `ovvvzrqo`) and copied, cached by its
stat as in #16747. An origin inside `_build` (fetched or prepared
source) is built, then hard linked into the mount with the producer's
digest; the link is up to date while it shares the origin's identity
(`Unix.stat` dev/ino, since dune's `Stat` reports inode 0 on Windows).

Rejected, do not retry: a `Load_rules` forward declaration of
`build_dep`; moving arbitration back to the rules side (the earlier
spike made subdirectory `copy_files` cyclic and lost duplicate-source
arbitration, `pin-stanza/duplicate-pins.t`).

### S7. Demand-driven loading (mechanism done; constraints)

Only demanded packages are fetched/loaded. Nothing context-wide may ask
a package's kind (native or opaque), because that needs its fetched
source:
- Env from lock metadata: PATH/OCAMLPATH etc. list every visible locked
  package's prefix without asking its kind; a native package's prefix is
  never populated.
- `Pkg_rules.find_locked ctx name` prepares and classifies one locked
  package on demand; `Pkg_rules.candidates` / `dependencies` are metadata
  only. `Dune_file.dune_files ~root` loads one tree (the context root or
  one native mount). `Scope` (`partition` memo keyed by root, `owner_db`)
  and `Artifacts_db.native_bins` ask per package.
- Whole-lock lookups remain only for binary lookup with no owning
  package, `dune exec`, the opaque scan on a library miss, and
  `@pkg-install`.

Traps: a local library id carries its local name, so look an id up by
the scope of its directory's tree root (`Scope`'s `partition`), never by
name. dune's own bootstrap rule reads mounted packages as installed
findlib packages through OCAMLPATH (`boot/dune`, nested dune), so the
generated dune-package/META of a mount must be complete. Avoid duplicate
loader/scope tables, repeated closures and memos over memos.

Gates to reconfirm at validation:
- Unrelated workspace targets from a directory with an owning package do
  not contact unused HTTP/Git sources or fail on an unused broken package
  (`unused-locked-packages.t`, `git-source.t`,
  `source-with-directory-symlink.t`).
- A named native-library or compiler-library hit does not load unrelated
  mounts. Install-directory lookups do not enumerate every mount.
- Deprecated library names, declared binary visibility, host/target
  selection and dev-tool sharing/isolation still work.
- Packages that build with `dune build -p <pkg>` under opam load here,
  subject to S14's vendored-public-library limitation.

Profile null builds on the submission revision if claiming a performance
benefit. Record package loads, cookie reads and dune's own time
separately from processes.

## Rules

### S8. Follow-ups to source preparation

No S8 work until a real case shows a problem (Ali, 2026-12-07; an
opam-repository survey of conditional patches found none).
- Current behaviour (S18.A2): a leading patch whose condition is unknown
  early (`Slang_expand`'s `Unavailable`), or that names any workspace
  package, is left to the recipe (opaque build, as on main). Recipe
  variables cover the dependency closure, as on main. Known: when
  `dep.config` overrides a direct dep's version the early check uses the
  lock file's version (mention in the PR). Pre-existing, low: errors in
  statically decidable early conditions are unlocated (`remove_locs`).
- Deferred (Ali, 2026-12-07): mounted substitution (leading
  `(substitute ..)` steps keep a package opaque). No real case: dune's own
  149-package lock has no `(substitute ..)` step (24 `(run dune subst)`
  are dev-only `run`s, not source transformations); substitution tests are
  all opaque packages. Reopen if a real native package needs it.
- OCaml-syntax dune files and mounted rule plugins still require a real
  prepared directory; preserve private writable execution and origin
  immutability.
- Whole-package re-preparation after one changed file is an accepted
  cost; note it in the PR. No rebuild-granularity comparison test exists.
- Known limitation, not pursued (Ali, 2026-11-12): OCaml-syntax dune
  files of mounted packages are re-run on every dune invocation, as
  workspace ones are on main, once per mount (twice for two native
  packages sharing a source), and for every such file of the source.
  Caching them as build rules was judged too complicated here. They run
  in the package's private copy (`_private/<ctx>/.dune-source/<name>/
  source`), never in `_fetch`; an unmodified package gets that copy only
  if it has such a file. A script that writes into its directory dirties
  that rule output, so the copy is redone on the next build. Still true:
  a `git` command in the script sees the user's repository, because
  `_build` is inside it.

### S10. One opaque-build path instead of two (post-merge)

Everything open here (compiler sharing, query migration, C27) is
post-merge work.

Dev tools build through the same recipe rule as mounted packages; the
legacy executor and package digests are gone. `Pkg` and `Resolve` remain
as a facts layer reading candidates; the queries still use them.
Accepted leftovers: dev tools read dependencies from their own prefixes,
not through the install layout; a cycle in a dev-tool lock is reported
by Memo's "- package" frames, not `DB`'s message with versions;
`pkg/mounted-source-preparation.t` lost its "Package digest index" log
line; the binaries map is built twice.

Design (Ali, 2026-11-17):
- Each dev tool is its own package set, mounted at
  `_private/default/.dev-tool/<tool>/<name>`. Its packages stay opaque
  recipes: native builds would need the private context threaded through
  source mounting, so they are a later step if wanted.
- One compiler everywhere. With a project lock dir, every tool is solved
  against the project's compiler (`bin/lock_dev_tool.ml` does this today
  only for `needs_to_build_with_same_compiler_as_project`), and the
  compiler package (`lockfile.ocaml`) with its closure resolves to the
  project's `.pkg/<name>` mounts, checked equal to the tool's lock entry.
  Nothing else is shared, with the project or between tools.
- Without a project lock dir, tools are solved against the system
  compiler (a system-compiler constraint, one platform); that package is
  cheap, so each tool's set holds its own.

Remaining work:
- [ ] Compiler sharing: widen the lock-time compiler rule above. Test
  compiler-closure sharing with a project lock, isolation of all other
  dependencies (including identical lock entries), and system-compiler
  operation without a project lock. Retain host/target coverage.
- [ ] Needs Ali: move the queries (package dep, cookie/installed-file,
  binary, env, OCAMLPATH, depexts) off `Pkg`/`Resolve` to
  per-context package facts. Judged churn without deletion: the roughly
  300-line layer would be rewritten at about the same size. If taken:
  verify/cache installed facts per context/package, not per consumer;
  replacing `Pkg`'s dependencies with installed-file facts can change
  opaque dependency coverage.
- [ ] C27, blocked by the query migration: `Expander.artifacts` and
  `Expander.depends` stay memo-wrapped while `Action_expander.expander`
  builds them lazily from a `Pkg` closure for `Pkg.resolve` and
  `all_filtered_depexts`; making them plain would build every dependency
  on resolve.
- [ ] Check whether `Pkg.t.depends` dropping workspace packages (recipe
  env, OCAMLPATH) breaks a real case.

Keep the common executor in `Pkg_rules` and `Dune_pkg.Package_universe`
(formulas, visibility, name checks, freshness). Do not grow the diff by
rewriting main's legacy source scanner merely to reuse a new helper.
Recipes still depend on the mount's files, not only its backing
directory; preserve writable-copy semantics.

### S11. One package graph per context (done; constraints)

`Pkg_rules.candidates` / `dependencies` are name-keyed lock metadata that
touch no source; `package_dependencies` and the memoised
`package_closure` are the one graph, used by visibility, `owner_db`
eligibility, `reaches_workspace` and materialisation
(`Pkg_rules.materialize`). Keep it so: no second closure, no
context-wide classification pass. Workspace packages contribute their
selected dependencies (formulas resolved by `Package_universe` against
the lock's platform); check alternatives, optional/platform dependencies
and workspace cycles before changing that. Dev tools stay isolated
except for S10's compiler-closure sharing.

### S13. Build-directory layout (deferred unless needed by S10)

Keep `_build/<ctx>/.pkg/<name>` for project mounts and
`_build/_private/default/.dev-tool/<tool>/<pkg>` for dev tools. Prepared
sources stay in `_private/<ctx>/.dune-source`.

### S14. Mounting model (decided) and the Menhir patch

Decided (Ali, 2026-11-13): one mount per locked package, masked to that
package. A source that vendors a project with its own package is
mounted like any other; nothing special is done for vendored packages,
so a vendored *public* library is masked out and not found
(`pkg/mounted-projects.t`, accepted: fixed in the package, not in dune).
Vendored code without packages (private libraries, the common case)
loads natively.

Menhir releases with vendored public libraries (`Library
"vendored_pprint" not found`) need the package fixed, not dune (Ali,
2026-11-26). The fix is in opam-overlays: ocaml-dune/opam-overlays#12
(menhir.20260209 unvendor patch, punchagan).

Considered and not pursued: sharing vendored projects between the
mounts of one source (needs a representative, a visibility exception and
a rule for patched copies); one mount per source (Menhir built once
natively, but a directory would no longer have one owning package);
vendored packages private to their mount (bookmark
`exp-vendored-native`: net zero lines, passes `pkg/` on a fixture, not
reviewed). In dune's lock only three sources are shared by several
packages (Menhir 5, js_of_ocaml 2, odoc 2). Upstream context: #4070 (why
Menhir renamed its vendored copies), #7058 (package subsetting for
vendored directories, unimplemented), #3911, #6830.

## Undecided simplifications (GPT-6.3 Astra review)

Ideas only, not assignments or decisions. Ali has not approved any of
these. The review was read-only (`c1f8f254..688d5044`); no proposed
change was tested. Existing decisions and S17 still stand. If revisited,
measure additions plus deletions against the merge base, not just lines
removed at the tip.

Rules and source discovery:

- `pkg_rules.ml`: could `Preparation` return the backing, patches,
  effective recipe and native eligibility directly? Compute the residual
  recipe once. Keep private preparation for `exec_dir` even on plain inputs.
- Share relative file/directory inventory construction, not the readers:
  staged lock files and physical sources have different filtering rules.
- Share variable lookup primitives between leading patches and recipes,
  not evaluation. Unavailable during preparation is not undefined.
- Move `Source_tree.find_build_dir` into `Pkg_rules` to remove the
  `set_mount_root` callback. Keep opaque data mounts visible to the engine
  but not to native rule lookup. Check `Per_context.valid` for context
  validation and the redundant context check in `implicit_default_alias`.
- Collect workspace projects and dune-file directories together in
  `Dune_load` rather than rescanning per context in `Dune_file.scan`.
  Keep mount scans separate and decoding lazy; preserve traversal order.
- Construct materialised dependencies once rather than rebuilding the
  package set, prefix and file inventories in `Layout.materialize`.
  Preserve export order, entryless providers and opaque `export_paths`.
- Consider `Env_path.extend_env_concat_path` in `gen_mounted_rule`.
  In `Scope.owner_db_of`, consider caching fallback candidates per owner
  and leaving opaque classification to `opaque_libs`. Filter eligibility
  and reverse dependencies before forcing providers.

Tests (see S19b/S19; keep shard placement and independent cold builds):

- Factor the five marker recipes in `mounted-eligibility.t` locally,
  without forcing either backend. Reuse `write_lockdir_consumer_rule` in
  `workspace-deps/{depopt-filter,development-back-edge,install-dependencies-filter}.t`.
- Share the authored consumer fixture between `bin-narrowing/deps-bin-pform`
  and its `-backends` test. See S19b V7 for the unconditional portable
  lockdir case; keep the macOS-only edge.

Separate scope questions:

- For #16747: could `Io.compare_files` replace `file_contents_equal`?
  Could `Load_rules` retain a backing directory and filtered filename set
  instead of building a per-file path map? Keep executable-bit checks,
  conflict diagnostics and fallback behaviour.
- For submission: consider keeping `PLAN.md` and `DESC` off the published
  branch and reviewing on top of #16747 and #17571 when available. This
  changes the comparison base, not the required behaviour.

## Diff hygiene

### S15. Remove unrelated changes from the diff

Listed items are resolved; do not repeat audits. For new suspects,
inspect `jj diff --from main --stat`: state a mount-related need or
revert.

### S16. Generalise workspace source paths in the rules

Direction (Ali): wherever the rules rely on a `Path.Source.t`, they must
work with sensible semantics for mounted sources (a build path, or a
`Path.Local.t` place in the context; see the path model under
"Decisions in force"). A mounted directory's source is its own build
directory; stripping the context to get "the source" yields a workspace
path that does not exist.

Invariants:
1. Rules never compute a source path from a build path by removing a
   prefix themselves. A build directory's place in its context is
   `Dune_project.dir_in_context dir`, its display path
   `Pkg_rules.source_location dir`, and its loaded directory
   `Pkg_rules.source_tree_dir ~dir`.
2. One directory type serves both kinds (`Source_tree.Dir.t`).
3. Looking upwards never leaves the mount.
4. `Path.Source.t` in the rules means the user's workspace: promotion,
   VCS, cram, lock directories, `bin/`.
5. No new hook in `src/source`; lookups are keyed by build directory.

Decided semantics for mounted sources (Ali, 2026-11-12):
- Listing, dune file, project, status: from the mounted tree.
- Warnings: off, as for vendored. Formatting and cram: no rules.
- Promotion: never; `(mode promote)` rules, melange's included, build
  without promoting.
- Install destination beginning with `..` (2026-12-04): accepted
  silently in mounts (warnings are off there); `source_trees` stays
  fatal; escaping the prefix is T3.8.
- Merlin and ocaml-index: generated too, with the mount as source dir;
  the mount's own `@ocaml-index` alias and merlin configs aggregate the
  mount's indexes (support deferred, see open questions).
- Locations and line directives supplied by dune use the full build
  path, `_build/<ctx>/.pkg/<n>/d/x.ml`. Compiler-emitted `File "..."`
  text keeps the compiler's short path (S16.F4, deferred).
- Package version in build-info and `%{version:..}`, VCS: parked; leave
  as today.
- odoc: a mounted package's docs build through its mount, minimal
  support only; no further odoc features or tests for mounts.

Open and parked:
- Leave `format_rules.gen_format_alias`'s workspace lookup alone while
  mounts get no formatting rules. `warning_emit`'s
  `Source_dir_or_enable of Path.Source.t option` is workspace-only:
  mounted escapes are errors.
- Deferred (Ali, 2026-11-25): `odoc_new`'s `is_vendored` query covers
  workspace projects only. Whether mounted projects take part waits for
  the odoc rewrite.
- Parked: mounted `doc-new` mld/index parity. Test/fix pair
  `vovulkvo`/`sxusotxx` (`/tmp/dune-doc-new.bKsxNX/ws`), not integrated;
  its owner validates the pair on the chosen tip first. It does not
  change vendored status.
- Named gap: the runtime libraries of mounted cinaps, mdx and melange
  (`cinaps.runtime`, `mdx.top`, `melange`) are not found from a mount;
  `pkg/mounted-{cinaps,mdx}.t` record that error, and all three tests
  record only the rule paths before it. A mounted `melange.emit` output
  repeats the mount path (`out/.pkg/foo/main.js`), as a workspace
  subdirectory does. Utop has no established mounted CLI entry point.
- Ali to review the current path-model diff against main.
- Factor the type change (`Path.Source.t` to `Path.Local.t` in
  `dune_lang`, `action_project_root`) into a patch on main (Ali: later).
  Rule-side ids (`Lib_id.src_dir`, `Dune_file.dir`) as `Path.Build.t`
  belong to that patch, not here: main has the same conversion line at
  each of the ~9 sites.
- Names that now mislead, undecided: `Source_tree.Dir.source_path`,
  `Source_tree_file.File.source_path`, `Expander.source_dir` return the
  place in the context.
- Trap, not a saving: the ppx key stores a mount's directory as a
  `Path.Source.t`, against the path-model decision.

Done when the remaining workspace lookups are intentional and every
generalised feature has mounted coverage or a named gap. Audit
`Source_tree` lookups and `drop_build_context` when moving consumers.

Leave alone (do not re-audit):
- `Path.Source.t` used as a context-relative name: `top_module`,
  `bootstrap_info`, `melange.ml`, `super_context`, `scope`, `module.ml`,
  `install_layout`, `install_rules`, `context.ml`, `pkg_rules`, and
  `extract_build_context` uses that only read the context name.
- Workspace-only by nature: `cram/`, `lock_rules`, `lock_dir`,
  `dune_load`, `pkg_rules`' lock candidates and source preparation,
  `bin/`, the upgrader, `pin.ml`, `Dune_project.gen_load`.
- Parked with versions: `link_time_code_gen`, `artifact_substitution`,
  `expander` `Git_sha`, `site_env`.
- Prefix-stripping calls found context-relative or mount-aware:
  `merlin.ml` dump-config `source_path` is `<context>/<local>`;
  `source_deps`, `action_unexpanded`, `simple_rules` copy_files,
  `rule_plugin_runner`, `file_binding_expand` and `melange_rules` branch
  on the mount first; `foreign_rules` only tells external directories
  apart; `env_stanza_db`, `library.ml`, `alias_rec`, `dune_load`,
  `dir_status`, `cram_rules` and `install_rules` symlinks only read the
  context name.

### S17. Kept on purpose (do not re-audit)

Read and found necessary, or measured and not worth it. Re-open only
with new evidence. Remaining minimisation needs a named decision or a
fresh audit against the accepted contracts; old estimates are not
permission to remove required plumbing.

Source, found necessary: `build_env_of_deps` is main's text (sharing it
is +11); jsoo `Config.compiler`'s "different backend" error (a dynamic
dep on the shared runtime path reaches it); `lib_entries_of_package`'s
empty-set match (removing it re-indents 28 lines); the two prepared-dir
computations (a shared helper is +6); `Lib.is_local` via
`Obj_dir.to_local` (main's text calls opaque installs under
`_build/default/.pkg` local, 17 `pkg/` tests fail); `owner_db
~include_owner:false` (with the package included, a hidden library
lookup re-enters its own database forever,
`pkg/findlib-meta-optional-directory.t` hangs); the S5 build-only root;
`warning_emit`'s context bag (net -32); `merlin`/`ocaml_index`
`~owner`; `Backing`'s path-derived equality, `File.parent_exn`/
`relative`, `Include_stanza` mount-root checks; `Dune_load`'s reserved
`.pkg` check; the project facts' masks (`Pkg_rules.stanza_mask`,
`visible_project`); `Dune_project` `display_root`/`name_hum`;
`Source_file_dir.rules`; `lib.ml`'s `src_dir` comparison and
`package_scope` (opaque packages can still carry one findlib name twice,
`pkg/package-library-closure.t`); `Findlib.create_for_package` and
`Findlib.lookup_and_load.resolve_package` (a package-specific DB may have
an explicit owner with `lock_dir_active = false`);
`resolve_command_line_program`; `Install.Entry.Expanded.make`;
`Paths.of_root`; `Layout.materialize`; `layout_env`;
`compiler_packages`; `Copy_source`; the recipe executor seam (S10); the
`dune_pkg` bundle and the `Path.Local` type change (parked); the
logical/backing pair in `Source_tree_file`; `bin/alias.ml` and
`bin/target.ml`; `Dependency.export_paths`; native branches in
`build_env_of_deps` and `Pkg`'s dependencies (a dev tool can share a
natively built dependency); the `install_paths` override; the
per-package `package_entries` memo;
`Package_universe.immediate_dependencies`; `Normal.combine_exn` map
unions; `simple_rules` `only_sources` branch; the one-line build-path
adaptations in `cram_rules`, `bootstrap_info`, `revdep_rules`,
`ocaml_index`, odoc; `directory_target_contents_opt`; the
`install-file-run` v2 filter (until the cookie fix reaches the base);
the `analyze_binary` helper in `artifacts.ml` (undoing it duplicates 14
lines or changes local-before-native precedence);
`Source.Dune_file.logical_path` in `dune_rules/dune_file.ml` (the
basename can be `dune-file`).

Library and binary resolution: `Scope.DB.for_package`,
`Expander.for_package`, `by_package`, `create_db_from_stanzas`,
`Found_or_redirect`'s owner, `Scope.public_libs`, `scope_host` and the
ppx `opaque_packages` map carry opaque/provider/private-scope duties
under the accepted visibility policy; native-public symmetry does not
remove them. Per-package scopes cost about 60 lines in the feature rules
(`Merlin.make ~scope ~expander`, `library_rules ~expander`,
`for_package` in `exe_rules`, `lib_rules`, `melange_rules`); they exist
because a stanza's scope can differ from its directory's. Scanning an
opaque package builds it: do not extend the native public-library rule
into unrestricted opaque forcing. The by-name closure check was dropped
(Ali, 2026-11-26).

Compile commands (main's rule): the database is the workspace only
(mounted stubs are not included). Ali: not addressed in the prototype.
The database's promotion is not a no-promotion violation; it is the
editor's global database.

Closed, do not revert or retry:
- `ml_sources.ml` threads `~source_dir` for message text; reverting
  would print `.pkg/n/d` (S16 chose the full build path).
- The dune-project existence check stays guarded inside its body.
- Restoring the dead `Lock_dir.transitive_dependency_closure` and
  `Packages.choose_pkg_for_platform` at main's positions.
- Sharing the `gen_load` reader for subdirectory `dune-project`/`*.opam`
  is not behaviour-preserving (a broken symlink makes it raise
  `Option.value_exn`).
- `Rules.create ?sources` adds an optional argument (AGENTS.md).
- Moving relocate helpers back into `Resolve`; the dead `Dependencies`
  branch of `Paths.make` (grows the diff); inlining `execute` (executor
  seam); `install_rules.ml` `~dir` of the dune-package/META/odoc-config
  rules (needs a test run to judge); the `Path.Local` call-site churn
  (needed).
- Restoring base's leading `let* () = Memo.return ()` in
  `Source_deps.files_with_filter` makes `watching/batch-mode.t` and
  `watch-mode.t` rerun a failing action (counter 2, not 1). Why is not
  investigated.

Boundaries the simplifications must retain:
- `Source_tree_file.Backing/File/Dir`: logical identity, physical reads
  and confinement are distinct concerns. Narrow construction, not the
  model.
- `Source_tree` versus `Source_file_dir`: authored-tree interpretation
  and source-copy rules/engine arbitration have different jobs.
- `Dune_load` (workspace load, main's module) below `Pkg_rules`:
  context-independent workspace discovery avoids package-loading cycles.
- `Candidate`, `Preparation`, `locked` (`find_locked`): metadata,
  required preparation and source-dependent classification are distinct
  stages. Share indexes rather than collapse them into an eager record.
- Project facts and `Scope`'s per-root partition: ownership/masks and
  distinct project versus tree roots matter; roots are lazy loading
  units.
- `Pkg_rules.materialize`/`Layout` and `Install_layout`: dependency
  materialisation and installation rules remain distinct
  responsibilities even when they share an entry calculation.
- `Pkg_rules.Dependency/Paths/Pkg`: installed facts, path handling and
  dev-tool compatibility are not automatically redundant; see S10.
- `Dune_pkg.Package_universe`: formula resolution and
  installation-universe isolation are not ordinary visibility closure.
- `Scope`/`Artifacts`: preserve opaque forcing eligibility,
  provider/private scopes, compiler precedence, reverse-workspace guards,
  duplicate diagnostics and current error semantics.
- Preserve engine source inventories, build-only roots, directory-target
  arbitration and whole-tree private preparation.
- Environment/PATH, mask and documentation policy choices are not
  mechanical simplifications.

### S18. Abstraction audit follow-ups

- [ ] S18.A9 (investigation, not an approved removal): opaque packages
  get an empty set of dune files (`Dune_file.dune_files_of_package`,
  `Scope`'s `of_dir`), requiring empty handling in loading and scope
  lookup. Consider an explicit "no parsed dune files" instead. Do not
  remove the physical mount or its source-copy rules. Check
  `pkg/mounted-eligibility.t`, `pkg/mounted-opam-sources.t`,
  `pkg/extra-source-overlap-with-source.t` and reserved-`.pkg` controls.
- Partial functions to check when moving callers:
  `Build_system.directory_target_contents_opt` raises a code error when
  its directory is not under a directory target (callers in
  `pkg_rules.ml`, `source_tree_file.ml`). Check the `(pkg enabled)` /
  opam-context boundary when moving calls to `Lock_dir.lock_dir_active`;
  do not make invalid-context errors eager.

# Tests

Paths are under `test/blackbox-tests/test-cases` unless they start with
`test/`. Keep one logical change per checkbox, name surviving coverage
for any deletion and ask Ali before promoting. Deleting a case must not
delete the only assertion of a behaviour; the remaining expected output
of a file must not change. Tests first, in their own commits; a test
that exposes a bug records the current output and a plan item, it does
not fix the bug.

Abbreviations under `pkg/`: DP `mounted-dune-package.t`, RP
`mounted-rule-parity.t`, PR `mounted-projects.t`, SP
`mounted-source-preparation.t`, PM `mounted-promotion.t`, OS
`mounted-opam-sources.t`.

### `pkg/` tests that record wrong behaviour (each has a note in the test)

- Deferred (see "Pending decisions"): demanded source/load errors lose
  "required by" in `unused-locked-packages.t` and
  `unavailable-package-source.t`.
- `sites-plugin.t`: not to be fixed (Ali, 2026-11-26). dune-site does
  not work with package management at the moment.
- `mounted-projects.t`: the vendored public library case (S14, accepted).

### S19b. Test-diff audit 2026-12-06: needs Ali

- Coverage trades: `mounted-promotion.t` 120-135;
  `mounted-compile-commands.t` 69-107 (now covers main's rule; keep or
  move to foreign-stubs/); `mounted-opam-sources.t` 26-57 (only
  transitive-tool-on-PATH test); third `leaf` variant in
  `compile-against-workspace-lib.t` 69-78; fold
  `compiler-runtime-dependency.t` into `relocatable-compiler-sandbox.t`;
  target-only case in `stanzas/rule-plugins/mounted-source-preparation.t`
  94-109; opaque-recipe marker checks repeated in five bin-narrowing
  files.
- Cannot-fail invariant guards: `patch.t` 56-58, `substitute.t` 22-24
  (translate to `$pkg_root`), `mounted-rocqproject.t:28` (should check
  `.pkg`; rocq not installed here).
- Output-changing shrink ideas (each names its surviving assertion):
  `mounted-projects.t` cut the undeclared-provider and vendored
  diagnostics to their `Error:` line (-8) and drop the workspace control
  before the disabled-vendored check (-3);
  `bin-narrowing/transitive-deps.t` compare opaque against native (-5);
  `package-deps-run-binary.t` `sort -u` the four identical "from
  provider" lines per cell (-8..-12).
- [ ] V7 (-11) `pkg/portable-lockdirs/
  portable-lockdirs-dedup-manifest-errors.t`: the unconditional
  `mkpkg foo` case used to test error deduplication; it now succeeds
  and asserts what `workspace-deps/solver-workspace-dep.t` and
  `pin-stanza/cycle.t` assert. Keep the macos-only case (the only
  solver-level platform-conditional workspace dependency).

### S19. Deduplicate the added tests (unclaimed)

- [ ] D12.b audit source/test pairs before removing unrelated changes:
  `library-enabled_if-with-package.t` and
  `package-materialization/single-package.t`. Package-specific indexing
  still has install/scope consumers; keep its coverage while those
  remain. Remove a source/test pair together or identify equivalent
  surviving coverage. A fixture merger must preserve independent cold
  metadata requests in the first and cold package materialisation in the
  second; do not warm one entrypoint with the other.
- [ ] D13 after fixture behaviour stabilises: split the remaining DP
  cases by fixture, including moving the scoped JS compiler-selection
  case to `jsoo/` (keep its workspace and mounted controls in standard
  `runtest`). Split RP into directory rules, warning policy and install
  parity without changing output. RP's middle cases run in `_build/host`
  only because an earlier case replaced the contexts.
- Not yet triaged against the 2026-12-06 trims (re-read the files; old
  line numbers are gone): "no context named default" asserted three
  times and negative binary lookup four times;
  `pkg/relocatable-compiler-sandbox.t` copies vendored flags into the
  test; "no writeback" checked in a `(source (copy ..))` origin where a
  promotion would never land (PM, RP, DP: use an empty `dune promotion
  list` and one `test ! -e .pkg`); tripwires that are never demanded
  (DP `src/unrelated`, PR `(libraries missing)`, OS `unused`); possible
  overlap of RP with main's `vendor/warnings.t`, `vendor/alerts.t`,
  `stanzas/copy_files/test6.t`,
  `dune-project-meta/duplicate-dependencies.t`, of DP with
  `opam-directory/generate-opam-file.t`, `doc-dependencies.t`,
  `pkg/package-library-closure.t`, and of PM with
  `promote/promotion-list.t` (retain workspace parity controls that
  establish the mounted policy).

Kept on purpose, do not redo or remove:
- RP's promoted-directory-target and `--promote-install-files` cases
  assert more than writeback; their writeback checks are on the
  workspace (`test ! -e .pkg`).
- PM's `test ! -e .pkg` lines: they follow `--auto-promote`, patch-back
  or `dune promote <file>`, which can write without registering, so an
  empty `dune promotion list` does not cover them.
- `@pkg-install` META in DP and PR: not duplicates (version vs
  `requires`).
- RP warning policy, `no_keep_locs`, duplicate-dependency: the workspace
  and vendored runs are the control; without them a silent mounted build
  shows nothing.
- RP relative globs are not `install-glob-relative.t` (that test is
  about the `..` destination error).
- DP's opam/odoc case compares against the workspace output with `cmp`;
  the control stays (Ali, 2026-11-26).
- SP's `cat _source/...` checks: a patch applied through a hard-linked
  or symlinked copy could modify the origin, so they can fail.
- DP's `(alias runtest) (enabled_if %{bin-available:..})` rule: its
  `enabled_if` is evaluated at rule generation and is the trigger the
  case is about.
- Implementation details kept as their case's subject: cookie checks of
  what a lookup builds, `_build/_fetch` in `unused-locked-packages.t`
  and `mounted-local-backing.t`, the host-context `.ppx` counts in RP.
- T24: the jsoo compiler-selection checks (see "jsoo").

Backend-fixture boundaries: use explicit stable matrices, not blanket
native/opaque parity. Keep requester roles, cold/warm controls and
backend-specific assertions. No helper options or generic runner.
- Retain the external-prefix/OCAMLPATH controls in
  `pkg-pform/installed.t` and `installed-missing-file.t`; managed
  providers do not cover that lookup. Directory pforms differ by backend
  (directory entries versus installed leaves); do not impose parity when
  sharing producer fixtures.
- Deferred: CLI companion PATH (`exec-dependency-binaries.t`,
  `bin-narrowing/dune-exec.t`) needs the environment/discovery contract.
  E2E explicit/autolock tests need a repository fixture selector: their
  Dune tarballs are already native; source(copy) would bypass solving
  and fetching. Remove neither E2E scenario.

# Supporting notes

## Possible future optimisations (null build)

Deferred by Ali; not planned work. Fresh per-fix results (2026-12-08,
25 null runs, low load; null `dune build` of ocaml-cohttp and of the
dune-repository bench):
- B (`lttwmrmu`, +7/-2, `ocaml_runtime_env.ml`: `toolchain` and
  `melange` read `Env_node.base_env`, not
  `Super_context.context_env_by_dir`): -0.21s cohttp, -0.29s bench. A
  main PR candidate.
- F (`qokwnylp`: each recipe-built package's install cookie loaded once,
  not per consumer; `pkg/install-cookie-load-dedup.t` states the
  intent): -0.17s / -0.20s.
- E (`ptzpyptk`): within noise; drop.
- Combined `ymmnmxzt`: -0.41s / -0.57s.
Remaining gap vs main on cohttp about 2.1s (3.35s vs 0.86s): about 51k
rules loaded vs about 1.9k; 7 OCaml-syntax dune files rerun per
invocation.

Trap for anyone profiling: do not start dune under `perf record --
dune ..`. perf changes the environment, one package rebuilds and
30,000 files are hashed. Attach to the running process
and check the trace shows 0 actions and 0 file digests.

Measured earlier (2026-11-26), little or no gain: C
(`context_env_by_dir` as a lazy field of `Env_node`; does not add to B);
D (`extend_env_concat_path_vars` linear); H (`get_installed_binaries`
expander only for `bin` installs; about 0.1s); GC `space_overhead`
(0.1-0.25s, memory not measured). Not measured:
`Dep.Facts.digest` nested path hashing; failing `opendir` calls under
`_build/.actions`; `Install_layout.deps` per-layout dependency sets;
`Pkg_rules.listing` building a full file list to test emptiness.

Ruled out, with evidence:
- The compiler dependency: at most 0.05s on the null build.
- Changing the binary-lookup rule for unowned directories: about 80 of
  310 native lookups per build come from them, and with all of them
  disabled 93 of 116 mounts still load through library resolution and
  install entries.
- Mount loading as a whole: about 0.55s, nothing read twice.
- `Env.update`/`Env.add`: a plain map, no cached array.

What remains is engine work per rule (66,995 rule digests and lookups,
496,457 file-dependency memo calls) and diffuse allocation. Main does
the same per rule; the graph is simply larger.

# Validation and submission

- [ ] Record the exact final code revision and main base, commands run,
  focused/full checks, exclusions and platform gaps. Historical passes
  do not certify a later tip.
- [ ] With Ali's approval, serialize one final
  `./dune.exe build @check @fmt @runtest` on that code revision.
  Documentation-only plan edits need `@check @fmt`, not the full suite.
- [ ] Confirm S7's gates, S10's dev-tool isolation and host/target
  regressions. Retain the upstream #17089
  host-context export checks when adapting `pkg/exported-env.t`.
- [ ] Validate local package backings on macOS/FSEvents and Windows:
  relative workspace URLs, absolute external sources, configured build
  directories and file-link vs directory-link behaviour.
- [ ] Re-lock and build fresh clones with the final binary (S14). Record
  source and lock revisions, any overlays, edits or fixups, and cache
  use. Report the exact target and whether benchmarks were built or run.

`bin-pform/windows-install-names.t` and `wasmoo/build-info.t` are outside
the default alias here; earlier checks found the same failures on main.
Reconfirm and report exclusions for the submitted revision, not as
passing coverage.

Report source size against main separately from tests and this plan: it
is the stack's measure (Direction), after the gates above pass. Follow
the PR template; the submission should not contain `PLAN.md` or `DESC`.

End-to-end (2026-12-08): ocaml-cohttp with the menhir overlay builds and
tests the same as main (only upstream Curl deprecation alerts).

Known limitations, for the PR description:
- Native package build output reaches the console (e.g. menhir,
  ca-certs-nss); main keeps it in the recipe sandbox.
- Vendored public libraries need the package fixed (S14, menhir
  overlay).
- `@ocaml-index` is not supported in mounts.
- The early patch-condition check ignores `.config` version overrides
  (S8).
- Whole-package re-preparation after one changed file (S8).
- Fresh-process `.js/<cfg>@<digest>` targets fail ("jsoo").
- The lock's `ocaml` field never names `ocaml-compiler` (see native
  eligibility under "Decisions in force").
- Null build slower than main (cohttp 3.35s vs 0.86s).

Other notes for the PR:
- Empty-provider PPX driver hashes change (one key encoding).
- Main only rejects a package directory outside the workspace
  (`zqqqsqwt`).
