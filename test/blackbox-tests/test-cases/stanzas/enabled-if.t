The enabled_if stanza is available from Dune language 3.26.

  $ echo '(lang dune 3.25)' > dune-project
  $ echo '(enabled_if false (rule (write-file result skipped)))' > dune
  $ dune build
  File "dune", line 1, characters 0-53:
  1 | (enabled_if false (rule (write-file result skipped)))
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: 'enabled_if' is only available since version 3.26 of the dune
  language. Please update your dune-project file to have (lang dune 3.26).
  [1]

Enabled groups contribute all their stanzas in the current context, and may
contain nested groups. A disabled body is not decoded or expanded.

  $ cat > dune-project <<'EOF'
  > (lang dune 3.26)
  > (using plugin 0.1)
  > EOF
  $ cat > dune-workspace <<'EOF'
  > (lang dune 3.26)
  > (context (default (name debug) (profile dev)))
  > (context (default (name optimized) (profile release)))
  > EOF
  $ cat > dune <<'EOF'
  > (enabled_if true
  >  (enabled_if (= %{profile} dev)
  >   (rule (write-file result debug))
  >   (rule (copy result extra)))
  >  (enabled_if (= %{profile} release)
  >   (rule (write-file result release))
  >   (enabled_if (= %{context_name} optimized)
  >    (rule (copy result extra)))))
  > (enabled_if false
  >  (plugin.not_defined)
  >  (dynamic_include missing.inc)
  >  (not_a_stanza))
  > EOF
  $ dune build _build/debug/extra _build/optimized/extra
  $ cat _build/debug/extra; echo
  debug
  $ cat _build/optimized/extra; echo
  release

A guarded static stanza, such as a library, is visible to the rest of the
build, not just to rule generation in its directory.

  $ cat > dune <<'EOF'
  > (enabled_if (= %{profile} release)
  >  (library (name selected) (modules selected)))
  > (executable (name main) (modules main) (libraries selected))
  > EOF
  $ echo 'let message = "selected"' > selected.ml
  $ echo 'let () = print_endline Selected.message' > main.ml
  $ dune build _build/optimized/main.exe
  $ ./_build/optimized/main.exe
  selected

The condition also applies when loading generated stanzas. A dynamic include
can both be guarded and produce guarded rules.

  $ mkdir generated inputs
  $ cat > generated/dune <<'EOF'
  > (enabled_if (= %{profile} release)
  >  (dynamic_include ../inputs/rules.inc))
  > EOF
  $ cat > inputs/rules.inc <<'EOF'
  > (enabled_if (= %{context_name} optimized)
  >  (rule (write-file result generated)))
  > (enabled_if false (dynamic_include missing.inc))
  > EOF
  $ dune build _build/optimized/generated/result
  $ cat _build/optimized/generated/result; echo
  generated

Source-tree stanzas cannot be included conditionally.

  $ echo '(enabled_if true (dirs :standard))' > dune
  $ dune build
  File "dune", line 1, characters 17-33:
  1 | (enabled_if true (dirs :standard))
                       ^^^^^^^^^^^^^^^^
  Error: The "dirs" stanza must be visible when Dune scans the source tree.
  [1]

A static include in an enabled body is rejected before reading the file.

  $ echo '(enabled_if true (include missing.inc))' > dune
  $ dune build
  File "dune", line 1, characters 17-38:
  1 | (enabled_if true (include missing.inc))
                       ^^^^^^^^^^^^^^^^^^^^^
  Error: The "include" stanza cannot be used inside an enabled_if stanza.
  [1]

Guards can use the compiler configuration. An unreachable branch does not
look up libraries while the static stanzas are being loaded.

  $ cat > dune <<'EOF'
  > (enabled_if (or (= %{ocaml_version} %{ocaml-config:version})
  >                 %{lib-available:selected})
  >  (library (name selected) (modules selected)))
  > EOF

A dynamic include can query a library from the static stanzas.

  $ cat > inputs/rules.inc <<'EOF'
  > (enabled_if %{lib-available:selected} (rule (write-file result found)))
  > EOF
  $ dune build _build/optimized/generated/result
  $ cat _build/optimized/generated/result; echo
  found

Using the same lookup to decide whether the library exists is a cycle.

  $ echo '(enabled_if %{lib-available:selected} (library (name selected)))' > dune
  $ dune build
  Error: Dependency cycle between:
     %{lib-available:selected} at dune:1
  [1]

An unguarded stanza emits its parse warning once, even in a build that uses
both contexts.

  $ cat >> dune-project <<'EOF'
  > (using melange 1.0)
  > EOF
  $ cat > dune <<'EOF'
  > (env (_ (melange.compile_flags -w +41)))
  > (rule (write-file result ok))
  > EOF
  $ dune build _build/debug/result _build/optimized/result > warnings 2>&1
  $ grep -c '^Warning:.*melange\.compile_flags' warnings
  1

The same stanza under enabled_if also emits the warning once. Both contexts
share the decoded body.

  $ cat > dune <<'EOF'
  > (enabled_if true (env (_ (melange.compile_flags -w +41))))
  > (rule (write-file result ok))
  > EOF
  $ dune build _build/debug/result _build/optimized/result > warnings 2>&1
  $ grep -c '^Warning:.*melange\.compile_flags' warnings
  1

A release-only body should stay silent in a dev-only workspace and warn once
in release, whether or not the workspace also has a dev context.

  $ cat > dune <<'EOF'
  > (enabled_if (= %{profile} release)
  >  (env (_ (melange.compile_flags -w +41))))
  > (rule (write-file result ok))
  > EOF
  $ mv dune-workspace dune-workspace.both
  $ dune build --profile dev result
  $ dune build --profile release result > warnings 2>&1
  $ grep -c '^Warning:.*melange\.compile_flags' warnings
  1
  $ mv dune-workspace.both dune-workspace
  $ dune build _build/debug/result _build/optimized/result > warnings 2>&1
  $ grep -c '^Warning:.*melange\.compile_flags' warnings
  1
