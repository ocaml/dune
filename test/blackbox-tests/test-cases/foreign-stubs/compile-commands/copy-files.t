Compilation database discovery must not load directory contents while
registering root rules. Doing so creates a cycle when copy_files needs those
root rules to discover its inputs (issue #16516).

With discovery off by default, the copy does not introduce a cycle.

  $ make_dune_project 3.26
  $ echo hello > file.txt
  $ mkdir foo
  $ echo '(copy_files ../file.txt)' > foo/dune
  $ dune build foo/file.txt @check
  $ cat _build/default/foo/file.txt
  hello
  $ test ! -f compile_commands.json

Even when enabled, a workspace without stanzas has no database target.

  $ mkdir empty
  $ cp dune-project empty/
  $ echo '(generate_compile_commands true)' >> empty/dune-project
  $ (cd empty && dune build compile_commands.json)
  Error: Don't know how to build compile_commands.json
  [1]

Opting in still triggers the cycle even though there is no foreign code.

  $ echo '(generate_compile_commands true)' >> dune-project
  $ dune build foo/file.txt
  Error: Dependency cycle between:
     Computing directory contents of _build/default/foo
  -> { dir = In_build_dir "default"
     ; predicate = Element (Glob "file.txt")
     ; only_generated_files = false
     }
  -> Computing directory contents of _build/default/foo
  [1]
  $ test ! -f compile_commands.json

Selecting only source files also works. No compilation database should be
produced without foreign stanzas.

  $ echo '(copy_files (only_sources true) (files ../file.txt))' > foo/dune
  $ dune build foo/file.txt @check
  $ cat _build/default/foo/file.txt
  hello
  $ test ! -f compile_commands.json

Generated inputs must also work, without relying on the only_sources
workaround or prebuilding the input.

  $ cat > dune <<EOF
  > (rule (action (write-file generated.txt generated)))
  > EOF
  $ echo '(copy_files ../generated.txt)' > foo/dune
  $ dune build foo/generated.txt @check
  Error: Dependency cycle between:
     Computing directory contents of _build/default/foo
  -> { dir = In_build_dir "default"
     ; predicate = Element (Glob "generated.txt")
     ; only_generated_files = false
     }
  -> Computing directory contents of _build/default/foo
  [1]
  $ cat _build/default/foo/generated.txt
  cat: _build/default/foo/generated.txt: No such file or directory
  [1]
  $ test ! -f compile_commands.json

A foreign library with copied sources also cycles. Skipping non-foreign
stanzas during database discovery is not sufficient to fix this case.

  $ echo 'int stub(void) { return 0; }' > stub.c
  $ cat > foo/dune <<EOF
  > (copy_files ../*.c)
  > (foreign_library (archive_name stubs) (language c))
  > EOF
  $ dune build foo/stub.c
  Error: Dependency cycle between:
     Computing directory contents of _build/default/foo
  -> { dir = In_build_dir "default"
     ; predicate = Element (Glob "*.c")
     ; only_generated_files = false
     }
  -> Computing directory contents of _build/default/foo
  [1]
  $ dune build compile_commands.json && jq '[.[].file]' compile_commands.json
  Error: Dependency cycle between:
     Computing directory contents of _build/default/foo
  -> { dir = In_build_dir "default"
     ; predicate = Element (Glob "*.c")
     ; only_generated_files = false
     }
  -> Computing directory contents of _build/default/foo
  [1]

The database can also be built through @check with only_sources.

  $ cat > foo/dune <<EOF
  > (copy_files (only_sources true) (files ../*.c))
  > (foreign_library (archive_name stubs) (language c))
  > EOF
  $ dune build @check
  $ jq '[.[].file]' compile_commands.json
  [
    "stub.c"
  ]

Generated root sources must also appear in the database. Restricting database
source discovery to the source tree would incorrectly omit generated.c.

  $ cat > dune <<EOF
  > (rule
  >  (action (write-file generated.c "int generated(void) { return 1; }")))
  > EOF
  $ cat > foo/dune <<EOF
  > (copy_files ../*.c)
  > (foreign_library (archive_name stubs) (language c))
  > EOF
  $ test ! -f _build/default/generated.c
  $ dune build compile_commands.json
  Error: Dependency cycle between:
     Computing directory contents of _build/default/foo
  -> { dir = In_build_dir "default"
     ; predicate = Element (Glob "*.c")
     ; only_generated_files = false
     }
  -> Computing directory contents of _build/default/foo
  [1]
  $ jq '[.[].file] | sort' compile_commands.json
  [
    "stub.c"
  ]
  $ test ! -f _build/default/generated.c
  $ dune build foo/generated.c @check
  Error: Dependency cycle between:
     Computing directory contents of _build/default/foo
  -> { dir = In_build_dir "default"
     ; predicate = Element (Glob "*.c")
     ; only_generated_files = false
     }
  -> Computing directory contents of _build/default/foo
  [1]
  $ cat _build/default/foo/generated.c
  cat: _build/default/foo/generated.c: No such file or directory
  [1]

Adding a source must invalidate the deferred discovery as well.

  $ echo 'int another(void) { return 2; }' > another.c
  $ dune build compile_commands.json && \
  >   jq '[.[].file] | sort' compile_commands.json
  Error: Dependency cycle between:
     Computing directory contents of _build/default/foo
  -> { dir = In_build_dir "default"
     ; predicate = Element (Glob "*.c")
     ; only_generated_files = false
     }
  -> Computing directory contents of _build/default/foo
  [1]

Even with only_sources, evaluating a foreign stanza's enabled_if during root
rule registration can create a cycle when it queries root build files.

  $ cat > foo/dune <<'EOF'
  > (copy_files (only_sources true) (files ../stub.c))
  > (foreign_library
  >  (archive_name stubs)
  >  (language c)
  >  (enabled_if %{file-available:../stub.c}))
  > EOF
  $ dune build compile_commands.json && jq '[.[].file]' compile_commands.json
  Error: Dependency cycle between:
     %{file-available:../stub.c} at foo/dune:5
  [1]

Unrelated generated files must not be inspected while collecting the database.
Here a report rule depends on the database and produces a directory target.
Enumerating that target for an unrelated copy_files stanza creates a cycle.

  $ cat >> dune <<EOF
  > (rule
  >  (target (dir reports))
  >  (deps compile_commands.json)
  >  (action (system "mkdir reports && echo report > reports/result.txt")))
  > EOF
  $ mkdir unrelated
  $ echo '(copy_files ../reports/*.txt)' > unrelated/dune
  $ dune build compile_commands.json
  Error: Dependency cycle between:
     Computing directory contents of _build/default/unrelated
  -> { dir = In_build_dir "default/reports"
     ; predicate = Element (Glob "*.txt")
     ; only_generated_files = false
     }
  -> Computing directory contents of _build/default/unrelated
  [1]
  $ test ! -d _build/default/reports

The report and its copy should still build when explicitly requested.

  $ dune build unrelated/result.txt && cat _build/default/unrelated/result.txt
  Error: Dependency cycle between:
     %{file-available:../stub.c} at foo/dune:5
  -> required by { dir = In_build_dir "default/reports"
     ; predicate = Element (Glob "*.txt")
     ; only_generated_files = false
     }
  -> required by Computing directory contents of _build/default/unrelated
  [1]

A workspace containing only disabled foreign stanzas currently has no
compilation database target.

  $ mkdir disabled && cd disabled
  $ make_dune_project 3.26
  $ echo '(generate_compile_commands true)' >> dune-project
  $ cat > dune <<EOF
  > (foreign_library
  >  (archive_name disabled)
  >  (language c)
  >  (names missing)
  >  (enabled_if false))
  > EOF
  $ dune build @check
  $ dune build compile_commands.json
  Error: Don't know how to build compile_commands.json
  [1]
  $ jq '.' compile_commands.json
  jq: error: Could not open file compile_commands.json: No such file or directory
  [2]
