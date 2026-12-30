Resolve files in a directory installed under a different name by a locked
package using %{pkg:...}.

  $ make_dir_with_dune _provider <<'EOF'
  > (rule
  >  (target (dir generated))
  >  (action
  >   (progn
  >    (system "mkdir -p %{target}/sub")
  >    (system "echo top > %{target}/a.txt")
  >    (system "echo nested > %{target}/sub/b.txt"))))
  > (install (section share) (dirs (generated as payload)))
  > EOF
  $ (cd _provider && make_dune_project_with_package 3.24 foo)
  $ make_named_package_project consumer 3.26 foo
  $ make_lockdir
  $ make_dune_source_lockpkg native foo "$PWD/_provider"

For a native package, the directory pform names the generated directory.
Appending paths to it gives access to both files.

  $ cat > dune <<'EOF'
  > (rule
  >  (target directory-files)
  >  (deps (package foo))
  >  (action
  >   (with-stdout-to %{target}
  >    (progn
  >     (cat %{pkg:foo:share:payload}/a.txt)
  >     (cat %{pkg:foo:share:payload}/sub/b.txt)))))
  > EOF
  $ dune build directory-files
  $ cat _build/default/directory-files
  top
  nested

An opaque installation records individual files, not the directory itself,
so appending a path to the directory pform fails.

  $ make_dune_source_lockpkg opaque foo "$PWD/_provider"
  $ dune build directory-files
  File "dune", line 7, characters 9-33:
  7 |     (cat %{pkg:foo:share:payload}/a.txt)
               ^^^^^^^^^^^^^^^^^^^^^^^^
  Error: File payload not found in section share of package foo
  File "dune", line 8, characters 9-33:
  8 |     (cat %{pkg:foo:share:payload}/sub/b.txt)))))
               ^^^^^^^^^^^^^^^^^^^^^^^^
  Error: File payload not found in section share of package foo
  [1]

Naming the installed files directly works, including for nested files.

  $ dune_cmd subst 'payload}/a\.txt' 'payload/a.txt}' dune
  $ dune_cmd subst 'payload}/sub/b\.txt' 'payload/sub/b.txt}' dune
  $ dune build directory-files
  $ cat _build/default/directory-files
  top
  nested
