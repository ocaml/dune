A binary registered via [(env (_ (binaries ...)))] becomes a [Resolved] entry
in [local_bins] (Artifacts.add_binaries) with NO owning package. So,
env-registered binaries are exempt from narrowing entirely.

  $ make_lockdir

A workspace executable exposed under a different name via [(env (binaries ...))]:

  $ cat >mytool.ml <<'EOF'
  > let () = print_endline "from env binary"
  > EOF
  $ cat >dune <<'EOF'
  > (executable (name mytool))
  > (env (_ (binaries (mytool.exe as mybin))))
  > (rule
  >  (with-stdout-to mybin-avail (echo %{bin-available:mybin})))
  > (rule
  >  (enabled_if %{bin-available:mybin})
  >  (action (with-stdout-to mybin-out (run %{bin:mybin}))))
  > EOF

  $ make_dune_project 3.26
  $ cat >> dune-project << 'EOF'
  > (package (name mypkg) (allow_empty) (dir .))
  > EOF

[mybin] resolves despite no declared deps, because env-registered binaries are
not narrowed:

  $ dune build @all
  $ cat _build/default/mybin-avail
  true
  $ cat _build/default/mybin-out
  from env binary

An env binary colliding with a lock-directory binary
-----------------------------------------------------

Env binaries take precedence over package binaries during artifact resolution,
and they keep that precedence on the action's [PATH]. Create a locked package
that installs another [mybin]:

  $ make_lockpkg provider <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (system "\| cat > mybin <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo from lockdir
  >           "\| EOI
  >   )
  >   (system "chmod +x mybin")
  >   (system "echo 'bin: [ \"mybin\" ]' > provider.install")
  >  ))
  > EOF

  $ make_dune_project 3.26
  $ cat >>dune-project <<'EOF'
  > (package (name mypkg) (allow_empty) (dir .) (depends provider))
  > EOF
  $ cat >>dune <<'EOF'
  > (rule
  >  (deps %{bin:mybin})
  >  (action (with-stdout-to mybin-from-path (system mybin))))
  > (rule
  >  (deps (package provider))
  >  (action (with-stdout-to mybin-from-pkg-dep (system mybin))))
  > (rule
  >  (deps (package provider) %{bin:mybin})
  >  (action (with-stdout-to mybin-from-both (system mybin))))
  > EOF

The pform still selects the env binding:

  $ dune clean
  $ dune build mybin-out mybin-from-path mybin-from-pkg-dep mybin-from-both
  $ cat _build/default/mybin-out
  from env binary

A bare-name lookup preserves it too. Here [(deps %{bin:mybin})] selects the env
binding, which is already on [PATH], so no lockdir binary is staged:

  $ cat _build/default/mybin-from-path
  from env binary

[(deps (package provider))] alone does not stage the undeclared env binding in
the sandbox, so [mybin] resolves to the lockdir binary:

  $ cat _build/default/mybin-from-pkg-dep
  from lockdir

When a rule depends on both [(package provider)] and [%{bin:mybin}], both
directories are on [PATH] with the env binding staged in the sandbox, and the
env binding takes precedence:

  $ cat _build/default/mybin-from-both
  from env binary

Removing only the env binding leaves the lock directory's [mybin] as the sole
candidate, so every lookup now finds it, and [(deps %{bin:mybin})] stages it.
Without this, the assertions above would also hold if [provider]'s [mybin] were
never visible in the first place:

  $ cat >dune <<'EOF'
  > (executable (name mytool))
  > (rule
  >  (with-stdout-to mybin-avail (echo %{bin-available:mybin})))
  > (rule
  >  (enabled_if %{bin-available:mybin})
  >  (action (with-stdout-to mybin-out (run %{bin:mybin}))))
  > (rule
  >  (deps %{bin:mybin})
  >  (action (with-stdout-to mybin-from-path (system mybin))))
  > (rule
  >  (deps (package provider))
  >  (action (with-stdout-to mybin-from-pkg-dep (system mybin))))
  > (rule
  >  (deps (package provider) %{bin:mybin})
  >  (action (with-stdout-to mybin-from-both (system mybin))))
  > EOF

  $ dune clean
  $ dune build mybin-avail mybin-out mybin-from-path mybin-from-pkg-dep mybin-from-both
  $ cat _build/default/mybin-avail
  true
  $ cat _build/default/mybin-out
  from lockdir
  $ cat _build/default/mybin-from-path
  from lockdir
  $ cat _build/default/mybin-from-pkg-dep
  from lockdir
  $ cat _build/default/mybin-from-both
  from lockdir
