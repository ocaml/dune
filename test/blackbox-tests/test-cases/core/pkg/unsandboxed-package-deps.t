Package dependencies should not be linked into a package build's sandbox,
nor into the sandbox of a workspace rule that depends on a lock-dir package.
They remain accessible through environment variables and action paths, and
changes to dependency packages still invalidate dependent builds.

  $ make_lockdir

  $ make_lockpkg leaf <<'EOF'
  > (version 0.0.1)
  > (install
  >  (progn
  >   (system "\| cat > leaf-tool <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo leaf-v1
  >           "\| EOI
  >   )
  >   (run chmod +x leaf-tool)
  >   (run cp leaf-tool %{pkg-self:bin}/leaf-tool)
  >   (system "echo leaf-data-v1 > %{pkg-self:share}/data")))
  > EOF

  $ make_lockpkg mid <<'EOF'
  > (version 0.0.1)
  > (depends leaf)
  > (install
  >  (progn
  >   (system "\| cat > mid-tool <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo "mid:$(leaf-tool)"
  >           "\| EOI
  >   )
  >   (run chmod +x mid-tool)
  >   (run cp mid-tool %{pkg-self:bin}/mid-tool)))
  > EOF

  $ mkdir consumer-src
  $ echo 'hello' > consumer-src/own.txt

  $ make_lockpkg consumer <<EOF
  > (version 0.0.1)
  > (depends mid)
  > (source (copy $PWD/consumer-src))
  > (build
  >  (progn
  >   (system "\| echo "own:\$(cat own.txt)"
  >           "\| echo "sandbox-pkg-dirs:\$(ls ../.. | sort | tr '\n' ' ')"
  >           "\| echo "via-path:\$(mid-tool)"
  >   )
  >   (run mid-tool)
  >   (run cat %{pkg:leaf:share}/data)))
  > EOF

Neither leaf nor mid should be linked into consumer's sandbox; only consumer
itself exists under .pkg in the sandbox.

  $ build_pkg consumer
  own:hello
  sandbox-pkg-dirs:consumer 
  via-path:mid:leaf-v1
  mid:leaf-v1
  leaf-data-v1

Modifying the transitive dependency leaf must invalidate and rebuild consumer.

  $ make_lockpkg leaf <<'EOF'
  > (version 0.0.1)
  > (install
  >  (progn
  >   (system "\| cat > leaf-tool <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo leaf-v2
  >           "\| EOI
  >   )
  >   (run chmod +x leaf-tool)
  >   (run cp leaf-tool %{pkg-self:bin}/leaf-tool)
  >   (system "echo leaf-data-v2 > %{pkg-self:share}/data")))
  > EOF

  $ build_pkg consumer
  own:hello
  sandbox-pkg-dirs:consumer 
  via-path:mid:leaf-v2
  mid:leaf-v2
  leaf-data-v2

Workspace rules with (deps (package ...)) on a lock-dir package also do not
link the package target directory into their sandbox, while still accessing it
via PATH and rebuilding when it changes.

  $ make_dune_project 3.26
  $ cat > dune <<'EOF'
  > (rule
  >  (target out)
  >  (deps (sandbox always) (package mid) (package leaf))
  >  (action
  >   (with-stdout-to %{target}
  >    (system "\| test ! -e ../_private/default/.pkg/mid && echo mid-not-in-sandbox
  >            "\| test ! -e ../_private/default/.pkg/leaf && echo leaf-not-in-sandbox
  >            "\| mid-tool
  >    ))))
  > EOF

  $ dune build --sandbox copy out
  $ cat _build/default/out
  mid-not-in-sandbox
  leaf-not-in-sandbox
  mid:leaf-v2

  $ make_lockpkg leaf <<'EOF'
  > (version 0.0.1)
  > (install
  >  (progn
  >   (system "\| cat > leaf-tool <<'EOI'
  >           "\| #!/bin/sh
  >           "\| echo leaf-v3
  >           "\| EOI
  >   )
  >   (run chmod +x leaf-tool)
  >   (run cp leaf-tool %{pkg-self:bin}/leaf-tool)
  >   (system "echo leaf-data-v3 > %{pkg-self:share}/data")))
  > EOF

  $ dune build --sandbox copy out
  $ cat _build/default/out
  mid-not-in-sandbox
  leaf-not-in-sandbox
  mid:leaf-v3
