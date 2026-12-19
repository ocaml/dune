Demonstrate inconsistent relative vs. absolute self-package path expansion in
pkg_rules.

Relative paths are already relocatable on their own, but callers and opam
packages often depend on absolute paths (for example across working-directory
changes, in generated config files, or in exported environment variables).
Currently (run ...), (system ...), (withenv ...), and OPAM_SWITCH_PREFIX
produce relocated absolute paths, while the remaining actions below produce
relative paths instead:
1. (withenv ...) expands self-package variables to relocated absolute paths.
2. (write-file ...) expands self-package variables to relative paths.
3. (substitute ...) expands %{prefix}% / %{lib}% to relative paths whose
depth depends on the input file's subdirectory.
4. (exported_env ...) expands self-package variables relative to source_dir,
so consumers receive ../target/... pointing at their own target directory
instead of the dependency's.

  $ make_lockdir

1. (withenv ...) expands self-package variables to relocated absolute paths, so
they remain valid after changing directory:

  $ make_lockpkg withenv-pkg <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (run mkdir -p %{prefix} sub)
  >   (withenv
  >    ((= MY_PREFIX %{prefix})
  >     (= MY_LIB %{lib}))
  >    (system "\| echo "PWD=$PWD"
  >            "\| echo "MY_PREFIX=$MY_PREFIX"
  >            "\| echo "MY_LIB=$MY_LIB"
  >            "\| (cd sub && if [ -d "$MY_PREFIX" ]; then echo "from-sub=ok"; else echo "from-sub=missing"; fi)
  >    ))))
  > EOF

  $ build_pkg withenv-pkg 2>&1 | censor
  PWD=$PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/withenv-pkg/source
  MY_PREFIX=$PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/withenv-pkg/target
  MY_LIB=$PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/withenv-pkg/target/lib
  from-sub=ok

2. (write-file ...) expands self-package variables to relative paths instead of
absolute paths (compare with (system ...)):

  $ make_lockpkg write-file-pkg <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (write-file config.txt "prefix=%{prefix}\nlib=%{lib}\n")
  >   (system "\| echo "system-prefix=%{prefix}"
  >           "\| cat config.txt
  >   )))
  > EOF

  $ build_pkg write-file-pkg 2>&1 | censor
  system-prefix=$PWD/_build/.sandbox/$DIGEST/_private/default/.pkg/write-file-pkg/target
  prefix=../target
  lib=../target/lib

3. (substitute ...) expands self-package variables to relative paths depending
on the input file's subdirectory depth:

  $ mkdir -p subst-src/sub
  $ cat > subst-src/sub/config.in <<'EOF'
  > prefix=%{prefix}%
  > lib=%{lib}%
  > EOF

  $ make_lockpkg subst-pkg <<EOF
  > (version 0.0.1)
  > (source (copy $PWD/subst-src))
  > (build
  >  (progn
  >   (substitute sub/config.in sub/config)
  >   (system "cat sub/config")))
  > EOF

  $ build_pkg subst-pkg 2>&1 | censor
  prefix=../../target
  lib=../../target/lib

4. (exported_env ...) expands self-package paths relative to source_dir, so a
consumer receives ../target/share instead of the dependency's target/share:

  $ make_lockpkg dep <<'EOF'
  > (version 0.0.1)
  > (build
  >  (progn
  >   (run mkdir -p %{share}/dep)
  >   (write-file %{share}/dep/data.txt "from-dep\n")))
  > (exported_env
  >  (= DEP_PREFIX %{prefix})
  >  (= DEP_SHARE %{share}))
  > EOF

  $ make_lockpkg consumer <<'EOF'
  > (version 0.0.1)
  > (depends dep)
  > (build
  >  (system "\| echo "DEP_PREFIX=$DEP_PREFIX"
  >          "\| echo "DEP_SHARE=$DEP_SHARE"
  >          "\| if [ -f "$DEP_SHARE/dep/data.txt" ]; then echo "found=yes"; else echo "found=no"; fi
  >  ))
  > EOF

  $ build_pkg consumer 2>&1 | censor
  DEP_PREFIX=../target
  DEP_SHARE=../target/share
  found=no
