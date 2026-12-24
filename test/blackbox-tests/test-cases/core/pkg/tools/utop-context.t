The utop dev tool can only be used in the context its tool group inherits,
the default context here. `dune utop --context foo` rejects it when foo uses
package management, and uses the utop of foo otherwise.

  $ mkrepo

A fake utop package, whose toplevel says it is the utop dev tool. It provides
the [Clflags] the generated toplevel uses:

  $ mkpkg utop <<'EOF'
  > build: [
  >   ["sh" "-c" "echo 'let include_dirs : string list ref = ref []' > clflags.ml"]
  >   ["sh" "-c" "echo 'let main () = print_endline \"utop dev tool\"' > uTop_main.ml"]
  >   ["ocamlc" "-a" "-o" "utop.cma" "clflags.ml" "uTop_main.ml"]
  >   ["sh" "-c" "echo 'archive(byte) = \"utop.cma\"' > META"]
  > ]
  > install: [
  >   ["mkdir" "-p" "%{lib}%/utop"]
  >   ["cp" "META" "utop.cma" "clflags.cmi" "uTop_main.cmi" "%{lib}%/utop"]
  > ]
  > EOF

  $ cat > dune-workspace <<EOF
  > (lang dune 3.26)
  > (lock_dir
  >  (repositories mock))
  > (lock_dir
  >  (path "_build/.dev-tools.locks/utop")
  >  (repositories mock))
  > (lock_dir
  >  (path foo.lock)
  >  (repositories mock))
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (context default)
  > (context (default (name foo) (lock_dir foo.lock)))
  > EOF
  $ cat > dune-project <<EOF
  > (lang dune 3.26)
  > EOF
  $ mkdir lib
  $ cat > lib/dune <<EOF
  > (library (name lib))
  > EOF
  $ touch lib/lib.ml

The default context uses package management, foo does not.

  $ dune pkg lock dune.lock > /dev/null 2>&1
  $ dune utop --context foo lib
  File "_build/foo/lib", line 1, characters 0-0:
  Error: Library "utop" not found.
  -> required by _build/foo/lib/.utop/.utop.eobjs/byte/dune__exe__Utop.cmo
  -> required by _build/foo/lib/.utop/utop.bc
  [1]

foo uses package management, the default context does not.

  $ rm -r dune.lock _build
  $ dune pkg lock foo.lock > /dev/null 2>&1
  $ dune utop --context foo lib
  Error: The utop dev tool cannot be used in context "foo".
  Its tool group "utop" inherits another context, and a dev tool can only be
  used in the context its tool group inherits.
  [1]

foo does not use package management, but the utop lock directory exists. The
default context uses it, foo does not:

  $ rm -r foo.lock
  $ dune pkg lock dune.lock > /dev/null 2>&1
  $ test -d _build/.dev-tools.locks && echo exists || echo absent
  absent
  $ dune utop --context foo lib
  File "_build/foo/lib", line 1, characters 0-0:
  Error: Library "utop" not found.
  -> required by _build/foo/lib/.utop/.utop.eobjs/byte/dune__exe__Utop.cmo
  -> required by _build/foo/lib/.utop/utop.bc
  [1]
  $ dune utop lib
  Solution for _build/.dev-tools.locks/utop:
  - utop.0.0.1
  utop dev tool
  $ dune utop --context foo lib
  File "_build/foo/lib", line 1, characters 0-0:
  Error: Library "utop" not found.
  -> required by _build/foo/lib/.utop/.utop.eobjs/byte/dune__exe__Utop.cmo
  -> required by _build/foo/lib/.utop/utop.bc
  [1]
