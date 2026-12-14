Installing an object in bin makes it executable. Artifact substitution should
not trigger signing because the object is not a linked image.

  $ make_dune_project_with_package 3.6 signing
  $ cat > object.c <<'EOF'
  > const char placeholder[] =
  >   "%%DUNE_PLACEHOLDER:40:repeat:1:5:hello%%";
  > EOF
  $ cc -c object.c -o object.o
  $ cat > dune <<'EOF'
  > (install
  >  (section bin)
  >  (files object.o))
  > EOF
  $ dune build @install

Sigtool itself reports that this object does not require a signature.

  $ sigtool -f object.o check-requires-signature
  [1]

Use sigtool's codesign frontend, installed alongside sigtool. Apple's codesign
accepts this object, so selecting codesign from PATH could hide the failure.

  $ export PATH="$(dirname "$(command -v sigtool)"):$PATH"

Installation succeeds without signing the object.

  $ dune install --prefix _install 2>error
  $ test ! -s error
  $ grep -q '=5:hello' _install/bin/object.o
