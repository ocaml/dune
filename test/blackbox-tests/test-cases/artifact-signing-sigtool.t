Installing an object in bin makes it executable. If it contains an artifact
substitution, Dune attempts to sign it even though it is not a linked image.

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

CR: Installation should succeed without signing the object. Instead, sigtool
fails while trying to allocate space for a signature.

  $ dune install --prefix _install 2>error
  [1]
  $ grep -o 'larger updated load commands do not fit' error
  larger updated load commands do not fit
