Record signing after artifact substitution, using the real signer for linked
images. For the script and object fixtures, only record calls so the result is
independent of how the host signer handles them.

  $ export REAL_CODESIGN=$(command -v codesign)
  $ cat > codesign <<'EOF'
  > #!/bin/sh
  > printf '%s\n' "${4##*/}" >> "$0.log"
  > case "${4##*/}" in
  >   .#object.o.dune-temp|.#script.dune-temp) exit 0 ;;
  > esac
  > exec "$REAL_CODESIGN" "$@"
  > EOF
  $ chmod +x codesign
  $ export PATH="$PWD:$PATH"

Build native code and bytecode with an embedded runtime.
Both contain a substitution, and are both promoted and installed.

  $ make_dune_project_with_package 3.6 signing
  $ cat > main.ml <<'EOF'
  > let placeholder = "%%DUNE_PLACEHOLDER:40:repeat:1:5:hello%%"
  > let () = print_endline (String.trim placeholder)
  > EOF
  $ cat > script <<'EOF'
  > #!/bin/sh
  > # %%DUNE_PLACEHOLDER:40:repeat:1:5:hello%%
  > echo script
  > EOF
  $ cat > object.c <<'EOF'
  > const char placeholder[] =
  >   "%%DUNE_PLACEHOLDER:40:repeat:1:5:hello%%";
  > EOF
  $ cc -c object.c -o object.o
  $ cat > dune <<'EOF'
  > (executable
  >  (name main)
  >  (modes byte_complete native)
  >  (promote (until-clean)))
  > (install
  >  (section bin)
  >  (files
  >   (main.exe as native)
  >   (main.bc.exe as custom)
  >   object.o
  >   script))
  > EOF
  $ dune build @install
  $ ./main.exe
  =5:hello
  $ ./main.bc.exe
  =5:hello
  $ dune install --prefix _install
  $ _install/bin/native
  =5:hello
  $ _install/bin/custom
  =5:hello
  $ _install/bin/script
  script

CR: Dune also attempts to sign the script and relocatable object after
substitution, although neither is a linked image.

  $ sed -n '/\.dune-temp$/p' codesign.log | sort -u
  .#custom.dune-temp
  .#main.bc.exe.dune-temp
  .#main.exe.dune-temp
  .#native.dune-temp
  .#object.o.dune-temp
  .#script.dune-temp

Signing failures for linked images must still fail installation.

  $ cat > codesign <<'EOF'
  > #!/bin/sh
  > test "${4##*/}" = .#native.dune-temp || exit 0
  > echo 'signature rejected' >&2
  > exit 17
  > EOF
  $ dune install --prefix _failed 2>error
  [1]
  $ grep 'signature rejected' error | sort -u
  signature rejected
