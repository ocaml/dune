Reproduce #18732 without relying on the installed ocamlobjinfo having any
particular DLL dependencies. Give it a native launcher that imports a private
DLL at startup. Only PATH points to the directory containing the DLL.

  $ make_dune_project 3.21
  $ echo '(executable (name main))' > dune
  $ echo 'let () = ()' > main.ml
  $ mkdir tools deps
  $ cat > dep.c <<'EOF'
  > __declspec(dllexport) int probe(void) { return 0; }
  > EOF
  $ real=$(cygpath -m "$(command -v ocamlobjinfo)")
  $ cat > launcher.c <<EOF
  > #include <process.h>
  > __declspec(dllimport) int probe(void);
  > int main(int argc, char **argv) {
  >   if (probe()) return 1;
  >   return _spawnv(_P_WAIT, "$real", (const char *const *)argv);
  > }
  > EOF
  $ cc=$(ocamlc -config-var c_compiler | tr -d '\r')
  $ if [ "$(ocamlc -config-var ccomp_type | tr -d '\r')" = msvc ]; then
  >   "$cc" -nologo -LD dep.c -Feobjinfo_probe.dll > /dev/null &&
  >   "$cc" -nologo launcher.c objinfo_probe.lib -Fetools/ocamlobjinfo.exe > /dev/null
  > else
  >   "$cc" -shared dep.c -o objinfo_probe.dll -Wl,--out-implib,libprobe.a &&
  >   "$cc" launcher.c libprobe.a -o tools/ocamlobjinfo.exe
  > fi
  $ mv objinfo_probe.dll deps/
  $ export PATH="$PWD/deps:$PATH"
  $ launcher=$(cygpath -m "$PWD/tools/ocamlobjinfo.exe")
  $ echo "ocamlobjinfo = \"$launcher\"" > findlib.conf
  $ export OCAMLFIND_CONF="$(cygpath -m "$PWD/findlib.conf")"

The launcher can load the DLL and run the real tool in the calling environment:

  $ ocamlc -c main.ml
  $ tools/ocamlobjinfo.exe main.cmo > info
  $ grep -o 'Unit name: Main' info
  Unit name: Main

The anonymous action currently loses PATH. Windows fails to start the same
launcher with STATUS_DLL_NOT_FOUND (0xc0000135):

  $ dune build --always-show-command-line @unused-libs > log 2>&1
  [1]
  $ grep -o 'ocamlobjinfo\.exe' log
  ocamlobjinfo.exe
  $ grep -o 'Command exited with code 0xc0000135\.' log
  Command exited with code 0xc0000135.
