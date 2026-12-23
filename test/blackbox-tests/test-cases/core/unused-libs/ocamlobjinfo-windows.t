Test the fix of #18732 without relying on the installed ocamlobjinfo having any
particular DLL dependencies. Give it a native launcher that imports a private
DLL at startup. Only PATH points to the directory containing the DLL. The
launcher records that it started by creating the file "launched".

  $ make_dune_project 3.21
  $ echo '(executable (name main))' > dune
  $ echo 'let () = ()' > main.ml
  $ mkdir tools deps
  $ cat > dep.c <<'EOF'
  > __declspec(dllexport) int probe(void) { return 0; }
  > EOF
  $ real=$(cygpath -m "$(command -v ocamlobjinfo)")
  $ launched=$(cygpath -m "$PWD/launched")
  $ cat > launcher.c <<EOF
  > #include <process.h>
  > #include <stdio.h>
  > __declspec(dllimport) int probe(void);
  > int main(int argc, char **argv) {
  >   FILE *launched = fopen("$launched", "w");
  >   if (!launched || fclose(launched) || probe()) return 1;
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
  $ rm launched

Dune runs it with the PATH of the context, so the DLL is found and the launcher
starts:

  $ dune build @unused-libs
  $ ls launched
  launched
