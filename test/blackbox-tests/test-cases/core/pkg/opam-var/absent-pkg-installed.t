Test the "installed" variable for packages not in the solution. In opam,
absent packages have installed=false. We test different syntactic contexts:
bare ident, string interpolation, and filter context.

  $ mkrepo

  $ mkpkg "test-installed-var" <<'EOF'
  > build: [
  >   [ "echo" absent:installed ]
  >   [ "echo" "%{absent:installed}%" ]
  >   [ "echo" "%{absent:installed?yes:no}%" ]
  >   [ "echo" "installed" ] {absent:installed}
  >   [ "echo" "not installed" ] {!absent:installed}
  > ]
  > EOF

  $ solve test-installed-var
  Solution for dune.lock:
  - test-installed-var.0.0.1

The installed variable resolves to "false" at solve time (matching opam
semantics). In filter context, commands with always-false conditions are
removed, and commands with always-true conditions have their filters removed:

  $ cat dune.lock/test-installed-var.0.0.1.pkg
  (version 0.0.1)
  
  (build
   (all_platforms
    ((action
      (progn
       (run echo false)
       (run echo false)
       (run echo no)
       (run echo "not installed"))))))

The "enable" variable is desugared to "installed?enable:disable". Since
"installed" is known to be false for absent packages, the conditional is
evaluated at solve time:

  $ mkpkg "test-enable-var" <<'EOF'
  > build: [
  >   [ "echo" absent:enable ]
  >   [ "echo" "%{absent:enable}%" ]
  >   [ "echo" "%{absent:enable?yes:no}%" ]
  > ]
  > EOF

  $ solve test-enable-var
  Solution for dune.lock:
  - test-enable-var.0.0.1

The first two cases resolve to "disable" because "enable" is desugared to
"installed?enable:disable", and installed=false for absent packages.

The third case "%{absent:enable?yes:no}%" is different: in opam, "enable" is a
pseudo-variable that only gets desugared when used without a "string converter"
(opam's term for the "?if_true:if_false" ternary suffix).
With a converter present, "enable" is treated as a literal variable name, but
no package actually defines an "enable" variable - it only exists as syntactic
sugar. Therefore "enable" is undefined, and undefined variables in ternary
context evaluate to the fallback ("no"). We could simplify this to "no" at
solve time, but it is tricky and this pattern does not appear in practice:

  $ cat dune.lock/test-enable-var.0.0.1.pkg
  (version 0.0.1)
  
  (build
   (all_platforms
    ((action
      (progn
       (run echo disable)
       (run echo disable)
       (run echo (if (catch_undefined_var %{pkg:absent:enable} false) yes no)))))))

Building test-enable-var currently fails instead of printing "no" for the
third command, because Dune evaluates %{pkg:absent:enable} to the non-boolean
string "disable" instead of treating "enable" as an undefined variable:

  $ build_pkg test-enable-var
  File "dune.lock/test-enable-var.0.0.1.pkg", line 9, characters 19-67:
  9 |      (run echo (if (catch_undefined_var %{pkg:absent:enable} false) yes no)))))))
                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: This expression is used as a condition and so must evaluate to either
  "true" or "false", however it evaluated to "disable".
  [1]

The same divergence applies to self and installed dependency packages with a
string converter (%{_:enable?yes:no}% and %{dep:enable?yes:no}%), which in
opam evaluate to "no" because "enable" is undefined when a converter is
present:

  $ mkpkg "dep" <<'EOF'
  > EOF
  $ mkpkg "test-enable-converter-self" <<'EOF'
  > build: [
  >   [ "echo" "%{_:enable?yes:no}%" ]
  > ]
  > EOF
  $ solve test-enable-converter-self
  Solution for dune.lock:
  - test-enable-converter-self.0.0.1
  $ build_pkg test-enable-converter-self
  File "dune.lock/test-enable-converter-self.0.0.1.pkg", line 6, characters 18-64:
  6 |     (run echo (if (catch_undefined_var %{pkg-self:enable} false) yes no))))))
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: This expression is used as a condition and so must evaluate to either
  "true" or "false", however it evaluated to "disable".
  [1]

  $ mkpkg "test-enable-converter-dep" <<'EOF'
  > depends: [ "dep" ]
  > build: [
  >   [ "echo" "%{dep:enable?yes:no}%" ]
  > ]
  > EOF
  $ solve test-enable-converter-dep
  Solution for dune.lock:
  - dep.0.0.1
  - test-enable-converter-dep.0.0.1
  $ build_pkg test-enable-converter-dep
  File "dune.lock/test-enable-converter-dep.0.0.1.pkg", line 6, characters 18-63:
  6 |     (run echo (if (catch_undefined_var %{pkg:dep:enable} false) yes no))))))
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: This expression is used as a condition and so must evaluate to either
  "true" or "false", however it evaluated to "enable".
  [1]

In substs files, OpamFilter.resolve_ident_raw parses the returned "enable" /
"disable" string as non-boolean and falls back to the else branch ("no"),
matching opam:

  $ mkpkg "test-enable-converter-subst" <<'EOF'
  > depends: [ "dep" ]
  > substs: [ "out.txt" ]
  > build: [
  >   [ "cat" "out.txt" ]
  > ]
  > EOF
  $ solve test-enable-converter-subst
  Solution for dune.lock:
  - dep.0.0.1
  - test-enable-converter-subst.0.0.1
  $ append_to_lockpkg test-enable-converter-subst.0.0.1 <<EOF
  > (source (copy $PWD/subst-src))
  > EOF
  $ mkdir subst-src
  $ cat > subst-src/out.txt.in <<'EOF'
  > self=%{_:enable?yes:no}% dep=%{dep:enable?yes:no}% absent=%{absent:enable?yes:no}%
  > EOF
  $ build_pkg test-enable-converter-subst
  self=no dep=no absent=no

