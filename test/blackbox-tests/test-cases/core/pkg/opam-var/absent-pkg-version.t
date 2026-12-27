Test the "version" variable for packages not in the solution. In opam, absent
packages have version="" in a string interpolation context and undefined in
filter context (which evaluates to false).

  $ mkrepo

Test the variable in string interpolation context (command argument) and filter
context:

  $ mkpkg "test-version-var" <<'EOF'
  > build: [
  >   [ "echo" absent:version ]
  >   [ "echo" "this is a long line to force breaking %{absent:version}%" ]
  >   [ "echo" "%{absent:version?yes:no}%" ]
  >   [ "echo" "old version" ] {absent:version < "1.0"}
  >   [ "echo" "new version" ] {absent:version >= "1.0"}
  >   [ "echo" "has version" ] {absent:version}
  >   [ "echo" "no version" ] {!absent:version}
  >   [ "echo" "negated comparison" ] {!(absent:version = "1.0")}
  >   [ "echo" "negated true and undef" ] {!(true & absent:version)}
  >   [ "echo" "negated false and undef" ] {!(false & absent:version)}
  >   [ "echo" "true or undef" ] {true | absent:version}
  > ]
  > EOF

  $ solve test-version-var
  Solution for dune.lock:
  - test-version-var.0.0.1

The variable resolves to empty string in string interpolation and false in
filter context at solve time. Commands with always-false conditions are removed,
and commands with always-true conditions have their filters removed:

  $ cat dune.lock/test-version-var.0.0.1.pkg
  (version 0.0.1)
  
  (build
   (all_platforms
    ((action
      (progn
       (run echo "")
       (run echo "this is a long line to force breaking ")
       (run echo no)
       (run echo "no version")
       (run echo "negated comparison")
       (run echo "negated true and undef")
       (run echo "negated false and undef")
       (run echo "true or undef"))))))

Test combining absent:version (undefined) with build-time package variables
(dep:installed = true, self installed = false). In opam, true absorbs in `|`
and false absorbs in `&`, while undefined otherwise propagates through `!` to
false, so only `dep:installed | absent:version` and `!(installed &
absent:version)` should run:

  $ mkpkg "dep" <<'EOF'
  > EOF

  $ mkpkg "test-dynamic-and-absent" <<'EOF'
  > depends: ["dep"]
  > build: [
  >   [ "echo" "dep:installed | absent:version" ] {dep:installed | absent:version}
  >   [ "echo" "!(dep:installed | absent:version)" ] {!(dep:installed | absent:version)}
  >   [ "echo" "dep:installed & absent:version" ] {dep:installed & absent:version}
  >   [ "echo" "!(dep:installed & absent:version)" ] {!(dep:installed & absent:version)}
  >   [ "echo" "installed | absent:version" ] {installed | absent:version}
  >   [ "echo" "!(installed | absent:version)" ] {!(installed | absent:version)}
  >   [ "echo" "installed & absent:version" ] {installed & absent:version}
  >   [ "echo" "!(installed & absent:version)" ] {!(installed & absent:version)}
  >   [ "echo" "!((installed | absent:version) & installed)" ] {!((installed | absent:version) & installed)}
  >   [ "echo" "!((installed | absent:version) & dep:installed)" ] {!((installed | absent:version) & dep:installed)}
  >   [ "echo" "args:" "a" {dep:installed | absent:version} "b" {!(dep:installed & absent:version)} "c" {!(installed & absent:version)} ]
  > ]
  > EOF

  $ solve test-dynamic-and-absent
  Solution for dune.lock:
  - dep.0.0.1
  - test-dynamic-and-absent.0.0.1

  $ cat dune.lock/test-dynamic-and-absent.0.0.1.pkg
  (version 0.0.1)
  
  (build
   (all_platforms
    ((action
      (progn
       (when %{pkg:dep:installed} (run echo "dep:installed | absent:version"))
       (when
        (not %{pkg:dep:installed})
        (run echo "!(dep:installed | absent:version)"))
       (run echo "!(dep:installed & absent:version)")
       (when %{pkg-self:installed} (run echo "installed | absent:version"))
       (when
        (not %{pkg-self:installed})
        (run echo "!(installed | absent:version)"))
       (run echo "!(installed & absent:version)")
       (when
        (not %{pkg-self:installed})
        (run echo "!((installed | absent:version) & installed)"))
       (when
        (not
         (and_absorb_undefined_var %{pkg-self:installed} %{pkg:dep:installed}))
        (run echo "!((installed | absent:version) & dep:installed)"))
       (run
        echo
        args:
        (when (catch_undefined_var %{pkg:dep:installed} false) a)
        b
        c))))))
  
  (depends
   (all_platforms (dep)))

  $ build_pkg test-dynamic-and-absent
  dep:installed | absent:version
  !(dep:installed & absent:version)
  !(installed | absent:version)
  !(installed & absent:version)
  !((installed | absent:version) & installed)
  !((installed | absent:version) & dep:installed)
  args: a b c
