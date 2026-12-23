Build failures in a tool group that inherits a context.

  $ mkrepo
  $ mkpkg bar <<EOF
  > build: [ "sh" "-c" "echo bar broke; exit 1" ]
  > EOF
  $ mkpkg buildfail <<EOF
  > build: [ "sh" "-c" "echo something went wrong; exit 1" ]
  > EOF
  $ mkpkg depfail <<EOF
  > depends: [ "bar" ]
  > EOF

  $ cat > dune-project <<EOF
  > (lang dune 3.20)
  > (package
  >  (name x)
  >  (allow_empty)
  >  (depends bar))
  > EOF
  $ cat > dune-workspace <<EOF
  > (lang dune 3.25)
  > (using unreleased 0.1)
  > (pkg enabled)
  > (repository
  >  (name mock)
  >  (url "file://$(pwd)/mock-opam-repository"))
  > (lock_dir
  >  (repositories mock))
  > (tool_group
  >  (tools buildfail)
  >  (inherit (context default)))
  > (tool_group
  >  (tools depfail)
  >  (inherit (context default)))
  > EOF
  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - bar.0.0.1

  $ dune tools install buildfail
  Solution for _build/.dev-tools.locks/buildfail:
  - buildfail.0.0.1
  something went wrong
  File "_build/.dev-tools.locks/buildfail/buildfail.pkg", line 4, characters 6-8:
  4 |  (run sh -c "echo something went wrong; exit 1"))
            ^^
  Error: Logs for package buildfail
  
  [1]

  $ dune tools install depfail
  Solution for _build/.dev-tools.locks/depfail:
  - bar.0.0.1
  - depfail.0.0.1
  bar broke
  File "dune.lock/bar.0.0.1.pkg", line 4, characters 30-32:
  4 |  (all_platforms ((action (run sh -c "echo bar broke; exit 1")))))
                                    ^^
  Error: Logs for package bar
  
  [1]


When the tool itself fails to build, the error points at the group's lock
directory:

  $ dune build _build/_private/default/.dev-tool/buildfail/buildfail/target
  something went wrong
  File "_build/.dev-tools.locks/buildfail/buildfail.pkg", line 4, characters 6-8:
  4 |  (run sh -c "echo something went wrong; exit 1"))
            ^^
  Error: Logs for package buildfail
  
  [1]

When a package of the project that the tool needs fails to build, the error
points at the project's lock directory:

  $ dune build _build/_private/default/.dev-tool/depfail/depfail/target
  bar broke
  File "dune.lock/bar.0.0.1.pkg", line 4, characters 30-32:
  4 |  (all_platforms ((action (run sh -c "echo bar broke; exit 1")))))
                                    ^^
  Error: Logs for package bar
  
  [1]
