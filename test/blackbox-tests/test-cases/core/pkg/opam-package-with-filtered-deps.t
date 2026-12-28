Demonstrate the translation of filtered dependencies

  $ mkrepo

  $ mkpkg pkg-post <<EOF
  > EOF
  $ mkpkg pkg-dev <<EOF
  > EOF
  $ mkpkg pkg-build <<EOF
  > EOF
  $ mkpkg pkg-dev <<EOF
  > EOF
  $ mkpkg pkg-test <<EOF
  > EOF

  $ mkpkg bar <<EOF
  > depends: [
  >   "pkg-post" {post}
  >   "pkg-dev" {dev}
  >   "pkg-test" {test}
  >   "pkg-doc" {doc}
  >   "pkg-build" {build}
  > ]
  > EOF

  $ solve bar 2>/dev/null
  Solution for dune.lock:
  - bar.0.0.1
  - pkg-build.0.0.1

  $ cat ${default_lock_dir}/bar.0.0.1.pkg
  (version 0.0.1)
  
  (depends
   (all_platforms (pkg-build)))

Version constraints that partially evaluate to Empty (both conjunctions of
undefined bounds and disjunctions with an undefined branch) preserve the
dependency and remain satisfied during lockfile generation:

  $ mkpkg undef-foo 1.0 <<EOF
  > EOF
  $ mkpkg undef-bar 3.0 <<EOF
  > EOF
  $ mkpkg undef-and-only <<EOF
  > depends: [
  >   "undef-foo" { >= undef1 & < undef2 }
  > ]
  > EOF
  $ mkpkg undef-or <<EOF
  > depends: [
  >   "undef-bar" { >= undef | < "2.0" }
  > ]
  > EOF

  $ solve undef-and-only
  Solution for dune.lock:
  - undef-and-only.0.0.1

  $ cat ${default_lock_dir}/undef-and-only.0.0.1.pkg
  (version 0.0.1)

  $ solve undef-or 2>&1 | grep -E 'Solution|- undef|Internal error|Dependencies of package|Unsatisfied_version_constraint'
  Internal error! Please report to https://github.com/ocaml/dune/issues,
    ("Dependencies of package can't be satisfied from packages in solution",
         [ Unsatisfied_version_constraint
  [1]
