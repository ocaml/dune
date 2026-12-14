A local package dependency alternative may select a different package on each
platform. Preserve every package selected by the per-platform solves when
constructing the portable lock directory.

  $ mkrepo
  $ write_linux_macos_workspace

  $ mkpkg linux-impl <<'EOF'
  > available: os = "linux"
  > EOF
  $ mkpkg macos-impl <<'EOF'
  > available: os = "macos"
  > EOF
  $ mkpkg arm-only

The local package accepts either implementation. Package availability forces
Linux and macOS to select different branches of the disjunction. It also
depends on arm-only on arm64, a set of platforms overlapping both of the
others.

  $ cat >dune-project <<'EOF'
  > (lang dune 3.18)
  > EOF
  $ cat >x.opam <<'EOF'
  > opam-version: "2.0"
  > depends: [
  >   "linux-impl" | "macos-impl"
  >   "arm-only" {arch = "arm64"}
  > ]
  > EOF

  $ dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  (none)
  
  Additionally, some packages will only be built on specific platforms.
  
  arch = arm64; os = linux
  arch = arm64; os = macos:
  - arm-only.0.0.1
  
  arch = arm64; os = linux
  arch = x86_64; os = linux:
  - linux-impl.0.0.1
  
  arch = arm64; os = macos
  arch = x86_64; os = macos:
  - macos-impl.0.0.1
  $ ls dune.lock/*.pkg | sort
  dune.lock/arm-only.0.0.1.pkg
  dune.lock/linux-impl.0.0.1.pkg
  dune.lock/macos-impl.0.0.1.pkg
