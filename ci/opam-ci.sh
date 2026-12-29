#!/usr/bin/env bash
# Usage: ci/opam-ci.sh prepare
#        ci/opam-ci.sh cache-key COMPILER
#        ci/opam-ci.sh setup
#        ci/opam-ci.sh deps
#        ci/opam-ci.sh test
#
# The steps of the opam build job of .github/workflows/workflow.yml.in, in
# the order the job runs them, after prepare, which only the jobs of
# .github/workflows/weekly.yml run. Its mingw-w64 job runs the same steps:
#
#   prepare  Before setup-ocaml: refresh the apt package listing if
#            APT_UPDATE is true, and select MSVC_CC as the C compiler of the
#            MSVC port if it is set.
#   cache-key  Name the cache of the dependencies at this commit.
#   setup    After setup-ocaml: install the dependencies dune needs to build
#            itself, pinning the repository at the version that
#            ci/dune-version.sh gives, and set up the macOS runner.
#   deps     Install the test dependencies, if RUN_TESTS is true.
#   test     Run the test suite, if RUN_TESTS is true.
#
# Run from the repository root.
#
# Environment: RUNNER_OS (Linux, macOS or Windows), APT_UPDATE and RUN_TESTS
# (true or false), MSVC_CC (empty for cl, or clang-cl), RUNNER_TEMP,
# OPAMJOBS, and GITHUB_ENV on macOS, and GITHUB_ENV and GITHUB_PATH with
# MSVC_CC.

set -euo pipefail

os=${RUNNER_OS:?RUNNER_OS is not set}

# opam builds with `dune build -p`, which ignores the user config. Keep the
# cache on the same drive as the switch, so that dune can hardlink. It cannot
# in opam's sandbox on Linux.
enable_dune_cache() {
  if [ "$os" != Linux ]; then
    export DUNE_CACHE=enabled DUNE_CACHE_ROOT="$RUNNER_TEMP/dune-cache"
  fi
}

case ${1:-} in
  prepare)
    # The 32 bit gcc/g++ packages are by default out-of-date so we need to
    # manually update our package listing. Only refresh the Ubuntu sources:
    # the runner's other sources (e.g. packages.microsoft.com) are not
    # needed and have failed the job before. Keep the other lists as they
    # are.
    if [ "${APT_UPDATE:-false}" = true ]; then
      sources=/etc/apt/sources.list.d/ubuntu.sources
      if [ ! -e "$sources" ]; then
        sources=/etc/apt/sources.list
      fi
      sudo apt-get update \
        -o Acquire::Retries=3 \
        -o Dir::Etc::sourcelist="$sources" \
        -o Dir::Etc::sourceparts=- \
        -o APT::Get::List-Cleanup=0
    fi
    if [ "${MSVC_CC:-}" = clang-cl ]; then
      # OCaml's configure takes the C compiler of the MSVC port from CC. Use
      # the clang-cl of Visual Studio: the LLVM in the runner's PATH can be
      # too old for the headers of Visual Studio.
      installer="/c/Program Files (x86)/Microsoft Visual Studio/Installer"
      vs=$("$installer/vswhere" -latest -property installationPath \
        -requires Microsoft.VisualStudio.Component.VC.Llvm.Clang |
        tr -d '\r')
      llvm="$vs\\VC\\Tools\\Llvm\\x64\\bin"
      "$llvm\\clang-cl" --version
      echo "$llvm" >> "$GITHUB_PATH"
      echo "CC=clang-cl" >> "$GITHUB_ENV"
      # CR-soon Alizter: OCaml 5.5.2 does not link its executable header
      # without this flag (see ocaml/ocaml#15458). clang-cl reads CL; CC
      # cannot hold the flag, as the build of flexdll does not quote it.
      # Remove it once the job uses OCaml 5.5.3.
      echo "CL=-fno-builtin-wcslen" >> "$GITHUB_ENV"
    fi
    ;;

  cache-key)
    compiler=${2:?Usage: ci/opam-ci.sh cache-key COMPILER}
    # Cache keys cannot contain commas.
    prefix=opam-deps-$os-${compiler//,/-}-
    {
      echo "key=$prefix$GITHUB_SHA"
      echo "prefix=$prefix"
    } >> "$GITHUB_OUTPUT"
    ;;

  setup)
    enable_dune_cache
    # The packages of the repository depend on the version of Dune in
    # development, which opam must take the pin for.
    opam pin -n . --with-version="$(bash ci/dune-version.sh)"
    # Install ocamlfind-secondary and ocaml-secondary-compiler, if needed
    opam install dune --deps-only
    if [ "$os" = macOS ]; then
      brew install coreutils pkg-config file
      # opam defaults to one build job fewer than the CPU count, which is 2
      # on the 3-vCPU macOS runner. Use every CPU for the dependency builds.
      echo "OPAMJOBS=$(sysctl -n hw.ncpu)" >> "$GITHUB_ENV"
    fi
    ;;

  deps)
    if [ "${RUN_TESTS:-false}" != true ]; then
      echo "RUN_TESTS is not true: skipping."
      exit 0
    fi
    enable_dune_cache
    if [ "$os" = macOS ]; then
      brew install openssl@3 libplist
      sigtool_rev=8909403b9e13544d6653611061edabf5bee65e0b
      sigtool_dir="$RUNNER_TEMP/sigtool"
      mkdir -p "$sigtool_dir"
      curl -fsSL \
        "https://github.com/nix-community/sigtool/archive/$sigtool_rev.tar.gz" |
        tar -xz -C "$sigtool_dir" --strip-components=1
      PKG_CONFIG_PATH="$(brew --prefix openssl@3)/lib/pkgconfig" \
        make -C "$sigtool_dir" -j "$OPAMJOBS" sigtool codesign
      # Keep Apple's codesign first; the sigtool test selects its own frontend.
      echo "PATH=$PATH:$sigtool_dir" >> "$GITHUB_ENV"
    fi
    # `make release` has already built Dune.
    opam install dune --assume-built
    if [ "$os" = Windows ]; then
      # CR-soon Alizter: ocaml_intrinsics_kernel v0.17 doesn't compile on
      # MSVC. Pin before the unreleased basement dependency was added.
      # Remove when v0.18 is released.
      opam pin add ocaml_intrinsics_kernel https://github.com/janestreet/ocaml_intrinsics_kernel.git#15f3a84aa61b2508ffd8599a323e7f63af81f524 --no-action
      # CR-soon Alizter: base v0.17 doesn't compile on MSVC.
      # Pin to fork with cherry-picked fix. Remove when merged upstream.
      # See: https://github.com/LexiFi/base/tree/fix_windows
      opam pin add base https://github.com/Alizter/base.git#fix_windows_v0.17 --no-action
      # CR-soon Alizter: time_now v0.17 passes GCC-specific C flags that
      # break MSVC. Pin to fork with fix. Remove when merged upstream.
      opam pin add time_now https://github.com/Alizter/time_now.git#fix_msvc_v0.17 --no-action
      # @runtest-windows needs expect tests and the Dune test binary,
      # but not the monitor or external-project tools.
      opam install 'pp>=2.0.0' 'ppx_expect>=v0.17' ppx_optcomp re
    else
      opam install . --deps-only --with-test
      # Add only the dev tools needed by @runtest-core.
      opam install ocamlfind 'ppx_expect>=v0.17' ppx_inline_test \
        ppx_optcomp 'ppxlib>=0.37.0'
      opam exec -- make install-ocamlformat
      opam exec -- ocamlformat --version
    fi
    ;;

  test)
    if [ "${RUN_TESTS:-false}" != true ]; then
      echo "RUN_TESTS is not true: skipping."
      exit 0
    fi
    if [ "$os" = Windows ]; then
      # No test in @runtest-windows needs the real ocamlformat.
      opam exec -- make test-windows
    else
      opam exec -- make test-core
    fi
    ;;

  *)
    echo "Usage: ci/opam-ci.sh prepare|cache-key COMPILER|setup|deps|test" >&2
    exit 2
    ;;
esac
