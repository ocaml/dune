#!/usr/bin/env bash
# Usage: ci/opam-ci.sh prepare
#        ci/opam-ci.sh setup VERSION
#        ci/opam-ci.sh deps
#        ci/opam-ci.sh test
#
# The steps of the opam build job of .github/workflows/workflow.yml.in, in
# the order the job runs them:
#
#   prepare  Before setup-ocaml: refresh the apt package listing if
#            APT_UPDATE is true.
#   setup    After setup-ocaml: install the dependencies dune needs to build
#            itself, pinning the repository at VERSION, and set up the macOS
#            runner.
#   deps     Install the test dependencies, if RUN_TESTS is true.
#   test     Run the test suite, if RUN_TESTS is true.
#
# Run from the repository root.
#
# Environment: RUNNER_OS (Linux, macOS or Windows), APT_UPDATE and RUN_TESTS
# (true or false), and RUNNER_TEMP, OPAMJOBS, and GITHUB_ENV on macOS.

set -euo pipefail

os=${RUNNER_OS:?RUNNER_OS is not set}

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
    ;;

  setup)
    version=${2:?Usage: ci/opam-ci.sh setup VERSION}
    # Install ocamlfind-secondary and ocaml-secondary-compiler, if needed
    opam pin -n . --with-version="$version"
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
      tools=(ocamlfind)
      if [ "$os" = macOS ]; then
        # macOS skips OCamlFormat, which otherwise pulls in cmdliner.
        tools+=(cmdliner)
      fi
      opam install "${tools[@]}" 'ppx_expect>=v0.17' ppx_inline_test \
        ppx_optcomp 'ppxlib>=0.37.0'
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
      if [ "$os" != macOS ]; then
        opam exec -- make install-ocamlformat
        opam exec -- ocamlformat --version
      fi
      opam exec -- make test-core
    fi
    ;;

  *)
    echo "Usage: ci/opam-ci.sh prepare|setup VERSION|deps|test" >&2
    exit 2
    ;;
esac
