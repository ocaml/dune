#!/usr/bin/env bash
# Usage: ci/check-binary.sh FILE TARGET
#
# Check that the binary FILE, built for TARGET, runs on systems without Nix:
# it must only load libraries that come with the operating system, and work in an
# empty environment. Its version must also be the one set in dune-project.
# Windows binaries run under Wine.

set -euo pipefail

file=$1
target=$2

fail() {
  echo "::error::$file ($target): $*"
  exit 1
}

# Print the lines of stdin that do not match the pattern.
except() { grep -vE "$1" || true; }

expect_file() {
  local description
  description=$(file -bL "$file")
  echo "$description"
  [[ $description =~ $1 ]] || fail "expected a file matching '$1'"
}

# The oldest macOS that the binaries support.
macos_version=14.0

check_macos() {
  expect_file "Mach-O 64-bit.* $1"
  local libraries foreign minos
  libraries=$(otool -L "$file" | tail -n +2)
  echo "$libraries"
  foreign=$(except '^[[:space:]]+(/usr/lib|/System/Library)/' <<<"$libraries")
  [ -z "$foreign" ] || fail "loads libraries that are not part of macOS"
  minos=$(otool -l "$file" | awk '$1 == "minos" { print $2 }')
  echo "Needs macOS $minos"
  [ "$minos" = "$macos_version" ] || fail "expected macOS $macos_version"
  # Only Apple Silicon needs a signature, and Nix does not sign for Intel.
  if [ "$1" = arm64 ]; then
    codesign --verify --strict --verbose "$file" || fail "invalid signature"
  fi
}

check_linux() {
  expect_file "ELF 64-bit.* $1.* (statically|static-pie) linked"
}

# The DLLs of Windows that Dune uses.
windows_dlls="advapi32|kernel32|msvcrt|ntdll|ole32|shell32|shlwapi|version|ws2_32"
windows_dlls+="|api-ms-win-core-synch-l1-2-0"

check_windows() {
  expect_file "PE32\+ executable.* x86-64"
  local libraries foreign
  libraries=$(objdump -p "$file" | sed -n 's/^.*DLL Name: //p')
  echo "$libraries"
  [ -n "$libraries" ] || fail "found no DLLs"
  foreign=$(except "^($windows_dlls)\.dll$" <<<"${libraries,,}")
  [ -z "$foreign" ] || fail "loads DLLs that are not part of Windows"
}

home=$(mktemp -d)

run() {
  (cd "$home" && env -i HOME="$home" PATH=/usr/bin:/bin "$binary" "$@")
}

run_windows() {
  WINEPREFIX=$(mktemp -d) WINEDEBUG=-all \
    nix shell --inputs-from . nixpkgs#wine64Packages.minimal \
    -c env -C "$home" wine "$binary" "$@" | tr -d '\r'
}

check_project() {
  [ -f "$home/hello/bin/main.ml" ] || fail "cannot create a project"
}

case $target in
  aarch64-apple-darwin) check_macos arm64 ;;
  x86_64-apple-darwin) check_macos x86_64 ;;
  aarch64-unknown-linux-musl) check_linux "ARM aarch64" ;;
  x86_64-unknown-linux-musl) check_linux x86-64 ;;
  x86_64-pc-windows-gnu) check_windows ;;
  *) fail "unknown target" ;;
esac

# A build needs OCaml or, to install it, the network. Creating a project does not.
binary=$(cd "$(dirname "$file")" && pwd)/$(basename "$file")
case $(basename "$file") in
  dune)
    version=$(run --version)
    run init project hello
    check_project
    ;;
  dune.exe)
    version=$(run_windows --version)
    run_windows init project hello
    check_project
    ;;
  dune-monitor) version=$(run --version) ;;
  *) fail "unknown binary" ;;
esac
expected=$(sed -n 's/^(version \(.*\))$/\1/p' dune-project)
echo "Version $version"
# Ignore quotes: the bootstrap keeps those of dune-project, Dune does not.
[[ -n $expected && ${version//\"/} == *"${expected//\"/}"* ]] ||
  fail "expected version $expected"
