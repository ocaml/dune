Successful portable locking preserves the extra files of the selected common
package version and omits files belonging only to rejected versions.

  $ mkrepo
  $ write_linux_macos_workspace

  $ VERSION1_FILE=mock-opam-repository/packages/foo/foo.1/files/version.txt
  $ VERSION2_FILE=mock-opam-repository/packages/foo/foo.2/files/version.txt
  $ VERSION2_ONLY_FILE=mock-opam-repository/packages/foo/foo.2/files/rejected.txt
  $ mkdir -p $(dirname $VERSION1_FILE) $(dirname $VERSION2_FILE)
  $ echo version_1 >$VERSION1_FILE
  $ echo version_2 >$VERSION2_FILE
  $ echo rejected_version >$VERSION2_ONLY_FILE

  $ mkpkg foo 1 <<EOF
  > build: [
  >   ["mkdir" "-p" "%{share}%"]
  >   ["cp" "version.txt" "%{share}%/version.txt"]
  > ]
  > extra-files: [
  >   ["version.txt" "md5=$(md5sum $VERSION1_FILE | cut -f1 -d' ')" ]
  > ]
  > EOF
  $ mkpkg foo 2 <<EOF
  > extra-files: [
  >   ["version.txt" "md5=$(md5sum $VERSION2_FILE | cut -f1 -d' ')" ]
  >   ["rejected.txt" "md5=$(md5sum $VERSION2_ONLY_FILE | cut -f1 -d' ')" ]
  > ]
  > EOF

  $ cat >dune-project <<'EOF'
  > (lang dune 3.18)
  > (package
  >  (name x)
  >  (depends (foo (= 1))))
  > EOF

  $ DUNE_CONFIG__PORTABLE_LOCK_DIR=enabled dune pkg lock
  Solution for dune.lock
  
  Dependencies common to all supported platforms:
  - foo.1

Inspect the selected version and its extra files.

  $ ls ${default_lock_dir}
  foo.1.files
  foo.1.pkg
  lock.dune
  $ cat ${default_lock_dir}/foo.1.files/version.txt
  version_1
  $ test ! -e ${default_lock_dir}/foo.1.files/rejected.txt
  $ grep '^(version' ${default_lock_dir}/foo.1.pkg
  (version 1)

The extra files are available when building the package.

  $ build_pkg foo
  $ cat $pkg_root/foo/_install/share/version.txt
  version_1
