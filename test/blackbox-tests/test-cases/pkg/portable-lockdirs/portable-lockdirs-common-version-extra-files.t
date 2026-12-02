Successful portable locking preserves the extra files of the selected common
package version and omits files belonging only to rejected versions.

  $ mkrepo
  $ add_mock_repo_if_needed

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
  foo.files
  foo.pkg
  lock.dune
  $ cat ${default_lock_dir}/foo.files/version.txt
  version_1
  $ test ! -e ${default_lock_dir}/foo.files/rejected.txt
  $ grep '^(version' ${default_lock_dir}/foo.pkg
  (version 1)

The extra files are available when building the package.

  $ build_pkg foo
  $ cat $pkg_root/foo/target/share/version.txt
  version_1

Legacy versioned paths cannot be built.

  $ mv ${default_lock_dir}/foo.pkg ${default_lock_dir}/foo.1.pkg
  $ mv ${default_lock_dir}/foo.files ${default_lock_dir}/foo.1.files
  $ build_pkg foo >error.log 2>&1
  [1]
  $ dune_cmd subst "['\"]dune[.]lock['\"]" "dune.lock" <error.log
  File "dune.lock/lock.dune", line 1, characters 0-0:
  Error: Versioned package paths in lock directories are no longer supported.
  - foo.1.files
  - foo.1.pkg
  Hint: Regenerate this lock directory with 'dune pkg lock -- dune.lock'
