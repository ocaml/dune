Testing the translation of the setenv field of an opam file into the dune lock dir.

  $ mkrepo

Make a package with a setenv. We also test all the kinds of env updates here except for
=+= which isn't used at all in the wild. 

  $ mkpkg with-setenv <<EOF
  > setenv: [
  >  [EXPORTED_ENV_VAR = "Hello from the other package!"]
  >  [prepend_with_trailing_sep := "Prepended with trailing sep"]
  >  [prepend_without_trailing_sep += "Prepended without trailing sep"]
  >  [append_without_leading_sep =+ "Appended without leading sep"]
  >  [append_with_leading_sep =: "Appended with leading sep"]
  > ]
  > EOF

Make another package that depends on that and outputs the exported env vars
  $ mkpkg deps-on-with-setenv <<'EOF'
  > depends: [ "with-setenv" ]
  > build: [
  >  [ "sh" "-c" "echo $EXPORTED_ENV_VAR" ]
  >  [ "sh" "-c" "echo $prepend_without_trailing_sep" ]
  >  [ "sh" "-c" "echo $prepend_with_trailing_sep" ]
  >  [ "sh" "-c" "echo $append_without_leading_sep" ]
  >  [ "sh" "-c" "echo $append_with_leading_sep" ]
  > ]
  > EOF
  $ solve deps-on-with-setenv
  Solution for dune.lock:
  - deps-on-with-setenv.0.0.1
  - with-setenv.0.0.1
The exported env from the first package should be in the lock dir.

  $ cat ${default_lock_dir}/with-setenv.0.0.1.pkg
  (version 0.0.1)
  
  (exported_env
   (= EXPORTED_ENV_VAR "Hello from the other package!")
   (:= prepend_with_trailing_sep "Prepended with trailing sep")
   (+= prepend_without_trailing_sep "Prepended without trailing sep")
   (=+ append_without_leading_sep "Appended without leading sep")
   (=: append_with_leading_sep "Appended with leading sep"))
  $ cat ${default_lock_dir}/deps-on-with-setenv.0.0.1.pkg
  (version 0.0.1)
  
  (build
   (all_platforms
    ((action
      (progn
       (run sh -c "echo $EXPORTED_ENV_VAR")
       (run sh -c "echo $prepend_without_trailing_sep")
       (run sh -c "echo $prepend_with_trailing_sep")
       (run sh -c "echo $append_without_leading_sep")
       (run sh -c "echo $append_with_leading_sep"))))))
  
  (depends
   (all_platforms (with-setenv)))

When building the second package the exported env vars from the first package should be
available and all the env updates should be applied correctly.

The output of opam when building the equivalent package is:

Hello from the other package!
Prepended without trailing sep
Prepended with trailing sep:
Appended without leading sep
:Appended with leading sep

  $ EXPORTED_ENV_VAR="I have not been exported yet." \
  > prepend_without_trailing_sep="foo:bar" \
  > prepend_with_trailing_sep="foo:bar" \
  > append_without_leading_sep="foo:bar" \
  > append_with_leading_sep="foo:bar" \
  > build_pkg deps-on-with-setenv 
  Hello from the other package!
  Prepended without trailing sep
  Prepended with trailing sep:
  Appended without leading sep
  :Appended with leading sep

We now make a third package that updates the env in a similar way, in order to see the
difference between a propagated export_env versus the initial env.

  $ mkpkg with-setenv-2 <<EOF
  > depends: [ "with-setenv" ]
  > setenv: [
  >  [EXPORTED_ENV_VAR = "Hello from the second package!"]
  >  [prepend_with_trailing_sep := "Prepended 2nd time with sep"]
  >  [prepend_without_trailing_sep += "Prepended 2nd time without trailing sep"]
  >  [append_without_leading_sep =+ "Appended 2nd time without leading sep"]
  >  [append_with_leading_sep =: "Appended 2nd time with leading sep"]
  > ]
  > EOF
  $ mkpkg deps-on-with-setenv-2 <<'EOF'
  > depends: [ "with-setenv-2" ]
  > build: [
  >  [ "sh" "-c" "echo $EXPORTED_ENV_VAR" ]
  >  [ "sh" "-c" "echo $prepend_without_trailing_sep" ]
  >  [ "sh" "-c" "echo $prepend_with_trailing_sep" ]
  >  [ "sh" "-c" "echo $append_without_leading_sep" ]
  >  [ "sh" "-c" "echo $append_with_leading_sep" ]
  > ]
  > EOF
  $ solve deps-on-with-setenv-2
  Solution for dune.lock:
  - deps-on-with-setenv-2.0.0.1
  - with-setenv.0.0.1
  - with-setenv-2.0.0.1
We can now observe how the environment updates are applied a second time.

We currently have the following issues:
- The leading and trailing separators are missing.
- The initial environment is missing.
- The order of applying environment updates is different from opam's.

The output of opam when building the equivalent package is:

Hello from the other package!
Prepended without trailing sep:Prepended 2nd time without trailing sep
Prepended with trailing sep:Prepended 2nd time with sep:
Appended 2nd time without leading sep:Appended without leading sep
:Appended 2nd time with leading sep:Appended with leading sep

  $ EXPORTED_ENV_VAR="I have not been exported yet." \
  > prepend_without_trailing_sep="foo:bar" \
  > prepend_with_trailing_sep="foo:bar" \
  > append_without_leading_sep="foo:bar" \
  > append_with_leading_sep="foo:bar" \
  > build_pkg deps-on-with-setenv-2
  Hello from the second package!
  Prepended 2nd time without trailing sep:Prepended without trailing sep
  Prepended 2nd time with sep:Prepended with trailing sep:
  Appended without leading sep:Appended 2nd time without leading sep
  :Appended with leading sep:Appended 2nd time with leading sep

In opam, setenv updates are expanded after the package is installed (over
st.installed), so self installed variables evaluate to "true", %{_:enable}%
evaluates to "enable", and unqualified %{enable}% is undefined (expands to ""):

  $ mkpkg with-setenv-vars <<'EOF'
  > setenv: [
  >   [SETENV_INSTALLED = "%{installed}%"]
  >   [SETENV_SELF_INSTALLED = "%{_:installed}%"]
  >   [SETENV_NAMED_INSTALLED = "%{with-setenv-vars:installed}%"]
  >   [SETENV_SELF_ENABLE = "%{_:enable}%"]
  >   [SETENV_UNQUAL_ENABLE = "%{enable}%"]
  > ]
  > EOF
  $ mkpkg deps-on-with-setenv-vars <<'EOF'
  > depends: [ "with-setenv-vars" ]
  > build: [
  >   [ "sh" "-c" "echo SETENV_INSTALLED=$SETENV_INSTALLED" ]
  >   [ "sh" "-c" "echo SETENV_SELF_INSTALLED=$SETENV_SELF_INSTALLED" ]
  >   [ "sh" "-c" "echo SETENV_NAMED_INSTALLED=$SETENV_NAMED_INSTALLED" ]
  >   [ "sh" "-c" "echo SETENV_SELF_ENABLE=$SETENV_SELF_ENABLE" ]
  >   [ "sh" "-c" "echo SETENV_UNQUAL_ENABLE=$SETENV_UNQUAL_ENABLE" ]
  > ]
  > EOF
  $ solve deps-on-with-setenv-vars
  Solution for dune.lock:
  - deps-on-with-setenv-vars.0.0.1
  - with-setenv-vars.0.0.1
  $ cat ${default_lock_dir}/with-setenv-vars.0.0.1.pkg
  (version 0.0.1)
  
  (exported_env
   (= SETENV_INSTALLED %{pkg-self:installed})
   (= SETENV_SELF_INSTALLED %{pkg-self:installed})
   (= SETENV_NAMED_INSTALLED %{pkg:with-setenv-vars:installed})
   (= SETENV_SELF_ENABLE %{pkg-self:enable})
   (= SETENV_UNQUAL_ENABLE %{pkg-self:enable}))

Dune gives the same values, except that it takes an unqualified variable that
isn't global for one of the package, as it does in commands:

  $ build_pkg deps-on-with-setenv-vars
  SETENV_INSTALLED=true
  SETENV_SELF_INSTALLED=true
  SETENV_NAMED_INSTALLED=true
  SETENV_SELF_ENABLE=enable
  SETENV_UNQUAL_ENABLE=enable

Variables from the .config file of the package can be used too, and variables are
also translated in build-env:

  $ mkpkg with-config-vars <<'EOF'
  > build-env: [BUILD_VERSION = "v%{version}%"]
  > build: [
  >   [ "sh" "-c" "echo BUILD_VERSION=$BUILD_VERSION" ]
  >   [ "sh" "-c" "echo 'variables { x: \"from config\" }' > with-config-vars.config" ]
  > ]
  > setenv: [SETENV_CONFIG = "x is %{_:x}%, 100%%"]
  > EOF
  $ mkpkg deps-on-with-config-vars <<'EOF'
  > depends: [ "with-config-vars" ]
  > build: [ "sh" "-c" "echo SETENV_CONFIG=$SETENV_CONFIG" ]
  > EOF
  $ solve deps-on-with-config-vars
  Solution for dune.lock:
  - deps-on-with-config-vars.0.0.1
  - with-config-vars.0.0.1
  $ build_pkg deps-on-with-config-vars
  BUILD_VERSION=v0.0.1
  SETENV_CONFIG=x is from config, 100%

Conditions aren't supported, and are reported when locking:

  $ mkpkg with-condition <<'EOF'
  > setenv: [SETENV_CONDITION = "%{_:installed?yes:no}%"]
  > EOF
  $ solve with-condition
  File "$TESTCASE_ROOT/mock-opam-repository/packages/with-condition/with-condition.0.0.1/opam", line 1, characters 0-0:
  Error: Unsupported variable in an environment variable of package
  with-condition.0.0.1:
  %{_:installed?yes:no}%
  [1]

In lockfiles that use Dune pforms directly in exported_env, self installed
variables should evaluate to "true" (matching opam's post-install setenv
semantics):

  $ rm -rf dune.lock
  $ make_lockdir
  $ make_lockpkg pkg-exported-installed <<'EOF'
  > (version 0.0.1)
  > (exported_env
  >  (= EXPORTED_SELF_INSTALLED %{pkg-self:installed})
  >  (= EXPORTED_NAMED_INSTALLED %{pkg:pkg-exported-installed:installed}))
  > EOF
  $ make_lockpkg use-exported-installed <<'EOF'
  > (version 0.0.1)
  > (depends pkg-exported-installed)
  > (build
  >  (system "\| echo EXPORTED_SELF_INSTALLED=$EXPORTED_SELF_INSTALLED
  >          "\| echo EXPORTED_NAMED_INSTALLED=$EXPORTED_NAMED_INSTALLED
  >  ))
  > EOF
  $ build_pkg use-exported-installed
  EXPORTED_SELF_INSTALLED=true
  EXPORTED_NAMED_INSTALLED=true

