Installing a file that happens to contain a malformed DUNE_PLACEHOLDER marker
should copy the file verbatim rather than crashing during artifact substitution.

  $ make_dune_project_with_package 3.0 mypkg

  $ cat >dune <<'EOF'
  > (install
  >  (section share)
  >  (files data.txt))
  > EOF

  $ cat >data.txt <<'EOF'
  > %%DUNE_PLACEHOLDER:40:repeat:1:999:abc%%
  > %%DUNE_PLACEHOLDER:44:location:bogus:3:foo%%
  > %%DUNE_PLACEHOLDER:43:vcs-describe:4:/abs%%
  > EOF

  $ dune build @install
  $ dune install --prefix "$PWD/prefix" 2>&1 | head -n 1
  $ cat prefix/share/mypkg/data.txt
  %%DUNE_PLACEHOLDER:40:repeat:1:999:abc%%
  %%DUNE_PLACEHOLDER:44:location:bogus:3:foo%%
  %%DUNE_PLACEHOLDER:43:vcs-describe:4:/abs%%
