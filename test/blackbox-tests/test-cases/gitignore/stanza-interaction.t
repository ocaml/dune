Test how ``.gitignore`` refines ``:standard`` for ``(dirs ...)``,
``(files ...)``, ``(data_only_dirs ...)``, ``(vendored_dirs ...)``, and
``(subdir ...)``.

  $ cat >dune-project <<EOF
  > (lang dune 3.26)
  > (gitignore enable)
  > EOF

  $ cat >.gitignore <<EOF
  > *.ignored
  > ignored_dir/
  > included_dir/
  > data_dir/
  > vendor_dir/
  > gen_dir/
  > EOF

  $ touch a.txt b.ignored force_kept.ignored extra_excluded.txt
  $ mkdir -p ignored_dir included_dir data_dir vendor_dir gen_dir
  $ touch ignored_dir/f.txt
  $ touch included_dir/f.txt included_dir/g.ignored
  $ touch data_dir/d.txt data_dir/d.ignored
  $ touch vendor_dir/v.txt vendor_dir/v.ignored
  $ touch gen_dir/stale.txt

  $ cat >dune <<EOF
  > (files (:standard force_kept.ignored) \ extra_excluded.txt)
  > (dirs :standard included_dir)
  > (data_only_dirs data_dir)
  > (vendored_dirs vendor_dir)
  > (subdir gen_dir
  >  (rule (with-stdout-to generated.txt (echo hello))))
  > (rule
  >  (alias list)
  >  (deps (source_tree .))
  >  (action
  >   (bash "find -L . -type f | LC_ALL=C sort")))
  > EOF

Notice that:
- ``force_kept.ignored`` is explicitly re-included via ``(files ...)``.
- ``extra_excluded.txt`` is excluded via ``\ extra_excluded.txt``.
- ``b.ignored`` is excluded by ``:standard`` (via ``.gitignore``).
- ``ignored_dir/`` is excluded by ``:standard`` (via ``.gitignore``).
- ``included_dir/`` is explicitly re-included via ``(dirs :standard included_dir)``, and inside it ``g.ignored`` is still ignored while ``f.txt`` is kept.
- ``data_dir/`` and ``vendor_dir/`` are explicitly marked and keep non-ignored files while still filtering ``*.ignored``.
- ``gen_dir/`` on disk is ignored, while virtual ``(subdir gen_dir ...)`` still generates ``gen_dir/generated.txt``!

  $ dune build @list gen_dir/generated.txt
  ./.gitignore
  ./a.txt
  ./data_dir/d.txt
  ./dune
  ./dune-project
  ./force_kept.ignored
  ./included_dir/f.txt
  ./vendor_dir/v.txt
  $ cat _build/default/gen_dir/generated.txt
  hello
