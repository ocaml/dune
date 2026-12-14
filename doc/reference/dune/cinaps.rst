cinaps
------

To use `Cinaps <https://github.com/janestreet/cinaps>`_, add the following
line to ``dune-project``:

.. code:: dune

   (using cinaps 1.3)

Dune uses Cinaps to generate an OCaml module from the selected files, then
builds and runs an executable to check for corrections. The ``cinaps`` stanza
accepts the following optional fields:

.. describe:: (files <globs>)

   Selects files by matching :ref:`globs <glob>` against their names. By
   default, Cinaps checks all source files in the stanza's directory.

.. describe:: (libraries <libraries>)

   Specifies :doc:`/reference/library-dependencies` for the executable in
   addition to ``cinaps.runtime``, which Dune links by default.

.. describe:: (preprocess <preprocess-spec>)

   Specifies how to preprocess the generated OCaml module. The default is
   ``no_preprocessing``. See :doc:`/reference/preprocessing-spec`.

.. describe:: (preprocessor_deps <deps-conf list>)

   Specifies extra dependencies of the preprocessor, such as a generated file
   it reads. See :doc:`/concepts/dependency-spec`.

.. describe:: (alias <name>)

   Specifies the alias that runs the checks. By default, Dune attaches the
   checks to ``cinaps`` and makes ``runtest`` depend on it. If you specify an
   alias, Dune does not add that dependency to ``runtest``.

.. describe:: (runtime_deps <deps-conf list>)

   Declares additional files the executable needs to read in its sandbox.
   See :doc:`/concepts/dependency-spec`.

.. describe:: (link_flags <flags>)

   Specifies flags for linking the executable using the
   :doc:`/reference/ordered-set-language`. The default is ``:standard``, which
   uses the directory's link flags.

If you set :ref:`format_generated_corrections <format-generated-corrections>`
to ``true`` in ``dune-project``, Dune formats Cinaps corrections using the
source's formatting configuration before comparing or promoting them.
