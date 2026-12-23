test
----

The ``test`` stanza defines a single test:

.. code:: dune

   (test
    (name foo))

.. describe:: (name <name>)

   Required. Names the test and identifies its entry point. Here, Dune
   builds ``foo.exe`` with ``Foo`` (usually in ``foo.ml``) as its main module.

``test`` accepts the same optional fields as :ref:`tests-stanza`.

.. _tests-stanza:

tests
-----

The ``tests`` stanza defines tests that share settings and can share modules:

.. code:: dune

   (tests
    (names mytest expect_test))

.. describe:: (names <names>)

   Required. Lists one or more entry point modules, one per test executable.

By default, ``dune runtest`` runs ``mytest.exe`` and ``expect_test.exe``
through the ``runtest`` alias. Since Dune 3.20, you can run them separately
with ``dune build @runtest-mytest`` or ``dune build @runtest-expect_test``.

If the directory contains ``expect_test.expected``, Dune compares it with
standard output from the ``expect_test`` action. A mismatch fails the test.
Use :doc:`promotion </concepts/promotion>` to accept the new output.
Since Dune 3.26, ``expect_test.expected`` must be a source file. Generating it
with a rule is an error.

Both stanzas accept :ref:`executable compilation fields <shared-exe-fields>`
such as ``libraries``, ``modules``, ``preprocess``, and ``flags``, as well as
``link_flags`` and ``forbidden_libraries``. Neither accepts ``public_name``,
``public_names``, ``link_deps``, ``optional``, ``promote``, or
``embed_in_plugin_libraries``.

By default, both stanzas select all modules in the directory. Use ``modules``
to restrict the selection so each module belongs to at most one stanza.
Each test's main module must be selected and have an implementation.

The following fields are also optional:

.. describe:: (deps <deps>)

   Declares extra dependencies of each test action (default: none). For
   example, ``(deps data.txt)`` makes ``data.txt`` available in the test
   sandbox. See :doc:`/concepts/dependency-spec`.

.. describe:: (locks <lock-names>)

   Lists the locks Dune holds during each test action (default: none). See
   :doc:`/concepts/locks`.

.. describe:: (package <name>)

   Associates the tests with a package for filtering with ``-p`` or
   ``--only-packages`` (default: no package).

.. describe:: (modes <modes>)

   Selects :doc:`executable` linking modes (default: ``exe``). Dune runs
   the action for each runnable executable. For example, ``(modes byte exe)``
   tests both ``.bc`` and ``.exe``. Before Dune language 3.0, the default
   was ``byte exe``, but Dune tested only ``.exe``.

   Avoid ``(modes byte_complete)`` on its own: it builds ``.bc.exe``, but
   the test action expects ``.exe``.

   JavaScript and Wasm tests use ``runtest`` by default. Set ``runtest_alias``
   in the corresponding :doc:`env` settings to override the alias and the
   prefix of the per-test aliases for that mode.

.. describe:: (enabled_if <blang>)

   .. versionadded:: 1.4

   When ``false``, Dune skips the tests and omits their per-test aliases.
   You can still build the executables. Defaults to ``true``.

.. describe:: (build_if <blang>)

   .. versionadded:: 3.9

   If ``false``, Dune neither builds nor runs the tests. Defaults to ``true``.

.. describe:: (action <action>)

   .. versionadded:: 1.2

   Overrides how Dune runs each test. By default, Dune runs the executable
   without arguments, using ``node`` for JavaScript and Wasm. ``%{test}``
   expands to the executable's path for the current test and mode.

   For example, pass ``-e`` to Alcotest to show all test failures:

   .. code:: dune

      (test
       (name mytest)
       (libraries alcotest mylib)
       (action (run %{test} -e)))

   The action runs in the stanza's build directory. By default, a nonzero
   exit status fails the test. Since Dune language 3.22, the action runs in
   a :doc:`sandbox </concepts/sandboxing>`.

Since Dune language 3.0, Dune generates empty interfaces by default for
main modules that lack them. See
:doc:`/reference/dune-project/executables_implicit_empty_intf`.
