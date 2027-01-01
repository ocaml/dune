.. _writing-tests:

*************************
Writing and Running Tests
*************************

.. TODO(diataxis)

   This is mostly a guide, or rather several of them. There is also some
   reference in it.

   Something we can do is split this into:

   - one how-to guide per test technique
   - a "choosing a test technique" how-to guide
   - reference for ``inline_tests.backend``
   - reference for cram tests

Dune tries to streamline the testing story as much as possible, so
you can focus on the tests themselves and not bother with setting
up various test frameworks.

In this section, we'll explain the workflow to deal with tests in Dune. In
particular, we'll see how to run the test suite of a project, how to describe
your tests to Dune, and how to promote test results as expectation.

We distinguish three kinds of tests:

* Inline tests - written directly inside the ``.ml`` files of a library

* Custom tests - run an executable, possibly followed by an action such as
  diffing the produced output.

* Cram tests - expect tests written in Cram_ style.


.. _writing-and-running-tests-running-tests:

Running Tests
=============

Whatever the tests of a project are, the usual way to run tests with Dune is to
call ``dune runtest`` from the shell. ``dune test`` is an alias for the same
command. Without arguments, this runs the tests defined in the current
directory and any subdirectory recursively.

``dune runtest`` and ``dune test`` are not exactly the same as
``dune build @runtest``. The ``runtest`` command treats its arguments as test
paths, defaulting to ``.`` when none are supplied, so it can run all tests in a
directory, one individual test, or several selected tests.

Most projects use Dune's implicit ``default`` :term:`build context` and do not
need to think about contexts when running tests. If a workspace defines
non-default :doc:`workspace contexts </reference/dune-workspace/context>`,
``dune runtest`` chooses the context named ``default``, or the only available
context when there is just one. If a workspace defines multiple contexts and
none of them is named ``default``, pass ``--context`` or a path under a
:term:`build context root`, such as ``_build/<context>``.

By contrast, ``dune build @runtest`` builds the ``runtest`` alias as a normal
build target. In a workspace with multiple contexts, an unqualified alias target
is built in every configured context. This form is useful when you want to run
tests in conjunction with other targets. For instance:

.. code:: console

   $ dune build @install @runtest
   $ dune build @install @test/runtest

This is distinct from plain ``dune build``, which builds the
:doc:`default alias </reference/aliases/default>`. By default, that alias
recursively builds :doc:`all </reference/aliases/all>` file targets, including
test executables and generated files in test directories, but it doesn't run
actions attached only to ``runtest``. If you want plain ``dune build`` to skip a
tests subtree, override ``default`` in a parent directory.


Running a Single Test
---------------------

If you would only like to run a single test for your project, you may use ``dune
exec`` to run the test executable (for the sake of this example,
``project/tests/myTest.ml``):

.. code:: console

  $ dune exec project/tests/myTest.exe

To run :ref:`cram-tests` you can pass their paths to the ``dune test``  command.

.. code:: console

   $ dune test tests/myCramTest.t

This works both for directory and file cram tests.

Running Tests in a Directory
----------------------------

You can also pass a directory argument to run the tests from a subtree. For
instance, ``dune runtest test`` will only run the tests from the ``test``
directory and any subdirectory of ``test`` recursively.

.. _inline_tests:


Inline Tests
============

There are several inline tests frameworks available for OCaml, such as
ppx_inline_test_ and qtest_. We will use ppx_inline_test_ as an
example because it has the necessary setup to be used with Dune out of the box.

ppx_inline_test_ allows one to write tests directly inside ``.ml`` files as
follows:


.. code:: ocaml


   let rec fact n = if n = 1 then 1 else n * fact (n - 1)

   let%test _ = fact 5 = 120

The file must be preprocessed with the ``ppx_inline_test`` PPX rewriter,
so for instance the ``dune`` file might look like this:

.. code:: dune

   (library
    (name foo)
    (preprocess (pps ppx_inline_test)))

In order to tell Dune that our library contains inline tests, 
we have to add an ``inline_tests`` field:

.. code:: dune

   (library
    (name foo)
    (inline_tests)
    (preprocess (pps ppx_inline_test)))

We can now build and execute this test by running ``dune runtest``. For
instance, if we make the test fail by replacing ``120`` by ``0`` we get:

.. code:: console

   $ dune runtest
   [...]
   File "src/fact.ml", line 3, characters 0-25: <<(fact 5) = 0>> is false.

   FAILED 1 / 1 tests

Every inline test library generates an alias with the library name prefixed by
`runtest-`. You can build the specific inline test library by running
``dune build @runtest-foo`` in this case.

Dune knows how to build and run these tests because ``ppx_inline_test``
defines an inline test backend. You can also select a backend explicitly
in ``inline_tests``.

.. describe:: (backend <library>)

   Selects the library that defines the inline test backend. Use this field
   when Dune can't infer the backend from the library's dependencies or PPX
   rewriters, as with qtest_:

   .. code:: dune

      (library
       (name foo)
       (inline_tests (backend qtest.lib)))

   The name ``qtest.lib`` comes from the ``public_name`` field in the
   ``dune`` file for qtest_.

Note that using ``ppx_inline_test`` requires that the opam package
``ppx_inline_test`` be installed in your switch. If you use ``ppx_inline_test``
in a package then that package must `unconditionally` depend on
``ppx_inline_test`` (ie. ``ppx_inline_test`` can't be a ``with-test``
dependency).

Inline Expectation Tests
------------------------

Inline expectation tests are a special case of inline tests where written OCaml code 
prints something followed by what you expect this code to print. 
For instance, using ppx_expect_:

.. code:: ocaml

   let%expect_test _ =
     print_endline "Hello, world!";
     [%expect{|
       Hello, world!
     |}]

The test procedure consist of executing the OCaml code and replacing
the contents of the ``[%expect]`` extension point by the real
output. You then get a new file that you can compare to the original
source file. Expectation tests are a neat way to write tests as the
following test elements are clearly identified:

- The code of the test
- The test expectation
- The test outcome

You can have a look at `this blog post
<https://blog.janestreet.com/testing-with-expectations/>`_ to find out
more about expectation tests. To Dune, the workflow for
expectation tests is always as follows:

- Write the test with some empty expect nodes in it
- Run the tests
- Check the suggested correction and promote it as the original source
  file if you are happy with it

Dune makes this workflow very easy. Simply add ``ppx_expect`` to
your list of PPX rewriters as follows:

.. code:: dune

   (library
    (name foo)
    (inline_tests)
    (preprocess (pps ppx_expect)))

Then calling ``dune runtest`` will run these tests, and in case of
mismatch, Dune will print a diff of the original source file and
the suggested correction. For instance:

.. code:: console

   $ dune runtest
   [...]
   -src/fact.ml
   +src/fact.ml.corrected
   File "src/fact.ml", line 5, characters 0-1:
   let rec fact n = if n = 1 then 1 else n * fact (n - 1)

   let%expect_test _ =
     print_int (fact 5);
   -  [%expect]
   +  [%expect{| 120 |}]

In order to accept the correction, simply run:

.. code:: console

   $ dune promote

You can also make Dune automatically accept the correction after
running the tests by typing:

.. code:: console

   $ dune runtest --auto-promote

Finally, some editor integration can make the editor do the
promotion, which in turn makes the workflow even smoother.


Running a Subset of the Test Suite
----------------------------------

You may also run a group of tests located under a directory with:

.. code:: console

  $ dune runtest mylib/tests

The above command will run all tests defined in tests and its subdirectories.


Running Inline Tests Conditionally
----------------------------------

.. describe:: (enabled_if <blang expression>)

   .. versionadded:: 3.0

   Dune runs the library's inline tests only when this
   :doc:`Boolean expression </reference/boolean-language>` is true.

Running Tests in Bytecode or JavaScript
---------------------------------------

.. describe:: (modes <mode> ...)

   .. versionadded:: 1.11

   Selects the modes in which Dune runs inline tests. The default is
   ``best``. The available modes are:

   - ``byte`` for bytecode
   - ``native`` for native code
   - ``best`` for native code if available for the library, otherwise bytecode
   - ``js`` for JavaScript using Node.js
   - ``wasm`` for Wasm using Node.js (since Dune 3.17)

   For example, to run the tests in several modes:

   .. code:: dune

      (library
       (name foo)
       (inline_tests (modes byte best js wasm))
       (preprocess (pps ppx_expect)))


Specifying Inline Test Dependencies
-----------------------------------

.. describe:: (deps <dep> ...)

   Declares dependencies of the inline tests using the usual
   :doc:`concepts/dependency-spec`. For example, if the tests read
   ``data.txt``, declare it as a dependency:

   .. code:: dune

      (library
       (name foo)
       (inline_tests (deps data.txt))
       (preprocess (pps ppx_expect)))

Specifying Inline Test arguments for Parameterised Libraries
------------------------------------------------------------

.. describe:: (arguments <library> ...)

   This field requires OxCaml and Dune language 3.20 or newer.
   Add ``(using oxcaml 0.1)`` to ``dune-project``.

   For a parameterized library, specify an implementation for each
   :doc:`library parameter </reference/dune/library_parameter>`. For
   example, to test ``foo`` with ``a_impl`` and ``b_impl``:

   .. code:: dune

      (library
       (name foo)
       (parameters a_param b_param)
       (inline_tests (arguments a_impl b_impl))
       (preprocess (pps ppx_inline_test)))


Passing Special Arguments to the Test Runner
--------------------------------------------

.. describe:: (flags <runner-flags>)

   Passes command-line arguments to the test runner after the backend's
   flags. The arguments depend on the backend and follow the
   :doc:`reference/ordered-set-language`. For example, to show each test
   as it runs:

   .. code:: dune

      (library
       (name foo)
       (inline_tests (flags -verbose))
       (preprocess (pps ppx_expect)))


Passing Special Arguments to the Test Executable
------------------------------------------------

.. describe:: (executable <fields> ...)

   .. versionadded:: 2.8

   Controls how Dune compiles and links the test runner. For example,
   to pass ``-nolabels`` to the compiler rather than to the runner:

   .. code:: dune

      (library
       (name foo)
       (inline_tests
        (executable
         (flags (:standard -nolabels))))
       (preprocess (pps ppx_expect)))

   .. describe:: (flags <compiler-flags>)

      Sets the flags passed to ``ocamlc`` and ``ocamlopt`` when compiling
      the test runner. The flags follow the
      :doc:`reference/ordered-set-language`.

Using Additional Libraries in the Test Runner
---------------------------------------------

.. describe:: (libraries <library> ...)

   Links additional libraries into the test runner. For example, qtest_
   tests are written in comments and may use libraries that the library
   under test doesn't need:

   .. code:: dune

      (library
       (name foo)
       (inline_tests
        (backend qtest.lib)
        (libraries bar)))


Changing the Flags of the Linking Step of the Test Runner
---------------------------------------------------------

.. describe:: (link_flags <flags>)

   .. versionadded:: 3.0

   Sets the flags Dune passes to the linker when building the test runner.
   Specify this field inside ``executable``. Keep the default ``-linkall``
   to load test modules even if the runner doesn't reference them directly.
   This field supports ``(:include ...)`` forms.

   .. code:: dune

      (library
       (name foo)
       (inline_tests
        (executable
         (link_flags -linkall -noautolink -cclib -Wl,-Bstatic -cclib -lm)))
       (preprocess (pps ppx_expect)))


Defining Your Own Inline Test Backend
-------------------------------------

If you are writing a test framework (or for other specific cases), you might
want to define your own inline tests backend. If your framework is
naturally implemented by a library or PPX rewriter that's necessary to write tests, 
you should define this library as a backend. Otherwise simply create an 
empty library with your chosen backend's name.

To define a backend, add ``inline_tests.backend`` to the ``library``
stanza. It accepts the following fields:

.. describe:: (generate_runner <action>)

   Dune runs this :doc:`action <reference/actions/index>` in the directory
   of the library under test. The action must write the OCaml source code
   for the test runner to standard output. It can use these variables:

   - ``%{impl-files}`` lists the library's implementation files, such as
     ``.ml`` and ``.re`` files.
   - ``%{intf-files}`` lists the library's interface files, such as
     ``.mli`` and ``.rei`` files.

.. describe:: (runner_libraries <library> ...)

   Lists the OCaml libraries the generated runner uses. For example, if
   ``generate_runner`` emits ``My_test_framework.runtests ()``, specify
   ``(runner_libraries my_test_framework)``.

.. describe:: (flags <backend-flags>)

   Passes arguments to the runner when running tests. Use
   ``%{library-name}`` for the name of the library under test and
   ``%{partition}`` for the current partition if the backend defines
   ``list_partitions_flags``.

.. describe:: (list_partitions_flags <flags>)

   .. versionadded:: 3.8

   Passes arguments to the runner to list test partitions. The runner
   must print one partition name per line. Dune then runs the tests once
   per partition. You can use ``%{library-name}`` in these flags.

.. describe:: (extends <backend> ...)

   Lists the backends this backend extends. For example, ppx_expect_
   extends ppx_inline_test_. If Dune finds several backends for a library,
   one must extend all the others, directly or indirectly.

   Dune concatenates the generated code, libraries, and flags from the
   backends. If backend ``b`` extends backend ``a``, ``a`` comes before
   ``b``. Otherwise, the order is unspecified.


Example of Backend
~~~~~~~~~~~~~~~~~~

In this example, we put tests in comments of the form:

.. code:: ocaml

   (*TEST: assert (fact 5 = 120) *)

The backend for such a framework looks like this:

.. code:: dune

   (library
    (name simple_tests)
    (inline_tests.backend
     (generate_runner (run sed "s/(\\*TEST:\\(.*\\)\\*)/let () = \\1;;/" %{impl-files}))))

To use this backend, add ``(inline_tests (backend simple_tests))`` to
your ``library`` stanza. This is only an example. We don't recommend
using ``sed`` in your build, as this would cause portability problems.


Custom Tests
============

For the common case of running an executable as a test, write a
:ref:`test stanza <tests-stanza>` in your ``dune`` file:

.. code:: dune

   (test
    (name my_test_program))

This declares a test executable whose main module is
``my_test_program.ml`` and arranges for ``dune runtest`` to run it. Dune will
report a test failure if the executable exits with a nonzero status.

The :ref:`tests-stanza` stanza is the multi-test form of ``test``:

.. code:: dune

   (tests (names test1 test2))

More generally, test actions are attached to the ``runtest`` alias. As a
result, you can also add an action to this alias in any directory in order to
define custom tests. For instance, if you have a binary ``tests.exe`` that you
want to run as part of running your test suite, simply add this to a ``dune``
file:

.. code:: dune

   (rule
    (alias  runtest)
    (action (run ./tests.exe)))


Diffing the Result
------------------

It's often the case that we want to compare the actual output of a test to
an expected one. For that, Dune offers the ``diff`` command,
which in essence is the same as running the ``diff`` tool, except that
it's more integrated in Dune, especially with the ``promote``
command. For instance, let's consider this test:

.. code:: dune

   (rule
   (with-stdout-to tests.output (run ./tests.exe)))

   (rule
    (alias runtest)
    (action (diff tests.expected tests.output)))

After having run ``tests.exe`` and dumping its output to ``tests.output``, Dune
will compare the latter to ``tests.expected``. In case of mismatch, Dune will
print a diff and then the ``dune promote`` command can be used to copy over the
generated ``test.output`` file to ``tests.expected`` in the source tree.

Alternatively, the :ref:`tests-stanza` also supports this style of tests.

.. code:: dune

   (tests (names tests))

Dune expects the existence of a ``tests.expected`` file to infer that this is an
expected test.

This provides a nice way of dealing with the usual *write code*,
*run*, and *promote* cycle of testing. For instance:

.. code:: console

    $ dune runtest
    [...]
    -tests.expected
    +tests.output
    File "tests.expected", line 1, characters 0-1:
    -Hello, world!
    +Good bye!
    $ dune promote
    Promoting _build/default/tests.output to tests.expected.

Note that if available, the diffing is done using the patdiff_ tool,
which displays nicer looking diffs than the standard ``diff``
tool. You can change that by passing ``--diff-command CMD`` to
Dune.

.. _cram-tests:


Cram Tests
==========

Cram tests are expectation tests written in a shell-like syntax. They are ideal
for testing binaries. Cram tests are automatically discovered from files or directories
with a ``.t`` extension. By default, this has been enabled since Dune 3.0. For
older versions, it must be manually enabled in the ``dune-project`` file:

.. code:: dune

   (lang dune 2.7)
   (cram enable)


File Tests
----------

To define a standalone test, we create a ``.t`` file. For example, ``foo.t``:

.. code:: cram

   Simplest possible Cram test
     $ echo "testing"

This simple example demonstrates two components of Cram tests: comments and
commands. See :doc:`reference/cram` for a description of the syntax.

To run the test and promote the results:

.. code:: console

   $ dune runtest
   $ dune promote

We now see the output of the command:

.. code:: cram

   Simplest possible cram test
     $ echo "testing"
     testing

This is the main advantage of expect tests. We don't need to write assertions
manually; instead we detect failure when the command produces a different output
than what is recorded in the test script.

For example, here's an example of how we'd test the ``wc`` utility. ``wc.t``:

.. code:: cram

   We create a test artifact called "foo"
     $ cat >foo <<EOF
     > foo
     > bar
     > baz
     > EOF

   After creating the fixture, we want to verify that ``wc`` gives us the right
   result:
     $ wc -l foo | awk '{ print $1 }'
     4

The above example uses the doc syntax, piping the subsequent lines to
``cat``. This is convenient for creating small test artifacts.


Directory Tests
---------------

In the above example we used ``cat`` to create the test artifact, but what if
there are too many artifacts to comfortably fit in test file? Or some of the
artifacts are binary? 

It's possible to include the artifacts as normal files or
directories, provided the test is defined as a directory. The name of the test
directory must end with ``.t`` and must include a ``run.t`` as the test script.
Everything else in that directory is treated as raw data for the test. It's not
possible to define rules using ``dune`` files in such a directory.

We convert the ``wc`` test above into a directory test ``wc.t``:

.. code:: console

   $ ls wc.t
   run.t foo.txt bar/

This defines a directory test ``wc.t`` which must include a ``run.t`` file as
the test script, with ``fool.txt`` and ``bar`` are test artifacts. We may then
access their contents in the test script ``run.t``:

.. code:: cram

   Testing wc:
     $ wc -l foo | awk '{ print $1 }'
     4
     $ wc -l $(ls bar) | awk '{ print $1 }'
     1231

Put the ``(cram)`` stanza for ``wc.t`` in the ``dune`` file in its parent
directory. Dune treats ``wc.t/dune`` as test data and ignores its stanzas.
Starting with Dune language 3.27, Dune warns when it finds a ``dune`` file next
to ``run.t``. If you enable ``(accept_alternative_dune_file_name)``, Dune also
warns about ``dune-file`` and gives it precedence when both files exist.

If the test needs this file as data, you can disable the warning in
``dune-project``:

.. code:: dune

   (warnings (dune_file_in_cram_test disabled))

If you already have a ``warnings`` stanza, add
``(dune_file_in_cram_test disabled)`` to that stanza.

.. seealso:: :doc:`(cram) stanza reference </reference/dune/cram>`

Testing an OCaml Program
------------------------

The most common testing situation involves testing an executable that is defined
in Dune. For example:

.. code:: dune

   (executable
    (name wc)
    (public_name wc))

To use this binary in the Cram test, we should depend on the binary in the test:

.. code::

   (cram
    (deps %{bin:wc}))


Sandboxing
----------

Since Cram tests often create intermediate artifacts, it's important that Cram
tests are executed in a clean environment. This is why all Cram tests are
sandboxed. To respect sandboxing, every test should specify dependency on any
artifact that might rely on using the ``deps`` field.

See :doc:`concepts/sandboxing` for details about the sandboxing mechanism.


Test Output Sanitation
----------------------

In some situations, Cram tests emit non portable or non-deterministic output. We
recommend sanitising such outputs using pipes. For example, we can scrub the
OCaml magic number using ``sed`` as follows:

.. code:: console

   $ ocamlc -config | grep "cmi_magic_number:" | sed 's/Caml.*/$SPECIAL_CODE/'
   cmi_magic_number: $SPECIAL_CODE

By default, Dune will scrub some paths from the output of the tests. The
default list of paths is:

- The ``PWD`` of the test will be replaced by ``$TESTCASE_ROOT``
- The temporary directory for the current script will be replaced by ``$TMPDIR``

To add additional paths to this sanitation mechanism, it's sufficient to modify
the standard BUILD_PATH_PREFIX_MAP_ environment variable. For example:

.. code:: console

   $ export BUILD_PATH_PREFIX_MAP="HOME=$HOME:$BUILD_PATH_PREFIX_MAP"
   $ echo $HOME
   $HOME

Note: Unlike Dune's version of Cram, the original specification for Cram
supports regular expression and glob filtering for matching output. We chose
not to implement this feature because it breaks the test, diff, and accept cycle.
With regex or glob matching, the output must now be manually inspected and
possibly updated. We consider the postprocessing approach described here as
superior and will not introduce output matchers.

.. _ppx_inline_test:       https://github.com/janestreet/ppx_inline_test
.. _ppx_expect:            https://github.com/janestreet/ppx_expect
.. _qtest:                 https://github.com/vincent-hugot/qtest
.. _patdiff:               https://github.com/janestreet/patdiff
.. _cram:                  https://bitheap.org/cram/
.. _BUILD_PATH_PREFIX_MAP: https://reproducible-builds.org/specs/build-path-prefix-map/
