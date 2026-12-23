.. _rocq:

******************************
The Rocq Prover Build Language
******************************

.. TODO(diataxis)

   This looks like there are several components in there:

   - reference info for stanzas and variables
   - tutorials (the examples part)

Introduction
------------

Dune can build Rocq theories and plugins with additional support for extraction
and ``.mlg`` file preprocessing.

A *Rocq theory* is a collection of ``.v`` files that define Rocq modules whose
names share a common prefix. The module names reflect the directory hierarchy.

Rocq theories may be defined using :ref:`rocq.theory<rocq-theory>` stanzas, or be
auto-detected by Dune by inspecting Rocq's install directories.

A *Rocq plugin* is an OCaml :doc:`/reference/dune/library` that Rocq can
load dynamically at runtime. Plugins are typically linked with the Rocq OCaml
API.

Rocq plugins need to be "public" libraries in Dune's terminology, that
is to say, they must declare a ``public_name`` field; this is
necessary as they are located using ``ocamlfind``.

A *Rocq project* is an informal term for a
:doc:`/reference/dune-project/index` containing a collection of Rocq
theories and plugins.

The ``.v`` files of a theory need not be present as source files. They may also
be Dune targets of other rules.

To enable Rocq support in a Dune project, specify the :ref:`Rocq language
version<rocq-lang>` in the :doc:`/reference/dune-project/index` file. For
example, adding

.. code:: dune

    (using rocq 0.15)

to a :doc:`/reference/dune-project/index` file enables using the
``rocq.theory`` stanza and other ``rocq.*`` stanzas. See the :ref:`Dune Rocq
language<rocq-lang>` section for more details.

.. _rocq-theory:

rocq.theory
-----------

The Rocq theory stanza is very similar in form to the OCaml
:doc:`/reference/dune/library` stanza:

.. code:: dune

    (rocq.theory
     (name <module_prefix>)
     (public_name <findlib_package>)
     (package <package>)
     (synopsis <text>)
     (enabled_if <blang expression>)
     (boot)
     (modules <ordered_set_lang>)
     (plugins <ocaml_plugins>)
     (flags <rocq_flags>)
     (modules_flags <flags_map>)
     (legacy_install)
     (generate_project_file)
     (rocqdep_flags <rocqdep_flags>)
     (rocqdoc_flags <rocqdoc_flags>)
     (rocqdoc_header <rocqdoc_header>)
     (rocqdoc_footer <rocqdoc_footer>)
     (timing <blang expression>)
     (profiling <blang expression>)
     (no_corelib)
     (mode <rocq_build_mode>)
     (theories <rocq_theories>))

The stanza builds all the ``.v`` files in the given directory and its
subdirectories if the :ref:`include-subdirs <include-subdirs-rocq>` stanza is
present.

When a ``.v`` file has a corresponding ``.expected`` file, Rocq's standard
output is captured instead of being output to the terminal, and the output is
diffed with the ``.expected`` file as part of the ``runtest`` alias. When the
output differs, it can be promoted as with, e.g., cram tests.

Every output test also creates an alias based on the name of its ``.expected``
file. For example, the output test ``foo.expected`` creates the alias
``foo.diff`` and can be run with ``dune build @foo.diff``.

(Appeared in :ref:`Rocq lang 0.12<rocq-lang>`)

For usage of this stanza, see the :ref:`rocq-examples`.

The semantics of the fields are:

.. describe:: (name <module_prefix>)

   Sets the module prefix under which Rocq compiles the theory (Rocq's ``-R``
   option). The prefix is a dot-separated list of valid Rocq module names.

   For example, with ``(name foo.Bar)``, the modules are named
   ``foo.Bar.module1``, ``foo.Bar.module2``, and so on. Modules in the theory
   don't see the ``foo.Bar`` prefix as they would in a ``wrapped`` OCaml
   library.

   Dune installs a theory named ``foo.Bar`` under ``foo/Bar``. Different
   theories can share part of a module path, as in ``foo.Bar`` and ``foo.Baz``.
   See the :ref:`multi-theory project example <rocq-example-multi-theory>`.

.. describe:: (modules <modules>)

   Selects the modules to include in the theory using the
   :doc:`/reference/ordered-set-language`. Use Rocq notation for module names:
   for example, write ``A.b`` for ``A/b.v``.

.. describe:: (public_name <findlib_package>)

   Exposes the theory as the Findlib package ``<findlib_package>``. The
   ``name`` field still gives the Rocq logical path, while ``public_name`` is
   the package name used by downstream ``(theories ...)`` dependencies and
   Rocq's ``-package`` option.

   Dune installs theory files in the new Rocq Findlib layout, under the public
   package directory's ``rocq.d`` subdirectory, and emits META metadata
   including the theory's ``rocqpath``.

   .. versionadded:: 3.26

.. describe:: (package <package>)

   Makes the theory public and installs its sources and compiled files as
   part of the named package in the current project. The :ref:`build mode
   <rocq-theory-mode>` determines which files Dune installs.

   Starting with :ref:`Rocq lang 0.15<rocq-lang>`, ``public_name`` subsumes
   ``package`` in the same spirit as OCaml libraries: it determines the package
   the public theory belongs to, but ``package`` may still be kept for
   migration. Without ``public_name``, Dune installs non-boot theories under
   ``lib/coq/user-contrib`` using the module prefix as the directory path.

.. describe:: (legacy_install)

   Additionally installs a ``public_name`` theory using the legacy
   ``coq/user-contrib/<module_prefix>`` layout. This is intended for migration
   and is available since Rocq lang 0.15.

.. _rocq-theory-flags:

.. describe:: (flags <rocq_flags>)

   Passes command-line options to ``rocq c``. ``:standard`` takes its value
   from ``(rocq (flags <flags>))`` in the active :doc:`/reference/dune/env`
   profile. See :ref:`rocq-env`.

.. describe:: (modules_flags <flags_map>)

   Overrides compiler flags for individual modules. Each pair consists of a
   Rocq module name and a list of flags. Here, ``:standard`` refers to the
   effective flags for the theory. For example, to remove the default ``-q``
   flag for ``bar`` only:

   .. code:: dune

      (rocq.theory
       (name Foo)
       (modules_flags
        (bar (:standard \ -q))))

   To add flags without losing the theory's flags, use
   ``(:standard <flag1> <flag2> ...)``.

.. describe:: (rocqdep_flags <rocqdep_flags>)

   Passes extra flags to ``rocq dep``. ``:standard`` comes from
   :ref:`rocqdep_flags in env <rocq-env-dep-flags>`. Use this field only for
   temporary changes, such as disabling ``rocq dep`` warnings.

.. describe:: (rocqdoc_flags <rocqdoc_flags>)

   Passes extra flags to ``rocq doc``. ``:standard`` comes from
   :ref:`rocqdoc_flags in env <rocq-env-doc-flags>`. Dune passes ``--html``
   or ``--latex`` separately depending on the target. See
   :ref:`Rocq Documentation <rocqdoc>`.

.. describe:: (rocqdoc_header <file>)

   Passes the file to ``rocq doc`` with ``--with-header`` to customize the
   header of the generated HTML pages.

.. describe:: (rocqdoc_footer <file>)

   Passes the file to ``rocq doc`` with ``--with-footer`` to customize the
   footer of the generated HTML pages.

.. describe:: (timing <blang expression>)

   Enables per-command timing when the
   :doc:`Boolean expression </reference/boolean-language>` evaluates to
   ``true``. Overrides the :ref:`timing setting <rocq-env-timing>` in the
   active ``env`` profile.

   .. versionadded:: 3.26

.. describe:: (profiling <blang expression>)

   Enables profiling when the
   :doc:`Boolean expression </reference/boolean-language>` evaluates to
   ``true``. Overrides the :ref:`profiling setting <rocq-env-profiling>` in
   the active ``env`` profile.

   .. versionadded:: 3.26

.. _rocq-theory-no-corelib:

.. describe:: (no_corelib)

   Disables Dune's automatic ``Corelib`` handling. Dune neither adds
   ``Corelib`` as an implicit dependency nor imports ``Corelib.Init.Prelude``
   by default. See :ref:`rocq-stdlib`.

   .. versionadded:: 3.24

   .. note::

      When upgrading to Rocq language 0.14, replace ``(stdlib no)`` with
      ``(no_corelib)`` and remove ``(stdlib yes)``.

.. _rocq-theory-plugins:

.. describe:: (plugins <ocaml_plugins>)

   Lists the OCaml plugins the theory depends on by their public library
   names. Dune passes the flags needed for ``rocq dep`` and ``rocq c`` to
   find these libraries.

.. _rocq-theory-theories:

.. describe:: (theories <rocq_theories>)

   Lists the theories this theory depends on, whether installed globally or
   defined in the current workspace. In Rocq lang 0.15 and later, these are
   Findlib package names. If a package is provided by a theory in the workspace,
   Dune uses its internal dependency graph and passes explicit ``-Q`` and ``-I``
   flags as before. Otherwise, Dune passes ``-package <pkg>`` to Rocq, letting
   Rocq Findlib metadata provide the transitive load path.

   In earlier Rocq language versions, these remain Rocq logical paths for
   backwards compatibility. Dune checks that the theories are available and
   registers them with Rocq. See
   :ref:`Locating Theories <rocq-locating-theories>`.

.. _rocq-theory-mode:

.. describe:: (mode <mode>)

   Selects which Rocq objects to build. By default, Dune builds ``.vo`` and
   ``.glob`` files. If Rocq's native compiler setting is ``yes`` or
   ``ondemand``, Dune also builds native ``.cmxs`` files.

   Use ``(mode vo)`` to disable native compilation, which can speed up the
   build. Use ``(mode vos)`` to build ``.vos`` interface files instead,
   skipping proof checking.

.. describe:: (generate_project_file)

   Generates a ``_RocqProject`` file in the theory's directory and promotes
   it to the source tree. Editors can use this file as an alternative to
   ``dune rocq top``. Run ``dune build @rocqproject`` to update and promote
   all such files.

   This field is incompatible with ``modules_flags``. Only one theory per
   directory can use it.

.. describe:: (synopsis <text>)

   Provides a short description of the theory.

.. describe:: (enabled_if <blang expression>)

   Dune generates build and install rules for the theory only when the
   :doc:`Boolean expression </reference/boolean-language>` evaluates to
   ``true``. The default is ``true``.

.. describe:: (boot)

   Marks this theory as the core library that provides the prelude (see
   :ref:`rocq-stdlib`). A boot theory cannot depend on other Rocq theories.

Rocq Dependencies
~~~~~~~~~~~~~~~~~

When a Rocq file ``a.v`` depends on another file ``b.v``, Dune is able to build
them in the correct order, even if they are in separate theories. Under the
hood, Dune uses ``rocq dep`` to resolve these dependencies, which is why it is
called once per theory.

.. _rocqdoc:

Rocq Documentation
~~~~~~~~~~~~~~~~~~

Given a :ref:`rocq-theory` stanza with ``name A``, Dune will produce two
*directory targets*, ``A.html/`` and ``A.tex/``. HTML or LaTeX documentation for
a Rocq theory may then be built by running ``dune build A.html`` or ``dune build
A.tex``, respectively (if the :doc:`dune file </reference/dune/index>` for the
theory is the current directory).

There are also two aliases :doc:`/reference/aliases/doc` and ``@doc-latex``
that will respectively build the HTML or LaTeX documentation when called. These
will determine whether or not Dune passes a ``--html`` or ``--latex`` flag to
``rocq doc``.

Further flags can also be configured using the ``(rocqdoc_flags)`` field in the
``rocq.theory`` stanza. These will be passed to ``rocq doc`` and the default
value is ``:standard`` which is ``--toc``. Extra flags can therefore be passed
by writing ``(rocqdoc_flags :standard --body-only)`` for example.

When building the HTML documentation, flags ``(rocqdoc_header)`` and
``(rocqdoc_footer)`` can also be used to configure a custom HTML header or
footer respectively.

.. _include-subdirs-rocq:

Recursive Qualification of Modules
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

If you add:

.. code:: dune

    (include_subdirs qualified)

to a :doc:`/reference/dune/index` file, Dune considers all the modules in
the directory and its subdirectories, adding a prefix to the module name in the
usual Rocq style for subdirectories. For example, file ``A/b/C.v`` becomes the
module ``A.b.C``.

.. _rocq-locating-theories:

How Dune Locates and Builds theories
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Dune organises its knowledge about Rocq theories in 3 databases:

- Scope database: A Dune *scope* is a part of the project sharing a single
  common ``dune-project`` file. In a single scope, any theory in the database
  can depend on any other theory in that database as long as their visibilities
  are compatible. A public theory for example cannot depend on a private
  theory.

- Public theory database: The set of all scopes that Dune knows about is termed
  a *workspace*. Only public theories coming from scopes are added to the
  database of all public theories in the current workspace.

  The public theory database allows theories to depend on theories that are in
  a different scope. Thus, you can depend on theories belonging to another
  :doc:`/reference/dune-project/index` as long as they share a common
  scope under another :doc:`/reference/dune-project/index` file or a
  :doc:`/reference/dune-workspace/index` file.

  Doing so is usually as simple as placing a Rocq project within the scope of
  another. This process is termed *composition*. See the :ref:`interproject
  composition<rocq-example-interproject-theory>` example.

  Inter-project composition allows Dune to compute module dependencies using a
  fine granularity. In practice, this means that Dune will only build the parts
  of a depended theory that are needed by your project.

- Installed theory database: If a theory cannot be found in the list of
  workspace-public theories, Dune will try to locate the theory in the list of
  installed locations Rocq knows about.

  This list is built using the output of ``rocq c --config``. That command
  reports the Rocq library root path under the key ``ROCQLIB`` (note: this key
  is still named ``COQLIB`` in current Rocq releases and will eventually be
  renamed). Each path under ``ROCQLIB/user-contrib`` is scanned to build the 
  database of installed theories.

  If the ``ROCQPATH`` environment variable is set, its paths are also scanned
  for installed theories. This is useful for theories installed outside the
  standard ``user-contrib`` location.

  Note that, for backwards compatibility purposes, installed theories do not
  have to be installed or built using Dune. Dune tries to infer the name of the
  theory from the installed layout. This is ambiguous in the sense that a
  file-system layout of `a/b` will provide theory names ``a`` and ``a.b``.

  Resolving this ambiguity in a backwards-compatible way is not possible, but
  future versions of Dune Rocq support will provide a way to improve this.

  Rocq's core library gets a special status in Dune. The location at
  ``ROCQLIB/theories`` will be assigned an entry with the theory name
  ``Corelib``, and added to the dependency list implicitly. This can be
  disabled with the ``(no_corelib)`` field in the ``rocq.theory`` stanza.
  Even if disabled, the ``Corelib`` theory is still available as an explicit
  dependency that can be added to the ``theories`` field.

  Note that ``Stdlib`` is a *separate* installed theory and is never added
  implicitly. To use ``Stdlib`` modules, add ``(theories Stdlib)`` to your
  stanza regardless of the ``(no_corelib)`` setting.

The databases above are used to locate a theory dependencies. Note that Dune has
a complete global view of every file involved in the compilation of your theory
and will therefore rebuild if any changes are detected.

.. _rocq-public-private-theory:

Public and Private Theories
~~~~~~~~~~~~~~~~~~~~~~~~~~~

A *public theory* is a :ref:`rocq-theory` stanza that is visible outside the
scope of a :doc:`/reference/dune-project/index` file.

A *private theory* is a :ref:`rocq-theory` stanza that is limited to the scope
of the :doc:`/reference/dune-project/index` file it is in.

A private theory may depend on both private and public theories; however, a
public theory may only depend on other public theories.

By default, all :ref:`rocq-theory` stanzas are considered private by Dune. In
order to make a private theory into a public theory, either the ``(package )``
field or the ``(public_name )`` field must be specified. For new Rocq projects,
``public_name`` is preferred because it gives the Findlib package name used by
Rocq's ``-package`` option.

.. code:: dune

  (rocq.theory
   (name private_theory))

  (rocq.theory
   (name private_theory)
   (package rocq-public-theory))

Limitations
~~~~~~~~~~~

- ``.v`` files always depend on the native OCaml version of the Rocq binary and
  its plugins, unless the natively compiled versions are missing.

.. _limitation-mlpack:

- A ``foo.mlpack`` file must the present in directories of locally defined
  plugins for things to work. ``rocq dep``, which is used internally by Dune,
  will recognize a plugin by looking at the existence of an ``.mlpack`` file,
  as it cannot access (for now) Dune's library database. This is a limitation
  of ``rocq dep``. See the :ref:`example plugin<rocq example plugin>` or the
  `this template <https://github.com/ejgallego/rocq-plugin-template>`_.

  This limitation will be lifted soon, as newer versions of ``rocq dep`` can
  use findlib's database to check the existence of OCaml libraries.

.. _rocq-lang:

Rocq Language Version
~~~~~~~~~~~~~~~~~~~~~

The Rocq lang can be modified by adding the following to a
:doc:`/reference/dune-project/index` file:

.. code:: dune

    (using rocq 0.15)

The supported Rocq language versions (not the version of Rocq) are:

- ``0.11``: Support for the Rocq Prover; most important changes are:

  + all deprecated features in ``(lang coq 0.10)`` have been removed.
  + Dune won't install .cmxs files in user-contrib (along .vo files) anymore.
  + ``(mode native)`` is not allowed anymore. It is the default if Rocq was
    configured with native compute enabled.
  + ``COQPATH`` is not recognized anymore, use ``ROCQPATH``.
- ``0.12``: Support for output tests.
- ``0.13``: ``rocq.extraction`` now uses ``extracted_files`` instead of
  ``extracted_modules``, supporting extraction to languages other than OCaml.
- ``0.14``: ``(stdlib ...)`` was replaced by ``(no_corelib)``.
- ``0.15``: ``rocq.theory`` supports ``public_name`` and the Rocq Findlib
  installation layout. The ``theories`` field is interpreted as Findlib package
  names, and ``legacy_install`` can be used to additionally install under
  ``coq/user-contrib``. This language version requires Rocq 9.3 or newer,
  which provides the ``-package`` option.

.. _rocq-lang-1.0:

Rocq Language Version 1.0
~~~~~~~~~~~~~~~~~~~~~~~~~

Guarantees with respect to stability are not yet provided, but we
intend that the ``(0.15)`` version of the language becomes ``1.0``.
The ``1.0`` version of Rocq lang will commit to a stable set of
functionality. All the features below are expected to reach ``1.0``
unchanged or minimally modified.

.. _rocq-stdlib:

The Rocq Standard Library
~~~~~~~~~~~~~~~~~~~~~~~~~

Rocq's standard library is divided into two separately-installed theories:

- **Corelib**: The core prelude, providing fundamental data types and basic
  logic. Corresponds to the path ``ROCQLIB/theories`` in the Rocq installation.
  See `The Rocq Reference Manual
  <https://rocq-prover.org/doc/master/refman/language/coq-library.html#the-prelude>`_
  for more information on the contents of this library.

  By default, Dune adds ``Corelib`` as an implicit dependency and automatically
  imports ``Corelib.Init.Prelude``. This makes basic syntax and types available
  without any explicit ``Require``. Add ``(no_corelib)`` to disable both the
  implicit dependency and the default prelude import.

  In Rocq language 0.13 and earlier, this setting was written as
  ``(stdlib no)``. When upgrading to Rocq language 0.14, replace
  ``(stdlib no)`` with ``(no_corelib)`` and remove ``(stdlib yes)``.

  .. code:: dune

    ; Rocq language 0.13 and earlier
    (rocq.theory
     (name MyTheory)
     (stdlib no))

    ; Rocq language 0.14 and later
    (rocq.theory
     (name MyTheory)
     (no_corelib))

- **Stdlib**: The standard library, providing additional modules such as
  ``Strings``, ``ZArith``, ``Lists``, etc. This is a regular installed theory,
  typically named ``Stdlib`` in the ``user-contrib`` directory. See
  `Rocq Stdlib <https://github.com/rocq-prover/stdlib>`_ for more information.

  .. warning:: ``Stdlib`` is *never* added implicitly regardless of
    the ``(no_corelib)`` setting. Use ``(theories Stdlib)`` to add ``Stdlib``.

.. _rocq-extraction:

rocq.extraction
---------------

Rocq may be instructed to *extract* sources as part of the compilation
process by using the ``rocq.extraction`` stanza:

.. code:: dune

   (rocq.extraction
    (prelude <name>)
    (extracted_files <filenames>)
    <optional-fields>)

.. describe:: (prelude <name>)

   Names the Rocq module that contains the extraction commands. Write the
   name without the ``.v`` extension.

.. describe:: (extracted_files <filenames>)

   Lists the files Dune expects extraction to produce. Include each file's
   extension, for example OCaml (``.ml``, ``.mli``), Haskell (``.hs``), or
   Scheme (``.scm``).
   The files are produced in the directory of the stanza, so each name must be
   a plain file name without a directory.

   .. versionadded:: 3.23

   .. note::

      Rocq language 0.12 and earlier used ``extracted_modules`` with bare
      module names and expected both a ``.ml`` and a ``.mli`` file for each.
      When upgrading, replace ``(extracted_modules M1 ... Mn)`` with
      ``(extracted_files M1.ml M1.mli ... Mn.ml Mn.mli)``.

The following optional fields also appear in :ref:`rocq-theory`. Here they
apply to the module named by ``prelude``.

.. describe:: (rocq.extraction (flags <rocq_flags>))

   See :ref:`flags in rocq.theory <rocq-theory-flags>`.

.. describe:: (rocq.extraction (no_corelib))

   Disables the default prelude import. Unlike
   :ref:`no_corelib in rocq.theory <rocq-theory-no-corelib>`, this field
   leaves the boot theory as a dependency when available.

.. describe:: (rocq.extraction (theories <rocq_theories>))

   See :ref:`theories in rocq.theory <rocq-theory-theories>`.

.. describe:: (rocq.extraction (plugins <ocaml_plugins>))

   See :ref:`plugins in rocq.theory <rocq-theory-plugins>`.

.. describe:: (mode <rocq_build_mode>)

   Selects the build mode (``vo`` or ``vos``) for the Rocq source named by
   ``prelude``. See :ref:`mode in rocq.theory <rocq-theory-mode>`.

The extracted sources can then be used in ``executable`` or ``library`` stanzas
as any other sources.

Note that the sources are extracted to the directory where the ``prelude`` file
lives. Thus the common placement for the ``OCaml`` stanzas is in the same
:doc:`/reference/dune/index` file.

**Warning**: using Rocq's ``Cd`` command to work around problems with the output
directory is not allowed when using extraction from Dune. Moreover the ``Cd``
command has been deprecated in Coq 8.12.

.. _rocq-pp:

rocq.pp
-------

Authors of Rocq plugins often need to write ``.mlg`` files to extend the Rocq
grammar. Such files are preprocessed using the ``rocq pp-mlg`` subcommand. To
help plugin authors avoid writing boilerplate, we provide a ``(rocq.pp ...)``
stanza:

.. code:: dune

    (rocq.pp
     (modules <ordered_set_lang>))

.. describe:: (modules <ordered_set_lang>)

   Selects the files to preprocess with ``rocq pp-mlg`` using the
   :doc:`/reference/ordered-set-language`. Write filenames without the
   ``.mlg`` extension. The default, ``:standard``, selects all ``.mlg``
   files in the current directory.

.. _rocq-examples:

Examples of Rocq Projects
-------------------------

Here we list some examples of some basic Rocq project setups in order.

.. _rocq-example-simple:

Simple Project
~~~~~~~~~~~~~~

Let us start with a simple project. First, make sure we have a
:doc:`/reference/dune-project/index` file with a :ref:`Rocq
lang<rocq-lang>` stanza present:

.. code:: dune

  (lang dune {{latest}})
  (using rocq 0.14)

Next we need a :doc:`/reference/dune/index` file with a :ref:`rocq-theory`
stanza:

.. code:: dune

  (rocq.theory
   (name myTheory))


Finally, we need a Rocq ``.v`` file which we name ``A.v``:


.. code:: coq

  (** This is my def *)
  Definition mydef := nat.

Now we run ``dune build``. After this is complete, we get the following files:

.. code::

  .
  ├── A.v
  ├── _build
  │   ├── default
  │   │   ├── A.glob
  │   │   ├── A.v
  │   │   └── A.vo
  │   └── log
  ├── dune
  └── dune-project

.. _rocq-example-multi-theory:

Multi-Theory Project
~~~~~~~~~~~~~~~~~~~~

Here is an example of a more complicated setup:

.. code::

  .
  ├── A
  │   ├── AA
  │   │   └── aa.v
  │   ├── AB
  │   │   └── ab.v
  │   └── dune
  ├── B
  │   ├── b.v
  │   └── dune
  └── dune-project

Here are the :doc:`/reference/dune/index` files:

.. code:: dune

  ; A/dune
  (include_subdirs qualified)
  (rocq.theory
   (name A))

  ; B/dune
  (rocq.theory
   (name B)
   (theories A))

Notice the ``theories`` field in ``B`` allows one :ref:`rocq-theory` to depend on
another. Another thing to note is the inclusion of the
:doc:`/reference/dune/include_subdirs` stanza. This allows our theory to
have :ref:`multiple subdirectories<include-subdirs-rocq>`.

Here are the contents of the ``.v`` files:

.. code:: coq

  (* A/AA/aa.v is empty *)

  (* A/AB/ab.v *)
  Require Import AA.aa.

  (* B/b.v *)
  From A Require Import AB.ab.

This causes a dependency chain ``b.v -> ab.v -> aa.v``. Now we might be
interested in building theory ``B``, so all we have to do is run ``dune build
B``. Dune will automatically build the theory ``A`` since it is a dependency.

.. _rocq-example-interproject-theory:

Composing Projects
~~~~~~~~~~~~~~~~~~

To demonstrate the composition of Rocq projects, we can take our previous two
examples and put them in project which has a theory that depends on theories in
both projects.

.. code::

  .
  ├── CombinedWork
  │   ├── comb.v
  │   └── dune
  ├── DeeperTheory
  │   ├── A
  │   │   ├── AA
  │   │   │   └── aa.v
  │   │   ├── AB
  │   │   │   └── ab.v
  │   │   └── dune
  │   ├── B
  │   │   ├── b.v
  │   │   └── dune
  │   ├── Deep.opam
  │   └── dune-project
  ├── dune-project
  └── SimpleTheory
      ├── A.v
      ├── dune
      ├── dune-project
      └── Simple.opam

The file ``comb.v`` looks like:

.. code:: coq

  (* Files from DeeperTheory *)
  From A.AA Require Import aa.
  (* In Rocq, partial prefixes for theory names are enough *)
  From A Require Import ab.
  From B Require Import b.

  (* Files from SimpleTheory *)
  From myTheory Require Import A.

We are referencing Rocq modules from all three of our previously defined
theories.

Our :doc:`/reference/dune/index` file in ``CombinedWork`` looks like:

.. code:: dune

  (rocq.theory
   (name Combined)
   (theories myTheory A B))

As you can see, there are dependencies on all the theories we mentioned.

All three of the theories we defined before were *private theories*. In order to
depend on them, we needed to make them *public theories*. See the section on
:ref:`rocq-public-private-theory`.

Composing With Installed Theories
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

We can also compose with theories that are installed. If we wanted to have a
theory that depends on the Rocq theory ``mathcomp.ssreflect`` we can add the
following to our stanza:

.. code:: dune

  (rocq.theory
   (name my_mathcomp_theory)
   (theories mathcomp.ssreflect))

Note that ``mathcomp`` on its own would also work, since there would be a
``matchcomp`` directory in ``user-contrib``, however it would not compose
locally with a ``rocq.theory`` stanza with the ``mathcomp.ssreflect`` name (in
case one exists). So it is advisable to use the actual theory name. Dune is not
able to validate theory names that have been installed since they do not include
their Dune metadata.

Building Documentation
~~~~~~~~~~~~~~~~~~~~~~

Following from our last example, we might wish to build the HTML documentation
for ``A``. We simply do ``dune build A/A.html/``. This will produce the
following files:

.. code::

  A
  ├── AA
  │   ├── aa.glob
  │   ├── aa.v
  │   └── aa.vo
  ├── AB
  │   ├── ab.glob
  │   ├── ab.v
  │   └── ab.vo
  └── A.html
      ├── A.AA.aa.html
      ├── A.AB.ab.html
      ├── rocqdoc.css
      ├── index.html
      └── toc.html

We may also want to build the LaTeX documentation of the theory ``B``. For this
we can call ``dune build B/B.tex/``. If we want to build all the HTML
documentation targets, we can use the :doc:`/reference/aliases/doc` alias as in
``dune build @doc``. If we want to build all the LaTeX documentation then we
use the ``@doc-latex`` alias instead.

.. _rocq example plugin:

Rocq Plugin Project
~~~~~~~~~~~~~~~~~~~

Let us build a simple Rocq plugin to demonstrate how Dune can handle this setup.

.. code::

  .
  ├── dune-project
  ├── src
  │   ├── dune
  │   ├── hello_world.ml
  │   ├── my_plugin.mlpack
  │   └── syntax.mlg
  └── theories
      ├── dune
      └── UsingMyPlugin.v

Our :doc:`/reference/dune-project/index` will need to have a package for
the plugin to sit in, otherwise Rocq will not be able to find it.

.. code:: dune

  (lang dune {{latest}})
  (using rocq 0.14)

  (package
   (name my-rocq-plugin)
   (synopsis "My Rocq Plugin")
   (depends rocq-core))

Now we have two directories, ``src/`` and ``theories/`` each with their own
:doc:`/reference/dune/index` file. Let us begin with the plugin
:doc:`/reference/dune/index` file:

.. code:: dune

  (library
   (name my_plugin)
   (public_name my-rocq-plugin.plugin)
   (synopsis "My Rocq Plugin")
   (flags :standard -rectypes -w -27)
   (libraries rocq-core.vernac))

  (rocq.pp
   (modules syntax))

Here we define a library using the :doc:`/reference/dune/library` stanza.
Importantly, we declared which external libraries we rely on and gave the
library a ``public_name``, which Rocq will use to identify the plugin.

The :ref:`rocq-pp` stanza allows ``src/syntax.mlg`` to be preprocessed, which for
reference looks like:

.. code:: ocaml

  DECLARE PLUGIN "my-rocq-plugin.plugin"

  VERNAC COMMAND EXTEND Hello CLASSIFIED AS QUERY
  | [ "Hello" ] -> { Feedback.msg_notice Pp.(str Hello_world.hello_world) }
  END

Together with ``hello_world.ml``:

.. code:: ocaml

  let hello_world = "hello world!"

They make up the plugin. There is one more important ingredient here and that is
the ``my_plugin.mlpack`` file, needed to signal ``rocq dep`` the existence of
``my_plugin`` in this directory. An empty file suffices. See :ref:`this note on
.mlpack files<limitation-mlpack>`.

The file for ``theories/`` is a standard :ref:`rocq-theory` stanza with an
included ``libraries`` field allowing Dune to see ``my-rocq-plugin.plugin`` as a
dependency.

.. code:: dune

  (rocq.theory
   (name MyPlugin)
   (package my-rocq-plugin)
   (plugins my-rocq-plugin.plugin))

Finally, our .v file will look something like this:

.. code:: coq

  Declare ML Module "my-rocq-plugin.plugin".

  Hello.

Running ``dune build`` will build everything correctly.

.. _running-rocq-top:

Running a Rocq Toplevel
-----------------------

Dune supports running a Rocq toplevel binary such as ``rocq top``, which is
typically used by editors such as RocqIDE or Proof General to interact with Rocq.

The following command:

.. code:: console

   $ dune rocq top <file> -- <args>

runs a Rocq toplevel (``rocq top`` by default) on the given Rocq file ``<file>``,
after having recompiled its dependencies as necessary. The given arguments
``<args>`` are forwarded to the invoked command. For example, this can be used
to pass a ``-emacs`` flag to ``rocq top``.

A different toplevel can be chosen with ``dune rocq top --toplevel CMD <file>``.
Note that using ``--toplevel echo`` is one way to observe what options are
actually passed to the toplevel. These options are computed based on the options
that would be passed to the Rocq compiler if it was invoked on the Rocq file
``<file>``.

In certain situations, it is desirable to not rebuild dependencies for ``.v``
files but still pass the correct flags to the toplevel. For this reason, a
``--no-build`` flag can be passed to ``dune rocq top`` which will skip any
building of dependencies.

Limitations
~~~~~~~~~~~

* Only files that are part of a stanza can be loaded in a Rocq toplevel.
* When a file is created, it must be written to the file system before the Rocq
  toplevel is started.
* When new dependencies are added to a file (via a Rocq ``Require`` vernacular
  command), it is in principle required to save the file and restart the Rocq
  toplevel process.

.. _rocq-variables:

Rocq-Specific Variables
-----------------------

There are some special variables that can be used to access data about the Rocq
configuration. These are:

- ``%{rocq:version}`` the version of Rocq.
- ``%{rocq:version.major}`` the major version of Rocq (e.g., ``9.1.2`` gives
  ``9``).
- ``%{rocq:version.minor}`` the minor version of Rocq (e.g., ``9.1.2`` gives
  ``1``).
- ``%{rocq:version.suffix}`` the suffix version of Rocq (e.g., ``9.1.2`` gives
  ``.2`` and ``9.2+rc1`` gives ``+rc1``).
- ``%{rocq:ocaml-version}`` the version of OCaml used to compile Rocq.
- ``%{rocq:rocqlib}`` the output of ``ROCQLIB`` from ``rocq c --config``.
- ``%{rocq:rocq_native_compiler_default}`` the output of
  ``ROCQ_NATIVE_COMPILER_DEFAULT`` from ``rocq c --config``.

See :doc:`concepts/variables` for more information on variables supported by
Dune.


.. _rocq-env:

Rocq Environment Fields
-----------------------

The :doc:`/reference/dune/env` stanza has a ``(rocq <rocq_fields>)`` field
with the following values for ``<rocq_fields>``:

.. describe:: (rocq (flags <flags>))

   Sets the default flags for ``rocq c`` (initially ``-q``). These become
   ``:standard`` for :ref:`flags in rocq.theory <rocq-theory-flags>` and
   ``rocq.extraction``.

.. _rocq-env-dep-flags:

.. describe:: (rocq (rocqdep_flags <flags>))

   Sets the default flags for ``rocq dep`` (initially empty). These become
   ``:standard`` for ``rocqdep_flags`` in :ref:`rocq-theory`. Changing these
   flags is discouraged.

.. _rocq-env-doc-flags:

.. describe:: (rocq (rocqdoc_flags <flags>))

   Sets the default flags for ``rocq doc`` (initially ``--toc``). These
   become ``:standard`` for ``rocqdoc_flags`` in :ref:`rocq-theory`.

.. describe:: (rocq (rocqdoc_header <file>))

   Sets the default HTML header file for ``rocq doc --with-header``. The
   ``rocqdoc_header`` field in :ref:`rocq-theory` overrides this setting.

.. describe:: (rocq (rocqdoc_footer <file>))

   Sets the default HTML footer file for ``rocq doc --with-footer``. The
   ``rocqdoc_footer`` field in :ref:`rocq-theory` overrides this setting.

.. describe:: (rocq (wrapper <program>))

   Runs Rocq build commands through ``<program>``. The first argument passed
   to the wrapper is the path to the actual ``rocq`` executable, followed by
   the arguments that would normally be passed to ``rocq``. Queries that Dune
   uses to determine the Rocq version and configuration bypass the wrapper.

   .. versionadded:: 3.26

.. _rocq-env-timing:

.. describe:: (rocq (timing <blang expression>))

   Controls whether ``rocq compile`` writes per-command timing information
   for ``foo.v`` to ``foo.v.timing`` using ``-time-file``. The default is
   ``false``.

   .. versionadded:: 3.26

.. _rocq-env-profiling:

.. describe:: (rocq (profiling <blang expression>))

   Controls whether ``rocq compile`` writes profiling information for
   ``foo.v`` to ``foo.vo.prof.json`` (``foo.vos.prof.json`` in ``vos`` mode)
   using ``-profile``. The default is ``false``.

   .. versionadded:: 3.26

``timing`` and ``profiling`` use the :doc:`/reference/boolean-language` and
allow :doc:`/concepts/variables`. An omitted field inherits its value from
the enclosing environment. Set it to ``false`` to override an inherited
setting. The corresponding fields in ``rocq.theory`` take precedence
when present. When enabled, these fields take precedence over conflicting Rocq
flags.

The output files are targets of the rule compiling ``foo.v``. You can build
them directly, and Dune keeps them in the build directory. Set these fields in
``dune-workspace``, or in a workspace file selected by ``DUNE_WORKSPACE``, to
provide defaults for the entire workspace, including when building packages
with ``dune build -p``. For example, to enable profiling only when the
``ROCQ_PROFILING`` environment variable is set to ``true``:

.. code:: dune

   (env
    (_
     (rocq
      (profiling (= %{env:ROCQ_PROFILING=false} true)))))
