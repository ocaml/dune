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

    (using rocq 0.14)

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
     (package <package>)
     (synopsis <text>)
     (enabled_if <blang expression>)
     (boot)
     (modules <ordered_set_lang>)
     (plugins <ocaml_plugins>)
     (flags <rocq_flags>)
     (modules_flags <flags_map>)
     (generate_project_file)
     (rocqdep_flags <rocqdep_flags>)
     (rocqdoc_flags <rocqdoc_flags>)
     (rocqdoc_header <rocqdoc_header>)
     (rocqdoc_footer <rocqdoc_footer>)
     (timing <blang expression>)
     (profiling <blang expression>)
     (interface_deps <ordered_set_lang>)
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

- ``<module_prefix>`` is a dot-separated list of valid Rocq module names and
  determines the module scope under which the theory is compiled (this
  corresponds to Rocq's ``-R`` option).

  For example, if ``<module_prefix>`` is ``foo.Bar``, the theory modules are
  named ``foo.Bar.module1``, ``foo.Bar.module2``, etc. Note that modules in the
  same theory don't see the ``foo.Bar`` prefix in the same way that OCaml
  ``wrapped`` libraries do.

  For compatibility, :ref:`Rocq lang 1.0<rocq-lang-1.0>` installs a theory named
  ``foo.Bar`` under ``foo/Bar``. Also note that Rocq supports composing a module
  path from different theories, thus you can name a theory ``foo.Bar`` and a
  second one ``foo.Baz``, and Dune composes these properly. See an example of
  :ref:`a multi-theory<rocq-example-multi-theory>` Rocq project for this.

- The ``modules`` field allows one to constrain the set of modules included in
  the theory, similar to its OCaml counterpart. Modules are specified in Rocq
  notation. That is to say, ``A/b.v`` is written ``A.b`` in this field.

- If the ``package`` field is present, Dune generates install rules for the
  ``.vo`` files of the theory. ``pkg_name`` must be a valid package name.

  Note that :ref:`Rocq lang 1.0<rocq-lang-1.0>` uses the Rocq install
  setup, where all packages share a common root namespace and install
  directory, ``lib/rocq/user-contrib/<module_prefix>``, as is
  customary in the Make-based Rocq package ecosystem.

  For compatibility, Dune also installs, under the ``user-contrib`` prefix, the
  ``.cmxs`` files that appear in ``<ocaml_plugins>``. This will be dropped in
  future versions.

- ``<rocq_flags>`` are passed to ``rocq c`` as command-line options.
  ``:standard`` is taken from the value set in the ``(rocq (flags <flags>))``
  field in ``env`` profile. See :doc:`/reference/dune/env` for more
  information.

- ``<flags_map>`` is a list of pairs of valid Rocq module names and a
  list of ``<rocq_flags>``. Note that if a module is present here, the
  ``:standard`` variable will be bound to the value of ``<rocq_flags>``
  effective for the theory. This way it is possible to override the
  default flags for particular files of the theory, for example:

  .. code:: dune

    (rocq.theory
      (name Foo)
      (modules_flags
        (bar (:standard \ -quiet))))


  It is more common to just use this field to *add* some particular
  flags, but that should be done using ``(:standard <flag1> <flag2>
  ...)`` as to propagate the default flags.

- ``<rocqdep_flags>`` are extra user-configurable flags passed to ``rocq dep``.
  The default value for ``:standard`` is empty. This field exists for transient
  use-cases, in particular disabling ``rocq dep`` warnings, but it should not
  be used in normal operations.

- ``<rocqdoc_flags>`` are extra user-configurable flags passed to ``rocq doc``.
  The default value for ``:standard`` is ``--toc``. The ``--html`` or
  ``--latex`` flags are passed separately depending on which mode is target.
  See the section on :ref:`Rocq Documentation<rocqdoc>` for more information.

- ``<rocqdoc_header>`` is a file passed to ``rocq doc`` using the
  ``--with-header`` option, to configure a custom HTML header for the
  generated HTML pages.

- ``<rocqdoc_footer>`` is a file passed to ``rocq doc`` using the
  ``--with-footer`` option, to configure a custom HTML footer for the
  generated HTML pages.

- ``(timing <blang expression>)`` and ``(profiling <blang expression>)``
  enable per-command timing and profiling information, respectively, when
  their :doc:`Boolean expressions </reference/boolean-language>` evaluate to
  ``true``. These fields take precedence over the corresponding fields in the
  active ``env`` profile. If omitted, the ``env`` values are used, defaulting
  to ``false``. See :ref:`rocq-env` for the output file names and details.

  .. versionadded:: 3.26

- ``(interface_deps <ordered_set_lang>)`` lists the modules of the theory
  whose compilation depends on the *interfaces* of the ``.vo`` files they
  import, rather than on their full contents. ``:standard`` stands for all the
  modules of the theory, so ``(interface_deps :standard)`` applies to every
  module and ``(interface_deps :standard \ M)`` to every module but ``M``.

  The interface of a ``.vo`` file is everything in it except the bodies of
  opaque constants, such as proofs ended with ``Qed``, which Rocq loads only
  when a command asks for them. The compiled code that ``vm_compute`` loads is
  part of the interface. With this field, a change to a proof alone
  does not recompile the modules that import the changed module, while a
  change to a statement, a transparent definition or anything else of the
  interface still does. Dune writes the interface of a module ``A`` of a
  theory with this field to ``A.vo.iface``; an imported ``.vo`` of a theory
  without the field, or of an installed theory, is depended on in full.

  Rocq records the position in the source file of each declaration in the
  interface. An edit that changes the length of a proof therefore changes the
  interface when another declaration follows the proof in the same file, and
  the importers are then recompiled. A change to the last proof of a file,
  for instance in a file that holds a single lemma, leaves the interface
  unchanged. The ``rocq compile`` option ``-command-relative-locations``,
  proposed in `rocq-prover/rocq#22973
  <https://github.com/rocq-prover/rocq/pull/22973>`_, counts positions from
  the start of each command; with it, an edit that changes the length of a
  proof or of the text between commands leaves the interface of the later
  declarations unchanged, and can be passed with ``(flags :standard
  -command-relative-locations)``.

  A module that forces the body of an imported opaque constant must not be
  listed: Dune would not recompile it when only that body changes. Commands
  that do so include ``Print Assumptions``, ``Print`` of an opaque constant,
  and plugins that read proof terms. A module that has an ``.expected`` output
  file is always compiled against the full ``.vo`` files it imports, and so is
  the ``rocq.extraction`` stanza.

  A module left out of the set depends on the full ``.vo`` files of its direct
  imports, as without this field, and on nothing more. If it forces the body
  of a constant of a module it reaches only through another import, a change
  to that body alone does not recompile it.

  .. versionadded:: 3.26

- ``(no_corelib)`` disables Dune's automatic ``Corelib`` handling. When this
  field is present, ``Corelib`` is not added as an implicit dependency and
  ``Corelib.Init.Prelude`` is not imported by default. See the section on
  :ref:`rocq-stdlib` for details.

  .. versionadded:: 3.24

  .. note::

     In Rocq language 0.13 and earlier, this setting was written as
     ``(stdlib no)``. In Rocq language 0.14 and later, ``stdlib`` was deleted:
     use ``(no_corelib)`` instead of ``(stdlib no)``, and remove
     ``(stdlib yes)`` entirely.

- If the ``plugins`` field is present, Dune will pass the corresponding flags to
  Rocq so that ``rocq dep`` and ``rocq c`` can find the corresponding OCaml
  libraries declared in ``<ocaml_plugins>``. This allows a Rocq theory to
  depend on OCaml plugins. The field must contain a public library name.

- Your Rocq theory can depend on other theories --- globally installed or defined
  in the current workspace --- by adding the theories names to the
  ``<rocq_theories>`` field. Then, Dune will ensure that the depended theories
  are present and correctly registered with Rocq.

  See :ref:`Locating Theories<rocq-locating-theories>` for more information on how
  Rocq theories are located by Dune.

- The ``<rocq_build_mode>`` field does control what Rocq objects are
  built. Allowed values are ``vo`` or ``vos``.

  By default, Dune will build Rocq's ``.vo`` and ``.glob`` files.

  If Rocq was configured with ``-native-compiler yes``, Dune will
  also build the corresponding ``cmxs`` native files.

  You may disable the compilation of native objects in this case by
  specifying ``(mode vo)``, which can bring an important speedup in some cases.

  If ``(mode vos)`` is set, Dune will instead output ``.vos``
  interface files, which skip proof checking.

- If the ``(generate_project_file)`` is present, a ``_RocqProject`` file is
  generated in the Rocq theory's directory (it is promoted to the source tree).
  This file should be suitable for editor compatibility, and it provides an
  alternative to using ``dune rocq top``. These files are attached to the
  ``@rocqproject`` alias, so ``dune build @rocqproject`` updates and promotes
  all of them. This feature is however limited in two ways: it is incompatible
  with the ``(modules_flags ...)`` field, and it cannot be used for two Rocq
  theories declared in the same directory.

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
order to make a private theory into a public theory, the ``(package )`` field
must be specified.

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

    (using rocq 0.14)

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

.. _rocq-lang-1.0:

Rocq Language Version 1.0
~~~~~~~~~~~~~~~~~~~~~~~~~

Guarantees with respect to stability are not yet provided, but we
intend that the ``(0.14)`` version of the language becomes ``1.0``.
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

- ``(prelude <name>)`` refers to the Rocq source that contains the extraction
  commands.

- ``(extracted_files <filenames>)`` is the list of files Dune expects the
  extraction to produce. Each entry is a filename with its extension, for
  example OCaml (``.ml``, ``.mli``), Haskell (``.hs``), or Scheme (``.scm``).

  .. versionadded:: 3.23


.. note::

   ``(extracted_modules <names>)`` is the predecessor to ``extracted_files``,
   available in ``(rocq 0.12)`` and below. It accepts bare module names and
   expects Dune to produce both a ``.ml`` and ``.mli`` file for each. Users
   upgrading from ``0.12`` should replace ``(extracted_modules M1 ... Mn)``
   with ``(extracted_files M1.ml M1.mli ... Mn.ml Mn.mli)``.

- ``<optional-fields>`` are ``flags``, ``no_corelib``, ``theories``,
  ``plugins``, and ``mode``. These fields have the same meaning as in
  :ref:`rocq-theory`.

.. describe:: (mode <rocq_build_mode>)

   Selects the build mode (``vo`` or ``vos``) for the Rocq source named by
   ``prelude``.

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

- ``(flags <flags>)``: The default flags passed to ``rocq c``. The default
  value is ``-q``. Values set here become the ``:standard`` value in the
  ``(rocq.theory (flags <flags>))`` field.
- ``(rocqdep_flags <flags>)``: The default flags passed to ``rocq dep``. The
  default value is empty. Values set here become the ``:standard`` value in
  the ``(rocq.theory (rocqdep_flags <flags>))`` field. As noted in the
  documentation of the ``(rocq.theory (rocqdep_flags <flags>))`` field,
  changing the ``rocq dep`` flags is discouraged.
- ``(rocqdoc_flags <flags>)``: The default flags passed to ``rocq doc``. The
  default value is ``--toc``. Values set here become the ``:standard`` value
  in the ``(rocq.theory (rocqdoc_flags <flags>))`` field.
- ``(rocqdoc_header <file>)``: The default HTML header passed to ``rocq doc``
  via the ``--with-header`` flag. Values set here become the ``:standard``
  value in the ``(rocq.theory (rocqdoc_header <file>))`` field.
- ``(rocqdoc_footer <file>)``: The default HTML footer passed to ``rocq doc``
  via the ``--with-footer`` flag. Values set here become the ``:standard``
  value in the ``(rocq.theory (rocqdoc_footer <file>))`` field.
- ``(timing <blang expression>)`` controls whether ``rocq compile`` writes
  per-command timing information for ``foo.v`` to ``foo.v.timing``, using
  ``-time-file``. The default is ``false``.

  .. versionadded:: 3.26

- ``(profiling <blang expression>)`` controls whether ``rocq compile`` writes
  profiling information for ``foo.v`` to ``foo.vo.prof.json``
  (``foo.vos.prof.json`` in ``vos`` mode), using ``-profile``. The default is
  ``false``.

  .. versionadded:: 3.26

Both fields use the :doc:`/reference/boolean-language` and allow
:doc:`/concepts/variables` in their expressions. An omitted field inherits the
setting from the enclosing environment; setting it to ``false`` overrides an
inherited setting. The corresponding fields in ``rocq.theory`` take precedence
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
