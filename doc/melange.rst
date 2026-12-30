.. _melange_main:

***********************************
JavaScript Compilation With Melange
***********************************

Introduction
============

`Melange <https://github.com/melange-re/melange>`_ compiles OCaml to
JavaScript. It produces one JavaScript file per OCaml module. Melange can
be installed with opam:

.. code:: console

   $ opam install melange

Dune can build Melange projects, and produces JavaScript files by defining a
:ref:`melange-emit` stanza. Dune libraries may also define Melange libraries by
adding ``melange`` to ``(modes ...)`` in the :doc:`/reference/dune/library`
stanza.

Melange support must be enabled in the :doc:`/reference/dune-project/index`
file:

.. code:: dune

    (using melange 1.0)

Once that's in place, you can use the Melange mode in
:doc:`/reference/dune/library` and ``melange.emit`` stanzas.

Simple Project
==============

Let's start by looking at a simple project with Melange and Dune. Subsequent
sections explain the different concepts used here in further detail.

First, make sure that the :doc:`/reference/dune-project/index` file
specifies at least version 3.20 of the Dune language, and the Melange extension
is enabled:

.. code:: dune

  (lang dune {{latest}})
  (using melange 1.0)

Next, write a :doc:`/reference/dune/index` file with a
:ref:`melange-emit` stanza:

.. code:: dune

  (melange.emit
   (target output))

Finally, add a source file to build:

.. code:: console

  $ echo 'Js.log "hello from melange"' > hello.ml

After running ``dune build @melange`` or just ``dune build``, Dune
produces the following file structure:

.. code::

  .
  ├── _build
  │   └── default
  │       └── output
  │           └── hello.js
  ├── dune
  ├── dune-project
  └── hello.ml

The resulting JavaScript can now be run:

.. code:: console

   $ node _build/default/output/hello.js
   hello from melange


Libraries
=========

Dune libraries can be compiled as OCaml libraries, Melange libraries, or both.
The selected modes control which compiler is used, and the Melange-specific
library fields let one stanza describe sources, dependencies, and preprocessing
that differ between OCaml and Melange builds.

Certain Melange-only fields are only available from Dune 3.24:

.. code:: dune

  (lang dune 3.24)
  (using melange 1.0)

Choosing Library Modes
----------------------

The ``modes`` field of the :doc:`/reference/dune/library` stanza decides which
library variants Dune builds:

- ``(modes melange)`` builds only the Melange variant of the library.

- ``(modes :standard melange)`` builds the usual OCaml variants from
  ``:standard`` and also builds a Melange variant. This is the common choice
  when one library is shared by native OCaml code and Melange code.

- ``(modes byte)`` or ``(modes :standard)`` builds only OCaml variants. Such a
  library cannot specify ``melange.libraries`` or be used as a library
  dependency of a ``melange.emit`` stanza. OCaml PPX rewriters can still
  declare ``melange.ppx_runtime_libraries`` for their Melange consumers.

The ``modes`` field supports the :doc:`/reference/ordered-set-language`.
``:standard`` contains ``byte`` and ``best``; Melange must be added explicitly.

Selecting Melange Sources
-------------------------

By default, a mixed-mode library uses the ``modules`` field for both OCaml and
Melange compilation. Source files are selected separately for each mode:

- ``foo.melange.ml`` replaces ``foo.ml`` when compiling module ``Foo`` in
  Melange mode.

- ``foo.melange.mli`` replaces ``foo.mli`` when compiling module ``Foo``'s
  interface in Melange mode.

- Reason sources and other dialects work the same way. For example,
  ``foo.melange.re`` and ``foo.melange.rei`` replace ``foo.re`` and
  ``foo.rei`` in Melange mode.

- A ``*.melange.ml`` or ``*.melange.re`` file can also define a module that
  exists only in the Melange variant, as long as that module is part of the
  Melange module set.

``:standard`` selects the modules available in each mode, so a Melange-only
source can add a module to the Melange variant even when ``melange.modules``
is omitted. Implementation and interface overrides are independent: for
example, ``foo.melange.ml`` can use the shared ``foo.mli``.

For example, this library builds ``Shared`` in both modes, but uses
``override.ml`` for OCaml and ``override.melange.ml`` for Melange:

.. code:: dune

  (library
   (name shared_with_override)
   (modes :standard melange)
   (modules shared override))

To select a different module set explicitly for Melange, use
``melange.modules``:

.. versionadded:: 3.24

.. code:: dune

  (library
   (name platform_code)
   (modes :standard melange)
   (modules common ocaml_extra)
   (melange.modules common melange_extra))

In this example, the OCaml variants contain ``Common`` and ``Ocaml_extra``.
The Melange variant contains ``Common`` and ``Melange_extra``.

``melange.modules`` uses the same
:doc:`/reference/ordered-set-language` as ``modules``. If it is omitted,
Melange compilation uses the ``modules`` field.

Mode-Specific Dependencies
--------------------------

By default, the Melange variant of a library uses the same ``libraries`` field
as the OCaml variants. Use ``melange.libraries`` when the dependencies differ:

.. versionadded:: 3.24

.. code:: dune

  (library
   (name app)
   (modes :standard melange)
   (libraries native_dep)
   (melange.libraries melange_dep))

In this example, bytecode and native compilation depend on ``native_dep``.
Melange compilation depends on ``melange_dep`` instead.

``melange.libraries`` replaces ``libraries`` for Melange compilation. An empty
``(melange.libraries)`` removes the dependencies listed in ``libraries`` from
the Melange variant. PPX runtime dependencies are still added separately.

For PPX rewriters with runtime dependencies that differ between OCaml and
Melange, use ``melange.ppx_runtime_libraries``:

.. versionadded:: 3.24

.. code:: dune

  (library
   (name my_ppx)
   (kind ppx_rewriter)
   (ppx_runtime_libraries my_ppx.native_runtime)
   (melange.ppx_runtime_libraries my_ppx.melange_runtime))

These dependencies are added to Melange code preprocessed by ``my_ppx``. The
rewriter itself is built and run with OCaml and does not need a Melange mode.
If ``melange.ppx_runtime_libraries`` is omitted, its Melange consumers use
``ppx_runtime_libraries``.

Mode-Specific Preprocessing
---------------------------

By default, the Melange variant of a library uses both ``preprocess`` and
``preprocessor_deps`` from the OCaml configuration. Use ``melange.preprocess``
when Melange needs different preprocessing:

.. versionadded:: 3.24

.. code:: dune

  (library
   (name portable_ui)
   (modes :standard melange)
   (modules shared components)
   (preprocess
    (action
     (run sh %{dep:pp_ocaml.sh} %{input-file})))
   (melange.preprocess
    (pps melange.ppx)))

``melange.preprocess`` replaces the preprocessing configuration for Melange
compilation. Its extra dependencies come only from
``melange.preprocessor_deps``, which defaults to an empty list; they do not
inherit ``preprocessor_deps``. For example:

.. versionadded:: 3.24

.. code:: dune

  (library
   (name generated)
   (modes :standard melange)
   (melange.preprocess
    (action
     (run ./pp.sh %{input-file})))
   (melange.preprocessor_deps pp.sh))

If ``melange.preprocess`` is omitted, ``melange.preprocessor_deps`` is ignored
and Melange inherits both ordinary preprocessing fields. To disable inherited
preprocessing, use ``(melange.preprocess no_preprocessing)``.

In mixed-mode libraries, generating editor configuration can still require
the ordinary ``preprocessor_deps``, even when building a Melange target.

Melange Compile Flags and Runtime Dependencies
----------------------------------------------

``melange.flags`` specifies the flags passed to ``melc`` for the Melange
variant of a library, independently of the shared ``flags``:

.. versionadded:: 3.26

.. code:: dune

  (library
   (name warning_policy)
   (modes :standard melange)
   (melange.flags :standard -w +a-70))

The field uses the :doc:`/reference/ordered-set-language`, supports
``(:include ...)`` forms, and can also be set in :doc:`/reference/dune/env`
stanzas. ``:standard`` inherits Melange flags from the environment. If this
field is omitted, the library inherits its environment's Melange configuration,
falling back to the shared ``flags`` when no ``melange.flags`` is set.

The older field, ``melange.compile_flags``, remains supported and keeps
appending its flags to the shared ``flags``. It is deprecated in Dune language
3.26 and later. The two fields cannot be used together in the same
configuration.

``melange.runtime_deps`` declares files that are needed at runtime when a
``melange.emit`` stanza depends on the library. The field is analogous to
``runtime_deps`` in ``melange.emit`` stanzas:

.. code:: dune

  (library
   (name components)
   (public_name my_package.components)
   (modes melange)
   (melange.runtime_deps ./style.css ./assets/logo.svg))

Runtime dependencies can include assets such as CSS, images, fonts, or
JavaScript files. They use the formats described in
:doc:`/concepts/dependency-spec`.

Putting the Pieces Together
---------------------------

This example combines the common patterns for a library shared by OCaml and
Melange builds:

.. code:: dune

  (library
   (name editor_mode_demo)
   (modes :standard melange)
   (modules common override dep_user)
   (melange.modules common override melange_extra dep_user)
   (libraries native_dep)
   (melange.libraries melange_dep)
   (preprocess
    (action
     (run sh %{dep:pp_ocaml.sh} %{input-file})))
   (melange.preprocess
    (action
     (run sh %{dep:pp_melange.sh} %{input-file}))))

With these source files:

.. code::

  common.ml
  override.ml
  override.melange.ml
  dep_user.ml
  melange_extra.melange.ml

OCaml compilation uses ``common.ml``, ``override.ml``, and ``dep_user.ml`` with
``native_dep`` and ``pp_ocaml.sh``. Melange compilation uses ``common.ml``,
``override.melange.ml``, ``dep_user.ml``, and
``melange_extra.melange.ml`` with ``melange_dep`` and ``pp_melange.sh``.

Add an ``app.ml`` entry point and a ``melange.emit`` stanza that depends on the
library:

.. code:: dune

  (melange.emit
   (target output)
   (libraries editor_mode_demo)
   (modules app))

Building Without Melange
------------------------

.. versionadded:: 3.25

A library can support Melange without requiring it in every opam switch.
Declare both OCaml and Melange modes, for example:

.. code:: dune

  (library
   (public_name portable)
   (modes :standard melange))

If Dune cannot find the Melange compiler, ``melc``, in the build context, it
skips the Melange variant of this library. The OCaml variants can still be
built.

When ``melc`` is available, the library retains both OCaml and Melange modes.
Libraries installed without that variant must be rebuilt and reinstalled with
``melc`` available before they can be used by Melange consumers.

This behavior is available with Dune 3.25 and later.

There are two important limits:

- A library with only ``(modes melange)`` still requires ``melc``; it is not
  silently skipped when the compiler is missing.
- Building the outputs of a ``melange.emit`` stanza still requires ``melc``.
  This includes ``@all`` when it selects those outputs. Merely declaring the
  stanza does not prevent building an unrelated OCaml target without Melange.

The OCaml variants must still have all their dependencies and preprocessors
available. This behavior does not make an unconditional ``melange`` dependency
in an opam package optional.

.. _melange-emit:

melange.emit
============

Use ``melange.emit`` to build JavaScript from your modules and the Melange
libraries they depend on. See the
:doc:`melange.emit stanza reference </reference/dune/melange_emit>` for the
syntax and all available fields.

.. _target:

Target Directory
----------------

In the default build context, ``(target output)`` in ``lib/dune`` creates
``_build/default/lib/output``. Within the target directory, JavaScript files
for your modules and private libraries mirror the source tree.

For example, consider a stanza at the workspace root:

.. code::

    ├── dune # (melange.emit (target output) (libraries lib))
    ├── app.ml
    └── lib
        ├── dune # (library (name lib) (modes melange))
        └── helper.ml

The resulting layout in ``_build/default/output`` will be as follows:

.. code::

    output
    ├── app.js
    └── lib
        ├── lib.js
        └── helper.js

.. _melange-emit-artifact-variable:

Artifact Variable
-----------------

.. versionadded:: 3.25

The ``%{melange.emit:<target-dir>}`` variable expands to the output directory
of the selected ``melange.emit`` stanza. ``<target-dir>`` is the path to the
stanza's target directory, relative to the ``dune`` file containing the
variable. Like other :ref:`artifact variables <variables-for-artifacts>`, it
adds a dependency on the stanza's outputs.

For example, suppose ``lib/dune`` contains a stanza with ``(target output)``.
In that file, ``%{melange.emit:output}`` expands to ``output/lib``. In a
``dune`` file at the workspace root, ``%{melange.emit:lib/output}`` expands to
``lib/output/lib``.

Recommended Practices
=====================

Keep Bundles Small by Reducing the Number of ``melange.emit`` Stanzas
---------------------------------------------------------------------

It is recommended to minimize the number of ``melange.emit`` stanzas
that a project defines: using multiple ``melange.emit`` stanzas will cause
multiple copies of the JavaScript files to be generated if the same libraries
are used across them. As an example:

.. code:: dune

  (melange.emit
   (target app1)
   (libraries foo))

  (melange.emit
   (target app2)
   (libraries foo))

The JavaScript artifacts for library ``foo`` will be emitted twice in the
``_build`` folder. They will be present under ``_build/default/app1``
and ``_build/default/app2``.

This can have unexpected impact on bundle size when using tools like Webpack or
Esbuild, as these tools will not be able to see shared library code as such,
as it would be replicated across the paths of the different stanzas
``target`` folders.


Faster Builds With ``subdir`` and ``dirs`` Stanzas
--------------------------------------------------

Melange libraries might be installed from the ``npm`` package repository,
together with other JavaScript packages. To avoid having Dune inspect
unnecessary folders in ``node_modules``, it is recommended to explicitly
include only the folders that are relevant for Melange builds.

This can be accomplished by combining :doc:`/reference/dune/subdir` and
:doc:`/reference/dune/dirs` stanzas in a ``dune`` file next to the
``node_modules`` folder. The :doc:`/reference/dune/vendored_dirs` stanza
can be used to avoid warnings in Melange libraries during the application
build. The :doc:`/reference/dune/data_only_dirs` stanza can be useful as
well if you need to override the build rules in one of the packages.

.. code:: dune

  (subdir
   node_modules
   (vendored_dirs reason-react)
   (dirs reason-react))

.. _melange_promote:

Promotion
=========

Some JavaScript tools expect generated files next to the original sources.
To put ``app.js`` next to ``app.ml`` in the :ref:`target directory example
<target>`, add ``(promote (until-clean))`` to the
:doc:`melange.emit stanza </reference/dune/melange_emit>`.

Even with promotion, Dune's `rule production
<https://github.com/ocaml/dune/blob/main/doc/dev/rule-streaming.md>`_ requires
a :ref:`target directory <target>`. This directory is :ref:`total <total>`:
you can export it directly from the build directory.

Design choices
=====================

Melange support in Dune follows the following design choices:

.. _total:

- :ref:`melange-emit` produces a "total" directory: the artifacts in the
  ``target`` directory contain all the JavaScript and ``runtime_deps`` assets
  necessary to run the application either through a JS framework, a bundler, or
  otherwise a deployment (excluding external dependencies installed via a JS
  package manager). The structure is designed such that relative paths and
  dependencies work out of the box relative to their paths in the source tree,
  before compilation.
- public libraries are compiled to ``%{target}/node_modules/%{lib_name}`` such
  that the `resolution algorithm
  <https://nodejs.org/api/modules.html#all-together>`_ works to resolve Melange
  libraries from compiled JS code.
- Dune copies JavaScript output to the source tree only when you request
  :ref:`promotion <melange_promote>`.
