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

Adding Melange support to Dune libraries is done as follows:

- ``(modes melange)``: adding ``melange`` to  ``modes`` is required. This
  field also supports the :doc:`reference/ordered-set-language`.

- ``(melange.runtime_deps <deps>)``: optionally, define any runtime dependencies
  using ``melange.runtime_deps``. This field is analog to the ``runtime_deps``
  field used in ``melange.emit`` stanzas.

- ``(melange.flags <flags>)``: optionally, specify the flags passed to ``melc``
  independently of the shared ``flags``. This field is available since Dune
  3.26 and can also be set in :doc:`/reference/dune/env` stanzas. It uses the
  :doc:`reference/ordered-set-language`, like the ``compile_flags`` field in
  ``melange.emit`` stanzas.

  ``:standard`` inherits Melange flags from the environment. If this field
  is omitted, the library inherits its environment's Melange configuration,
  falling back to the shared ``flags`` when no ``melange.flags`` is set.

  The older field, ``melange.compile_flags``, remains supported and keeps
  appending its flags to the shared ``flags``. It is deprecated in Dune
  language 3.26 and later. The two fields cannot be used together in the same
  configuration.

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
