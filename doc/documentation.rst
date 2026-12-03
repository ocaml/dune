.. _documentation:

************************
Generating Documentation
************************

.. TODO(diataxis)

   Split between:

   - A "generating API documentation" how-to guide
   - Some reference documentation

Prerequisites
=============

Documentation in Dune is done courtesy of the odoc_ tool. Therefore, to
generate documentation in Dune, you will need to install this tool. This
should be done with opam:

::

  $ opam install odoc

Writing Documentation
=====================

Documentation comments will be automatically extracted from your OCaml source
files following the syntax described in the section ``Text formatting`` of
the `OCaml manual <http://caml.inria.fr/pub/docs/manual-ocaml/ocamldoc.html>`_.

Additional documentation pages may be attached to a package using the
:doc:`/reference/dune/documentation` stanza. This stanza attaches ``.mld``
pages to packages rather than to executables.

Building Documentation
======================

Dune's generated documentation is package-oriented. The
:doc:`/reference/aliases/doc` alias builds HTML documentation for public
libraries, that is, libraries with a ``(public_name ...)``, and for ``.mld``
pages attached to packages. Packages are declared with
:doc:`/reference/dune-project/package` stanzas or inferred from ``.opam`` files.

Executable stanzas are not documented as API pages by ``@doc``. A project that
contains only executables may therefore build ``@doc`` successfully without
producing package API pages. To produce API documentation, put the documented
code in a library with a ``(public_name ...)`` or attach ``.mld`` pages to a
package.

To generate documentation using ``@doc``, build this alias:

.. code:: console

  $ dune build @doc

An index page containing links to all the opam packages in your project can be
found in:

.. code:: console

  $ open _build/default/_doc/_html/index.html

Each package and each of its public libraries also has a landing page, found at
``<package>/index.html`` and ``<package>/<library>/index.html``. They list the
pages and libraries of the package, and the modules of the library. A package
can replace them by installing its own ``index.mld`` or
``<library>/index.mld`` page.

The source code of the modules of these libraries is rendered at
``<package>/src/<library>/<file>.ml.html``, and the documentation of each module
links to it. Building the documentation thus compiles the implementations of the
modules. The sources of a package have a landing page at
``<package>/src/index.html``, which a package can replace by installing its own
``src/index.mld`` page.

Documentation for private libraries may also be built with
:doc:`/reference/aliases/doc-private`:

.. code:: console

  $ dune build @doc-private

But these libraries will not be in the main HTML listing above, since they
don't belong to any particular package, but the generated HTML will still be
found in ``_build/default/_doc/_html/<library>``.

Documentation for public libraries can also be generated as JSON files with the
:doc:`/reference/aliases/doc-json` alias:

.. code:: console

  $ dune build @doc-json

These files are produced by ``odoc`` and can be used by external tools or
custom documentation websites.


Documentation Stanza: Examples
------------------------------

The :doc:`/reference/dune/documentation` stanza will attach all the
``.mld`` files in the current directory in a project with a single package.

.. code-block:: dune

   (documentation)

This stanza will attach three ``.mld`` files to package ``foo``. The ``.mld`` files should
be named ``foo.mld``, ``bar.mld``, and ``baz.mld``

.. code-block:: dune

   (documentation
    (package foo)
     (mld_files foo bar baz))

This stanza will attach all ``.mld`` files to the inferred package, 
excluding ``wip.mld``, in the current directory:

.. code-block:: dune

   (documentation
    (mld_files :standard \ wip))

All ``.mld`` files attached to a package will be included in the generated
``.install`` file for that package. They'll be installed by opam.

.. code-block:: dune

   (documentation
    (files
     (glob_files_rec
      (doc/* with_prefix .))))

All files in the ``doc/`` folder will be attached to the inferred package. The
hierarchy between them will be preserved, relative to ``doc/`` considered as the
root. The documentation built by ``dune build @doc`` follows the same hierarchy:
a page installed as ``guide/intro.mld`` can be referenced as
``{!/foo/guide/intro}``.

The documentation of a package can also reference the pages and assets of
another package of the workspace, provided it declares a dependency on that
package with the ``:with-doc`` filter, as in ``(depends (bar :with-doc))``.
This is the dependency that ``dune`` lists in the ``odoc-config.sexp`` file it
installs for the package.


Package Entry Page
------------------

The ``index.mld`` file (specified as ``index`` in ``mld_files``) is treated
specially by Dune. This will be the file used to generate the entry page for
the package, linked from the main package listing.

To generate pleasant documentation, we recommend writing an ``index.mld`` file
with at least short description of your package and possibly some examples.

If you do not write your own ``index.mld`` file, Dune will generate one with
the entry modules for your package. But this generated file will not be
installed.

.. _odoc-options:

Passing Options to ``odoc``
===========================

.. code-block:: dune

    (env
     (<profile>
      (odoc <optional-fields>)))

See :doc:`/reference/dune/env` for more details on the ``(env ...)``
stanza. ``<optional-fields>`` are:

- ``(warnings <mode>)`` specifies how warnings should be handled. ``<mode>``
  can be: ``fatal`` or ``nonfatal``. The default value is ``nonfatal``. This
  field is available since Dune 2.4.0 and requires odoc_ 1.5.0.

.. _odoc: https://github.com/ocaml-doc/odoc

Local Documentation Search Using Sherlodoc
==========================================

If Sherlodoc is installed, generated HTML documentation will include a
search bar. It supports search by name, documentation and fuzzy type search.

In can be installed with:

.. code:: console

  $ opam install sherlodoc
