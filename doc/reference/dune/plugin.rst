plugin and dune_site.plugin
---------------------------

Rule plugins
~~~~~~~~~~~~

.. versionadded:: 3.26

Rule plugins are experimental. Enable version 0.1 in ``dune-project`` before
using them:

.. code:: dune

   (using plugin 0.1)

Rule plugins generate stanzas by calling a project-local executable. A plugin
is defined with:

.. code:: dune

   (plugin
    (name <name>)
    (executable <relative-path>)
    (expand_if <blang>))

``name`` and ``executable`` are required; ``expand_if`` is optional:

.. describe:: (name <name>)

   Names the plugin within the project. The name must follow local library-name
   rules: a non-empty sequence of ASCII letters, digits, or underscores.

.. describe:: (executable <relative-path>)

   Specifies the executable relative to the directory containing the plugin
   definition. Dune uses that directory as the process's working directory.

.. describe:: (expand_if <blang>)

   Optional boolean condition controlling whether invocations of this plugin are
   expanded. When ``<blang>`` evaluates to ``false``, invocations of
   ``(plugin.<name> ...)`` expand to no stanzas without building or running the
   executable.

Invoke the plugin with a top-level form in a ``dune`` file:

.. code:: dune

   (plugin.<name> <argument> ...)

``<argument>`` values are passed to the plugin as s-expressions. The returned
s-expressions are decoded as stanzas in the directory containing the
invocation. They have the same restrictions as stanzas loaded with
:ref:`dynamic_include`. They may contain further plugin invocations, including
invocations of the same plugin.

For Lwt, the executable should link the ``dune-rules-plugin-lwt`` library and
call ``Dune_rules_plugin_lwt.run`` with an asynchronous callback. The caller owns
the event loop and can run the returned promise with ``Lwt_main.run``. The
``dune-rules-plugin`` library provides ``Dune_rules_plugin.Make`` for other fiber
and RPC client implementations and has no Lwt dependency. Both libraries require
OCaml 5.4 or later.

Callbacks receive a ``Request.t`` carrying the invocation's source location,
directory (``Request.dir`` as an abstract ``Path.t``), project root
(``Request.project_root``), and located ``Sexp.Ast.t`` arguments, and return stanzas using ``Stdune.Dune_sexp.t``
(re-exported as ``Dune_rules_plugin.Sexp``). Use ``Path`` and ``Path.Filename``
to construct and format workspace-relative source paths (``Path.to_string`` for
paths relative to the workspace root, ``Path.reach ~from`` for paths relative
to a directory), ``Request.decode`` to decode arguments with ``Sexp.Decoder``
while preserving source locations, ``Request.query`` with
``Dune_rules_plugin.Query`` (for example ``Query.profile``,
``Query.ocaml_config``, ``Query.file_exists``, ``Query.dir_exists``,
``Query.file_contents``, and ``Query.read_dir``, combinable into a single RPC
request with ``Query.both``, ``Query.all``, or ``Query.O``) to query build
metadata and source files from Dune, and ``Dune_rules_plugin.error`` /
``errorf`` (or ``Request.error`` / ``Request.errorf``) to raise located user
errors. Use ``Sexp.form``, ``Sexp.string``, ``Sexp.atom``, ``Sexp.quoted``,
``Sexp.list``, ``Sexp.var``, ``Sexp.macro``, ``Sexp.parse_single``, and
``Sexp.parse_many`` to build stanzas, and ``Sexp.Decoder.command``,
``Sexp.Decoder.repeat1_list``, and ``Sexp.Decoder.filename`` when decoding
invocation arguments.

It is not safe to store or cache values returned by ``Request.query`` across
requests. Dune only records dependencies for queries performed during the
current request, so any queried value used to produce stanzas must be
re-fetched on every invocation.

Dune builds the executable as a host tool and starts one process per plugin and
build context. Invocations in one ``dune`` file are processed in source order,
while invocations from different directories may be sent concurrently. At the
end of each build, Dune closes the plugin's RPC connection and waits for its
process to exit.

The executable's rules must be loadable without evaluating the invocation's
generated stanzas. Keep the executable in a separate directory if loading its
rules would otherwise depend on its own output. The definition and invocation
may share a directory when the executable can be built independently.

Dune site plugins
~~~~~~~~~~~~~~~~~

.. versionadded:: 2.8

Dune site plugins are a way to load OCaml libraries at runtime.

.. versionchanged:: 3.26

   The site plugin stanza was renamed from ``plugin`` to
   ``dune_site.plugin``. Projects using Dune language 3.25 or earlier continue
   to use ``plugin``.

Enable the extension with ``(using dune_site 0.1)`` in ``dune-project``.

.. code:: dune

   (dune_site.plugin
    (name <name>)
    (libraries <library> ...)
    (site (<package> <site>))
    <optional-fields>)

The following fields are required:

.. describe:: (name <plugin-name>)

   Specifies the name used to load the plugin at runtime.

.. describe:: (libraries <library> ...)

   Lists the public libraries to load when the plugin is loaded.
   This field is required but can be empty: ``(libraries)`` loads no libraries.

.. describe:: (site (<package> <site>))

   Installs the plugin in the :ref:`site <sites>` named ``<site>`` defined by
   ``<package>``.

The following fields control installation:

.. describe:: (package <package>)

   Specifies which package installs the plugin. This field is required if the
   current scope contains multiple packages. The installing package can differ
   from the package that defines the site.

.. describe:: (optional)

   Skips installation of the plugin if any of its libraries are unavailable.

The loading of the plugin is done using the facilities generated by
:doc:`generate_sites_module`.
