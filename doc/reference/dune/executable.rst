executable
----------

The ``executable`` stanza defines one executable:

.. code:: dune

   (executable
    (name <name>)
    <optional-fields>)

.. describe:: (name <name>)

   Names the executable and its entry point module. For ``main.ml``, write
   ``(name main)``, not ``(name main.ml)``. By default, Dune links ``Main``
   and the modules it depends on into ``main.exe``.

   If you omit ``name``, Dune uses ``public_name`` as the module name.
   Since Dune language 3.0, explicit and inferred module names must start
   with an ASCII letter and contain only ASCII letters, digits, underscores,
   or apostrophes.

   The installation name need not be a module name. To install ``main.exe``
   as ``my-tool``, use ``(name main)`` and ``(public_name my-tool)``.

The default ``exe`` mode produces a native executable with ``ocamlopt``.
If ``ocamlopt`` isn't available alongside ``ocamlc``, Dune embeds the
bytecode and its runtime in ``<name>.exe`` instead. Prefer ``<name>.exe``
in custom rules and when running the program by hand: a plain bytecode
executable may need extra setup to find locally built shared libraries.

Use ``modes`` to request other outputs:

- ``byte`` produces ``<name>.bc``, which normally runs under ``ocamlrun``.
- ``js`` uses ``js_of_ocaml`` to produce ``<name>.bc.js``.
- ``wasm`` uses ``wasm_of_ocaml`` to produce a JavaScript loader,
  ``<name>.bc.wasm.js``, and Wasm modules in ``<name>.bc.wasm.assets``.

See `Linking Modes`_ for all outputs, including object and shared object files.

The optional fields are:

.. describe:: (public_name <public-name>)

   Installs the executable in ``bin`` as ``<public-name>``. With the
   default linking mode, this installs the same file as:

   .. code:: dune

      (install
       (section bin)
       (files (<name>.exe as <public-name>)))

   Installation requires at least one of these modes: ``exe``, ``native``,
   ``byte``, or ``byte_complete``. Dune installs the output of the first
   mode in this list that appears in ``modes``.

   To skip installation, omit ``public_name`` or, since Dune language 3.8,
   use ``(public_name -)``. In either case, you must give a ``name``.

.. _shared-exe-fields:

.. describe:: (package <package>)

   Selects the package for installation. This field requires ``public_name``
   or ``public_names``. You can omit it if the project defines exactly one
   package.

.. describe:: (libraries <library-dependencies>)

   Lists the libraries the executable depends on. See
   :doc:`/reference/library-dependencies`.

.. describe:: (link_flags <flags>)

   Passes extra flags to ``ocamlc`` or ``ocamlopt`` only when linking.
   Supports ``(:include ...)`` forms.

   Dune adds ``-linkall`` automatically when linking with ``dune-site``,
   ``dune-site.plugins``, or ``findlib.dynload``.

.. describe:: (link_deps <deps>)

   Declares dependencies of the link step only, such as a version script.
   This doesn't pass the files to the linker. Use ``link_flags`` for that.
   See :doc:`/concepts/dependency-spec`.

.. describe:: (modules <modules>)

   Selects the stanza's modules (by default, all modules in the directory).
   Use module names, not filenames. Include each entry point module, which
   must have an implementation. See ``modules`` in :doc:`library`.

.. describe:: (root_module <module>)

   Generates a module with aliases for the modules exposed by the libraries
   in ``libraries``. For example, ``(root_module root)`` lets you refer to
   ``Root.Foo`` even if a local module shadows ``Foo``. See ``root_module``
   in :doc:`library`.

.. describe:: (modes <modes>)

   Selects one or more `linking modes`_. The default is ``(modes exe)``,
   equivalent to ``(modes (best exe))``. Before Dune language 2.0, the
   default was ``(modes byte exe)``.

.. describe:: (preprocess <preprocess-spec>)

   Controls how Dune preprocesses sources before compilation. The default is
   ``no_preprocessing``. See :doc:`/reference/preprocessing-spec`.

.. describe:: (lint <preprocess-spec>)

   Runs checks on source files when you build ``@lint``. See
   :ref:`lint-field`.

.. describe:: (preprocessor_deps <deps>)

   Declares extra inputs the preprocessor reads, such as generated files.
   See :doc:`/concepts/dependency-spec`.

.. describe:: (instrumentation (backend <name> <args>) <optional-fields>)

   .. versionadded:: 2.7

   Instruments the executable's modules when the named backend is active.
   Repeat this field for multiple backends. See :doc:`/instrumentation`.

.. describe:: (js_of_ocaml <options>)

   Configures ``js_of_ocaml`` for the ``js`` mode. See :ref:`jsoo-field`.

.. describe:: (wasm_of_ocaml <options>)

   Configures ``wasm_of_ocaml`` for the ``wasm`` mode. See :ref:`wasmoo-field`.

.. describe:: (flags <flags>)

   Passes flags to both ``ocamlc`` and ``ocamlopt`` when compiling and
   linking. See :doc:`/concepts/ocaml-flags`.

.. describe:: (ocamlc_flags <flags>)

   Appends to ``flags`` when compiling or linking with ``ocamlc``.

.. describe:: (ocamlopt_flags <flags>)

   Appends to ``flags`` when compiling or linking with ``ocamlopt``.

.. describe:: (modules_without_implementation <modules>)

   Lists modules with an interface but no implementation. If you set
   ``modules``, include these modules there too.

.. describe:: (allow_overlapping_dependencies)

   Allows a dependency on an installed library even if a library in the
   workspace has the same name.

.. describe:: (optional)

   Skips installation if Dune can't resolve the executable's direct library
   dependencies. Building the executable explicitly or through ``@all``
   still fails if a required library is missing.

.. describe:: (enabled_if <blang expression>)

   Disables both building and installing the executable when the
   :doc:`Boolean expression </reference/boolean-language>` is false.

.. describe:: (promote <options>)

   Copies linked outputs to the source tree. With the default mode,
   ``(promote (until-clean))`` copies ``<name>.exe`` there and ``dune clean``
   removes the copy. See :ref:`rule promote mode <promote>`.

.. describe:: (foreign_stubs <foreign-stubs-spec>)

   Compiles foreign sources, such as C or C++ stubs, and links the resulting
   object files into the executable. See :doc:`/reference/foreign-stubs`.

.. describe:: (foreign_archives <foreign-archives-list>)

   Links separately built archives of foreign object files into the
   executable. See :doc:`/reference/foreign-archives`.

.. describe:: (extra_objects <objects>)

   .. versionadded:: 3.5

   Links native object files into the executable. Give paths relative to
   the stanza's build directory, without the extension. Dune appends
   ``%{ext_obj}``, so ``(extra_objects src/add)`` links ``src/add.o`` on
   Unix. See :doc:`/reference/extra-objects`.

.. describe:: (forbidden_libraries <libraries>)

   .. versionadded:: 2.0

   Rejects direct or transitive dependencies on the listed libraries. Dune
   reports how the forbidden library entered the dependency chain.

.. describe:: (embed_in_plugin_libraries <library-list>)

   Statically links the listed libraries into the plugin. This requires
   a ``plugin`` mode. By default, Dune embeds no libraries. Use
   ``(link_flags -linkall)`` to include unreferenced library modules.

.. describe:: (ctypes <ctypes field>)

   .. versionadded:: 3.0

   Uses ``ctypes`` to generate C bindings from your type and function
   descriptions. See :ref:`ctypes-stubgen`.

.. describe:: (empty_module_interface_if_absent)

   .. versionadded:: 3.0

   Generates an empty interface for every module that lacks one. Use this
   for modules that run only for their side effects.

   Since Dune language 3.0, Dune does this by default for entry point
   modules. See :doc:`/reference/dune-project/executables_implicit_empty_intf`.

Linking Modes
~~~~~~~~~~~~~

The ``modes`` field allows selecting which linking modes will be used to link
executables. Most modes are pairs ``(<compilation-mode> <binary-kind>)``, where
``<compilation-mode>`` describes whether the bytecode or native code backend of
the OCaml compiler should be used and ``<binary-kind>`` describes what kind of
file should be produced. The special mode ``byte_complete`` is described below.

``<compilation-mode>`` must be ``byte``, ``native``, or ``best``, where ``best``
is ``native`` with a fallback to bytecode when native compilation isn't
available.

``<binary-kind>`` is one of:

- ``c`` for producing OCaml bytecode embedded in a C file
- ``exe`` for normal executables
- ``object`` for producing static object files that can be manually linked into
  C applications
- ``shared_object`` for producing object files that can be dynamically loaded
  into an application. This mode can be used to write a plugin in OCaml for a
  non-OCaml application.
- ``js`` for producing JavaScript from bytecode executables, see
  :doc:`/reference/dune-project/explicit_js_mode`.
- ``wasm`` for producing JavaScript from bytecode executables.
- ``plugin`` for producing a plugin (``.cmxs`` if native or ``.cma`` if
  bytecode).

For instance the following ``executables`` stanza will produce bytecode
executables and native shared objects:

.. code:: dune

   (executables
     (names a b c)
     (modes (byte exe) (native shared_object)))

Additionally, you can use the following shorthands:

- ``c`` for ``(byte c)``
- ``exe`` for ``(best exe)``
- ``object`` for ``(best object)``
- ``shared_object`` for ``(best shared_object)``
- ``byte`` for ``(byte exe)``
- ``native`` for ``(native exe)``
- ``js`` for ``(byte js)``
- ``wasm`` for ``(byte wasm)``
- ``plugin`` for ``(best plugin)``

For instance, the following ``modes`` fields are all equivalent:

.. code:: dune

   (modes (exe object shared_object))
   (modes ((best exe)
           (best object)
           (best shared_object)))

Use the special mode ``byte_complete`` for building a bytecode executable as a
native self-contained executable, i.e., an executable that doesn't require the
``ocamlrun`` program to run and doesn't require the C stubs to be installed as
shared object files. This mode has been available since Dune 3.6.

The extensions for the various linking modes are chosen as follows:

.. list-table::
   :header-rows: 1

   * - Linking mode
     - Extension
   * - ``byte``
     - ``.bc``
   * - ``native`` or ``best``
     - ``.exe``
   * - ``byte_complete``
     - ``.bc.exe``
   * - ``(byte object)``
     - ``.bc%{ext_obj}``
   * - ``(native object)`` or ``(best object)``
     - ``.exe%{ext_obj}``
   * - ``(byte shared_object)``
     - ``.bc%{ext_dll}``
   * - ``(native shared_object)`` or ``(best shared_object)``
     - ``%{ext_dll}``
   * - ``c``
     - ``.bc.c``
   * - ``js``
     - ``.bc.js``
   * - ``wasm``
     - ``.bc.wasm.js``
   * - ``(best plugin)``
     - ``%{ext_plugin}``
   * - ``(byte plugin)``
     - ``.cma``
   * - ``(native plugin)``
     - ``.cmxs``

``%{ext_obj}`` and ``%{ext_dll}`` are the extensions for object and shared
object files. Their value depends on the OS. For instance, on Unix
``%{ext_obj}`` is usually ``.o`` and ``%{ext_dll}`` is usually ``.so``, while on
Windows ``%{ext_obj}`` is ``.obj`` and ``%{ext_dll}`` is ``.dll``.

When ``byte`` is specified but neither ``native`` nor ``exe`` is specified,
Dune also builds a self-contained bytecode executable with the ``.exe``
extension for compatibility. This is similar to ``byte_complete``, but uses the
``.exe`` extension rather than ``.bc.exe``. ``.bc`` files require additional
files at runtime that aren't currently tracked by Dune, so Dune doesn't run
``.bc`` files during the build. Run the ``.bc.exe`` or ``.exe`` targets instead,
as these are self-contained.

Lastly, note that ``.bc`` executables cannot contain C stubs. If your executable
contains C stubs you may want to use ``(modes exe)``.

.. _jsoo-field:

js_of_ocaml
~~~~~~~~~~~

In ``library`` and ``executable`` stanzas, you can specify ``js_of_ocaml``
options using ``(js_of_ocaml (<js_of_ocaml-options>))``.

``<js_of_ocaml-options>`` are all optional:

- ``(flags <flags>)`` to specify flags passed to ``js_of_ocaml compile``. This
  field supports ``(:include ...)`` forms

- ``(build_runtime_flags <flags>)`` to specify flags passed to ``js_of_ocaml
  build-runtime``. This field supports ``(:include ...)`` forms

- ``(link_flags <flags>)`` to specify flags passed to ``js_of_ocaml link``. This
  field supports ``(:include ...)`` forms

- ``(javascript_files (<files-list>))`` to specify ``js_of_ocaml`` JavaScript
  runtime files.

- ``(compilation_mode <mode>)`` where ``<mode>>`` is either ``whole_program`` or ``separate``.
  This is only available inside ``executable`` stanzas.

- ``(sourcemap <config>)`` where ``<config>>`` is one of ``no``, ``file`` or ``inline``.
  This is only available inside ``executable`` stanzas.

- ``(enabled_if <blang expression>)`` to specify whether the ``js`` mode is enabled. It is enabled by default.
  This is only available inside ``executable`` stanzas.

``<flags>`` is specified in the :doc:`/reference/ordered-set-language`.
``<blang expression>`` is specified using the :doc:`/reference/boolean-language`,

The default values for ``flags``, ``compilation_mode`` and ``sourcemap`` depend on the selected build profile. The
build profile ``dev`` (the default) will enable inline sourcemap, separate compilation and pretty
JavaScript output.

See :ref:`jsoo` for more information.

.. _wasmoo-field:

wasm_of_ocaml
~~~~~~~~~~~~~

In ``library`` and ``executable`` stanzas, you can specify ``wasm_of_ocaml``
options using ``(wasm_of_ocaml (<wasm_of_ocaml-options>))``.

``<wasm_of_ocaml-options>`` are all optional. They are the same as the ``<js_of_ocaml-options>`` above plus:

- ``(wasm_files (<files-list>))`` to specify ``wasm_of_ocaml``
  Wasm runtime files.

For the ``(sourcemap <config>)`` option, ``<config>`` must be one of ``no`` or ``inline``. Source maps are put within the ``.bc.wasm.assets``  directory.

The default values for ``flags``, ``compilation_mode`` and ``sourcemap`` depend on the selected build profile. The
build profile ``dev`` (the default) will enable sourcemaps, separate compilation and pretty Wasm output.

See :ref:`wasmoo` for more information.

executables
-----------

The ``executables`` stanza defines executables that share settings and can
share modules. It accepts the same fields as ``executable``, except that
``names`` and ``public_names`` replace ``name`` and ``public_name``.

.. describe:: (names <names>)

   Lists one or more entry point modules, one per executable. If you omit
   ``names``, Dune uses ``public_names`` instead. Each entry must then be
   a valid module name.

.. describe:: (public_names <names>)

   Lists installation names. If you give both lists, Dune pairs entries
   by position and requires the lists to have the same length. Use ``-``
   to skip installation for an executable. This requires an explicit
   ``names`` list.

   For example, ``(names foo bar)`` with ``(public_names my-tool -)``
   installs ``foo.exe`` as ``my-tool`` and leaves ``bar.exe`` uninstalled.

For example, if ``Foo`` and ``Bar`` both use ``Baz``, you can build
``foo.exe`` and ``bar.exe`` with one stanza:

.. code:: dune

   (executables
     (names foo bar))

With separate ``executable`` stanzas, put ``Baz`` in a library to share it:

.. code:: dune

   (library
     (name baz)
     (modules baz))
   
   (executable
     (name foo)
     (modules foo)
     (libraries baz))
   
   (executable
     (name bar)
     (modules bar)
     (libraries baz))
