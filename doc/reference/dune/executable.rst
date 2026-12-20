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

   .. versionchanged:: 1.1
      You can omit ``name`` if you specify ``public_name``. Dune then uses
      ``public_name`` as the module name.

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

   .. versionchanged:: 3.6
      Dune can now install executables built in ``byte_complete`` mode.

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

   Dune adds ``-linkall`` automatically when linking with
   ``dune-site.plugins`` or ``findlib.dynload``. Before ``(lang dune 3.26)``,
   it also did so for ``dune-site``.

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

   .. versionadded:: 3.17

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

   .. versionadded:: 2.0

   Skips installation if Dune can't resolve the executable's direct library
   dependencies. Building the executable explicitly or through ``@all``
   still fails if a required library is missing.

.. describe:: (enabled_if <blang expression>)

   .. versionadded:: 2.3

   Disables both building and installing the executable when the
   :doc:`Boolean expression </reference/boolean-language>` is false.

.. describe:: (promote <options>)

   .. versionadded:: 1.11

   Copies linked outputs to the source tree. With the default mode,
   ``(promote (until-clean))`` copies ``<name>.exe`` there and ``dune clean``
   removes the copy. See :ref:`rule promote mode <promote>`.

.. describe:: (foreign_stubs <foreign-stubs-spec>)

   .. versionadded:: 2.0

   Compiles foreign sources, such as C or C++ stubs, and links the resulting
   object files into the executable. See :doc:`/reference/foreign-stubs`.

.. describe:: (foreign_archives <foreign-archives-list>)

   .. versionadded:: 2.0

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

   .. versionadded:: 2.4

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

Use ``modes`` to choose which files Dune builds. Most modes are pairs
``(<compilation-mode> <binary-kind>)`` that select the compiler backend and
output format. The special mode ``byte_complete`` is described below.

``<compilation-mode>`` must be ``byte``, ``native``, or ``best``, where ``best``
is ``native`` with a fallback to bytecode when native compilation isn't
available.

``<binary-kind>`` is one of:

- ``c`` for embedding OCaml bytecode in a C file (use ``(byte c)``)
- ``exe`` for normal executables
- ``object`` for producing static object files that can be manually linked into
  C applications
- ``shared_object`` for producing object files that can be dynamically loaded
  into an application. This mode can be used to write a plugin in OCaml for a
  non-OCaml application.
- ``js`` for producing JavaScript from bytecode executables, see
  :doc:`/reference/dune-project/explicit_js_mode`.
- ``wasm`` for producing Wasm modules and a JavaScript loader.
- ``plugin`` for producing a plugin (``.cmxs`` if native or ``.cma`` if
  bytecode).

For instance the following ``executables`` stanza will produce bytecode
executables and native shared objects:

.. code:: dune

   (executables
     (names a b c)
     (modes (byte exe) (native shared_object)))

Additionally, you can use the following shorthands:

- ``exe`` for ``(best exe)``
- ``object`` for ``(best object)``
- ``shared_object`` for ``(best shared_object)``
- ``byte`` for ``(byte exe)``
- ``native`` for ``(native exe)``
- ``js`` for ``(byte js)``
- ``wasm`` for ``(byte wasm)``
- ``plugin`` for ``(best plugin)``

These two forms are equivalent:

.. code:: dune

   (modes exe object shared_object)
   (modes (best exe) (best object) (best shared_object))

Use ``byte_complete`` to embed the bytecode runtime and C stubs in the
executable. You don't need a separate ``ocamlrun`` or shared libraries for
the stubs.

The extensions for the various linking modes are chosen as follows:

.. list-table::
   :header-rows: 1

   * - Linking mode
     - Extension
   * - ``byte``
     - ``.bc``
   * - ``native`` or ``exe``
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
   * - ``(byte c)``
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

If you select ``byte`` but neither ``native`` nor ``exe``, Dune also builds
a self-contained bytecode executable for compatibility. It uses the ``.exe``
extension instead of the ``.bc.exe`` extension used by ``byte_complete``.
Prefer ``.exe`` or ``.bc.exe`` in build rules because ``.bc`` files may
need additional shared libraries at runtime.

By default, ``byte`` mode disallows ``foreign_stubs``, ``foreign_archives``,
and ``extra_objects`` in the executable stanza. Use ``(modes exe)`` instead,
or put the stubs in a library and depend on it. For static linking in
``byte`` mode, see :doc:`/reference/foreign-archives`.

.. _jsoo-field:

js_of_ocaml
~~~~~~~~~~~

Group all options in a single ``js_of_ocaml`` field. Both ``library`` and
``executable`` stanzas accept the following optional subfields. The three
flag subfields use the :doc:`/reference/ordered-set-language` and support
``(:include ...)``.

.. describe:: (js_of_ocaml (flags <flags>))

   Passes flags to ``js_of_ocaml compile``.

   .. versionchanged:: 3.0
      Before Dune 3.0, these flags also applied to linking.

.. describe:: (js_of_ocaml (build_runtime_flags <flags>))

   .. versionadded:: 3.0

   Passes flags to ``js_of_ocaml build-runtime``.

.. describe:: (js_of_ocaml (link_flags <flags>))

   .. versionadded:: 3.0

   Passes flags to ``js_of_ocaml link``.

.. describe:: (js_of_ocaml (javascript_files <file> ...))

   Lists JavaScript runtime files, for example
   ``(javascript_files runtime.js)``.

Only executables accept these additional subfields:

.. describe:: (js_of_ocaml (compilation_mode <mode>))

   .. versionadded:: 3.17

   Selects ``whole_program`` or ``separate`` compilation.

.. describe:: (js_of_ocaml (sourcemap <config>))

   .. versionadded:: 3.17

   Selects ``no``, ``file``, or ``inline`` for source maps.

.. describe:: (js_of_ocaml (enabled_if <blang expression>))

   .. versionadded:: 3.17

   If ``js`` mode is selected, Dune builds it only when this
   :doc:`expression </reference/boolean-language>` is true.
   The default is ``true``.

The ``dev`` profile defaults to separate compilation, inline source maps,
and pretty-printed JavaScript.

See :ref:`jsoo` for more information.

.. _wasmoo-field:

wasm_of_ocaml
~~~~~~~~~~~~~

.. versionadded:: 3.17

Group all options in a single ``wasm_of_ocaml`` field. It accepts the same
subfields as :ref:`jsoo-field`, with the same restrictions on libraries.
The options apply to ``wasm`` mode instead of ``js`` mode, with two changes:

.. describe:: (wasm_of_ocaml (wasm_files <file> ...))

   Lists Wasm runtime files, for example ``(wasm_files runtime.wat)``.
   Both libraries and executables accept this additional subfield.

.. describe:: (wasm_of_ocaml (sourcemap <config>))

   Accepts only ``no`` or ``inline`` and is available only for executables.
   With ``inline``, Dune puts source maps in the ``.bc.wasm.assets`` directory.

The ``dev`` profile defaults to separate compilation, source maps, and
pretty-printed Wasm output.

See :ref:`wasmoo` for more information.

executables
-----------

The ``executables`` stanza defines executables that share settings and can
share modules. It accepts the same fields as ``executable``, except that
``names`` and ``public_names`` replace ``name`` and ``public_name``.

.. describe:: (names <names>)

   Lists one or more entry point modules, one per executable.

   .. versionchanged:: 1.1
      You can omit ``names`` if you specify ``public_names``. Dune then uses
      the public names as module names, so each must be a valid module name.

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
