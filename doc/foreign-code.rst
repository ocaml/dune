******************************
Dealing with Foreign Libraries
******************************

.. TODO(diataxis)

   There are various types of content here:

   - how-to guide for adding C stubs to an existing library
   - tutorial for ctypes
   - reference for ctypes field

The OCaml programming language can interface with libraries written in foreign
languages such as C. This section explains how to do this with Dune. Note that
it does not cover how to write the C stubs themselves, but this is covered by
the `OCaml manual <https://caml.inria.fr/pub/docs/manual-ocaml/intfc.html>`_.

More precisely, this section covers:

- How to add C/C++ stubs to an OCaml library
- How to pass specific compilation flags for compiling the stubs
- How to build a library with a foreign build system

In general, Dune has limited support for building source files written in
foreign languages. This support is suitable for most OCaml projects containing
C stubs, but it is too limited for building complex libraries written in C or
other languages. For such cases, Dune can integrate a foreign build system into
a normal Dune build.

Adding C/C++ Stubs to an OCaml Library
======================================

To add C stubs to an OCaml library, simply list the C files without the ``.c``
extension in the :doc:`(foreign_stubs) </reference/foreign-stubs>` field. For
instance:

.. code:: dune

   (library
    (name mylib)
    (foreign_stubs (language c) (names file1 file2)))

You can also add C++ stubs to an OCaml library by specifying
``(language cxx)`` instead.

Dune is currently not flexible regarding the extension of the C/C++ source
files. They have to be ``.c`` for C files and ``.cpp``, ``.cc`` or ``.cxx`` for
C++ files. If you have source files with other extensions and you want to build
them with Dune, you need to rename them first. Alternatively, you can use the
:ref:`foreign build sandboxing <foreign-sandboxing>` method described below.

Header Files
------------

C/C++ source files may include header files in the same directory as the C/C++
source files or in the same directory group when using
:doc:`/reference/dune/include_subdirs`.

The header files must have the ``.h`` extension.

For headers that are part of the current project, use ``include_dirs`` to add
an include directory that Dune can track as a dependency:

.. code:: dune

   (library
    (name mylib)
    (foreign_stubs
     (language c)
     (names mystubs)
     (include_dirs include)))

For headers and libraries installed by the operating system, prefer querying
``pkg-config`` with ``dune-configurator`` and passing the discovered compiler
and linker flags to Dune. This is useful on systems where libraries are
installed in non-standard locations, such as Homebrew prefixes.

.. code:: dune

   (library
    (name lz4)
    (foreign_stubs
     (language c)
     (names lz4_stubs)
     (flags (:standard (:include c_flags.sexp))))
    (c_library_flags (:standard (:include c_library_flags.sexp))))

The generated ``c_flags.sexp`` file should contain the C compilation flags,
such as ``-I`` include paths, and ``c_library_flags.sexp`` should contain link
flags, such as ``-L`` and ``-l`` flags. See the quick-start section on
:ref:`defining a library with C stubs using pkg-config
<defining-library-with-c-stubs-pkg-config>` for a complete example.

Installing Header Files
-----------------------

It is sometimes desirable to install header files with the library. For that
you have two choices: install them explicitly with an
:doc:`/reference/dune/install` stanza or use the ``install_c_headers``
field of the :doc:`/reference/dune/library` stanza. This field takes a
list of header files names without the ``.h`` extension. When a library
installs header files, they are made visible to users of the library via the
include search path.

.. _ctypes-stubgen:

Stub Generation with Dune Ctypes
================================

Beginning in Dune 3.0, it's possible to use the ctypes_ field to generate
bindings for C libraries without writing any C code.

Note that Dune support for this feature is experimental and is not subject to
backward compatibility guarantees.

To use Dune ctypes stub generation, you must provide two OCaml modules: a "type
description" module for describing the C library types and constants, and a
"function description" module for describing the C library functions.
Additionally, you must list any C headers and a method for resolving build and
link flags.

If you're binding a library distributed by your OS, you can use the pkg-config_
utility to resolve any build and link flags. Alternatively, if you're using a
locally installed library or a vendored library, you can provide the flags
manually.

The "type description" module must define a functor named ``Types`` with
signature ``Ctypes.TYPE``. The "function description" module must define a
functor named ``Functions`` with signature ``Ctypes.FOREIGN``.

A Toy Example
-------------

To begin, you must declare the ``ctypes`` extension in your ``dune-project``
file:

.. code:: dune

  (lang dune {{latest}})
  (using ctypes 0.3)


Next, here is a ``dune`` file you can use to define an OCaml program that binds
a C system library called ``libfoo``, which offers ``foo.h`` in a standard
location.

.. code:: dune

   (executable
    (name foo)
    (libraries core)
    ; ctypes backward compatibility shims warn sometimes; suppress them
    (flags (:standard -w -9-27))
    (ctypes
     (external_library_name libfoo)
     (build_flags_resolver pkg_config)
     (headers (include "foo.h"))
     (type_description
      (instance Types)
      (functor Type_description))
     (function_description
      (concurrency unlocked)
      (instance Functions)
      (functor Function_description))
     (generated_types Types_generated)
     (generated_entry_point C)))

This field will introduce a module named ``C`` into your project, with the
sub-modules ``Types`` and ``Functions`` that will have your fully-bound C
types, constants, and functions.

Given ``libfoo`` with the C header file ``foo.h``:

.. code:: c

  #define FOO_VERSION 1

  int foo_init(void);

  int foo_fnubar(char *);

  void foo_exit(void);

Your example ``type_description.ml`` file is:

.. code:: ocaml

  open Ctypes

  module Types (F : Ctypes.TYPE) = struct
    open F

    let foo_version = constant "FOO_VERSION" int
  end

Your example ``function_description.ml`` file is:

.. code:: ocaml

  open Ctypes

  (* This Types_generated module is an instantiation of the Types
     functor defined in the type_description.ml file. It's generated by
     a C program that Dune creates and runs behind the scenes. *)
  module Types = Types_generated

  module Functions (F : Ctypes.FOREIGN) = struct
    open F

    let foo_init = foreign "foo_init" (void @-> returning int)

    let foo_fnubar = foreign "foo_fnubar" (string_opt @-> returning int)

    let foo_exit = foreign "foo_exit" (void @-> returning void)
  end

Finally, the entry point of your executable named above, ``foo.ml``,
demonstrates how to access the bound C library functions and values:

.. code:: ocaml

  let () =
    if (C.Types.foo_version <> 1) then
      failwith "foo only works with libfoo version 1";

    match C.Functions.foo_init () with
    | 0 ->
      C.Functions.foo_fnubar "fnubar!";
      C.Functions.foo_exit ()
    | err_code ->
      Printf.eprintf "foo_init failed: %d" err_code;
  ;;

From here, one only needs to run ``dune build ./foo.exe`` to generate the stubs
and build and link the example ``foo.exe`` program.

Complete information about the ``ctypes`` combinators used above is available
at the ctypes_ project.

Ctypes Field Reference
------------------------

The ``ctypes`` field can be used in any ``executable(s)`` or ``library``
stanza.

.. code:: dune

  ((executable|library)
    ...
    (ctypes
      (external_library_name <package-name>)
      (type_description
        (instance <module-name>)
        (functor <module-name>))
      (function_description
        (instance <module-name>)
        (functor <module-name>)
        <optional-function-description-fields>)
      (generated_entry_point <module-name>)
      <optional-ctypes-fields>)
    )

.. describe:: (external_library_name <package-name>)

   Names the C library to bind. The ``pkg_config`` resolver uses this name
   to look up the package.

.. describe:: (type_description ...)

   Describes the C library's types and constants using ``ctypes``.

   .. describe:: (instance <types-module>)

      Names the submodule of ``generated_entry_point`` that exposes the
      instantiated types and constants.

   .. describe:: (functor <type-description-module>)

      Names the OCaml module that defines the ``Types`` functor.

.. describe:: (function_description ...)

   Describes the C library's functions using ``ctypes``. Omit this field
   for types and constants only, or repeat it to bind groups of functions
   with different concurrency policies.

   .. describe:: (instance <functions-module>)

      Names the submodule of ``generated_entry_point`` that exposes the
      bound functions.

   .. describe:: (functor <function-description-module>)

      Names the OCaml module that defines the ``Functions`` functor.

   The ``<optional-function-description-fields>`` are:

   .. describe:: (concurrency <policy>)

      Tells ``ctypes stubgen`` whether to call C functions with the runtime
      lock held or released. The values correspond to the
      ``concurrency_policy`` type in ``ctypes``: ``sequential`` (the
      default), ``unlocked``, ``lwt_jobs``, or ``lwt_preemptive``.

   .. describe:: (errno_policy <ignore_errno|return_errno>)

      Sets the errno_policy_ passed to the code generator. With
      ``ignore_errno`` (the default), function calls neither read nor
      return ``errno``. With ``return_errno``, each function returns the
      tuple ``(retval, errno)``.

.. describe:: (generated_entry_point <module-name>)

   Names the generated module that contains the submodules named by the
   ``instance`` fields. We suggest calling it ``C``.

The ``ctypes`` field adds generated modules to the stanza, including the
modules of the programs that generate the stubs. If the stanza has a
``(modules ...)`` field, these modules and the ``functor`` modules must be
included in it. When the stub generators are left out, Dune reports an error
that lists the missing modules.

``<optional-ctypes-fields>`` are:

.. describe:: (build_flags_resolver <resolver>)

   Specifies how Dune obtains compilation and link flags. The default,
   ``pkg_config``, queries pkg-config_ for ``external_library_name``.

   For vendored libraries, use
   ``(vendored (c_flags <flags>) (c_library_flags <flags>))``. Both flag
   fields are optional. For a prebuilt library, specify the necessary
   compiler and linker flags and declare the files Dune needs in ``deps``.
   Only add a build rule if Dune needs to build the library, for example
   with the :doc:`/reference/dune/foreign_library` stanza.

   .. describe:: (c_flags <flags>)

      Specifies additional C compiler flags. When compiling generated C
      code, Dune applies the standard foreign flags separately, so you
      don't need to include ``:standard`` here.

   .. describe:: (c_library_flags <flags>)

      Specifies the flags for linking against the vendored library.

.. describe:: (generated_types <module-name>)

   Names the intermediate module that exposes the instantiated types to
   your function description modules. The default is ``Types_generated``.

.. describe:: (headers <headers>)

   Adds headers to the generated C files in one of two ways:

   .. describe:: (headers (include <files>))

      Adds an ``#include`` directive for each file. For example,
      ``(headers (include foo.h))`` adds ``#include <foo.h>``. The list
      uses the :doc:`reference/ordered-set-language`.

   .. describe:: (headers (preamble <preamble>))

      Inserts the preamble directly. You can use variables such as
      ``%{read:preamble.sexp}`` in it.

.. describe:: (deps <deps-conf list>)

   Declares additional dependencies, such as local headers or libraries.
   Ctypes stub generation is sandboxed, so you must declare these
   dependencies. For example, use ``(deps (source_tree vendor))`` for
   headers kept in ``vendor``. See :doc:`concepts/dependency-spec` for
   more details.

.. _foreign-sandboxing:

Foreign Build Sandboxing
========================

When the build of a C library is too complicated to express in the
Dune language, it's possible to simply *sandbox* a foreign
build. Note that this method can be used to build other things, not
just C libraries.

To do that, follow the following procedure:

- Put all the foreign code in a sub-directory
- Tell Dune not to interpret configuration files in this directory via an
  :doc:`/reference/dune/data_only_dirs` stanza
- Write a custom rule that:

  - depends on this directory recursively via :ref:`source_tree <source_tree>`
  - invokes the external build system
  - copies the generated files
  - the C archive ``.a`` must be built with ``-fpic``
  - the ``libfoo.so`` must be copied as ``dllfoo.so``, and no ``libfoo.so``
    should appear, otherwise the dynamic linking of the C library will be
    attempted. However, this usually fails because the ``libfoo.so`` isn't available at
    the time of the execution.
- *Attach* the C archive files to an OCaml library via
  :doc:`/reference/foreign-archives`.

For instance, let's assume that you want to build a C library
``libfoo`` using ``libfoo``'s own build system and attach it to an
OCaml library called ``foo``.

The first step is to put the sources of ``libfoo`` in your project,
for instance in ``src/libfoo``. Then tell Dune to consider
``src/libfoo`` as raw data by writing the following in ``src/dune``:

.. code:: dune

   (data_only_dirs libfoo)

The next step is to setup the rule to build ``libfoo``. For this,
writing the following code ``src/dune``:

.. code:: dune

   (rule
    (deps (source_tree libfoo))
    (targets libfoo.a dllfoo.so)
    (action
    (no-infer
     (progn
      (chdir libfoo (run make))
      (copy libfoo/libfoo.a libfoo.a)
      (copy libfoo/libfoo.so dllfoo.so)))))

We copy the resulting archive files to the top directory where they can be
declared as ``targets``. The build is done in a
:doc:`/reference/actions/no-infer` action because ``libfoo/libfoo.a`` and
``libfoo/libfoo.so`` are dependencies produced by an external build system.

The last step is to attach these archives to an OCaml library as follows:

.. code:: dune

   (library
    (name bar)
    (foreign_archives foo))

Then, whenever you use the ``bar`` library, you'll also be able to
use C functions from ``libfoo``.

Limitations
-----------

When using the sandboxing method, the following limitations apply:

- The build of the foreign code will be sequential
- The build of the foreign code won't be incremental

Both these points could be improved. If you're interested in helping make this
happen, please let the Dune team know and someone will guide you.

Real Example
------------

The `re2 project <https://github.com/janestreet/re2>`_ uses this method to
build the ``re2`` C library. You can look at the file ``re2/src/re2_c/dune`` in
this project to see a full working example.

.. _compile-commands:

Editor Support for C/C++ Stubs
==============================

.. versionadded:: 3.23

Language servers such as `clangd <https://clangd.llvm.org/>`_ and `ccls
<https://github.com/MaskRay/ccls>`_ need a ``compile_commands.json`` file to
provide code navigation, completion, and diagnostics for C and C++ sources.
Dune can generate this file for you.

.. versionchanged:: 3.26
   Generation is now opt-in. To enable it, add the following to the workspace
   root's ``dune-project`` (requires Dune language 3.26 or later):

   .. code:: dune

      (generate_compile_commands true)

When enabled, ``dune build @check`` produces a
`compilation database <https://clang.llvm.org/docs/JSONCompilationDatabase.html>`_
covering all C and C++ sources declared via ``foreign_stubs``,
``foreign_library``, and ctypes stanzas in the workspace. If there are no
entries, the database contains an empty JSON array. The file is promoted to the
workspace root so that editors can find it without configuration. Running
``dune clean`` removes it. You can also build the file directly with
``dune build compile_commands.json``.

Each entry records the full compiler invocation that Dune would use for that
source file, including the C compiler, base flags from ``ocamlc -config``,
user-specified ``(flags ...)``, ``-I`` paths for the OCaml standard library,
library dependencies (via ``install_c_headers``), and ``(include_dirs ...)``.

Since the file is a build artifact promoted to the source tree, you should add
``compile_commands.json`` to your ``.gitignore``.

.. _ctypes: https://github.com/ocamllabs/ocaml-ctypes
.. _pkg-config: https://www.freedesktop.org/wiki/Software/pkg-config/
.. _errno_policy: https://ocaml.org/p/ctypes/0.20.1/doc/Cstubs/index.html#type-errno_policy
