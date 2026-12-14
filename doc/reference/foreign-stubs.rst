Foreign Stubs
-------------

.. versionadded:: 2.0

You can specify foreign sources using the ``foreign_stubs`` field of the
``library`` and ``executable`` stanzas. For example:

.. code:: dune

   (library
    (name lib)
    (foreign_stubs (language c) (names src1 src2))
    (foreign_stubs (language cxx) (names src3) (flags -O2)))

Dune compiles the C sources ``src1`` and ``src2`` and the C++ source ``src3``.
Only ``src3`` gets the explicit ``-O2`` flag. Dune packages the compiled
objects with the OCaml library ``lib``, along with the flags needed to link
the final executables.

The :doc:`dune/foreign_library` stanza accepts all the following fields
except ``mode``.

.. describe:: (language <language>)

   Selects the source language. This field is required. Use ``c`` for C
   (``.c``) or ``cxx`` for C++ (``.cpp``, ``.cc``, or ``.cxx``).

   Since Dune 3.26, ``asm`` selects assembly sources (``.s``, ``.S``, or
   ``.asm``). Dune compiles them using the C compiler driver or, on MSVC
   x86-64, ``ml64``.

.. describe:: (names <names>)

   Selects the source files to compile. Omit directories and file extensions.
   This field uses the :doc:`ordered-set-language`. The ``:standard`` set
   contains the names of all source files whose extensions match ``language``.

   Dune searches the current directory and any subdirectories included by
   :doc:`dune/include_subdirs`. If multiple files map to the same object
   name, Dune reports an error. To use both, build separate
   :doc:`foreign-archives` in different directories and list them in
   ``foreign_archives``.

.. describe:: (flags <flags>)

   Specifies compiler flags using the :doc:`ordered-set-language`.
   The ``:standard`` set comes from the ``c_flags`` environment setting for C
   and ``cxx_flags`` for C++.

   For C stubs, the :doc:`dune-project/use_standard_c_and_cxx_flags` option
   controls whether Dune includes ``ocamlc_cflags`` and ``ocamlc_cppflags``
   in ``:standard`` or always adds them to the compiler command line.

   For assembly, ``:standard`` is empty and Dune adds no C or C++ compiler
   flags. Specify assembler options explicitly in this field.

.. describe:: (include_dirs <dirs>)

   Specifies directories to pass to the C or C++ compiler with ``-I``.
   Dune tracks files in source directories recursively. For example,
   ``(include_dirs dir)`` tracks both ``dir/base.h`` and ``dir/lib/lib.h``.
   For external directories, Dune tracks only files directly in the directory.

   You can use :doc:`../concepts/variables` in paths and ``(lib library-name)``
   to refer to a library's source directory. Use ``(include filename)`` to
   read more arguments from a file. The file can contain a single path or
   an S-expression listing arguments, including ``(lib ...)`` and
   ``(include ...)``.

   For example:

   .. code:: dune

      (include_dirs dir1 (lib lib1) (lib lib2) (include inc1) dir2)

   This adds ``dir1``, the source directories of ``lib1`` and ``lib2``, the
   directories listed in ``inc1``, and ``dir2``, in that order. For example,
   ``inc1`` could contain:

   - ``dir3`` to add the directory ``dir3``.
   - ``((lib lib3) dir4 (include inc2))`` to add the source directory of
     ``lib3``, the directory ``dir4``, and the directories listed in ``inc2``.

.. describe:: (extra_deps <deps>)

   Specifies additional dependencies to track when compiling C or C++ sources.
   For example, use ``(extra_deps ../a.h)`` for a header in a parent directory
   included with ``#include "../a.h"``.


Mode-Dependent Stubs
^^^^^^^^^^^^^^^^^^^^

.. describe:: (mode <mode>)

   .. versionadded:: 3.5

   Restricts these stubs to ``byte`` or ``native`` mode. If you omit this
   field, the stubs apply to both modes. To use ``mode``, add
   ``(using mode_specific_stubs 0.1)`` to ``dune-project``. This extension
   applies only to ``foreign_stubs``, not to ``foreign_archives``.

Use separate ``foreign_stubs`` fields to select different flags or source
files for each mode. For example:

.. code:: dune

   (executable
    (name main)
    (modes native byte_complete)
    (foreign_stubs
     (language c)
     (mode byte)
     (names c_stubs))
    (foreign_stubs
     (language c)
     (mode native)
     (flags :standard -DNATIVE_CODE) ; A flag specific to native builds
     (names c_stubs)))  ; This could be the name of an implementation
                        ; specific to native builds
