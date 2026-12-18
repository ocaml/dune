(lang dune 3.26)
;;         ^^^^
;; When changing the version, don't forget to regenerate *.opam files
;; by running [$ dune build @opam --auto-promote].
(name dune)

(format_generated_corrections false)

(gitignore enable)

(generate_opam_files true)
(opam_file_location inside_opam_directory)

(accept_alternative_dune_file_name)

(strict_package_deps false)

;; Reserved for Dune itself. This is to help with the bootstrap
(using dune-bootstrap-info 0.1)

;; This is required to allow Dune to access OxCaml variable. It
;; won't affect the behaviour of Dune if OxCaml is not available.
(using oxcaml 0.1)

(using plugin 0.1)

(license MIT)
(maintainers "Jane Street Group, LLC <opensource@janestreet.com>")
(authors "Jane Street Group, LLC <opensource@janestreet.com>")
(source (github ocaml/dune))
(documentation "https://dune.readthedocs.io/")

(implicit_transitive_deps false)

(package
 (name dune)
 (synopsis "Fast, portable, and opinionated build system")
 (depends
  ; Tools built with Dune depend on Dune itself. Mark them :post so opam
  ; can install them without making them prerequisites of the bootstrap.
  (base (and :with-test :post (<> :os win32)))
  base-threads
  base-unix
  (cinaps (and :with-test :post (= :os linux)))
  (conf-bash (and :with-test (<> :os win32)))
  (conf-diffutils (and :with-test (<> :os win32)))
  (conf-git (and :with-test (<> :os win32)))
  (conf-git-daemon (and :with-test (<> :os win32)))
  (conf-jq (and :with-test (<> :os win32)))
  (conf-pkg-config (and :with-test (<> :os win32)))
  (conf-timeout (and :with-test (<> :os win32)))
  (conf-which (and :with-test (<> :os win32)))
  (core_bench (and :with-dev-setup :post (= :os linux)))
  (csexp (and :with-test :post (<> :os win32) (>= 1.5.0)))
  (ctypes (and :with-test :post (= :os linux)))
  (integers (and :with-test :post (= :os linux)))
  (js_of_ocaml (and :with-test :post (= :os linux) (>= 6.4)))
  (js_of_ocaml-compiler (and :with-test :post (= :os linux) (>= 6.4)))
  (lwd (and :with-test :post (= :os linux) (>= 0.5)))
  (lwt (and :with-test :post (= :os linux) (>= 5.6.0)))
  (mdx (and :with-test :post (= :os linux) (>= 2.3.0)))
  (melange (and :with-test :post (= :os linux) (>= 7.0.0)))
  (menhir (and :with-test :post (= :os linux)))
  (nottui (and :with-test :post (= :os linux) (>= 0.5)))
  (notty-community (and :with-test :post (= :os linux) (>= 0.2.4)))
  (ocaml
   (and
    (>= 4.14)
    (or
     (not :with-test)
     (>= 5.5.0))))
  (ocamlfind (and :with-test (<> :os win32)))
  (odoc (and :post (or :with-doc (and :with-test (= :os linux))) (>= 3.2.0)))
  (pp (and :with-test :post (>= 2.0.0)))
  (ppx_bench (and :with-dev-setup :post (= :os linux)))
  (ppx_expect (and :with-test :post (>= v0.17)))
  (ppx_inline_test (and :with-test :post (<> :os win32)))
  (ppx_optcomp (and :with-test :post))
  (ppx_quick_test (and :with-test :post (<> :os win32)))
  (ppxlib (and :with-test :post (<> :os win32) (>= 0.37.0)))
  (re (and :with-test :post))
  (stdio (and :with-test :post (<> :os win32)))
  (utop (and :with-test :post (= :os linux) (>= 2.6.0))))
 (conflicts
  (merlin (< 3.4.0))
  (ocaml-lsp-server (< 1.3.0))
  (dune-configurator (< 2.3.0))
  (odoc (< 2.0.1))
  (dune-release (< 2.0.0))
  (js_of_ocaml-compiler (< 3.6.0))
  (jbuilder (= transition)))
 (description "
Dune is a build system that was designed to simplify the release of
Jane Street packages. It reads metadata from \"dune\" files following a
very simple s-expression syntax.

Dune is fast, has very low-overhead, and supports parallel builds on
all platforms. It has no system dependencies; all you need to build
dune or packages using dune is OCaml. You don't need make or bash
as long as the packages themselves don't use bash explicitly.

Dune is composable; supporting multi-package development by simply
dropping multiple repositories into the same directory.

Dune also supports multi-context builds, such as building against
several opam roots/switches simultaneously. This helps maintaining
packages across several versions of OCaml and gives cross-compilation
for free.
"))

(package
 (name dune-build-info)
 (dir otherlibs/dune-build-info)
 (synopsis "Embed build information inside executable")
 (depends
  ; NOTE: The wider OCaml ecosystem can be deeply affected by changes to the dune
  ; lower bound. Increases should be announced in advance, and only occur at
  ; minor version bounds.
  (ocaml (>= 4.14))
  (conf-git :with-test))
 (description "\
The build-info library allows to access information about how the
executable was built, such as the version of the project at which it
was built or the list of statically linked libraries with their
versions.  It supports reporting the version from the version control
system during development to get an precise reference of when the
executable was built.
"))

(package
 (name dune-private-libs)
 (dir otherlibs/dune-private-libs)
 (synopsis "Private libraries of Dune")
 (depends
  (csexp (>= 1.5.0))
  (pp (>= 1.1.0))
  (dyn (= :version))
  (stdune (= :version))
  (ocaml (>= 4.14)))
 (maintenance_intent none)
 (description "\
!!!!!!!!!!!!!!!!!!!!!!
!!!!! DO NOT USE !!!!!
!!!!!!!!!!!!!!!!!!!!!!

This package contains code that is shared between various dune-xxx
packages. However, it is not meant for public consumption and provides
no stability guarantee.
"))

(package
 (name dune-configurator)
 (dir otherlibs/configurator)
 (synopsis "Helper library for gathering system configuration")
 (depends
  (ocaml (>= 4.14))
  base-unix
  (csexp (>= 1.5.0))
  (conf-pkg-config :with-test))
 (description "\
dune-configurator is a small library that helps writing OCaml scripts that
test features available on the system, in order to generate config.h
files for instance.
Among other things, dune-configurator allows one to:
- test if a C program compiles
- query pkg-config
- import #define from OCaml header files
- generate config.h file
"))

(package
 (name dune-site)
 (dir otherlibs/dune-site)
 (synopsis "Embed locations information inside executable and libraries")
 (depends
  (ocaml (>= 4.14))
  (dune-private-libs (= :version))
  (dune-build-info :with-test)
  (base-threads :with-test))
 (description ""))

(package
 (name dune-rpc)
 (dir otherlibs/dune-rpc)
 (synopsis "Communicate with dune using rpc")
 (depends
  (ocaml (>= 4.14))
  ocamlc-loc
  csexp
  ordering
  dyn
  xdg
  re
  (stdune (= :version))
  (pp (>= 1.1.0))
  base-unix
  (ppx_expect :with-test))
 (description "Library to connect and control a running dune instance"))

(package
 (name dune-rpc-lwt)
 (dir otherlibs/dune-rpc-lwt)
 (synopsis "Communicate with dune using rpc and Lwt")
 (depends
  (ocaml (>= 4.14))
  (dune-rpc (= :version))
  (csexp (>= 1.5.0))
  (lwt (>= 5.6.0))
  (stdune (= :version))
  base-unix
  (ppx_expect :with-test)
  (conf-jq :with-test)
  (conf-timeout :with-test)
  (conf-bash :with-test))
 (description "Specialization of dune-rpc to Lwt"))

(package
 (name dune-monitor)
 (dir otherlibs/dune-monitor)
 (synopsis "Interactive terminal monitor for Dune builds")
 (depends
  (ocaml (>= 4.14))
  (dune-rpc (= :version))
  (dune-rpc-lwt (= :version))
  (stdune (= :version))
  (xdg (= :version))
  (csexp (>= 1.5.0))
  (pp (>= 2.0.0))
  (lwt (>= 5.6.0))
  (lwd (>= 0.5))
  (nottui (>= 0.5))
  (notty-community (>= 0.2.4))
  base-unix
  (ppx_expect :with-test))
 (description
  "Terminal monitor for inspecting running Dune instances over RPC and build traces."))

(package
 (name dune-rules-plugin)
 (dir otherlibs/dune-rules-plugin)
 (synopsis "Transport-independent API for writing Dune rule plugins")
 (depends
  (ocaml (>= 5.4))
  (dune-rpc (= :version))
  (csexp (>= 1.5.0)))
 (description "Experimental API for generating Dune rules from plugins."))

(package
 (name dune-rules-plugin-lwt)
 (dir otherlibs/dune-rules-plugin-lwt)
 (synopsis "API for writing Dune rule plugins using Lwt")
 (depends
  (ocaml (>= 5.4))
  (dune-rules-plugin (= :version))
  (dune-rpc-lwt (= :version))
  (lwt (>= 5.6.0))
  base-unix)
 (description "Lwt specialization of the experimental Dune rule plugin API."))

(package
 (name dyn)
 (dir otherlibs/dyn)
 (synopsis "Dynamic type")
 (depends
  (ocaml (>= 4.14))
  (ordering (= :version))
  (pp (>= 1.1.0))
  (ppx_expect :with-test))
 (maintenance_intent none)
 (description "Dynamic type"))

(package
 (name ordering)
 (dir otherlibs/ordering)
 (synopsis "Element ordering")
 (depends
  (ocaml (>= 4.14)))
 (maintenance_intent none)
 (description "Element ordering"))

(package
 (name xdg)
 (dir otherlibs/xdg)
 (synopsis "XDG Base Directory Specification")
 (depends
  (ocaml (>= 4.14)))
 (description "https://specifications.freedesktop.org/basedir-spec/basedir-spec-latest.html"))

(package
 (name top-closure)
 (dir otherlibs/top-closure)
 (synopsis "Topological Closure")
 (depends
  (ocaml (>= 4.14)))
 (maintenance_intent none)
 (description "Generic Topological Closure"))

(package
 (name stdune)
 (dir otherlibs/stdune)
 (synopsis "Dune's unstable standard library")
 (depends
  (ocaml (>= 4.14))
  base-unix
  (csexp (>= 1.5.0))
  (dyn (= :version))
  (fs-io (= :version))
  (ordering (= :version))
  (pp (>= 2.0.0))
  (top-closure (= :version))
  base-threads
  (ppx_expect :with-test))
 (maintenance_intent none)
 (description "This library offers no backwards compatibility guarantees. Use at your own risk."))

(package
 (name ocamlc-loc)
 (dir otherlibs/ocamlc-loc)
 (synopsis "Parse ocaml compiler output into structured form")
 (conflicts
  (ocaml-lsp-server (< 1.17.0)))
 (depends
  (ocaml (>= 4.14))
  (dyn (= :version))
  (ppx_expect :with-test)
  (stdune (and :with-test (= :version))))
 (maintenance_intent none)
 (description "This library offers no backwards compatibility guarantees. Use at your own risk."))

(package
 (name chrome-trace)
 (dir otherlibs/chrome-trace)
 (synopsis "Chrome trace event generation library")
 (depends
  (ocaml (>= 4.14))
  (ppx_expect :with-test)
  (stdune (and :with-test (= :version))))
 (description "This library offers no backwards compatibility guarantees. Use at your own risk."))

(package
 (name fs-io)
 (dir otherlibs/fs-io)
 (synopsis "File System Operations")
 (depends
  base-unix
  (ocaml (>= 4.14))
  (ppx_expect :with-test))
 (maintenance_intent none)
 (description "Misc. Collection of File System Operations"))

(package
 (name dune-action-trace)
 (dir otherlibs/dune-action-trace)
 (synopsis "Dune Action Traces")
 (depends
  (csexp (>= 1.5.0))
  (ocaml (>= 4.14)))
 (maintenance_intent none)
 (description "Produce trace events from dune actions"))
