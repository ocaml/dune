(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2020 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

(** OPAM file data structures *)

open OpamParserTypes.FullPos

type package_flag =
  | Pkgflag_LightUninstall
  | Pkgflag_Verbose
  | Pkgflag_Plugin
  | Pkgflag_Compiler
  | Pkgflag_Conf
  | Pkgflag_AvoidVersion
  | Pkgflag_Deprecated
  | Pkgflag_Unknown of string

val pkg_flag_of_string : string -> package_flag
val string_of_pkg_flag : package_flag -> string

type simple_arg =
  | CString of string
  | CIdent of string

type arg = simple_arg * OpamFilter.t option
type command = arg list * OpamFilter.t option

type env_update =
  string * OpamParserTypes.FullPos.env_update_op_kind * string * string option

module Descr : sig
  type t

  val create : string -> t
  val make : synopsis:string -> body:string -> t
  val synopsis : t -> string
  val body : t -> string
  val full : t -> string
end

module URL : sig
  type t

  val create
    :  ?mirrors:Dune_lang.Url.t list
    -> ?checksum:Checksum.t list
    -> ?subpath:OpamFilename.SubPath.t
    -> Dune_lang.Url.t
    -> t

  val make
    :  mirrors:Dune_lang.Url.t list
    -> checksum:Checksum.t list
    -> subpath:OpamFilename.SubPath.t option
    -> Dune_lang.Url.t
    -> t

  val url : t -> Dune_lang.Url.t
  val mirrors : t -> Dune_lang.Url.t list
  val checksum : t -> Checksum.t list
  val subpath : t -> OpamFilename.SubPath.t option
  val with_url : Dune_lang.Url.t -> t -> t
end

module OPAM : sig
  type t =
    { opam_version : OpamVersion.t
    ; name : OpamPackage.Name.t option
    ; version : OpamPackage.Version.t option
    ; depends : OpamFilter.filtered_formula
    ; depopts : OpamFilter.filtered_formula
    ; conflicts : OpamFilter.filtered_formula
    ; conflict_class : OpamPackage.Name.t list
    ; available : OpamFilter.t
    ; flags : package_flag list
    ; env : env_update list
    ; build : command list
    ; run_test : command list
    ; install : command list
    ; remove : command list
    ; substs : OpamFilename.Base.t list
    ; patches : (OpamFilename.Base.t * OpamFilter.t option) list
    ; build_env : env_update list
    ; features : (OpamVariable.t * OpamFilter.filtered_formula * string) list
    ; extra_sources : (OpamFilename.Base.t * URL.t) list
    ; messages : (string * OpamFilter.t option) list
    ; post_messages : (string * OpamFilter.t option) list
    ; depexts : (OpamSysPkg.Set.t * OpamFilter.t) list
    ; libraries : (string * OpamFilter.t option) list
    ; syntax : (string * OpamFilter.t option) list
    ; dev_repo : Dune_lang.Url.t option
    ; pin_depends : (OpamPackage.t * Dune_lang.Url.t) list
    ; maintainer : string list
    ; author : string list
    ; license : string list
    ; tags : string list
    ; homepage : string list
    ; doc : string list
    ; bug_reports : string list
    ; extensions : value Stdune.String.Map.t
    ; url : URL.t option
    ; descr : Descr.t option
    ; extra_files : (OpamFilename.Base.t * Checksum.t) list option
    ; locked : string option
    ; format_errors : (string * OpamPp.bad_format) list
    ; ocaml_version : (OpamFormula.relop * string) OpamFormula.formula option
    ; os : (bool * string) OpamFormula.formula
    ; deprecated_build_test : command list
    ; deprecated_build_doc : command list
    }

  val format_version : OpamVersion.t
  val empty : t
  val create : OpamPackage.t -> t
  val equal : t -> t -> bool
  val name : t -> OpamPackage.Name.t
  val package : t -> OpamPackage.t
  val available : t -> OpamFilter.t
  val substs : t -> OpamFilename.Base.t list
  val build_env : t -> env_update list
  val build : t -> command list
  val install : t -> command list
  val depends : t -> OpamFilter.filtered_formula
  val depopts : t -> OpamFilter.filtered_formula
  val depexts : t -> (OpamSysPkg.Set.t * OpamFilter.t) list
  val extra_sources : t -> (OpamFilename.Base.t * URL.t) list
  val extensions : t -> value Stdune.String.Map.t
  val conflicts : t -> OpamFilter.filtered_formula
  val conflict_class : t -> OpamPackage.Name.t list
  val patches : t -> (OpamFilename.Base.t * OpamFilter.t option) list
  val author : t -> string list
  val flags : t -> package_flag list
  val has_flag : package_flag -> t -> bool
  val env : t -> env_update list
  val synopsis : t -> string option
  val url : t -> URL.t option
  val get_url : t -> Dune_lang.Url.t option
  val locked : t -> string option
  val format_errors : t -> (string * OpamPp.bad_format) list
  val dev_repo : t -> Dune_lang.Url.t option
  val pin_depends : t -> (OpamPackage.t * Dune_lang.Url.t) list
  val with_name : OpamPackage.Name.t -> t -> t
  val with_version : OpamPackage.Version.t -> t -> t
  val with_depends : OpamFilter.filtered_formula -> t -> t
  val with_depopts : OpamFilter.filtered_formula -> t -> t
  val with_conflicts : OpamFilter.filtered_formula -> t -> t
  val with_conflict_class : OpamPackage.Name.t list -> t -> t
  val with_build : command list -> t -> t
  val with_install : command list -> t -> t
  val with_extensions : value Stdune.String.Map.t -> t -> t
  val with_url : URL.t -> t -> t
  val with_format_errors : (string * OpamPp.bad_format) list -> t -> t
  val flags_of_tags : init:package_flag list -> string list -> package_flag list

  val cleanup_depopts
    :  OpamVersion.t
    -> pos:pos
    -> OpamFilter.filtered_formula
    -> OpamFilter.filtered_formula

  val cleanup_conflicts
    :  OpamVersion.t
    -> pos:pos
    -> OpamFilter.filtered_formula
    -> OpamFilter.filtered_formula

  val cleanup_dev_repo : OpamVersion.t -> pos:pos -> Dune_lang.Url.t -> Dune_lang.Url.t
  val post_parse : filename:string -> t -> t
end
