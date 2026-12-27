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

open OpamParserTypes

type bad_format = Stdune.Loc.t option * string

exception Bad_format of bad_format
exception Bad_version of bad_format

val bad_format : ?pos:Stdune.Loc.t -> ('a, unit, string, 'b) format4 -> 'a
val bad_version : ?pos:Stdune.Loc.t -> ('a, unit, string, 'b) format4 -> 'a
val string_of_bad_format : ?file:string -> exn -> string

module Sys_pkg : sig
  type t

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val of_string : string -> t
  val to_string : t -> string

  module Set : sig
    include Set.S with type elt = t

    val to_list_map : (elt -> 'b) -> t -> 'b list
  end
end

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
type env_update = string * OpamParserTypes.env_update_op * string * string option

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
    -> ?subpath:string
    -> Dune_lang.Url.t
    -> t

  val make
    :  mirrors:Dune_lang.Url.t list
    -> checksum:Checksum.t list
    -> subpath:string option
    -> Dune_lang.Url.t
    -> t

  val url : t -> Dune_lang.Url.t
  val mirrors : t -> Dune_lang.Url.t list
  val checksum : t -> Checksum.t list
  val subpath : t -> string option
  val with_url : Dune_lang.Url.t -> t -> t
end

module OPAM : sig
  type t =
    { opam_version : string
    ; name : Dune_lang.Package_name.t option
    ; version : OpamPackage.Version.t option
    ; depends : OpamFilter.filtered_formula
    ; depopts : OpamFilter.filtered_formula
    ; conflicts : OpamFilter.filtered_formula
    ; conflict_class : Dune_lang.Package_name.t list
    ; available : OpamFilter.t
    ; flags : package_flag list
    ; env : env_update list
    ; build : command list
    ; run_test : command list
    ; install : command list
    ; remove : command list
    ; substs : string list
    ; patches : (string * OpamFilter.t option) list
    ; build_env : env_update list
    ; features :
        (Dune_lang.Package_variable_name.t * OpamFilter.filtered_formula * string) list
    ; extra_sources : (string * URL.t) list
    ; messages : (string * OpamFilter.t option) list
    ; post_messages : (string * OpamFilter.t option) list
    ; depexts : (Sys_pkg.Set.t * OpamFilter.t) list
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
    ; extra_files : (string * Checksum.t) list option
    ; locked : string option
    ; format_errors : (string * bad_format) list
    ; ocaml_version : (OpamFormula.relop * string) OpamFormula.formula option
    ; os : (bool * string) OpamFormula.formula
    ; deprecated_build_test : command list
    ; deprecated_build_doc : command list
    }

  val format_version : string
  val current_version : string
  val empty : t
  val create : OpamPackage.t -> t
  val equal : t -> t -> bool
  val name : t -> Dune_lang.Package_name.t
  val package : t -> OpamPackage.t
  val available : t -> OpamFilter.t
  val substs : t -> string list
  val build_env : t -> env_update list
  val build : t -> command list
  val install : t -> command list
  val depends : t -> OpamFilter.filtered_formula
  val depopts : t -> OpamFilter.filtered_formula
  val depexts : t -> (Sys_pkg.Set.t * OpamFilter.t) list
  val extra_sources : t -> (string * URL.t) list
  val extensions : t -> value Stdune.String.Map.t
  val conflicts : t -> OpamFilter.filtered_formula
  val conflict_class : t -> Dune_lang.Package_name.t list
  val patches : t -> (string * OpamFilter.t option) list
  val author : t -> string list
  val flags : t -> package_flag list
  val has_flag : package_flag -> t -> bool
  val env : t -> env_update list
  val synopsis : t -> string option
  val url : t -> URL.t option
  val get_url : t -> Dune_lang.Url.t option
  val locked : t -> string option
  val format_errors : t -> (string * bad_format) list
  val dev_repo : t -> Dune_lang.Url.t option
  val pin_depends : t -> (OpamPackage.t * Dune_lang.Url.t) list
  val with_name : Dune_lang.Package_name.t -> t -> t
  val with_version : OpamPackage.Version.t -> t -> t
  val with_depends : OpamFilter.filtered_formula -> t -> t
  val with_depopts : OpamFilter.filtered_formula -> t -> t
  val with_conflicts : OpamFilter.filtered_formula -> t -> t
  val with_conflict_class : Dune_lang.Package_name.t list -> t -> t
  val with_build : command list -> t -> t
  val with_install : command list -> t -> t
  val with_extensions : value Stdune.String.Map.t -> t -> t
  val with_url : URL.t -> t -> t
  val with_format_errors : (string * bad_format) list -> t -> t
  val flags_of_tags : init:package_flag list -> string list -> package_flag list

  val cleanup_depopts
    :  string
    -> OpamFilter.filtered_formula
    -> OpamFilter.filtered_formula

  val cleanup_conflicts
    :  string
    -> OpamFilter.filtered_formula
    -> OpamFilter.filtered_formula

  val cleanup_dev_repo : string -> Dune_lang.Url.t -> Dune_lang.Url.t
  val post_parse : filename:string -> t -> t
end
