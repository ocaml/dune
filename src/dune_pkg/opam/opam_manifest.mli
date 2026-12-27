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

open Opam_syntax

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

type arg = simple_arg * Opam_filter.t option
type command = arg list * Opam_filter.t option
type env_update = string * Opam_syntax.env_update_op * string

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

type t =
  { opam_version : string
  ; name : Dune_lang.Package_name.t option
  ; version : Opam_package.Version.t option
  ; depends : Opam_filter.filtered_formula
  ; depopts : Opam_filter.filtered_formula
  ; conflicts : Opam_filter.filtered_formula
  ; conflict_class : Dune_lang.Package_name.t list
  ; available : Opam_filter.t
  ; flags : package_flag list
  ; env : env_update list
  ; build : command list
  ; install : command list
  ; substs : string list
  ; patches : (string * Opam_filter.t option) list
  ; build_env : env_update list
  ; extra_sources : (string * URL.t) list
  ; depexts : (Sys_pkg.Set.t * Opam_filter.t) list
  ; pin_depends : (Opam_package.t * Dune_lang.Url.t) list
  ; url : URL.t option
  ; synopsis : string option
  ; format_errors : (string * bad_format) list
  }

val format_version : string
val current_version : string
val empty : t
val create : Opam_package.t -> t
val equal : t -> t -> bool
val name : t -> Dune_lang.Package_name.t
val package : t -> Opam_package.t
val available : t -> Opam_filter.t
val substs : t -> string list
val build_env : t -> env_update list
val build : t -> command list
val install : t -> command list
val depends : t -> Opam_filter.filtered_formula
val depopts : t -> Opam_filter.filtered_formula
val depexts : t -> (Sys_pkg.Set.t * Opam_filter.t) list
val extra_sources : t -> (string * URL.t) list
val conflicts : t -> Opam_filter.filtered_formula
val conflict_class : t -> Dune_lang.Package_name.t list
val patches : t -> (string * Opam_filter.t option) list
val flags : t -> package_flag list
val has_flag : package_flag -> t -> bool
val env : t -> env_update list
val synopsis : t -> string option
val url : t -> URL.t option
val format_errors : t -> (string * bad_format) list
val pin_depends : t -> (Opam_package.t * Dune_lang.Url.t) list
val with_name : Dune_lang.Package_name.t -> t -> t
val with_version : Opam_package.Version.t -> t -> t
val with_depends : Opam_filter.filtered_formula -> t -> t
val with_depopts : Opam_filter.filtered_formula -> t -> t
val with_conflicts : Opam_filter.filtered_formula -> t -> t
val with_conflict_class : Dune_lang.Package_name.t list -> t -> t
val with_build : command list -> t -> t
val with_install : command list -> t -> t
val with_url : URL.t -> t -> t
val with_format_errors : (string * bad_format) list -> t -> t
val flags_of_tags : init:package_flag list -> string list -> package_flag list

val cleanup_depopts
  :  string
  -> Opam_filter.filtered_formula
  -> Opam_filter.filtered_formula

val cleanup_conflicts
  :  string
  -> Opam_filter.filtered_formula
  -> Opam_filter.filtered_formula

val post_parse
  :  filename:string
  -> ocaml_version:(Opam_formula.relop * string) Opam_formula.formula option
  -> os:(bool * string) Opam_formula.formula
  -> x_subpath:value option
  -> x_locked:value option
  -> t
  -> t
