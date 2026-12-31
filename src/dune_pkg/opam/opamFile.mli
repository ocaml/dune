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

type bad_format = Stdune.Loc.t option * string

exception Bad_format of bad_format

val string_of_bad_format : ?file:string -> exn -> string

module Sys_pkg : sig
  type t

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
type env_update = string * OpamParserTypes.env_update_op * string

module URL : sig
  type t =
    { url : Dune_lang.Url.t
    ; mirrors : Dune_lang.Url.t list
    ; checksum : Checksum.t list
    ; subpath : string option
    }

  val of_url : Dune_lang.Url.t -> t

  val make
    :  mirrors:Dune_lang.Url.t list
    -> checksum:Checksum.t list
    -> subpath:string option
    -> Dune_lang.Url.t
    -> t

  val with_subpath : string -> t -> t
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
    ; install : command list
    ; substs : Stdune.Path.Local.t list
    ; patches : (Stdune.Path.Local.t * OpamFilter.t option) list
    ; build_env : env_update list
    ; extra_sources : (Stdune.Path.Local.t * URL.t) list
    ; depexts : (Sys_pkg.Set.t * OpamFilter.t) list
    ; pin_depends : (OpamPackage.t * Dune_lang.Url.t) list
    ; url : URL.t option
    ; synopsis : string option
    ; format_errors : (string * bad_format) list
    }

  val format_version : string
  val current_version : string
  val empty : t
  val create : OpamPackage.t -> t
  val equal : t -> t -> bool
  val name : t -> Dune_lang.Package_name.t
  val package : t -> OpamPackage.t
  val has_flag : package_flag -> t -> bool
  val cleanup_depopts : OpamFilter.filtered_formula -> OpamFilter.filtered_formula
  val cleanup_conflicts : OpamFilter.filtered_formula -> OpamFilter.filtered_formula
end
