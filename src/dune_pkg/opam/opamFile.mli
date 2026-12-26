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

open OpamTypes
open OpamParserTypes.FullPos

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
    :  ?mirrors:url list
    -> ?checksum:OpamHash.t list
    -> ?subpath:subpath
    -> url
    -> t

  val make
    :  mirrors:url list
    -> checksum:OpamHash.t list
    -> subpath:subpath option
    -> url
    -> t

  val url : t -> url
  val mirrors : t -> url list
  val checksum : t -> OpamHash.t list
  val subpath : t -> subpath option
  val with_url : url -> t -> t
end

module OPAM : sig
  type t =
    { opam_version : opam_version
    ; name : name option
    ; version : version option
    ; depends : filtered_formula
    ; depopts : filtered_formula
    ; conflicts : filtered_formula
    ; conflict_class : name list
    ; available : filter
    ; flags : package_flag list
    ; env : env_update list
    ; build : command list
    ; run_test : command list
    ; install : command list
    ; remove : command list
    ; substs : basename list
    ; patches : (basename * filter option) list
    ; build_env : env_update list
    ; features : (OpamVariable.t * filtered_formula * string) list
    ; extra_sources : (basename * URL.t) list
    ; messages : (string * filter option) list
    ; post_messages : (string * filter option) list
    ; depexts : (OpamSysPkg.Set.t * filter) list
    ; libraries : (string * filter option) list
    ; syntax : (string * filter option) list
    ; dev_repo : url option
    ; pin_depends : (package * url) list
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
    ; extra_files : (OpamFilename.Base.t * OpamHash.t) list option
    ; locked : string option
    ; format_errors : (string * OpamPp.bad_format) list
    ; ocaml_version : (OpamFormula.relop * string) OpamFormula.formula option
    ; os : (bool * string) generic_formula
    ; deprecated_build_test : command list
    ; deprecated_build_doc : command list
    }

  val format_version : opam_version
  val empty : t
  val create : package -> t
  val equal : t -> t -> bool
  val name : t -> name
  val package : t -> package
  val available : t -> filter
  val substs : t -> basename list
  val build_env : t -> env_update list
  val build : t -> command list
  val install : t -> command list
  val depends : t -> filtered_formula
  val depopts : t -> filtered_formula
  val depexts : t -> (OpamSysPkg.Set.t * filter) list
  val extra_sources : t -> (basename * URL.t) list
  val extensions : t -> value Stdune.String.Map.t
  val conflicts : t -> filtered_formula
  val conflict_class : t -> name list
  val patches : t -> (basename * filter option) list
  val author : t -> string list
  val flags : t -> package_flag list
  val has_flag : package_flag -> t -> bool
  val env : t -> env_update list
  val synopsis : t -> string option
  val url : t -> URL.t option
  val get_url : t -> url option
  val locked : t -> string option
  val format_errors : t -> (string * OpamPp.bad_format) list
  val dev_repo : t -> url option
  val pin_depends : t -> (package * url) list
  val with_name : name -> t -> t
  val with_version : version -> t -> t
  val with_depends : filtered_formula -> t -> t
  val with_depopts : filtered_formula -> t -> t
  val with_conflicts : filtered_formula -> t -> t
  val with_conflict_class : name list -> t -> t
  val with_build : command list -> t -> t
  val with_install : command list -> t -> t
  val with_extensions : value Stdune.String.Map.t -> t -> t
  val with_url : URL.t -> t -> t
  val with_format_errors : (string * OpamPp.bad_format) list -> t -> t
  val flags_of_tags : init:package_flag list -> string list -> package_flag list
  val cleanup_depopts : opam_version -> pos:pos -> filtered_formula -> filtered_formula
  val cleanup_conflicts : opam_version -> pos:pos -> filtered_formula -> filtered_formula
  val cleanup_dev_repo : opam_version -> pos:pos -> url -> url
  val post_parse : filename:string -> t -> t
end
