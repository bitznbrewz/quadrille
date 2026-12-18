(** Private deterministic metadata extraction, catalog sanitization, and 0-LLM fast-paths
    for [Card_compiler]. *)

open! Core
open Quadrille_table

val parse_pt_opt : string option -> int option
val front_oracle_text : Card_ref.t -> string
val parse_front_type_line : Card_ref.t -> Quadrille_core.Card_metadata.Type_line.t

val parse_basic_land_type_opt
  :  string
  -> Quadrille_rules.Cr_types.Basic_land_type.t option

val extract_cr_subtypes : Card_ref.t -> Quadrille_rules.Cr_types.Subtype.t list
val parse_proto_color_opt : string -> Quadrille_protocol.Card.Color.t option
val parse_core_color_opt : string -> Quadrille_core.Color.t option
val parse_keyword_token : string -> Quadrille_rules.Cr_types.Cr_keyword.t option
val extract_printed_keywords : Card_ref.t -> Quadrille_rules.Cr_types.Cr_keyword.t list

val extract_back_land
  :  Card_ref.t
  -> Quadrille_rules.Cr_card_dsl.Face_def.land_face option

val is_pure_mana_only_land_face : Card_face.t -> bool
val multi_face_omission_reason : Card_ref.t -> string option

(** Sanitize catalog abilities against deterministic card metadata. *)
val sanitize_catalog_abilities
  :  Card_ref.t
  -> Quadrille_core.Catalog.Ability.t list
  -> Quadrille_core.Catalog.Ability.t list

(** Construct a [Catalog.Entry.t] taking all card stats strictly from [Card_ref.t]. *)
val build_catalog_entry
  :  Card_ref.t
  -> Quadrille_core.Catalog.Ability.t list
  -> Quadrille_core.Catalog.Entry.t

(** Deterministic 0-LLM fast-paths (also re-exported for offline unit tests). *)
val try_fast_path_catalog : Card_ref.t -> Quadrille_core.Catalog.Entry.t option

val try_fast_path_rules
  :  Card_ref.t
  -> (Quadrille_rules.Cr_card_dsl.Card_def.t * string list) option
