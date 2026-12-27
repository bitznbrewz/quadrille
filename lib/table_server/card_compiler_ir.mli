(** Private JSON IR extraction, lowering, summary formatting, and Sparky prompts for
    [Card_compiler]. *)

open! Core
open Quadrille_table

(** Extract the outermost JSON object after stripping [<think>...</think>] tags and
    markdown code fences. *)
val extract_json_object : string -> Yojson.Safe.t Or_error.t

val json_field : Yojson.Safe.t -> string -> Yojson.Safe.t option
val json_string_opt : Yojson.Safe.t -> string -> string option

(** Return [true] iff [json] supplies a well-formed ["catalog_abilities"] or
    ["abilities"] list where every item parses as a valid catalog ability (or the list
    is explicitly empty [[]]). Evaluated before printed-keyword sanitization so printed
    Haste cannot mask malformed entries such as [[null]] or [[{"kind":"bogus"}]]. *)
val has_valid_catalog_abilities_field : Yojson.Safe.t -> bool

(** Lower the ["catalog_abilities"] / ["abilities"] array of a JSON response into
    sanitized [Quadrille_core.Catalog.Ability.t] values. *)
val lower_catalog_abilities_json
  :  card:Card_ref.t
  -> Yojson.Safe.t
  -> Quadrille_core.Catalog.Ability.t list

(** Lower a Sparky JSON IR object into a [Cr_card_dsl.Card_def.t] and validate it through
    [Cr_engine.validate_card_def] (Stage 1 linter + Honesty Rule + Stage 2 sandbox). *)
val lower_cr_dsl_json
  :  card:Card_ref.t
  -> Yojson.Safe.t
  -> (Quadrille_rules.Cr_card_dsl.Card_def.t * string list, string) Result.t

(** Generate a crisp one-line human-readable summary for a compiled [Card_def.t]. *)
val summarize_card_def : Quadrille_rules.Cr_card_dsl.Card_def.t -> string

(** Constant Sparky system prompts (maximize Flare KV prefix caching). *)
val catalog_only_system_prompt : string

val combined_cr_dsl_system_prompt : string
val format_user_prompt : card:Card_ref.t -> rulings:string list -> string
