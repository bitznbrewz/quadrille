(** Sparky-powered and deterministic fast-path card compiler producing both
    [Quadrille_core.Catalog.Entry.t] entries (for goldfish/bracket/refine) and validated
    [Quadrille_rules.Cr_card_dsl.Card_def.t] definitions (for [Cr_engine]). *)

open! Core
open Async
open Quadrille_table

type compile_request =
  { card : Card_ref.t
  ; need_catalog : bool
  ; need_rules : bool
  ; rulings : string list
  }

type compile_outcome =
  { card_name : string
  ; catalog_entry : Quadrille_core.Catalog.Entry.t option
  ; rules_def : Quadrille_rules.Cr_card_dsl.Card_def.t option
  ; rules_status :
      [ `Already_builtin
      | `Compiled_full
      | `Compiled_partial of string
      | `Failed of string
      | `Skipped
      ]
  ; summary : string
  ; sexp_preview : string option
  ; warnings : string list
  }

type custom_compiler = compile_request -> compile_outcome Deferred.t
type t

val create
  :  sparky_config:Bot_seat.Sparky_config.t
  -> ?max_concurrent_jobs:int
  -> ?custom_compiler:custom_compiler
  -> unit
  -> t

val sparky_config : t -> Bot_seat.Sparky_config.t
val sparky_configured : t -> bool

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

(** Deterministic 0-LLM fast-paths (also exposed for offline unit tests). *)
val try_fast_path_catalog : Card_ref.t -> Quadrille_core.Catalog.Entry.t option

val try_fast_path_rules
  :  Card_ref.t
  -> (Quadrille_rules.Cr_card_dsl.Card_def.t * string list) option

(** Extract the outermost JSON object after stripping [<think>...</think>] tags and
    markdown code fences. *)
val extract_json_object : string -> Yojson.Safe.t Or_error.t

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

(** Format the user prompt sent to Sparky (including all secondary faces for multi-face
    cards). *)
val format_user_prompt : card:Card_ref.t -> rulings:string list -> string

(** Compile a single card (deduplicating concurrent in-flight compilations of the same
    card + flags). *)
val compile_one : t -> compile_request -> compile_outcome Deferred.t

(** Compile a batch of cards with server-wide bounded concurrency and optional progress
    callbacks. Failures on individual cards never abort sibling cards. *)
val compile_batch
  :  t
  -> ?on_progress:
       (completed:int
        -> total:int
        -> current_card:string option
        -> stage:Protocol.Compile_stage.t
        -> unit)
  -> compile_request list
  -> compile_outcome list Deferred.t
