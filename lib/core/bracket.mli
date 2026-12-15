(** Codified Magic: The Gathering Commander Brackets (1-5) rules and
    heuristic deck classifier.

    Implements the official Wizards of the Coast / Commander Format Panel
    Commander Brackets framework (updated December 14, 2026, with the
    59-card Game Changers list across 5 categories) in two transparent layers:

    1. {b Deterministic Bracket Floor ([minimum_bracket])}: Hard structural
       rules covering Game Changers count (0 for B1-B2, up to 3 for B3,
       up to 6 for B4, unlimited for B5), Permanent Fast Mana Game Changers
       (0 for B1-B3, up to 3 for B4, unlimited for B5), Mass Land Denial
       (MLD -> B5), Extra-Turn spells and chaining (isolated -> B2+,
       chaining/repeatable -> B4+), and known 2-card infinite combos
       (any 2-card combo -> B4+).
    2. {b Heuristic Bracket Estimate ([estimated_bracket])}: Evaluates curve,
       fast mana, mana-base speed, ramp/draw/interaction density, nonland
       tutors, free interaction, cEDH meta signatures, and optional Monte Carlo
       goldfish velocity metrics to distinguish B1 vs. B2 vs. B3 and B4 vs. B5. *)

open! Core

(** Human-readable version tag for the codified ruleset and Game Changers list. *)
val rules_version : string

module Tier : sig
  type t =
    | Bracket_1 (** Exhibition: theme/flavor over power, 0 GCs, ~9+ turns *)
    | Bracket_2 (** Battlecruiser: unoptimized casual / precon baseline, 0 GCs, ~8+ turns *)
    | Bracket_3 (** Clash: strong synergy, up to 3 GCs (0 Perm. Fast Mana), no 2-card combos, 6-7 turns *)
    | Bracket_4 (** High-Power: up to 6 GCs (max 3 Perm. Fast Mana), 2-card combos ok, no MLD, 5+ turns *)
    | Bracket_5 (** Unlimited: unrestricted Commander including cEDH, MLD & unlimited GCs, any turn *)
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  val to_int : t -> int
  val of_int_opt : int -> t option
  val name : t -> string
  val short_label : t -> string
  val label : t -> string
  val expected_turns : t -> string
  val max_game_changers : t -> int option
  val max_permanent_fast_mana_game_changers : t -> int option
  val description : t -> string
  val max : t -> t -> t
  val min : t -> t -> t
end

module Game_changer_category : sig
  type t =
    | Disruption
    | Tutors
    | Resource_advantage
    | Permanent_fast_mana
    | Combo_pieces
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  val to_string : t -> string
end

module Combo_speed : sig
  type t =
    | Early (** Compact / low-mana 2-card infinite combo -> Bracket 4+ *)
    | Late (** High-mana / slower 2-card infinite combo -> Bracket 4+ *)
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val to_string : t -> string
end

module Combo_match : sig
  type t =
    { card_a : string
    ; card_b : string
    ; speed : Combo_speed.t
    ; description : string
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  val to_string : t -> string
end

module Extra_turn_hit : sig
  type t =
    { card_name : string
    ; repeatable_or_loop : bool
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Floor_trigger : sig
  type kind =
    | Game_changers of { count : int }
    | Mass_land_denial of { count : int }
    | Extra_turns of
        { count : int
        ; chaining : bool
        }
    | Two_card_combo of { speed : Combo_speed.t }
    | Permanent_fast_mana of { count : int }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  type t =
    { kind : kind
    ; floor : Tier.t
    ; cards : string list
    ; reason : string
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Heuristic_signal : sig
  type t =
    { label : string
    ; points : float
    ; detail : string
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Velocity_metrics : sig
  (** Optional Monte Carlo goldfish metrics (from [quadrille.goldfish]) used to
      refine pacing and combo-clock heuristics without coupling [quadrille.core]
      to the simulator. [turn_3_mana_mean] and [turn_5_mana_mean] are [None]
      when the corresponding turn was not simulated (or [num_games = 0]). *)
  type t =
    { num_games : int
    ; turn_3_mana_mean : float option
    ; turn_5_mana_mean : float option
    ; commander_cast_turn_mean : float option
    ; commander_cast_rate : float
    ; keep_opening_seven_rate : float
    ; fastest_combo_turn_median : float option
    ; fastest_combo_turn_p25 : float option
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Metrics : sig
  type t =
    { total_cards : int
    ; lands : int
    ; tapped_lands : int
    ; tapped_land_ratio : float
    ; avg_nonland_cmc : float
    ; ramp_count : int
    ; fast_mana_count : int
    ; has_sol_ring : bool
    ; card_draw_count : int
    ; tutor_count : int
    ; cheap_tutor_count : int
    ; interaction_count : int
    ; free_interaction_count : int
    ; cedh_staple_count : int
    ; cedh_commander : bool
    ; catalog_hits : int
    ; catalog_coverage : float
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Card_input : sig
  (** Normalized card input for bracket evaluation. Callers with only card names
      can build inputs from names + an optional [Catalog.t]; callers with
      Scryfall or pod metadata can also pass [oracle_text] / [metadata] /
      [entry] directly. *)
  type t =
    { name : string
    ; is_commander : bool
    ; quantity : int
    ; oracle_text : string option
    ; entry : Catalog.Entry.t option
    ; metadata : Card_metadata.t option
    ; game_changer_override : bool option
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  val make
    :  name:string
    -> ?is_commander:bool
    -> ?quantity:int
    -> ?oracle_text:string
    -> ?entry:Catalog.Entry.t
    -> ?metadata:Card_metadata.t
    -> ?game_changer_override:bool
    -> unit
    -> t
end

module Report : sig
  type t =
    { deck_name : string
    ; commanders : string list
    ; rules_version : string
    ; minimum_bracket : Tier.t
    ; estimated_bracket : Tier.t
    ; power_score : float
    ; game_changers : string list
    ; permanent_fast_mana_game_changers : string list
    ; mass_land_denial : string list
    ; extra_turns : Extra_turn_hit.t list
    ; extra_turn_chaining : bool
    ; two_card_combos : Combo_match.t list
    ; floor_triggers : Floor_trigger.t list
    ; signals : Heuristic_signal.t list
    ; metrics : Metrics.t
    ; velocity : Velocity_metrics.t option
    ; downgrade_suggestions : string list
    ; notes : string list
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  val to_string : t -> string
  val one_line_summary : t -> string
end

(** {1 Curated Official & Heuristic Registries} *)

(** Official 59-card Commander Game Changers list organized by the 5 official
    categories (December 14, 2026). *)
val game_changers_by_category : (Game_changer_category.t * string list) list

(** Sorted official 59-card Commander Game Changers list (December 14, 2026). *)
val game_changers : string list

(** Look up the official category of a Game Changer card (case-insensitive,
    matching full name or front-face name). *)
val game_changer_category : string -> Game_changer_category.t option

(** Case-insensitive check matching full name or front-face name. *)
val is_game_changer : string -> bool

(** True iff the card is one of the 12 Permanent Fast Mana Game Changers. *)
val is_permanent_fast_mana_game_changer : string -> bool

(** Curated Mass Land Denial cards plus conservative Oracle-text fallback. *)
val is_mass_land_denial : ?oracle_text:string -> string -> bool

(** Detect extra-turn cards and whether the card is repeatable / self-looping. *)
val classify_extra_turn : ?oracle_text:string -> string -> Extra_turn_hit.t option

(** Curated fast-mana staples (excluding universal Sol Ring, tracked separately). *)
val is_fast_mana : string -> bool

(** Curated free-interaction staples (Force of Will, Fierce Guardianship, etc.). *)
val is_free_interaction : string -> bool

(** Known high-signal 2-card infinite combos present in the given card names. *)
val detect_combos : string list -> Combo_match.t list

(** {1 Evaluation Entry Points} *)

val evaluate_cards
  :  ?deck_name:string
  -> ?catalog:Catalog.t
  -> ?velocity:Velocity_metrics.t
  -> Card_input.t list
  -> Report.t

val evaluate_decklist
  :  ?catalog:Catalog.t
  -> ?velocity:Velocity_metrics.t
  -> Decklist.t
  -> Report.t

(** Evaluate a list of card names. Any names passed in [~commanders] that are
    not already in [names] are prepended as commanders so callers may pass
    either the full 100-card list or the 99-card mainboard separately. *)
val evaluate_names
  :  ?deck_name:string
  -> ?commanders:string list
  -> ?catalog:Catalog.t
  -> ?velocity:Velocity_metrics.t
  -> string list
  -> Report.t

(** Format a concise reference guide of the codified Commander Brackets rules
    and the official Game Changers list. *)
val format_rules_reference : unit -> string
