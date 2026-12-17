(** Fast O(1)-indexed typed Commander card catalog (6,000+ cards from
    [catalogs/edh_staples.sexp]), structured trait extraction for both
    [quadrille.goldfish] and [quadrille.rules], and deck/pod coverage auditing. *)

open! Core

module Tutor_target : sig
  type t =
    | Any
    | Land
    | Creature
    | Artifact
    | Instant_or_sorcery
    | Mana_rock
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

module Interaction_kind : sig
  type t =
    | Counterspell
    | Removal
    | Board_wipe
    | Protection
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

module Ability : sig
  type t =
    | Mana_producer of
        { produces : Mana.Production.t
        ; amount : int
        }
    | Ramp of
        { lands_fetched : int
        ; tapped : bool
        ; basic_only : bool
        ; to_hand : int
        }
    | Card_draw of int
    | Tutor of
        { target : Tutor_target.t
        ; to_hand : bool
        }
    | Interaction of Interaction_kind.t
    | Extra_land_drop of int
    | Landfall_draw of int
    | Enters_tapped
    | Haste
    | Enters_tapped_after of int
    | Enters_tapped_unless_reveal of string list
    | Return_land_on_entry
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Role : sig
  type t =
    | Land
    | Mana_producer
    | Ramp
    | Card_draw
    | Tutor
    | Counterspell
    | Removal
    | Board_wipe
    | Protection
    | Threat
    | Utility
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  val to_string : t -> string
end

module Entry : sig
  type t =
    { name : string
    ; mana_cost : Mana.Cost.t
    ; cmc : int
    ; supertypes : Card_metadata.Supertype.t list
    ; card_types : Card_metadata.Card_type.t list
    ; subtypes : string list
    ; abilities : Ability.t list
    ; power : int option
    ; toughness : int option
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val make
    :  name:string
    -> ?mana_cost:Mana.Cost.t
    -> ?supertypes:Card_metadata.Supertype.t list
    -> card_types:Card_metadata.Card_type.t list
    -> ?subtypes:string list
    -> ?abilities:Ability.t list
    -> ?power:int
    -> ?toughness:int
    -> unit
    -> t

  val of_metadata : ?abilities:Ability.t list -> Card_metadata.t -> t

  val to_metadata
    :  ?color_identity:Color_identity.t
    -> ?oracle_text:string
    -> ?keywords:Card_metadata.Keyword.t list
    -> t
    -> Card_metadata.t

  val name_matches : target:string -> t -> bool @@ portable
  val is_land : t -> bool @@ portable
  val is_basic_land : t -> bool @@ portable
  val is_legendary : t -> bool @@ portable
  val is_creature : t -> bool @@ portable
  val is_artifact : t -> bool @@ portable
  val is_enchantment : t -> bool @@ portable
  val is_instant : t -> bool @@ portable
  val is_sorcery : t -> bool @@ portable
  val is_permanent : t -> bool @@ portable
  val enters_tapped : t -> bool @@ portable
  val has_haste : t -> bool @@ portable
  val mana_productions : t -> (Mana.Production.t * int) list @@ portable
  val is_mana_producer : t -> bool @@ portable
  val max_mana_produced : t -> int @@ portable
  val is_mana_rock : t -> bool @@ portable
  val is_mana_dork : t -> bool @@ portable
  val is_ramp : t -> bool @@ portable
  val is_card_draw : t -> bool @@ portable
  val is_tutor : t -> bool @@ portable
  val is_interaction : t -> bool @@ portable
  val is_instant_interaction : t -> bool @@ portable
  val extra_land_drops : t -> int @@ portable
  val landfall_draws : t -> int @@ portable
  val colors : t -> Color.t list @@ portable
  val color_identity : t -> Color.t list
  val effective_cost_with_tax : commander_tax:int -> t -> Mana.Cost.t @@ portable
  val to_string : t -> string
end

module Traits : sig
  type t =
    { is_land : bool
    ; is_basic_land : bool
    ; is_mana_producer : bool
    ; mana_productions : (Mana.Production.t * int) list
    ; max_mana_produced : int
    ; is_mana_rock : bool
    ; is_mana_dork : bool
    ; is_ramp : bool
    ; ramp_lands_fetched : int
    ; is_card_draw : bool
    ; draw_amount : int
    ; is_tutor : bool
    ; tutor_targets : Tutor_target.t list
    ; is_interaction : bool
    ; interaction_kinds : Interaction_kind.t list
    ; is_instant_interaction : bool
    ; extra_land_drops : int
    ; landfall_draws : int
    ; enters_tapped : bool
    ; has_haste : bool
    ; roles : Role.t list
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  val of_entry : Entry.t -> t
end

(** Deterministic oracle-text fallback ability inference when a card is not in
    the compiled sexp catalog. *)
val infer_abilities_from_metadata : Card_metadata.t -> Ability.t list

(** Fast O(1) case-insensitive catalog indexed by both full name and front-face name. *)
type t

val empty : unit -> t
val of_entries : Entry.t list -> t
val copy : t -> t

(** Return a new catalog with [overlay] entries taking precedence over [base]. *)
val merge : base:t -> overlay:t -> t

val add : t -> Entry.t -> unit
val size : t -> int
val mem : t -> string -> bool
val find : t -> string -> Entry.t option
val all_entries : t -> Entry.t list

(** Load a compiled S-expression catalog file (such as [catalogs/edh_staples.sexp]),
    optionally overlaying it on top of [~base]. *)
val load_sexp_file : ?base:t -> string -> t Or_error.t

(** Resolve a [Card_metadata.t] against [t]: uses the catalog entry if present,
    otherwise converts [meta] with deterministic oracle-text trait inference. *)
val resolve_metadata : t -> Card_metadata.t -> Entry.t

module Audit_report : sig
  type t =
    { deck_name : string
    ; total_cards : int
    ; unique_cards : int
    ; catalog_hits : int
    ; unique_hits : int
    ; coverage_rate : float
    ; classified_cards : int
    ; missing_cards : string list
    ; unclassified_cards : string list
    ; lands_without_mana : string list
    ; role_counts : (Role.t * int) list
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  val to_string : t -> string
end

module Pod_audit_report : sig
  type t =
    { catalog_size : int
    ; total_cards : int
    ; total_hits : int
    ; overall_coverage_rate : float
    ; seats : (string * Audit_report.t) list
    ; all_missing_cards : string list
    ; all_unclassified_cards : string list
    ; all_lands_without_mana : string list
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  val to_string : t -> string
end

val audit_names : ?deck_name:string -> t -> string list -> Audit_report.t
val audit_decklist : t -> Decklist.t -> Audit_report.t
val audit_pod : t -> Decklist.Pod.t -> Pod_audit_report.t

(** Immutable, multidomain-safe read-only catalog snapshot backed by sorted
    immutable arrays ([iarray]). Statically crosses OxCaml's [portable] and
    [contended] modes so worker domains can query card definitions without
    synchronization. *)
module Snapshot : sig
  type catalog := t
  type t : value mod contended portable

  val of_catalog : catalog -> t
  val size : t -> int @@ portable
  val find : t -> string -> Entry.t option @@ portable
  val mem : t -> string -> bool @@ portable
  val all_entries : t -> Entry.t list @@ portable
end
