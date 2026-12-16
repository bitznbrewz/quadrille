(** Multiplayer-ready game state for Commander (EDH) simulations, built with Jane Street's
    [Core] and [Splittable_random]. *)

open! Core
module Player_id = Int

module Phase : sig
  type t =
    | Untap
    | Upkeep
    | Draw
    | Main1
    | Combat
    | Main2
    | End
  [@@deriving sexp, compare, equal]
end

module Permanent : sig
  type t =
    { instance_id : int
    ; card : Card.t
    ; tapped : bool
    ; summoning_sick : bool
    ; turn_entered : int
    ; controller : Player_id.t
    ; owner : Player_id.t
    }
  [@@deriving sexp, compare, equal]
end

module Player : sig
  type t =
    { id : Player_id.t
    ; name : string
    ; commander_name : string
    ; library : Card.t list
    ; hand : Card.t list
    ; graveyard : Card.t list
    ; exile : Card.t list
    ; command_zone : Card.t list
    ; commander_tax : int
    ; commander_casts : int
    ; mana_pool : Mana.Pool.t
    ; life : int
    ; lands_played_this_turn : int
    ; mulligans_taken : int
    }
  [@@deriving sexp, compare, equal]
end

type t =
  { players : Player.t array
  ; active_player : Player_id.t
  ; turn_order : Player_id.t list
  ; battlefield : Permanent.t list
  ; turn_number : int
  ; phase : Phase.t
  ; rng_seed : int
  ; rng : (Splittable_random.t[@sexp.opaque])
  ; next_instance_id : int
  ; priority_tutor_targets : string list list
  }
[@@deriving sexp_of]

(** Initialize a seeded multiplayer pod state from a non-empty list of decks. Shuffles
    each player's library deterministically from [seed]. *)
val init_multiplayer
  :  seed:int
  -> ?starting_life:int
  -> ?priority_tutor_targets:string list list
  -> Deck.t list
  -> t
  @@ portable

(** Initialize a seeded single-player goldfish state for [deck]. *)
val init_solitaire
  :  seed:int
  -> ?starting_life:int
  -> ?priority_tutor_targets:string list list
  -> Deck.t
  -> t
  @@ portable

(** {2 Player and zone accessors} *)

val player : t -> Player_id.t -> Player.t @@ portable
val active_player_state : t -> Player.t @@ portable
val update_player : t -> Player_id.t -> f:(Player.t -> Player.t) @ local -> t @@ portable
val player_permanents : t -> Player_id.t -> Permanent.t list @@ portable
val player_lands : t -> Player_id.t -> Permanent.t list @@ portable
val max_lands_per_turn : t -> Player_id.t -> int @@ portable
val can_play_land : t -> Player_id.t -> bool @@ portable
val commander_on_battlefield : t -> Player_id.t -> bool @@ portable

(** {2 Library and hand operations} *)

val shuffle_library : t -> Player_id.t -> t @@ portable
val draw_one : t -> Player_id.t -> t @@ portable
val draw_cards : t -> Player_id.t -> int -> t @@ portable
val return_hand_to_library_and_shuffle : t -> Player_id.t -> t @@ portable
val put_hand_indices_on_bottom : t -> Player_id.t -> int list -> t @@ portable

(** {2 Mana source modeling} *)

(** Floating mana plus mana producible from all currently untapped, ready mana sources
    controlled by the player. *)
val potential_mana_pool : t -> Player_id.t -> Mana.Pool.t @@ portable

(** Total mana producible across all non-summoning-sick mana sources controlled by the
    player (ignoring tapped state). *)
val total_mana_capacity : t -> Player_id.t -> int @@ portable

(** {2 Battlefield entry, spell casting, and ability resolution} *)

(** Whether [card] would enter tapped given the current lands and hand. *)
val enters_tapped : t -> Player_id.t -> Card.t -> bool @@ portable

(** Place [card] onto the battlefield under the player's control, triggering landfall draw
    abilities when [card] is a land. *)
val enter_battlefield
  :  ?tapped_override:bool
  -> t
  -> Player_id.t
  -> Card.t
  -> t
  @@ portable

val play_land_from_hand : t -> Player_id.t -> int -> t option @@ portable

(** Resolve a tutor effect, prioritizing missing cards from [priority_tutor_targets]
    (defaulting to [t.priority_tutor_targets]) when legal for [target]. *)
val resolve_tutor
  :  ?priority_tutor_targets:string list list
  -> t
  -> Player_id.t
  -> target:Card.Tutor_target.t
  -> to_hand:bool
  -> t
  @@ portable

val cast_from_hand : t -> Player_id.t -> int -> t option @@ portable
val cast_from_command_zone : t -> Player_id.t -> int -> t option @@ portable

(** {2 Turn phase transitions} *)

val start_turn : t -> t @@ portable
val cleanup_step : t -> t @@ portable
val advance_active_player : t -> t @@ portable
