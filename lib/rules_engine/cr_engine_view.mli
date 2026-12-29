(** Engine invariants, table talk, audit logging, hidden-info firewall projection,
    statistics, engine construction, and deterministic inspection helpers. *)

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state

val set_check_invariants : t -> bool -> unit
val invariant : t -> unit
val record_speech : t -> Seat.t -> Table_talk.Trigger.t -> Table_talk.Submission.t -> unit
val record_audit_event : t -> Event.Payload.t -> unit
val reveal_card_to_seat : t -> card_id:Ids.Card_instance_id.t -> viewer:Seat.t -> unit
val project_for_seat : t -> Seat.t -> View.Seat_view.t

val determinize_for_seat
  :  t
  -> observer:Seat.t
  -> seed:int
  -> sample_opponent_cards:
       (seat:Seat.t
        -> unknown_hand_count:int
        -> unknown_library_count:int
        -> rng:Splittable_random.t
        -> Card.Oracle_card.t list * Card.Oracle_card.t list)
  -> t

val events : t -> Event.t list
val events_since : t -> after_seq:Ids.Event_seq.t -> Event.t list
val stats : t -> Engine_intf.Engine_stats.t

val create
  :  game_id:Ids.Game_id.t
  -> seed:int
  -> ?max_turns:int
  -> ?enable_talk:bool
  -> ?opening_mulligans:bool
  -> ?extra_defs:Cr_card_dsl.Card_def.t String.Map.t
  -> decks:(Seat.t * Deck.t) list
  -> unit
  -> (t, string) Result.t

module Inspect : sig
  module Stack_item_info = View.Stack_entry_view

  module Opening_prompt : sig
    type t =
      | Keep_or_mull of
          { mulligans_taken : int
          ; next_mulligan_free : bool
          ; bottom_if_keep : int
          ; can_mulligan : bool
          ; hand_card_ids : Ids.Card_instance_id.t list
          }
      | Bottom of
          { mulligans_taken : int
          ; bottom_count : int
          ; hand_card_ids : Ids.Card_instance_id.t list
          }
    [@@deriving sexp, compare, equal]
  end

  val seats : t -> Seat.t list
  val turn : t -> int
  val turn_id : t -> int
  val phase : t -> Phase.t
  val active_seat : t -> Seat.t
  val priority_seat : t -> Seat.t
  val life : t -> Seat.t -> int
  val is_alive : t -> Seat.t -> bool
  val outcome : t -> Event.Game_outcome.t option
  val has_play_permission : t -> Seat.t -> Cr_object.t -> bool
  val delayed_trigger_count : t -> int
  val play_permission_count : t -> int
  val mana_pool : t -> Seat.t -> Mana_pool.t
  val open_mana_sources : t -> Seat.t -> int
  val hand : t -> Seat.t -> Cr_object.t list
  val visible_library_top : t -> Seat.t -> Cr_object.t option
  val revealed_library_top
    :  ?eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
    -> t
    -> Seat.t
    -> Cr_object.t option
  val library : t -> Seat.t -> Cr_object.t list
  val attraction_deck : t -> Seat.t -> Cr_object.t list
  val junkyard : t -> Seat.t -> Cr_object.t list
  val wishboard : t -> Seat.t -> Cr_object.t list
  val level : t -> Cr_object.t -> int
  val object_status : t -> Cr_object.t -> Quadrille_core.Rules_view.object_status option
  val player_status : t -> Seat.t -> Quadrille_core.Rules_view.player_status option
  val visit_links : t -> Cr_object.t -> Cr_object.t list
  val visits_this_turn : t -> Seat.t -> int
  val ring_level : t -> Seat.t -> int
  val ring_bearer : t -> Seat.t -> Cr_object.t option
  val tickets : t -> Seat.t -> int
  val graveyard : t -> Seat.t -> Cr_object.t list
  val exile : t -> Seat.t -> Cr_object.t list
  val command_zone : t -> Seat.t -> Cr_object.t list
  val battlefield : t -> Cr_object.t list
  val public_id_for_viewer
    :  t
    -> viewer:Seat.t option
    -> Ids.Card_instance_id.t
    -> Ids.Card_instance_id.t
  val public_seen_card_names : t -> observer:Seat.t -> String.Set.t Seat.Map.t
  val find_object : t -> Ids.Card_instance_id.t -> Cr_object.t option
  val all_objects : t -> Cr_object.t Ids.Card_instance_id.Map.t
  val stack_labels : t -> string list
  val stack_entries : ?viewer:Seat.t option -> t -> Stack_item_info.t list
  val stack_cast_plan : t -> Ids.Stack_item_id.t -> Cr_card_dsl.Cast_plan.t option

  (** Face visible when the spell or ability was announced. The source may
      have moved or changed faces since then. Face-down sources yield [None]. *)
  val stack_entries_with_faces
    : t -> (Stack_item_info.t * Card.Oracle_card.t option) list

  (** Project the public stack in one pass. Copies can be spells while
      their source remains on the battlefield or has already left play. *)
  val map_stack_entries
    :  ?viewer:Seat.t option
    -> t
    -> f:(Stack_item_info.t -> kind:[ `Spell | `Ability ] -> face:Card.Oracle_card.t option -> 'a)
    -> 'a list

  val event_revision : t -> int
  val set_public_id_allocator
    :  t
    -> [ `Disjoint_all | `Disjoint_no_foretell | `Shared_card_no_foretell ]
    -> unit

  val set_record_legacy_summaries : t -> [ `Pre_redacted | `Ba0d59a ] option -> unit
  val set_legacy_pre_track_b_rules : t -> bool -> unit
  val legacy_summary_overrides : t -> string Ids.Event_seq.Map.t

  val combat_attackers : t -> (Ids.Card_instance_id.t * Seat.t) list
  val combat_blockers : t -> (Ids.Card_instance_id.t * Ids.Card_instance_id.t) list
  val standing_yield : t -> Seat.t -> Action.Standing_yield.t option
  val set_standing_yield : t -> Seat.t -> Action.Standing_yield.t option -> unit
  val hold_priority : t -> Seat.t -> bool
  val set_hold_priority : t -> Seat.t -> bool -> unit

  (** Complete, deterministic gameplay state, including hidden cards, RNG,
      and suspended decisions. Excludes only the rejection count and trailing
      rejection events. For tests only. Never expose this in a player view. *)
  val gameplay_snapshot : t -> Sexp.t

  (** Run a synchronous scenario and unconditionally restore the action
      checkpoint, including object identities and the random stream. *)
  val with_saved_state : t -> f:(t -> 'a) -> 'a

  (** Replace a live suspension by the decoded form of its S-expression.
      Tests can resume it through the normal action API. *)
  val round_trip_suspension : t -> unit

  (** Declarations follow turn order. During simultaneous bottom selections
      each seat with an [opening_prompt] may act, and [advance] reports the
      first outstanding choice in seat order. *)
  val pending_prompt : t -> (Seat.t * Action.Prompt_kind.t) option
  val opening_prompt : t -> Seat.t -> Opening_prompt.t option
  val mulligan_status : t -> (Seat.t * int * bool) list
  val evaluated_battlefield : t -> Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  val evaluated_object : t -> Ids.Card_instance_id.t -> Evaluated_characteristics.t option

  (** Rules text on the current layer-1 face, after ability loss. Separately
      granted abilities are flags on [evaluated_object]. *)
  val evaluated_rules : t -> Ids.Card_instance_id.t -> Cr_card_dsl.Card_def.t option

  (** Use the same zone snapshot and predicates as targeting and triggers. *)
  val matches_filter
    :  t
    -> controller:Seat.t
    -> ?source:Ids.Card_instance_id.t
    -> Object_filter.t
    -> Ids.Card_instance_id.t
    -> bool

  val emblems : t -> Seat.t -> string list
  val commanders : t -> Seat.t -> Cr_object.t list
  val commander_damage_by_id : t -> defender:Seat.t -> Ids.Card_instance_id.t -> int
  val commander_casts_by_id : t -> Ids.Card_instance_id.t -> int

  (** Highest damage from one commander of the given owner. *)
  val commander_damage : t -> defender:Seat.t -> from_commander_owner:Seat.t -> int

  (** Total number of casts across this seat’s commanders. *)
  val commander_casts : t -> Seat.t -> int
  val experience_counters : t -> Seat.t -> int
  val attack_tax_against : t -> defender:Seat.t -> num_attackers:int -> int
  val set_life : t -> Seat.t -> int -> unit
  val set_phase : t -> ?active:Seat.t -> Phase.t -> unit

  val put_on_battlefield
    :  t
    -> owner:Seat.t
    -> ?controller:Seat.t
    -> ?tapped:bool
    -> ?summoning_sick:bool
    -> Card.Oracle_card.t
    -> Cr_object.t

  val put_in_hand : t -> owner:Seat.t -> Card.Oracle_card.t -> Cr_object.t
  val put_on_top_of_library : t -> owner:Seat.t -> Card.Oracle_card.t -> Cr_object.t
  val put_in_graveyard : t -> owner:Seat.t -> Card.Oracle_card.t -> Cr_object.t
  val replace_in_graveyard
    :  t
    -> owner:Seat.t
    -> remove:Ids.Card_instance_id.t
    -> Card.Oracle_card.t
    -> Cr_object.t
  val set_commander_casts : t -> Seat.t -> Ids.Card_instance_id.t -> int -> unit

  val attach_to
    :  t
    -> attachment_id:Ids.Card_instance_id.t
    -> target_id:Ids.Card_instance_id.t
    -> unit

  val add_continuous_effect : t -> Cr_layers.Continuous_effect.t -> unit
  val grant_extra_turn : t -> Seat.t -> unit
  val add_mana : t -> Seat.t -> Mana_symbol.t -> int -> unit
  val run_sbas_and_flush_triggers : t -> unit
  val resolve_all_stack : t -> unit
  val check_hidden_info_invariant : t -> unit
end
