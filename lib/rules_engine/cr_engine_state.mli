(** Core mutable state types and low-level helpers shared across the internal [Cr_engine]
    submodules. *)

open! Core
open Quadrille_protocol
open Cr_types
module Dsl = Cr_card_dsl

(* Once-per-turn restrictions belong to an ability, independent of its label. *)
type activation_kind = Printed of int | Granted | Cycling | Channel | Turn_face_up

type activation_plan =
  { obj_id : Ids.Card_instance_id.t
  ; kind : activation_kind
  ; ability : Dsl.Activated_ability_def.t
  ; targets : Dsl.Bound_targets.t
  ; chosen_x : int option
  }

type internal_action =
  | Int_pass
  | Int_play_land of
      { obj_id : Ids.Card_instance_id.t
      ; from_zone : Zone.t
      ; back_land : Dsl.Face_def.land_face option
      }
  | Int_cast_spell of Dsl.Cast_plan.t
  | Int_activate_ability of activation_plan

type x_action =
  | Cast of Dsl.Cast_plan.t * Card.Color.t list
  | Activate of activation_plan

(* CR 113.7a, 608.2h. An ability outlives its source. Record only
   information needed by pending abilities at the moment the source leaves.
   [became] identifies the immediate destination object for CR 400.7e. *)
type source_snapshot =
  { characteristics : Evaluated_characteristics.t option
  ; counters : int Counter_kind.Map.t
  ; tapped : bool
  ; was_attached_to : (Ids.Card_instance_id.t * Timestamp.t) option
  ; was_paired_with : (Ids.Card_instance_id.t * Timestamp.t) option
  ; dealt_damage_this_turn : bool
  ; chosen_mode : int option
  ; became : Timestamp.t
  }

type ability_source =
  { source_id : Ids.Card_instance_id.t
  ; source_timestamp : Timestamp.t
  ; public_face : Printed_characteristics.t option
  ; mutable last_known : source_snapshot option
  }

(* The subject can be the spell copied by Storm, including its cast choices. *)
type 'subject trigger =
  { source : ability_source
  ; triggered_by_trigger : bool
  ; is_chapter : bool
  ; controller : Seat.t
  ; label : string
  ; subject : 'subject option
  ; intervening_if : Dsl.Trigger_condition.t
  ; eff : Dsl.Effect.t
  ; trigger_amount : int
  ; affected_seat : Seat.t option
  ; optional_payment : Dsl.Trigger_payment.t option
  }

(* Only Additional_targets contributes to ward, retargeting and CR 608.2b.
   An empty list after filtering retains the announced split of Forked Bolt. *)
type stack_choice =
  | No_choice
  | Promised_gift of Seat.t
  | Additional_targets of { rule : Target_spec.t; targets : Action.Target.t list }

type target_version =
  { stamp : Timestamp.t
  ; controller_at_choice : Seat.t
  }

type stack_kind =
  | Spell of
      { plan : Dsl.Cast_plan.t
      ; is_copy : bool
      }
  | Triggered of trigger_subject trigger
  | Activated of
      { source : ability_source
      ; label : string
      ; resolution_text : string option
      ; eff : Dsl.Effect.t
      ; chosen_x : int option
      }

and stack_item =
  { stack_id : Ids.Stack_item_id.t
  ; origin_stack_id : Ids.Stack_item_id.t
  ; controller : Seat.t
  ; card_name : string
  ; oracle_text : string
  ; source_card_id : Ids.Card_instance_id.t
  ; target : Action.Target.t option
  ; target_rule : Target_spec.t
  ; choice : stack_choice
  ; announcements : string list
  ; target_versions : (Ids.Card_instance_id.t * target_version) list
  ; kind : stack_kind
  }

(* A subject is fixed by the triggering event (e.g. Ghyrson or ward). It
   is not a chosen target, even when the effect uses the same operation. *)
and trigger_subject =
  | Event_permanent of ability_source
  | Event_player of Seat.t
  | Event_stack_item of Ids.Stack_item_id.t
  | Storm_spell of stack_item

type pending_trigger = trigger_subject trigger

(* CR 603.7. One occurrence, with its own controller and source visit.
   The optional zone guard is checked at the event, before announcement. *)
module Delayed_trigger : sig
  type t =
    { step : Dsl.Trigger_event.step
    ; whose : Player_rel.t
    ; source_zone : Zone.t option
    ; trigger : pending_trigger
    }
end

(* A grant to one object is tied to its visit to the zone (CR 400.7).
   A filter grant can cover cards arriving after the grant resolved. *)
module Play_permission : sig
  type scope =
    | One of Ids.Card_instance_id.t * Timestamp.t
    | Matching of
        { filter : Object_filter.t
        ; source : ability_source
        ; affected : Seat.t option
        ; x : int option
        ; trigger_amount : int
        }

  type t =
    { player : Seat.t
    ; lands : bool
    ; zone : Zone.t
    ; scope : scope
    ; duration : Dsl.Permission_duration.t
    ; free_cast : bool
    ; stack_exit : Cr_object.stack_exit
    }
end

(* Keep unplaced triggers separate from triggers created by announcing
   targets. The latter wait for the next CR 603.3b round. *)
type trigger_batch =
  | Order_triggers of pending_trigger list
  | Place_triggers of pending_trigger list

type payment_option =
  | Choose_recipient of Seat.t
  | Pay_card of Ids.Card_instance_id.t
  | Pay_mana_mode of Ids.Card_instance_id.t option * Seat.t * Mana_symbol.t

type resolution_context =
  { resolving : stack_item
  ; mutable deeds_rev : Event.Resolution_deed.t list
  ; mutable final_summary : string option
  }

type replacement_choice =
  | Damage
  | Entry of Ids.Card_instance_id.t

type choice_origin =
  | Standalone
  | Rule_action
  | During_resolution of resolution_context
  | Replacement of replacement_choice * resolution_context option

type choice_continuation =
  | Resume_choice of
      { origin : choice_origin
      ; validate : int list -> (unit, string) Result.t
      ; resume : int list -> unit
      }
  | Choose_activation_payment of
      { plan : activation_plan
      ; candidates : payment_option list
      }
  | Trigger_payment_prompt of
      { item : stack_item
      ; payer : Seat.t
      ; event_subject : Action.Target.t option
      ; mana : Cr_mana_cost.t
      ; if_paid : [ `Prevent | `Resolve ]
      }
  | Choose_x of { action : x_action; x_options : int list }
  | Choose_trigger_target of
      { stack_id : Ids.Stack_item_id.t
      ; candidates : Action.Target.t list
      }

module Opening : sig
  type seat_stage =
    | Decide
    | Redraw
    | Chosen of Ids.Card_instance_id.t list
    | Bottom of
        { hand : Ids.Card_instance_id.t list
        ; count : int
        }
    | Kept

  type t =
    { stage : seat_stage Array.t
    ; mulls : int Array.t
    ; free_first : bool
    }

  val is_kept : t -> Seat.t -> bool
  val bottom_count : free_first:bool -> int -> int
end

(* CR 702.26g-i. Only a direct return is scheduled. Its indirect
   attachments follow it if that same object actually phases in. *)
type phase_return = Phase_in of Ids.Card_instance_id.t * Timestamp.t * phase_return list

type player_state =
  { deck_name : string
  ; deck_primer : string
  ; commander_colors : Card.Color.t list
  ; mutable alive : bool
  ; mutable life : int
  ; mana_pool : Mana_pool.t
  ; mutable library : Ids.Card_instance_id.t list
  ; mutable hand : Ids.Card_instance_id.t list
  ; mutable graveyard : Ids.Card_instance_id.t list
  ; mutable exile : Ids.Card_instance_id.t list
  ; mutable command_zone : Ids.Card_instance_id.t list
  ; mutable commander_casts : int
  ; commander_damage_from : int Array.t
  ; mutable standing_yield : Action.Standing_yield.t option
  ; mutable hold_priority : bool
  ; mutable drew_from_empty_library : bool
  ; mutable cards_drawn_this_turn : int
  ; mutable extra_land_drops_this_turn : int
  ; mutable spells_cast_this_turn : int
  ; mutable instants_sorceries_cast : int
  ; mutable life_gained_this_turn : int
  ; mutable cant_gain_life_this_turn : bool
  ; mutable life_lost_this_turn : int
  ; mutable dealt_damage_this_turn : bool
  ; mutable noncombat_damage_dealt_to_opps_this_turn : int
  ; mutable spells_cast_by_name : int String.Map.t
  ; mutable protected_until_next_turn : bool
  ; mutable hand_size_rule : (Timestamp.t * int option) option
  ; mutable hexproof_this_turn : bool
  ; mutable rad_counters : int
  ; mutable experience_counters : int
  ; mutable phase_in_at_untap : phase_return list
  }

type combat_damage_stage =
  | Pending_first_strike
  | In_first_strike_priority
  | Pending_regular
  | In_regular_priority
[@@deriving equal]

type walker_target =
  | Attacked of Ids.Card_instance_id.t
  | Removed_from_combat

type combat_state =
  { mutable attackers_declared : bool
  ; mutable walker_targets : walker_target Ids.Card_instance_id.Map.t
  ; mutable attacks : Action.Attack_assignment.t list
  ; mutable defenders_to_block : Seat.t list
  ; mutable blockers_declared : bool
  ; mutable blocks : Action.Block_assignment.t list
  ; mutable blocked_attackers : Ids.Card_instance_id.Set.t
  ; mutable blocking_creatures : Ids.Card_instance_id.Set.t
  ; mutable first_strikers : Ids.Card_instance_id.Set.t
  ; mutable damage_stage : combat_damage_stage
  ; mutable prevent_all_combat_damage : bool
  }

type eval_obj_key =
  { id : Ids.Card_instance_id.t
  ; controller : Seat.t
  ; owner : Seat.t
  ; timestamp : int
  ; tapped : bool
  ; phased_out : bool
  ; suspected : bool
  ; attached_to : Ids.Card_instance_id.t option
  ; copy_of : Printed_characteristics.t option
  ; paired_with : Ids.Card_instance_id.t option
  ; counter_state : int Counter_kind.Map.t
  ; attacking : bool
  ; dealt_damage : bool
  }
[@@deriving equal]

type eval_player_key =
  { alive : bool
  ; life : int
  ; hand_size : int
  ; graveyard_size : int
  ; dealt_damage : bool
  ; noncombat_damage : int
  ; lost : int
  ; gained : int
  ; draws : int
  ; casts : int
  ; instants : int
  ; experience : int
  ; rad : int
  }
[@@deriving equal]

type eval_cache_key =
  { active_seat : Seat.t
  ; player_filter_state : eval_player_key list
  ; effect_states : (int * int * bool) list
  ; objects : eval_obj_key list
  }
[@@deriving equal]

type t =
  { game_id : Ids.Game_id.t
  ; max_turns : int
  ; enable_talk : bool
  ; seats : Seat.t list
  ; extra_defs : Dsl.Card_def.t String.Map.t
  ; rng : Splittable_random.t
  ; objects : Cr_object.t Ids.Card_instance_id.Table.t
  ; players : player_state Array.t
  ; mutable battlefield : Ids.Card_instance_id.t list
  ; mutable stack : stack_item list
  ; mutable pending_triggers : pending_trigger list
  ; mutable delayed_triggers : Delayed_trigger.t list
  ; mutable play_permissions : Play_permission.t list
  ; mutable trigger_batches : trigger_batch list
  ; mutable active_effects : Cr_layers.Continuous_effect.t list
  ; mutable phased_static_grants : Int.Set.t Ids.Card_instance_id.Map.t
  ; mutable effect_provenance : (Seat.t * string * Ids.Stack_item_id.t option) Int.Map.t
  ; mutable commanders_pending_cz_sba : Ids.Card_instance_id.t list
  ; mutable extra_turns : Seat.t list
  ; mutable extra_combats : int
  ; mutable resume_turn : Seat.t option
  ; mutable turn : int
  ; mutable active_seat : Seat.t
  ; mutable priority_seat : Seat.t
  ; mutable phase : Phase.t
  ; mutable consecutive_passes : int
  ; mutable lands_played_this_turn : int
  ; mutable draw_step_done : bool
  ; mutable cleanup_priority : bool
  ; mutable total_spells_cast_this_turn : int
  ; mutable turn_talk_done : bool
  ; mutable combat_talk_done : bool
  ; mutable pending_talk : (Table_talk.Trigger.t * Seat.t list) option
  ; mutable pending_prompt : (Seat.t * Action.Prompt_kind.t) option
  ; mutable pending_internal_choices : internal_action list
  ; mutable pending_continuation : choice_continuation option
  ; mutable opening : Opening.t option
  ; mutable pending_first_turn : bool
  ; mutable pending_target_choices :
      (Ids.Stack_item_id.t * Seat.t * string * Action.Target.t list) list
  ; mutable combat : combat_state
  ; mutable next_card_id : Ids.Card_instance_id.t
  ; mutable next_stack_id : Ids.Stack_item_id.t
  ; mutable next_timestamp : int
  ; mutable next_effect_id : int
  ; mutable next_seq : Ids.Event_seq.t
  ; mutable events_rev : Event.t list
  ; mutable recent_talk_rev : Table_talk.Public_utterance.t list
  ; mutable recent_log_rev : string list
  ; mutable entry_reveals : (Ids.Card_instance_id.t * Timestamp.t * Card.Visibility.t) list
  ; state_hash_counts : (int * int list) Int.Table.t
  ; mutable outcome : Event.Game_outcome.t option
  ; mutable eval_cache :
      (eval_cache_key * Evaluated_characteristics.t Ids.Card_instance_id.Map.t) option
  ; mutable raw_priority_checks : int
  ; mutable auto_passes_compressed : int
  ; mutable prompt_reported : bool
  ; mutable decisions_requested : int
  ; mutable tier_1_decisions : int
  ; mutable tier_2_decisions : int
  ; mutable talk_windows_opened : int
  ; mutable utterances_spoken : int
  ; mutable illegal_actions_rejected : int
  ; mutable check_invariants : bool
  ; mutable resolving_stack_context : resolution_context option
  }

val split_n : 'a list -> int -> 'a list * 'a list
val shuffle_ids : Splittable_random.t -> 'a list -> 'a list
val conceal_reordered_cards : t -> Ids.Card_instance_id.t list -> unit
val shuffled_library : t -> Ids.Card_instance_id.t list -> Ids.Card_instance_id.t list
val draw_opening_hand : t -> Seat.t -> unit
val first_opening_prompt : t -> Opening.t -> (Seat.t * Action.Prompt_kind.t) option
val refresh_opening_prompt : t -> Opening.t -> unit
val empty_combat : unit -> combat_state
val player : t -> Seat.t -> player_state
val game_id : t -> Ids.Game_id.t
val deck_name : t -> Seat.t -> string
val deck_primer : t -> Seat.t -> string
val next_ts : t -> int
val next_eff_id : t -> int
val obj_exn : t -> Ids.Card_instance_id.t -> Cr_object.t
val track_source : Cr_object.t -> ability_source
val ability_source : stack_item -> ability_source option
val same_source_object : t -> ability_source -> bool
val additional_targets : stack_choice -> Action.Target.t list
val target_versions
  : t -> Action.Target.t option -> stack_choice -> (Ids.Card_instance_id.t * target_version) list
val same_target_object : t -> stack_item -> Action.Target.t -> bool
val retarget : t -> stack_item -> Action.Target.t option -> stack_item
val find_obj : t -> Ids.Card_instance_id.t -> Cr_object.t option
val lookup_def : t -> Card.Oracle_card.t -> Dsl.Card_def.t
val face_has_type : t -> Card.Oracle_card.t -> Card.Card_type.t -> bool
val prune_effect_provenance : t -> unit
val emit : t -> Event.Payload.t -> Ids.Event_seq.t
val all_seats : t -> Seat.t list
val still_playing : t -> Seat.t -> bool
val apnap_order_in_game : t -> active:Seat.t -> Seat.t list
val opponents_in_game : t -> Seat.t -> Seat.t list
val alive_seats : t -> Seat.t list
val next_alive_seat : t -> Seat.t -> Seat.t option
val first_priority_seat : t -> Seat.t
val prev_alive_seat : t -> Seat.t -> Seat.t option
val reject : t -> Seat.t -> string -> ('a, string) Result.t
val is_high_leverage_card : Card.Oracle_card.t -> from_command_zone:bool -> bool

val pending_choice_origin : t -> choice_origin
val resume_choice : t -> choice_origin -> (int list -> unit) -> int list -> unit
(** Use [~suspend_sbas:true] for choices within a single rules action outside
    resolution, such as simultaneous state-based actions (CR 704.3).
    [validate] runs before resuming. An error preserves the pending choice. *)
val choose : ?replacement:replacement_choice -> ?suspend_sbas:bool -> ?validate:(int list -> (unit, string) Result.t) -> t -> Seat.t -> string -> min:int -> max:int -> string list -> (int list -> unit) -> unit
val choose_one : ?replacement:replacement_choice -> ?suspend_sbas:bool -> ?validate:(int -> (unit, string) Result.t) -> t -> Seat.t -> string -> string list -> (int -> unit) -> unit
val choose_cards : ?replacement:replacement_choice -> ?suspend_sbas:bool -> t -> Seat.t -> string -> min:int -> max:int -> Ids.Card_instance_id.t list -> (Ids.Card_instance_id.t list -> unit) -> unit
val question_with_prior : string list -> string -> string
val choose_order : t -> Seat.t -> string -> 'a list -> describe:('a -> string) -> ('a list -> unit) -> unit
val after_choice : t -> (unit -> unit) -> unit
val finish_resolution : t -> resolution_context -> string -> unit
