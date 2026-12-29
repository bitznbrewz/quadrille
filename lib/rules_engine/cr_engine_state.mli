(** Core mutable state types and low-level helpers shared across the internal [Cr_engine]
    submodules. *)

open! Core
open Quadrille_protocol
open Cr_types
module Dsl = Cr_card_dsl

(* Once-per-turn restrictions belong to an ability, independent of its label. *)
type activation_kind = Printed of int | Granted | Cycling | Channel | Turn_face_up
[@@deriving sexp]

type activation_plan =
  { obj_id : Ids.Card_instance_id.t
  ; kind : activation_kind
  ; ability : Dsl.Activated_ability_def.t
  ; targets : Dsl.Bound_targets.t
  ; chosen_x : int option
  }
[@@deriving sexp]

type internal_action =
  | Int_pass
  | Int_play_land of
      { obj_id : Ids.Card_instance_id.t
      ; from_zone : Zone.t
      ; back_land : Dsl.Face_def.land_face option
      }
  | Int_exile_from_hand of
      { obj_id : Ids.Card_instance_id.t
      ; action : [ `Suspend of int | `Foretell of Cr_mana_cost.t ]
      ; cost : Cr_mana_cost.t
      }
  | Int_cast_spell of Dsl.Cast_plan.t
  | Int_activate_ability of activation_plan
[@@deriving sexp]

type x_action =
  | Cast of Dsl.Cast_plan.t * Card.Color.t list
  | Activate of activation_plan * Card.Color.t list
[@@deriving sexp]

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
[@@deriving sexp]

type ability_source =
  { source_id : Ids.Card_instance_id.t
  ; source_timestamp : Timestamp.t
  ; source_refresh : Timestamp.t option
  ; public_face : Printed_characteristics.t option
  }
[@@deriving sexp]

(* The subject can be the spell copied by Storm, including its cast choices. *)
type 'subject trigger =
  { source : ability_source
  ; triggered_by_trigger : bool
  ; ability_index : int option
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
[@@deriving sexp]

(* Only Additional_targets contributes to ward, retargeting and CR 608.2b.
   An empty list after filtering retains the announced split of Forked Bolt. *)
type stack_choice =
  | No_choice
  | Promised_gift of Seat.t
  | Additional_targets of { rule : Target_spec.t; targets : Action.Target.t list }
[@@deriving sexp]

type target_version =
  { stamp : Timestamp.t
  ; controller_at_choice : Seat.t
  ; public_id_at_choice : Ids.Card_instance_id.t option
  }
[@@deriving sexp]

(* A copy of a card can be cast and paid for without moving a physical
   card to the stack. A copy of a spell was never cast (CR 707.10, 707.12). *)
type spell_origin =
  | Cast_card
  | Cast_copy of Card.Color.t list
  | Spell_copy
[@@deriving sexp]

type stack_kind =
  | Spell of
      { plan : Dsl.Cast_plan.t
      ; origin : spell_origin
      }
  | Triggered of trigger_subject trigger
  | Activated of
      { source : ability_source
      ; label : string
      ; resolution_text : string option
      ; paid : Eval_filter.result option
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
  | Event_cards of ability_source list
  | Event_player of Seat.t
  | Event_stack_item of Ids.Stack_item_id.t
  | Event_spell of stack_item * Cr_keyword.t option
[@@deriving sexp]

type pending_trigger = trigger_subject trigger
[@@deriving sexp]

(* CR 603.7. One occurrence or an explicit duration, with the creating source visit.
   The optional zone guard is checked at the event, before announcement. *)
module Delayed_trigger : sig
  type t =
    { event : Dsl.Core_effect.delayed_event
    ; whose : Player_rel.t
    ; source_zone : Zone.t option
    ; trigger : pending_trigger
    }
  [@@deriving sexp]
end

(* A grant to one object is tied to its visit to the zone (CR 400.7).
   A filter grant can cover cards arriving after the grant resolved. *)
module Play_permission : sig
  type mode =
    | Normal
    | On_adventure
    | Flashback of Cr_mana_cost.t
    | Foretold of Cr_mana_cost.t
  [@@deriving sexp, compare, equal]

  type scope =
    | One of Ids.Card_instance_id.t * Timestamp.t
    | Matching of
        { filter : Object_filter.t
        ; source : ability_source
        ; affected : Seat.t option
        ; x : int option
        ; trigger_amount : int
        }
  [@@deriving sexp]

  type t =
    { player : Seat.t
    ; lands : bool
    ; zone : Zone.t
    ; scope : scope
    ; mode : mode
    ; duration : Dsl.Permission_duration.t
    ; free_cast : bool
    ; stack_exit : Cr_object.stack_exit
    }
  [@@deriving sexp]
end

(* Keep unplaced triggers separate from triggers created by announcing
   targets. The latter wait for the next CR 603.3b round. *)
type trigger_batch =
  | Order_triggers of pending_trigger list
  | Place_triggers of pending_trigger list
[@@deriving sexp]

type payment_option =
  | Choose_recipient of Seat.t
  | Pay_card of Ids.Card_instance_id.t
  | Pay_mana_mode of Ids.Card_instance_id.t option * Seat.t * Mana_symbol.t
[@@deriving sexp]

(* Only data crosses a decision boundary. A reference to a live card is an
   instance ID. Frozen facts (an assignment, a cost, a previous result) are
   values, never aliases to a mutable player, pool or battlefield object. *)
type card_id = Ids.Card_instance_id.t [@@deriving sexp, equal]
type graveyard_orders = (Seat.t * card_id list) list [@@deriving sexp]

type resolution_context =
  { resolving : stack_item
  ; deeds_rev : Event.Resolution_deed.t list
  ; final_summary : string option
  ; final_legacy_summary : string option [@sexp.option]
  ; returned_legacy_summary : string option [@sexp.option]
  ; previous : Eval_filter.result option
  }
[@@deriving sexp]

type replacement_choice =
  | Damage
  | Entry of card_id
[@@deriving sexp]

type choice_origin =
  | Standalone
  | Rule_action
  | During_resolution
  | Replacement of replacement_choice
[@@deriving sexp]

type additional_payment =
  { retrace_lands : card_id list option
  ; discardable : card_id list
  ; life_or_discard : int option
  ; discard_required : bool
  ; required_life : int
  ; pay_x_life : bool
  ; sacrifice_reduction : (int * card_id list) option
  }
[@@deriving sexp]

module Stack_frame : sig
  type cast =
    { seat : Seat.t
    ; stack_id : Ids.Stack_item_id.t
    ; plan : Dsl.Cast_plan.t
    ; cost : Cr_mana_cost.t
    ; leave_open : Card.Color.t list
    ; payment : Cr_mana.Payment_plan.t
    ; life_payments : int list
    ; extra : additional_payment
    ; x_life : int
    ; retrace_land : card_id option
    ; discard : card_id option
    ; additional_life : int
    ; sacrifices : card_id list
    ; casualty_paid : int
    }
  [@@deriving sexp]

  type activation =
    { seat : Seat.t
    ; plan : activation_plan
    ; payment : payment_option list
    ; mana : Cr_mana.Payment_plan.t
    }
  [@@deriving sexp]

  type modes = (string * Dsl.Core_effect.t) list [@@deriving sexp]

  type copying =
    { original : stack_item
    ; remaining : int
    ; label : string
    ; retarget_by : Seat.t option
    ; chosen_rev : Action.Target.t option list
    }
  [@@deriving sexp]

  type choice =
    | Modes of stack_item * modes * int list
    | Independent_target of
        stack_item * modes * Action.Target.t option * Action.Target.t list
    | Mode_targets of Ids.Stack_item_id.t * modes * Target_spec.t * Action.Target.t list
    | Gift of stack_item * Seat.t list
    | Other_targets of stack_item * Target_spec.t * Action.Target.t list
    | All_targets of Ids.Stack_item_id.t * Target_spec.t * Action.Target.t list
    | Activation_target of activation_plan * Target_spec.t * card_id list
    | Divide of stack_item * Target_spec.t * Action.Target.t list
    | Sacrifice_for_cost of Dsl.Cast_plan.t * Card.Color.t list * card_id list
    | Pay_casualty of cast * int list * card_id list
    | Delve of cast * card_id list
    | Improvise of cast * card_id list
    | Retrace of cast * card_id list
    | Life_or_discard of cast * card_id list * Cr_mana.Payment_plan.t option
    | Copy_target of copying * Action.Target.t option list
    | Order_copies of stack_item list * int
    | Cast_during_resolution of Dsl.Cast_plan.t list
    | Choose_copy_to_cast of Dsl.Cast_plan.t list * ability_source list
    | Pay_trigger_life of stack_item * int * [ `Prevent | `Resolve ]
  [@@deriving sexp]

  type step =
    | Pay_cast of cast
    | Commit_cast of cast * graveyard_orders
    | Announce_cast of cast
    | Pay_activation of activation * graveyard_orders
    | Permanent_entered of Seat.t * card_id * Dsl.Cast_plan.t
    | Copy_group of [ `Order | `Copy ] * stack_item list * int
    | Offer_copies of Seat.t * ability_source list
    | Leave_stack of card_id * Seat.t option
  [@@deriving sexp]
end

module Zone_frame : sig
  type entrant =
    { card : card_id
    ; controller : Seat.t
    ; attach_to : card_id option
    ; force_tapped : bool
    ; was_cast : bool
    ; back_land : Dsl.Face_def.land_face option
    }
  [@@deriving sexp]

  type entry =
    { request : entrant
    ; entering_controller : Seat.t
    ; untap_replacement : bool
    ; back_face : Printed_characteristics.t option
    ; tapped : bool
    ; extra_counters : (Counter_kind.t * int) list
    ; chosen_mode : int option
    }
  [@@deriving sexp]

  type batch =
    { prepared_rev : entry list
    ; remaining : entrant list
    }
  [@@deriving sexp]

  type roll_purpose =
    | Effect_result
    | Visit
    | Entering of batch * entry * int option
  [@@deriving sexp]

  type roll =
    { roller : Seat.t
    ; sides : int
    ; purpose : roll_purpose
    ; ignores : Seat.t option list
    ; rolls : int list
    ; remaining_results : int list
    ; rerolls : (card_id * Cr_mana_cost.t) list
    ; exchanges : card_id list
    }
  [@@deriving sexp]

  type entry_order =
    { groups : (Seat.t * entry list) list
    ; ordered_rev : entry list
    ; announced : string list
    }
  [@@deriving sexp]

  type moves =
    { cards : (card_id * Zone.t) list
    ; to_top : bool
    ; is_cost : bool
    ; revealed : bool
    ; order_graveyard : bool
    }
  [@@deriving sexp]

  type sba =
    { losses : (Seat.t * Event.Elimination_reason.t) list
    ; deaths : (card_id * Event.Destroy_cause.t) list
    ; sacrifices : card_id list
    ; leaving : card_id list
    ; detach : card_id list
    ; counters : (card_id * int) list
    }
  [@@deriving sexp]

  type sba_task =
    | Commander_return of card_id
    | Legend of string * card_id list
    | Order_graveyard of card_id list
  [@@deriving sexp]

  type sba_round =
    { actions : sba
    ; announced : string list
    ; returns : card_id list
    ; losers : card_id list
    ; orders : graveyard_orders
    ; pending : (bool * sba_task list) Seat.Map.t
    }
  [@@deriving sexp]

  type burial =
    | To_graveyard
    | Destroy of (card_id * Event.Destroy_cause.t) list
    | State_based of sba * card_id list
    | Sacrifice_cost
    | Sacrifice_effect
  [@@deriving sexp]

  type cost =
    | Activation of Stack_frame.activation
    | Spell of Stack_frame.cast
  [@@deriving sexp]

  type ordered_move =
    | Move of moves
    | Bury of burial * (card_id * Zone.t) list
    | Sacrifice_payment of cost
  [@@deriving sexp]

  type graveyards =
    { action : ordered_move
    ; announced : string list
    ; orders : graveyard_orders
    ; groups : (Seat.t * card_id list) list
    }
  [@@deriving sexp]

  type commanders =
    { moves : moves
    ; announced : string list
    ; selected : card_id list
    ; candidates : (card_id * Zone.t) list
    }
  [@@deriving sexp]

  type transfers =
    { announced : string list
    ; selected : (Seat.t * card_id * Seat.t) list
    ; remaining : (Seat.t * card_id) list
    }
  [@@deriving sexp]

  type aura_returns =
    { cards : card_id list
    ; auras : (card_id * Target_spec.permanent) list
    ; attachments : card_id Ids.Card_instance_id.Map.t
    ; under_control : Seat.t option
    }
  [@@deriving sexp]

  type choice =
    | Roll_order of roll
    | Ignore_roll of roll
    | Reroll of roll * (card_id * Cr_mana.Payment_plan.t) list
    | Exchange_roll of roll * (card_id * [ `Power | `Toughness ]) list
    | Opening_permanent of card_id list
    | Entry_tap_order of batch * entry
    | Entry_controller of batch * entrant * Seat.t list
    | Entry_mode of batch * entry * Dsl.Land_etb_condition.t * string
    | Entry_life of batch * entry * string * int
    | Entry_reveal of batch * entry * Basic_land_type.t list * card_id list
    | Order_entries of entry_order * Seat.t * entry list
    | Aura_attachment of aura_returns * card_id * card_id list
    | Commander of commanders * card_id * Zone.t * bool
    | Graveyard of graveyards * card_id list
    | State_order of sba_round * sba_task list
    | State_choice of sba_round * sba_task
    | Draw_replacement
    | Transfer_damage of transfers * card_id * Seat.t list
    | Trigger_permanents of Ids.Stack_item_id.t * Target_spec.t * card_id list * bool
    | Trigger_mode of pending_trigger * (string * Dsl.Core_effect.t) list * int list
    | Per_opponent of Ids.Stack_item_id.t * card_id list * Seat.t list * card_id list
    | Trigger_order of pending_trigger list
  [@@deriving sexp]

  type step =
    | Opening_actions of Seat.t list
    | Prepare_entries of batch
    | Return_auras of aura_returns
    | Draw_cards of Seat.t * int
    | Transfer of transfers
    | Draw_step
    | Land_played of Seat.t * card_id
  [@@deriving sexp]
end

module Effect_frame : sig
  type context =
    { item : stack_item option
    ; event_subject : Action.Target.t option
    ; controller : Seat.t
    ; source_id : card_id
    ; source_name : string
    ; target : Action.Target.t option
    ; chosen_x : int option
    ; trigger_amount : int
    ; affected_seat : Seat.t option
    }
  [@@deriving sexp]

  type attacking_copies =
    { face : Printed_characteristics.t
    ; tapped : bool
    ; defenders : Seat.t list
    ; assignments : (Seat.t * card_id option) list
    }
  [@@deriving sexp]

  type selection =
    { from_zone : [ `Battlefield | `Hand | `Hand_or_graveyard | `Wishboard ]
    ; filter : Object_filter.t
    ; min : int
    ; max : int option
    ; destination : [ `Battlefield | `Hand | `Library_top | `Library_bottom | `Discard | `Sacrifice ]
    ; prompt : string
    ; decline : string option
    }
  [@@deriving sexp]

  type search =
    { filter : Object_filter.t
    ; to_zone : Zone.t
    ; to_top : bool
    ; tapped : bool
    ; count : int
    ; reveal : bool
    ; optional : bool
    ; shuffle : bool
    ; by_controller : bool
    }
  [@@deriving sexp]

  type player_task =
    | Select of selection
    | Search of search
  [@@deriving sexp]

  type 'task collection =
    { task : 'task
    ; remaining : Seat.t list
    ; picks : (Seat.t * card_id list) list
    ; count : int
    }
  [@@deriving sexp]

  type sacrifice =
    { filter : Object_filter.t
    ; announced : string list
    ; victims : card_id list
    ; remaining : (Seat.t * int) list
    }
  [@@deriving sexp]

  type keepers =
    { announced : string list
    ; choices : (card_id * card_id list) list
    ; remaining : Seat.t list
    }
  [@@deriving sexp]

  type draws =
    { reason : string
    ; announced : string list
    ; selected : Seat.t list
    ; remaining : Seat.t list
    }
  [@@deriving sexp]

  type tap_action =
    [ `Tap
    | `Untap
    | `Remove_from_combat_and_untap
    | `Prepare
    | `Unprepare
    ]
  [@@deriving sexp]

  (* Each replacement can apply once per creation event (CR 614.5).
     Keep inapplicable rules around as another rule can enable them. *)
  type token_rule =
    { label : string
    ; subtypes : Subtype.t list
    ; instead : Dsl.Token_spec.t list
    }
  [@@deriving sexp]

  type token = Printed_characteristics.t * bool [@@deriving sexp]

  type creation =
    { seat : Seat.t
    ; batch : token list
    ; rules : token_rule list
    ; remaining_events : (Seat.t * token list) list
    ; created : card_id list
    }
  [@@deriving sexp]

  type choice =
    | Replace_tokens of creation * int list
    | Acknowledge
    | Acknowledge_top of card_id
    | Call_coin
    | Take_revealed of Seat.t * card_id list * card_id list
    | May of Dsl.Core_effect.t
    | Designate_bearer of card_id list
    | Choose_branch of Seat.t list * string * (string * Dsl.Core_effect.t) list
    | Modal of Dsl.Core_effect.t list * int list
    | Discard of
        { filter : Object_filter.t
        ; requested : int
        ; candidates : card_id list
        ; chosen : (Seat.t * int * card_id list) list
        ; rest : (Seat.t * int * card_id list) list
        }
    | Tuck of card_id
    | Select_cards of selection collection * card_id list
    | Sacrifice of sacrifice * card_id list
    | Sacrifice_for_trigger of card_id list * string * Dsl.Core_effect.t
    | Counter_unless_paid of stack_item * Cr_mana.Payment_plan.t
    | Offer_search of search collection
    | Search_cards of Seat.t * search collection * card_id list
    | Choose_tap_state of card_id list
    | Attack_copy of attacking_copies * card_id option list
    | Tap_cards of tap_action * card_id list
    | Mana of Mana_pool.retention * (Seat.t * (Mana_symbol.t * int) list) list
    | Scry of bool * card_id list * card_id list
    | Order_kept of bool * card_id list * card_id list * card_id list
    | Take_cards of card_id list * card_id list * [ `Graveyard | `Bottom ]
    | Choose_opponent of Seat.t list
    | Opposing_creature of card_id list
    | Your_creature of card_id option * card_id list
    | Exile_or_fight of card_id list
    | Bottom_linked of card_id list
    | Link_permanent of
        { candidates : card_id list
        ; links : ability_source list
        ; event : Dsl.Core_effect.delayed_event
        ; whose : Player_rel.t
        ; counter : Counter_kind.t
        ; label : string
        ; body : Dsl.Core_effect.t
        }
    | Order_bottom of card_id list * card_id list
    | Order_top of card_id list * card_id list * bool
    | Top_permutation of card_id list list * card_id list
    | Shuffle
    | Pair of card_id list
    | Redirect of Ids.Stack_item_id.t * Action.Target.t list
    | Equip_token of card_id * card_id list
    | Iteration_hand of card_id list
    | Iteration_bottom of card_id list
    | Gifts_pick of Seat.t * card_id list * card_id list
    | Gifts_split of card_id list
    | Keep_creature of keepers * card_id list
    | Join_forces of int * Seat.t list
    | Return_destroyed of card_id list
    | Optional_draw of draws
  [@@deriving sexp]

  type step =
    | Next_chooser of Seat.t list * string * (string * Dsl.Core_effect.t) list
    | Resolve_sequence of Dsl.Core_effect.t list
    | Bottom_random of Seat.t * card_id list
    | Queue_reflexive of int * string * Dsl.Core_effect.t
    | Report_return of card_id
    | Record_draws of Seat.t list * int
    | Return_at_end_step of card_id list
    | Refresh_card of card_id
    | Record_cards of card_id list
    | Bottom_exiled_randomly of ability_source list
    | Remove_spell of Ids.Stack_item_id.t
    | Collect_players of player_task collection
    | Shuffle_search of Seat.t * card_id list * [ `Top | `Bottom | `None ]
    | Grant_exile of card_id list * Dsl.Permission_duration.t option * bool
    | Bottom of card_id list * card_id list
    | Iteration of card_id list
    | Approach of card_id option
    | Truce of bool
    | Warp of card_id
    | Sweep of bool
    | Return_after_sweep of card_id list
    | Draw_then_gain of string * (Seat.t * int) list
  [@@deriving sexp]
end

module Combat_frame : sig
  type attacks =
    { assignments : Action.Attack_assignment.t list
    ; destinations : (card_id * (string * card_id option * int) list) list
    ; taps : Ids.Card_instance_id.Set.t
    ; walkers : card_id Ids.Card_instance_id.Map.t
    }
  [@@deriving sexp]

  type packet =
    { source_id : card_id
    ; target : Action.Target.t
    ; amount : int
    ; defender : Seat.t option
    ; trample : bool
    }
  [@@deriving sexp]

  type assignment =
    { first_strike_only : bool
    ; packets_rev : packet list
    ; attacks : Action.Attack_assignment.t list
    }
  [@@deriving sexp]

  type division =
    { assignment : assignment
    ; attacker : card_id
    ; defender : Seat.t
    ; destination : Action.Target.t option
    ; blockers : card_id list
    ; remaining : (card_id * int) list
    }
  [@@deriving sexp]

  type allocation =
    | Trample of division * int * int
    | Blocker of division * int * card_id * int
  [@@deriving sexp]

  type prevention = string * (string * Cr_replacement.Side_effect.t list) list
  [@@deriving sexp]

  type damage =
    { first_strike_only : bool
    ; unprevented : packet list
    ; groups : (Seat.t * prevention list) list
    ; announced : string list
    ; effects_rev : Cr_replacement.Side_effect.t list
    }
  [@@deriving sexp]

  type choice =
    | Attack_destination of
        attacks * card_id * (card_id option * int * Cr_mana.Payment_plan.t option) list
    | Damage_amount of string * (int * int) list * allocation
    | Order_prevention of damage * prevention list
    | Prevent of damage * prevention * prevention list
    | Cleanup_discard of card_id list
  [@@deriving sexp]
end

type decision =
  | Zone_choice of Zone_frame.choice
  | Effect_choice of Effect_frame.context * Effect_frame.choice
  | Stack_choice of Stack_frame.choice
  | Combat_choice of Combat_frame.choice
[@@deriving sexp]

type step_frame =
  | Zone_step of Zone_frame.step
  | Effect_step of Effect_frame.context * Effect_frame.step
  | Stack_step of Stack_frame.step
  | Finish_cleanup
  | Finish_resolution of string
[@@deriving sexp]

type choice_continuation =
  | Await_choice of { origin : choice_origin; decision : decision }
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
[@@deriving sexp]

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
  [@@deriving sexp]

  type t =
    { stage : seat_stage Array.t
    ; mulls : int Array.t
    ; free_first : bool
    }
  [@@deriving sexp]

  val is_kept : t -> Seat.t -> bool
  val bottom_count : free_first:bool -> int -> int
end

(* CR 702.26g-i. Only a direct return is scheduled. Its indirect
   attachments follow it if that same object actually phases in. *)
type phase_return = Phase_in of Ids.Card_instance_id.t * Timestamp.t * phase_return list
[@@deriving sexp]

type player_state =
  { deck_name : string
  ; deck_primer : string
  ; commander_colors : Card.Color.t list
  ; mutable alive : bool
  ; mutable life : int
  ; mana_pool : Mana_pool.t
  ; mutable restricted_mana : (Mana_symbol.t * Card.Card_type.t list) list
  ; mutable library : Ids.Card_instance_id.t list
  ; mutable attraction_deck : card_id list
  ; mutable junkyard : card_id list
  ; mutable wishboard : card_id list
  ; mutable visits_this_turn : int
  ; mutable last_visit : Quadrille_core.Rules_view.visit option
  ; mutable tickets : int
  ; mutable ring_level : int
  ; mutable ring_bearer : (card_id * Timestamp.t) option
  ; mutable hand : Ids.Card_instance_id.t list
  ; mutable graveyard : Ids.Card_instance_id.t list
  ; mutable exile : Ids.Card_instance_id.t list
  ; mutable command_zone : Ids.Card_instance_id.t list
  ; commanders : (Ids.Card_instance_id.t * Printed_characteristics.t) list
        (** The public designations are independent of cards currently in hidden zones. *)
  ; mutable commander_casts : int Ids.Card_instance_id.Map.t
  ; mutable commander_damage_from : int Ids.Card_instance_id.Map.t
  ; mutable standing_yield : Action.Standing_yield.t option
  ; mutable hold_priority : bool
  ; mutable drew_from_empty_library : bool
  ; mutable turns_taken : int
  ; mutable cards_drawn_this_turn : int
  ; mutable extra_land_drops_this_turn : int
  ; mutable attacked_this_turn : bool
  ; mutable creature_spells_cast_this_turn : int
  ; mutable mana_spent_casting_this_turn : int
  ; mutable sacrificed_this_turn : Subtype.t list list
  ; mutable spells_cast_this_turn : int
  ; mutable next_cast_keywords : [ `Flash | `Affinity | `Improvise ] list
  ; mutable instants_sorceries_cast : int
  ; mutable life_gained_this_turn : int
  ; mutable cant_gain_life_this_turn : bool
  ; mutable life_lost_this_turn : int
  ; mutable dealt_damage_this_turn : bool
  ; mutable noncombat_damage_dealt_to_opps_this_turn : int
  ; mutable spells_cast_by_name : int String.Map.t
  ; mutable protected_until_next_turn : bool
  ; mutable hand_size_rules : (Timestamp.t * int option * string option) list
  ; mutable hexproof_this_turn : bool
  ; mutable rad_counters : int
  ; mutable experience_counters : int
  ; mutable phase_in_at_untap : phase_return list
  ; mutable phase_in_on_visit : (int * phase_return list) list
  ; mutable ignore_next_roll : Seat.t list
  }
[@@deriving sexp_of]

type combat_damage_stage =
  | Pending_first_strike
  | In_first_strike_priority
  | Pending_regular
  | In_regular_priority
[@@deriving sexp_of, equal]

type walker_target =
  | Attacked of Ids.Card_instance_id.t
  | Removed_from_combat
[@@deriving sexp_of]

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
[@@deriving sexp_of]

type eval_obj_key =
  { id : Ids.Card_instance_id.t
  ; controller : Seat.t
  ; owner : Seat.t
  ; timestamp : int
  ; tapped : bool
  ; phased_out : bool
  ; suspected : bool
  ; prepared : bool
  ; attacked_this_turn : bool
  ; attached_to : Ids.Card_instance_id.t option
  ; copy_of : Printed_characteristics.t option
  ; paired_with : Ids.Card_instance_id.t option
  ; counter_state : int Counter_kind.Map.t
  ; attacking : bool
  ; dealt_damage : bool
  }
[@@deriving sexp_of, equal]

type eval_gy_card_key =
  { gy_id : card_id
  ; gy_timestamp : int
  ; gy_counters : int Counter_kind.Map.t
  }
[@@deriving sexp_of, equal]

type eval_player_key =
  { alive : bool
  ; life : int
  ; hand_size : int
  ; library_size : int
  ; graveyard_cards : eval_gy_card_key list
  ; commander_cast_total : int
  ; dealt_damage : bool
  ; noncombat_damage : int
  ; lost : int
  ; gained : int
  ; draws : int
  ; casts : int
  ; instants : int
  ; experience : int
  ; visits : int
  ; bearer : (card_id * Timestamp.t) option
  ; rad : int
  }
[@@deriving sexp_of, equal]

(* Compare recurrences by value. A hash is needed only for the public
   draw event, never to decide whether two game positions are alike. *)
module Loop : sig
  type key =
    { round : int * Seat.t * Phase.t
    ; stack_depth : int
    ; source : card_id
    ; controller : Seat.t
    ; target : Action.Target.t option
    ; affected : Seat.t option
    ; trigger_effect : Dsl.Effect.t
    ; guard : Dsl.Trigger_condition.t
    ; players : (bool * int * int) list
    ; permanents :
        (card_id * Evaluated_characteristics.t * bool * int list * Counter_kind.t list)
          list
    ; tokens : (Evaluated_characteristics.t * bool) list
    }
  [@@deriving sexp_of, equal]

  type progress =
    { repetitions : int
    ; player_minima : int list
    ; permanent_minima : (card_id * int list) list
    ; token_minima : int list
    }
  [@@deriving sexp_of]

  type guard = card_id * Static_condition.t [@@deriving sexp_of, equal]

  type history =
    { positions : (key * progress) list
    ; closest : (guard * int) list
    }
  [@@deriving sexp_of]

  val empty : history
end

type eval_cache_key =
  { active_seat : Seat.t
  ; creatures_died : int
  ; player_filter_state : eval_player_key list
  ; levels : int Int.Map.t
  ; phase_history : Int.Set.t Int.Map.t
  ; damage_history : Int.Set.t Int.Map.t
  ; effect_states : (int * int * bool) list
  ; objects : eval_obj_key list
  }
[@@deriving sexp_of, equal]

type battlefield_statics =
  { active_statics :
      (Cr_object.t * Evaluated_characteristics.t * Dsl.Static_def.t list) list
  ; has_cost_modifier : bool
  ; has_grant_cast_keyword : bool
  ; has_krrik : bool
  ; has_spend_as_any_color : bool
  ; has_urza : bool
  ; has_activation_discount : bool
  ; has_library_top : bool
  ; has_paying_for_mana : bool
  }

type eval_cache_entry =
  { active_seat : Seat.t
  ; creatures_died : int
  ; levels : int Int.Map.t
  ; phase_history : Int.Set.t Int.Map.t
  ; damage_history : Int.Set.t Int.Map.t
  ; map : Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  ; battlefield_ref : Ids.Card_instance_id.t list
  ; active_effects_ref : Cr_layers.Continuous_effect.t list
  ; attacks_ref : Action.Attack_assignment.t list
  ; in_combat_phase : bool
  ; seat_indices : int array
  ; player_hands : Ids.Card_instance_id.t list array
  ; player_libs : Ids.Card_instance_id.t list array
  ; player_gys : Ids.Card_instance_id.t list array
  ; player_gy_objs : (Cr_object.t * eval_gy_card_key) array array
  ; player_cmd_casts : int Ids.Card_instance_id.Map.t array
  ; player_keys : eval_player_key array
  ; obj_refs : Cr_object.t array
  ; obj_keys : eval_obj_key array
  ; effect_states : (int * int * bool) array
  ; statics_summary : battlefield_statics Lazy.t
  }

val sexp_of_eval_cache_entry : eval_cache_entry -> Sexp.t

type t =
  { game_id : Ids.Game_id.t
  ; max_turns : int
  ; enable_talk : bool
  ; seats : Seat.t list
  ; extra_defs : Dsl.Card_def.t String.Map.t
  ; mutable rng : Splittable_random.t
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
  ; mutable departed_tokens : Ids.Card_instance_id.t list
  ; mutable public_id_aliases : (Ids.Card_instance_id.t * Timestamp.t) Ids.Card_instance_id.Map.t
  ; mutable next_public_id : int
  ; mutable next_foretell_public_id : int
  ; mutable public_id_allocator :
      [ `Disjoint_all | `Disjoint_no_foretell | `Shared_card_no_foretell ]
  ; mutable record_legacy_summaries : [ `Pre_redacted | `Ba0d59a ] option
  ; mutable legacy_summary_overrides : string Ids.Event_seq.Map.t
  ; mutable legacy_pre_track_b_rules : bool
  ; mutable extra_turns : Seat.t list
  ; mutable combats_started : int
  ; mutable extra_combats : pending_trigger option list
  ; mutable resume_turn : Seat.t option
  ; mutable turn : int
  ; mutable turn_id : int
  ; mutable active_seat : Seat.t
  ; mutable priority_seat : Seat.t
  ; mutable phase : Phase.t
  ; mutable consecutive_passes : int
  ; mutable lands_played_this_turn : int
  ; mutable draw_step_done : bool
  ; mutable cleanup_priority : bool
  ; mutable permanent_levels : int Int.Map.t
  ; mutable phased_pairs : Int.Set.t Int.Map.t
  ; mutable damage_pairs_this_turn : Int.Set.t Int.Map.t
  ; mutable permanents_to_graveyard_this_turn : int
  ; mutable creatures_died_this_turn : int
  ; mutable ability_resolutions : int Int.Map.t Int.Map.t
  ; mutable total_spells_cast_this_turn : int
  ; mutable turn_talk_done : bool
  ; mutable combat_talk_done : bool
  ; mutable pending_talk : (Table_talk.Trigger.t * Seat.t list) option
  ; mutable pending_prompt : (Seat.t * Action.Prompt_kind.t) option
  ; mutable pending_internal_choices : internal_action list
  ; mutable pending_continuation : choice_continuation option
  ; mutable pending_steps : step_frame list
  ; mutable source_history : source_snapshot Int.Map.t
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
  ; mutable temporary_reveals : (Ids.Card_instance_id.t * Timestamp.t * Card.Visibility.t) list
  ; mutable loop_history : Loop.history
  ; mutable outcome : Event.Game_outcome.t option
  ; mutable eval_cache : eval_cache_entry option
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

(** A single-use checkpoint of one engine. Rollback preserves references
    to the original objects, players and mana pools. *)
type snapshot

val checkpoint : t -> snapshot
val rollback : t -> snapshot -> unit
val gameplay_snapshot : t -> Sexp.t

val split_n : 'a list -> int -> 'a list * 'a list
val shuffle_ids : Splittable_random.t -> 'a list -> 'a list
val conceal_reordered_cards : t -> Ids.Card_instance_id.t list -> unit
val shuffled_library : t -> Ids.Card_instance_id.t list -> Ids.Card_instance_id.t list
val draw_opening_hand : t -> Seat.t -> unit
val first_opening_prompt : t -> Opening.t -> (Seat.t * Action.Prompt_kind.t) option
val refresh_opening_prompt : t -> Opening.t -> unit
val empty_combat : unit -> combat_state
val player : t -> Seat.t -> player_state
val is_bearer : t -> Cr_object.t -> bool
val casts_from_command : player_state -> Ids.Card_instance_id.t -> int
val damage_from_commander : player_state -> Ids.Card_instance_id.t -> int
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
val assign_public_id : t -> Cr_object.t -> unit
val assign_foretell_public_id : t -> Cr_object.t -> unit
val refresh_public_id_timestamp : t -> Cr_object.t -> unit
val retire_public_id : t -> Cr_object.t -> unit
val projected_id : t -> viewer:Seat.t option -> Ids.Card_instance_id.t -> Ids.Card_instance_id.t
val projected_target : t -> viewer:Seat.t option -> Action.Target.t -> Action.Target.t
val resolve_viewer_card_id
  :  t
  -> viewer:Seat.t option
  -> Ids.Card_instance_id.t
  -> (Ids.Card_instance_id.t, string) Result.t
val resolve_any_public_id : t -> Ids.Card_instance_id.t -> Ids.Card_instance_id.t
val format_object_for_viewer
  :  t
  -> viewer:Seat.t option
  -> ?name:string
  -> Ids.Card_instance_id.t
  -> string
val lookup_def : t -> Card.Oracle_card.t -> Dsl.Card_def.t
val prune_effect_provenance : t -> unit
val emit : t -> Event.Payload.t -> Ids.Event_seq.t
val record_rejection : t -> Seat.t -> string -> unit
val all_seats : t -> Seat.t list
val still_playing : t -> Seat.t -> bool
val apnap_order_in_game : t -> active:Seat.t -> Seat.t list
val opponents_in_game : t -> Seat.t -> Seat.t list
val alive_seats : t -> Seat.t list
val next_alive_seat : t -> Seat.t -> Seat.t option
val first_priority_seat : t -> Seat.t
val prev_alive_seat : t -> Seat.t -> Seat.t option
val is_high_leverage_card : Card.Oracle_card.t -> from_command_zone:bool -> bool

val reveal_for_decision : t -> card_id -> unit
val last_known : t -> ability_source -> source_snapshot option
val pending_choice_origin : t -> choice_origin

(** [~suspend_sbas:true] groups choices within a single rule action (CR 704.3). Only ask
    nonempty questions. Handle the zero-choice case at the call site. *)
val choose
  :  ?replacement:replacement_choice
  -> ?suspend_sbas:bool
  -> t
  -> Seat.t
  -> string
  -> min:int
  -> max:int
  -> string list
  -> decision
  -> unit

val choose_one
  :  ?replacement:replacement_choice
  -> ?suspend_sbas:bool
  -> t
  -> Seat.t
  -> string
  -> string list
  -> decision
  -> unit

val choose_cards
  :  ?suggested:card_id list
  -> ?replacement:replacement_choice
  -> ?suspend_sbas:bool
  -> t
  -> Seat.t
  -> string
  -> min:int
  -> max:int
  -> card_id list
  -> decision
  -> unit

val select : 'a list -> int list -> 'a list
val question_with_prior : string list -> string -> string
val choose_order
  :  t
  -> Seat.t
  -> string
  -> 'a list
  -> describe:('a -> string)
  -> decision
  -> unit

val defer_if_suspended : t -> step_frame -> bool
val start_resolution : t -> stack_item -> unit
val report_resolution : ?legacy:string -> t -> string -> unit
val set_returned_legacy_summary : t -> string option -> unit
val returned_legacy_summary : t -> string option
val finish_resolution : t -> string -> unit
