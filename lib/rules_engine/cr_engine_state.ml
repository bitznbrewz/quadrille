open! Core
open Quadrille_protocol
open Cr_types
module Dsl = Cr_card_dsl

let split_n xs n = List.take xs n, List.drop xs n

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
      [@sexp.default None] [@sexp_drop_if Option.is_none]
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
module Delayed_trigger = struct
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
module Play_permission = struct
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

module Stack_frame = struct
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

module Zone_frame = struct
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

module Effect_frame = struct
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

module Combat_frame = struct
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

module Opening = struct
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

  let is_kept t seat =
    match t.stage.(Seat.to_int seat) with
    | Kept -> true
    | Decide | Redraw | Chosen _ | Bottom _ -> false
  ;;

  let bottom_count ~free_first m = if free_first then Int.max 0 (m - 1) else m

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
[@@deriving sexp_of, fields ~iterators:map_poly]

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
module Loop = struct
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

  let empty = { positions = []; closest = [] }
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

let sexp_of_eval_cache_entry e =
  let player_filter_state =
    Array.to_list
      (Array.mapi e.player_keys ~f:(fun i pk ->
         let graveyard_cards =
           Array.to_list (Array.map e.player_gy_objs.(i) ~f:snd)
         in
         { pk with graveyard_cards }))
  in
  let key : eval_cache_key =
    { active_seat = e.active_seat
    ; creatures_died = e.creatures_died
    ; player_filter_state
    ; levels = e.levels
    ; phase_history = e.phase_history
    ; damage_history = e.damage_history
    ; effect_states = Array.to_list e.effect_states
    ; objects = Array.to_list e.obj_keys
    }
  in
  [%sexp_of: eval_cache_key * Evaluated_characteristics.t Ids.Card_instance_id.Map.t]
    (key, e.map)
;;

type object_table = Cr_object.t Ids.Card_instance_id.Table.t

let sexp_of_object_table objects =
  (* @deterministic-order-ok: sorted by card id before serializing. *)
  Hashtbl.to_alist objects
  |> Ids.Card_instance_id.Map.of_alist_exn
  |> [%sexp_of: Cr_object.t Ids.Card_instance_id.Map.t]
;;

type random_stream = Splittable_random.t

let sexp_of_random_stream rng =
  (* Both the current position and the increment determine a SplitMix stream. Two
     consecutive full-width outputs identify both because the 64-bit mixing function is
     bijective. Do not consume the stream. *)
  let copy = Splittable_random.copy rng in
  let draw () = Splittable_random.int64 copy ~lo:Int64.min_value ~hi:Int64.max_value in
  let first = draw () in
  [%sexp (first : int64), (draw () : int64)]
;;

type t =
  { game_id : Ids.Game_id.t
  ; max_turns : int
  ; enable_talk : bool
  ; seats : Seat.t list
  ; extra_defs : Dsl.Card_def.t String.Map.t
  ; mutable rng : random_stream
  ; objects : object_table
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
  ; mutable departed_tokens : Ids.Card_instance_id.t list [@sexp_drop_if List.is_empty]
  ; mutable public_id_aliases :
      (Ids.Card_instance_id.t * Timestamp.t) Ids.Card_instance_id.Map.t
      [@sexp_drop_if Map.is_empty]
  ; mutable next_public_id : int [@sexp_drop_if fun n -> n = 1_000_000]
  ; mutable next_foretell_public_id : int [@sexp_drop_if fun n -> n = 2_000_000]
  ; mutable public_id_allocator :
      [ `Disjoint_all | `Disjoint_no_foretell | `Shared_card_no_foretell ]
      [@sexp_drop_if
        function
        | `Disjoint_all -> true
        | `Disjoint_no_foretell | `Shared_card_no_foretell -> false]
  ; mutable record_legacy_summaries : [ `Pre_redacted | `Ba0d59a ] option
      [@sexp_drop_if Option.is_none]
  ; mutable legacy_summary_overrides : string Ids.Event_seq.Map.t
      [@sexp_drop_if Map.is_empty]
  ; mutable legacy_pre_track_b_rules : bool [@sexp_drop_if not]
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
[@@deriving sexp_of, fields ~iterators:map_poly]

(* CR 734.1. A shallow record copy captures every persistent field, including
   the suspended instruction stack. Copy the mutable leaves separately.
   Rollback preserves object and player identities for callers of Inspect. *)
type snapshot =
  { state : t
  ; cards : (Cr_object.t * Cr_object.t) list
  }

let checkpoint t =
  let players =
    Array.map t.players ~f:(fun p ->
      { p with mana_pool = Mana_pool.copy p.mana_pool })
  in
  let opening =
    Option.map t.opening ~f:(fun op ->
      { op with stage = Array.copy op.stage; mulls = Array.copy op.mulls })
  in
  let combat = { t.combat with attacks = t.combat.attacks } in
  let state = { t with rng = Splittable_random.copy t.rng; players; opening; combat } in
  (* @deterministic-order-ok: independent backups indexed by immutable card ID. *)
  let cards =
    Hashtbl.fold t.objects ~init:[] ~f:(fun ~key:_ ~data:card acc ->
      (card, { card with id = card.id }) :: acc)
  in
  { state; cards }
;;

let rollback t { state; cards } =
  ignore
    (Fields.map_poly
       { f =
           (fun field ->
             Option.iter (Field.setter field) ~f:(fun set ->
               set t (Field.get field state)))
       }
     : unit list);
  Array.iter2_exn t.players state.players ~f:(fun p saved ->
    ignore
      (Fields_of_player_state.map_poly
         { f =
             (fun field ->
               Option.iter (Field.setter field) ~f:(fun set ->
                 set p (Field.get field saved)))
         }
       : unit list);
    Mana_pool.restore p.mana_pool ~from:saved.mana_pool);
  Hashtbl.clear t.objects;
  List.iter cards ~f:(fun (card, from) ->
    Cr_object.restore card ~from;
    Hashtbl.set t.objects ~key:card.id ~data:card)
;;

let gameplay_snapshot t =
  (* Peel only the trailing rejection records, rewinding their sequence numbers. All
     earlier event history and the next game event are checked. *)
  let rec without_rejections next_seq = function
    | { Event.seq; payload = Illegal_action_rejected _; _ } :: rest ->
      without_rejections seq rest
    | events_rev -> next_seq, events_rev
  in
  let next_seq, events_rev = without_rejections t.next_seq t.events_rev in
  sexp_of_t { t with next_seq; events_rev; illegal_actions_rejected = 0 }
;;

let player t seat = t.players.(Seat.to_int seat)

let casts_from_command p id = Map.find p.commander_casts id |> Option.value ~default:0

let damage_from_commander p id =
  Map.find p.commander_damage_from id |> Option.value ~default:0
;;
let game_id t = t.game_id
let deck_name t seat = (player t seat).deck_name
let deck_primer t seat = (player t seat).deck_primer

let next_ts t =
  let ts = t.next_timestamp in
  t.next_timestamp <- ts + 1;
  ts
;;

let next_eff_id t =
  let id = t.next_effect_id in
  t.next_effect_id <- id + 1;
  id
;;

let obj_exn t id = Hashtbl.find_exn t.objects id
let find_obj t id = Hashtbl.find t.objects id

let assign_public_id t (obj : Cr_object.t) =
  let pid =
    match t.public_id_allocator with
    | `Disjoint_all | `Disjoint_no_foretell ->
      let id = Ids.Card_instance_id.of_int t.next_public_id in
      t.next_public_id <- t.next_public_id + 1;
      id
    | `Shared_card_no_foretell ->
      let id = t.next_card_id in
      t.next_card_id <- Ids.Card_instance_id.succ id;
      id
  in
  obj.public_id <- Some pid;
  t.public_id_aliases <- Map.set t.public_id_aliases ~key:pid ~data:(obj.id, obj.timestamp)
;;

(* Under legacy replay allocators ([`Disjoint_no_foretell] / [`Shared_card_no_foretell]),
   Foretell must still receive an opaque public ID so restored legacy sessions never leak
   physical deck-slot IDs on live Foretells, while leaving [next_public_id] and
   [next_card_id] untouched so historical Disguise alias numbering stays bit-identical. *)
let assign_foretell_public_id t (obj : Cr_object.t) =
  match t.public_id_allocator with
  | `Disjoint_all -> assign_public_id t obj
  | `Disjoint_no_foretell | `Shared_card_no_foretell ->
    let pid = Ids.Card_instance_id.of_int t.next_foretell_public_id in
    t.next_foretell_public_id <- t.next_foretell_public_id + 1;
    obj.public_id <- Some pid;
    t.public_id_aliases
    <- Map.set t.public_id_aliases ~key:pid ~data:(obj.id, obj.timestamp)
;;

let refresh_public_id_timestamp t (obj : Cr_object.t) =
  Option.iter obj.public_id ~f:(fun pid ->
    t.public_id_aliases <- Map.set t.public_id_aliases ~key:pid ~data:(obj.id, obj.timestamp))
;;

let retire_public_id t (obj : Cr_object.t) =
  Option.iter obj.public_id ~f:(fun pid ->
    t.public_id_aliases <- Map.remove t.public_id_aliases pid;
    obj.public_id <- None)
;;

let projected_id t ~viewer id =
  match find_obj t id with
  | Some obj -> Cr_object.public_id_for_viewer ~viewer obj
  | None -> id
;;

let projected_target t ~viewer (target : Action.Target.t) : Action.Target.t =
  match target with
  | Permanent id -> Permanent (projected_id t ~viewer id)
  | (Player _ | Stack_item _) as other -> other
;;

let resolve_viewer_card_id t ~viewer id =
  match Map.find t.public_id_aliases id with
  | Some (phys_id, ts) ->
    (match find_obj t phys_id with
     | Some obj
       when Timestamp.equal obj.timestamp ts
            && Option.equal Ids.Card_instance_id.equal obj.public_id (Some id) ->
       Ok phys_id
     | _ -> Error "Stale or invalid face-down permanent reference")
  | None ->
    (match find_obj t id with
     | Some obj
       when Option.is_some obj.public_id
            && not (Option.exists viewer ~f:(Seat.equal obj.owner)) ->
       Error "Cannot reference a face-down permanent by its hidden deck identifier"
     | _ -> Ok id)
;;

let resolve_any_public_id t id =
  match Map.find t.public_id_aliases id with
  | Some (phys_id, _) -> phys_id
  | None -> id
;;

let format_object_for_viewer t ~viewer ?name id =
  let pid = projected_id t ~viewer id in
  let label =
    match name with
    | Some n -> n
    | None ->
      (match find_obj t id with
       | Some obj ->
         if obj.face_down
         then
           if Zone.equal obj.zone Exile
           then "Face-down card"
           else "Face-down creature"
         else Cr_object.name obj
       | None -> "Permanent")
  in
  sprintf "%s (#%d)" label (Ids.Card_instance_id.to_int pid)
;;

let is_bearer t (obj : Cr_object.t) =
  Option.exists (player t obj.controller).ring_bearer ~f:(fun (id, timestamp) ->
    Ids.Card_instance_id.equal obj.id id && Timestamp.equal obj.timestamp timestamp)
;;
let lookup_def t oracle =
  Dsl.lookup ~legacy_pre_track_b:t.legacy_pre_track_b_rules ~extra_defs:t.extra_defs oracle
;;

(* Protocol cards encode a planeswalker as an artifact or enchantment. *)
let track_source (obj : Cr_object.t) =
  { source_id = obj.id
  ; source_timestamp = obj.timestamp
  ; source_refresh = obj.refreshed_timestamp
  ; public_face = Option.some_if (not obj.face_down) (Cr_object.current_face obj)
  }
;;

let ability_source item =
  match item.kind with
  | Spell _ -> None
  | Activated { source; _ } | Triggered { source; _ } -> Some source
;;

let same_source_object t source =
  Timestamp.equal (obj_exn t source.source_id).timestamp source.source_timestamp
;;

let additional_targets = function
  | Additional_targets { targets; _ } -> targets
  | No_choice | Promised_gift _ -> []
;;

(* CR 400.7. Instance IDs survive a zone change, the target does not. *)
let target_versions t target choice =
  List.filter_map (Option.to_list target @ additional_targets choice) ~f:(function
    | Action.Target.Permanent id ->
      let o = obj_exn t id in
      Some
        ( id
        , { stamp = o.timestamp
          ; controller_at_choice = o.controller
          ; public_id_at_choice = o.public_id
          } )
    | Player _ | Stack_item _ -> None)
;;

let same_target_object t item = function
  | Action.Target.Permanent id ->
    Option.exists (List.Assoc.find item.target_versions id ~equal:Ids.Card_instance_id.equal)
      ~f:(fun version -> Timestamp.equal version.stamp (obj_exn t id).timestamp)
  | Player _ | Stack_item _ -> true
;;

(* Changing one target never renews any of the other targets. *)
let retarget t item target =
  let others =
    match item.target with
    | Some (Permanent id) -> List.Assoc.remove item.target_versions id ~equal:Ids.Card_instance_id.equal
    | _ -> item.target_versions
  in
  { item with target; target_versions = target_versions t target No_choice @ others }
;;

let prune_effect_provenance t =
  if not (Map.is_empty t.effect_provenance)
  then (
    let active_ids =
      List.fold t.active_effects ~init:Int.Set.empty ~f:(fun acc eff ->
        Set.add acc eff.id)
    in
    t.effect_provenance
    <- Map.filter_keys t.effect_provenance ~f:(fun id -> Set.mem active_ids id))
;;

let append_event t payload =
  let seq = t.next_seq in
  t.next_seq <- Ids.Event_seq.succ seq;
  let ev : Event.t = { seq; turn = t.turn; payload } in
  t.events_rev <- ev :: t.events_rev;
  ev
;;

let emit t payload =
  let ev = append_event t payload in
  (match Event.to_transcript_line ~reveal_private:false ev with
   | Some line -> t.recent_log_rev <- line :: List.take t.recent_log_rev 19
   | None -> ());
  ev.seq
;;

(* The rejection belongs to the audit journal alone. It must not displace
   a gameplay event in a player's recent public log. *)
let record_rejection t seat reason =
  t.illegal_actions_rejected <- t.illegal_actions_rejected + 1;
  ignore (append_event t (Illegal_action_rejected { seat; reason }) : Event.t)
;;

let all_seats t = t.seats

(* [t.seats] retains the original seating for logs and ownership. Turn-order
   choices and opponent lists must skip players who have left the game. *)
let still_playing t s = List.mem t.seats s ~equal:Seat.equal && (player t s).alive
let apnap_order_in_game t ~active = List.filter (Seat.apnap_order ~active) ~f:(still_playing t)
let opponents_in_game t seat = List.filter (Seat.opponents seat) ~f:(still_playing t)

let alive_seats t = List.filter t.seats ~f:(fun s -> (player t s).alive)

let next_alive_seat t from =
  let rec loop s steps =
    if steps > 4
    then None
    else if (player t s).alive
    then Some s
    else loop (Seat.next s) (steps + 1)
  in
  loop (Seat.next from) 1
;;

(* CR 800.4j. Keep the turn's seat as the turn-order anchor after
   elimination. Only the right to receive priority passes to a survivor. *)
let first_priority_seat t =
  if (player t t.active_seat).alive then t.active_seat
  else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat
;;

let prev_alive_seat t from =
  let alive = alive_seats t in
  match List.rev alive with
  | [] -> None
  | _ ->
    let rec step s n =
      if n > 4
      then None
      else (
        let prev =
          match s with
          | Seat.Seat_0 -> Seat.Seat_3
          | Seat_1 -> Seat_0
          | Seat_2 -> Seat_1
          | Seat_3 -> Seat_2
        in
        if (player t prev).alive then Some prev else step prev (n + 1))
    in
    step from 1
;;

let shuffle_ids rng ids =
  let arr = Array.of_list ids in
  let n = Array.length arr in
  for i = n - 1 downto 1 do
    let j = Splittable_random.int rng ~lo:0 ~hi:i in
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done;
  Array.to_list arr
;;

(* CR 701.20d. A revealed library card becomes a new, hidden object
   when the cards containing it are shuffled or otherwise reordered.
   Continuous permission to see the top is evaluated separately. *)
let conceal_reordered_cards t ids =
  List.iter ids ~f:(fun id ->
    let obj = obj_exn t id in
    match obj.visibility with
    | Hidden_from_all -> ()
    | Public | Only _ ->
      assert (Zone.equal obj.zone Library);
      retire_public_id t obj;
      Cr_object.reset_for_zone_change obj ~new_zone:Library ~new_timestamp:(next_ts t))
;;

let shuffled_library t ids =
  conceal_reordered_cards t ids;
  shuffle_ids t.rng ids
;;

(* Opening draws do not fire in-game triggers or count against the turn's draws. *)
let draw_opening_hand t seat =
  let p = player t seat in
  let drawn, rest = split_n p.library 7 in
  p.library <- rest;
  List.iter drawn ~f:(fun id ->
    let o = obj_exn t id in
    o.zone <- Hand;
    o.visibility <- Only [ seat ];
    p.hand <- id :: p.hand;
    ignore
      (emit t (Card_drawn { seat; card_name_private = Cr_object.physical_name o }) : Ids.Event_seq.t))
;;

(* CR 103.5, 800.6. Resolve a round after all declarations. Shuffle in
   turn order so the shared random stream is independent of response timing.
   Bottom selections stay private and take effect together before a player
   may declare again. Recheck after a player leaves during setup too. *)
let advance_opening_round t (op : Opening.t) =
  let put_in_library ids =
    List.iter ids ~f:(fun id ->
      let obj = obj_exn t id in
      obj.zone <- Library;
      obj.visibility <- Hidden_from_all)
  in
  if not (Array.exists op.stage ~f:(function Decide -> true | _ -> false))
  then
    List.iter t.seats ~f:(fun seat ->
      let idx = Seat.to_int seat in
      match op.stage.(idx) with
      | Redraw ->
        let p = player t seat in
        put_in_library p.hand;
        p.library <- shuffled_library t (p.hand @ p.library);
        p.hand <- [];
        draw_opening_hand t seat;
        let count = Opening.bottom_count ~free_first:op.free_first op.mulls.(idx) in
        op.stage.(idx) <- (if count = 0 then Decide else Bottom { hand = p.hand; count })
      | _ -> ());
  if not (Array.exists op.stage ~f:(function Bottom _ -> true | _ -> false))
  then
    List.iter t.seats ~f:(fun seat ->
      let idx = Seat.to_int seat in
      match op.stage.(idx) with
      | Chosen ids ->
        let p = player t seat in
        let chosen = Ids.Card_instance_id.Set.of_list ids in
        p.hand <- List.filter p.hand ~f:(fun id -> not (Set.mem chosen id));
        put_in_library ids;
        p.library <- p.library @ ids;
        op.stage.(idx) <- Decide
      | _ -> ())
;;

let first_opening_prompt t (op : Opening.t) =
  List.find_map t.seats ~f:(fun seat ->
    let idx = Seat.to_int seat in
    let prompt header count options =
      Some
        ( seat
        , Action.Prompt_kind.Choose_options
            { header; min_choices = count; max_choices = count; options } )
    in
    match op.stage.(idx) with
    | Kept | Redraw | Chosen _ -> None
    | Decide ->
      let can_mull = not (List.is_empty (player t seat).hand) in
      let options = if can_mull then [ "Keep"; "Mulligan" ] else [ "Keep" ] in
      prompt "Opening hand: keep or mulligan?" 1 options
    | Bottom { hand; count } ->
      prompt
        (sprintf "Put %d card(s) on bottom of library" count)
        count
        (List.map hand ~f:(fun id -> Cr_object.physical_name (obj_exn t id))))
;;

let refresh_opening_prompt t op =
  advance_opening_round t op;
  t.pending_continuation <- None;
  t.pending_prompt <- first_opening_prompt t op;
  if Option.is_none t.pending_prompt
  then (
    t.opening <- None;
    t.pending_first_turn <- true)
;;

let empty_combat () =
  { attackers_declared = false
  ; walker_targets = Ids.Card_instance_id.Map.empty
  ; attacks = []
  ; defenders_to_block = []
  ; blockers_declared = false
  ; blocks = []
  ; blocked_attackers = Ids.Card_instance_id.Set.empty
  ; blocking_creatures = Ids.Card_instance_id.Set.empty
  ; first_strikers = Ids.Card_instance_id.Set.empty
  ; damage_stage = Pending_first_strike
  ; prevent_all_combat_damage = false
  }
;;

let is_high_leverage_card (oracle : Card.Oracle_card.t) ~from_command_zone =
  from_command_zone
  || Card.Oracle_card.mana_value oracle >= 5
  ||
  match oracle.effect_spec with
  | Board_wipe_creatures | Pump_all_own_creatures _ -> true
  | _ -> false
;;

let reveal_for_decision t id =
  let card = obj_exn t id in
  if not (Card.Visibility.equal card.visibility Public)
  then (
    t.temporary_reveals <- (id, card.timestamp, card.visibility) :: t.temporary_reveals;
    card.visibility <- Public)
;;

let last_known t source = Map.find t.source_history source.source_timestamp

let pending_choice_origin t =
  match t.pending_continuation with
  | Some (Await_choice { origin; _ }) -> origin
  | _ when Option.is_some t.resolving_stack_context -> During_resolution
  | _ -> Standalone
;;

(* The wire carries only indices. All authority to interpret them stays in
   the engine, including ordered candidates and any provisional payments. *)
let choose ?replacement ?(suspend_sbas = false) t seat header ~min ~max options decision =
  let max_choices = Int.min max (List.length options) in
  let min_choices = Int.min min max_choices in
  assert (max_choices > 0);
  assert (Option.is_none t.pending_prompt && Option.is_none t.pending_continuation);
  let origin =
    match replacement, t.resolving_stack_context with
    | Some event, _ -> Replacement event
    | None, Some _ -> During_resolution
    | None, None -> if suspend_sbas then Rule_action else Standalone
  in
  t.pending_prompt
  <- Some (seat, Choose_options { header; min_choices; max_choices; options });
  t.pending_continuation <- Some (Await_choice { origin; decision })
;;

let choose_one ?replacement ?suspend_sbas t seat header options decision =
  if not (List.is_empty options)
  then choose ?replacement ?suspend_sbas t seat header ~min:1 ~max:1 options decision
;;

let choose_cards ?(suggested = []) ?replacement ?suspend_sbas t seat header ~min ~max ids decision =
  let options =
    List.map ids ~f:(fun id ->
      let prefix =
        if List.mem suggested id ~equal:Ids.Card_instance_id.equal
        then Action.Prompt_kind.suggested_prefix else ""
      in
      prefix ^ format_object_for_viewer t ~viewer:(Some seat) id)
  in
  choose ?replacement ?suspend_sbas t seat header ~min ~max options decision
;;

let select choices indices =
  let items = Array.of_list choices in
  List.map indices ~f:(Array.get items)
;;

let question_with_prior announced question =
  String.concat ~sep:"\n" (List.rev (question :: announced))
;;

let choose_order t seat question choices ~describe decision =
  let count = List.length choices in
  assert (count > 1);
  choose
    ~suspend_sbas:true
    t
    seat
    question
    ~min:count
    ~max:count
    (List.map choices ~f:describe)
    decision
;;

(* Unwinding a suspended operation saves its innermost unfinished step first. When
   resuming, the dispatcher detaches the outer steps so that a second suspension always
   finishes its own work before returning to them. *)
let defer_if_suspended t frame =
  if Option.is_none t.pending_continuation
  then false
  else (
    t.pending_steps <- t.pending_steps @ [ frame ];
    true)
;;

let start_resolution t resolving =
  assert (Option.is_none t.resolving_stack_context);
  t.resolving_stack_context
  <- Some
       { resolving
       ; deeds_rev = []
       ; final_summary = None
       ; final_legacy_summary = None
       ; returned_legacy_summary = None
       ; previous = (match resolving.kind with Activated { paid; _ } -> paid | _ -> None)
       }
;;

let report_resolution ?legacy t text =
  let final_legacy_summary =
    if Option.is_some t.record_legacy_summaries then legacy else None
  in
  t.resolving_stack_context
  <- Option.map t.resolving_stack_context ~f:(fun ctx ->
       { ctx with final_summary = Some text; final_legacy_summary })
;;

let set_returned_legacy_summary t legacy =
  let returned_legacy_summary =
    if Option.is_some t.record_legacy_summaries then legacy else None
  in
  t.resolving_stack_context
  <- Option.map t.resolving_stack_context ~f:(fun ctx ->
       { ctx with returned_legacy_summary })
;;

let returned_legacy_summary t =
  Option.bind t.resolving_stack_context ~f:(fun ctx -> ctx.returned_legacy_summary)
;;

let finish_resolution t summary =
  if not (defer_if_suspended t (Finish_resolution summary)) then (
    let context = Option.value_exn t.resolving_stack_context in
    t.resolving_stack_context <- None;
    let item = context.resolving in
    let live_summary, legacy_summary_opt =
      match context.final_summary with
      | Some s -> s, context.final_legacy_summary
      | None -> summary, context.returned_legacy_summary
    in
    let seq =
      emit t
        (Stack_resolved
           { stack_id = item.origin_stack_id
           ; card_name = item.card_name
           ; controller = item.controller
           ; effect_summary = live_summary
           ; deeds = List.rev context.deeds_rev
           })
    in
    if Option.is_some t.record_legacy_summaries
    then
      Option.iter legacy_summary_opt ~f:(fun legacy_summary ->
        t.legacy_summary_overrides
        <- Map.set t.legacy_summary_overrides ~key:seq ~data:legacy_summary))
;;
