(** Trigger queueing, zone movement, enters-the-battlefield handling, token creation,
    life/damage/draw/payment execution, CR 704 State-Based Actions, player elimination,
    and CR 603.3b APNAP trigger flushing. *)

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state

val queue_trigger
  :  t
  -> source_id:Ids.Card_instance_id.t
  -> source_name:string
  -> controller:Seat.t
  -> label:string
  -> ?subject:Action.Target.t option
  -> ?linked:ability_source list
  -> ?event_spell:(stack_item * Cr_keyword.t option)
  -> ?intervening_if:Cr_card_dsl.Trigger_condition.t
  -> ?trigger_amount:int
  -> ?affected_seat:Seat.t option
  -> ?optional_payment:Cr_card_dsl.Trigger_payment.t option
  -> ?is_chapter:bool
  -> ?triggered_by_trigger:bool
  -> ?ability_index:int
  -> ?delay:(Dsl.Core_effect.delayed_event * Player_rel.t * Zone.t option)
  -> ?extra_combat:bool
  -> ?source_visit:ability_source
  -> Cr_card_dsl.Effect.t
  -> unit

val check_ward_trigger
  : t -> caster:Seat.t -> target:Action.Target.t option -> stack_id:Ids.Stack_item_id.t -> unit

val advance_saga : t -> Cr_object.t -> unit
val attach_equipment : ?before:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> t -> Cr_object.t -> Ids.Card_instance_id.t option -> unit
val untap_permanent : t -> Cr_object.t -> unit

val remove_from_combat : t -> Ids.Card_instance_id.t -> unit
val remove_from_zone : t -> Cr_object.t -> unit

(** Read the controller in one layer snapshot, including surviving
    grants on absent permanents. *)
val battlefield_controller
  :  t
  -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> Cr_object.t
  -> Seat.t

(** Apply a simultaneous set of layer-2 grants, including the associated
    loss-of-control triggers and combat removals. *)
val grant_control
  :  t
  -> source_id:Ids.Card_instance_id.t
  -> source_controller:Seat.t
  -> duration:Duration.t
  -> (Ids.Card_instance_id.t * Seat.t) list
  -> unit

val add_effects : t -> Cr_layers.Continuous_effect.t list -> unit
val expire_effects : t -> f:(Cr_layers.Continuous_effect.t -> bool) -> unit

(** Schedule only directly phased permanents. Indirect attachments return
    with their host, and control is reconciled after the simultaneous event. *)
val phase_out : ?until_visit:(Timestamp.t * int) -> t -> controller:Seat.t -> Ids.Card_instance_id.t list -> unit
val phase_in_at_untap : t -> Seat.t -> unit

val apply_entry_control : t -> Cr_object.t -> unit

(** The object remains in its source zone until its entry choices finish.
    These functions handle removal from the source zone. *)
val enter_battlefield_object
  :  t
  -> Cr_object.t
  -> controller:Seat.t
  -> ?attach_to:Ids.Card_instance_id.t
  -> ?force_tapped:bool
  -> ?was_cast:bool
  -> ?back_land:Cr_card_dsl.Face_def.land_face
  -> unit
  -> unit

(** Collect as-entry choices for all objects before placing any of them.
    Supply the objects in the order in which their controllers make choices. *)
val enter_battlefield_together
  : t -> ?force_tapped:bool -> (Cr_object.t * Seat.t) list -> unit

(** Noncast entry from another zone. An Aura's controller chooses
    what it enchants without targeting. *)
val put_permanent_under_control : t -> controller:Seat.t -> Cr_object.t -> unit

val condition_holds : t -> pending_trigger -> bool

val fire_untap : t -> Cr_object.t -> unit
val fire_sacrificed : t -> before:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> Cr_object.t -> unit
val suspended : t -> Cr_object.t -> bool
val remove_counters : t -> Cr_object.t -> Counter_kind.t -> int -> int
val add_counters : t -> Cr_object.t list -> Counter_kind.t -> int -> unit
val fire_step : t -> Cr_card_dsl.Trigger_event.step -> unit
val fire_spell : t -> item:stack_item -> spent:int -> int
val roll_die : t -> roller:Seat.t -> visit:bool -> sides:int -> unit
val fire_library_action : t -> controller:Seat.t -> surveil:bool -> unit
val fire_blocks : t -> Action.Block_assignment.t list -> unit
val fire_attacks : t -> controller:Seat.t -> Action.Attack_assignment.t list -> unit

(** Move a group after collecting any commander replacements. Schedule subsequent
    instructions on the continuation stack. Use for moves into a hand or library. *)
val move_cards
  : t -> ?to_top:bool -> ?is_cost:bool -> ?order_graveyard:bool -> (Cr_object.t * Zone.t) list -> unit

(** Split publicly revealed library cards between hand and graveyard. Collect
    actual commander replacements and graveyard orders before the group moves. *)
val move_revealed_cards : t -> (Cr_object.t * Zone.t) list -> unit

(** Synchronous moves with no optional destination replacement. *)
val move_object_to_zone
  :  t
  -> Cr_object.t
  -> to_zone:Zone.t
  -> ?to_top:bool
  -> ?from_destroy:bool
  -> ?is_cost:bool
  -> ?activating:ability_source
  -> unit
  -> Zone.t

val create_token : t -> controller:Seat.t -> Cr_card_dsl.Token_spec.t -> Cr_object.t
val token_face : Cr_card_dsl.Token_spec.t -> Effect_frame.token
val permanent_copy : t -> controller:Seat.t -> Card.Oracle_card.t -> Cr_object.t
val enter_tokens : t -> controller:Seat.t -> Effect_frame.token list -> Cr_object.t list
val gain_life : t -> Seat.t -> int -> reason:string -> unit

val lose_life
  :  t
  -> Seat.t
  -> int
  -> reason:string
  -> ?is_payment:bool
  -> ?cause:Event.Life_change_cause.t
  -> unit
  -> unit

(** A draw may suspend for a commander replacement. Schedule subsequent
    instructions on the continuation stack. *)
val draw_one : t -> Seat.t -> unit
val draw_cards : t -> Seat.t -> int -> unit

(** Additional instructions following a single damage event (CR 615.5). *)
val damage_side_effects : t -> Cr_replacement.Side_effect.t list -> unit

(** The amount a single creature received from all sources in one event. *)
val trigger_player_damage
  :  t
  -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> Seat.t
  -> (Ids.Card_instance_id.t * int) list
  -> unit

val trigger_creature_damage : t -> is_combat:bool -> Ids.Card_instance_id.t -> int -> unit

(** One recipient's actual damage after prevention. The caller applies
    lifelink once per source across the simultaneous damage event. *)
val trigger_source_damage
  : t -> is_combat:bool -> Cr_object.t * Evaluated_characteristics.t -> int -> unit

val deal_damage
  :  t
  -> source_id:Ids.Card_instance_id.t option
  -> source_controller:Seat.t
  -> source_name:string
  -> target:Action.Target.t
  -> amount:int
  -> is_combat:bool
  -> ?trample:bool
  -> ?deathtouch:bool
  -> ?on_prevented:(Cr_replacement.Side_effect.t list -> unit)
  -> ?damage_source:(Cr_object.t * Evaluated_characteristics.t)
  -> ?on_creature_damage:(Ids.Card_instance_id.t -> int -> unit)
  -> ?on_source_damage:(Cr_object.t * Evaluated_characteristics.t -> int -> unit)
  -> unit
  -> int

val execute_payment_plan : t -> Seat.t -> Cr_mana.Payment_plan.t -> unit
val check_game_over : t -> Event.Game_outcome.t option

(** Mill the selected library cards simultaneously. May suspend for CR 404.3. *)
val mill : t -> Ids.Card_instance_id.t list -> unit

val sacrifice_together : t -> Cr_object.t list -> unit

(** Returns true if a graveyard order suspended this activation or cast. *)
val prepare_sacrifice_cost
  :  t
  -> source_name:string
  -> Zone_frame.cost
  -> Cr_object.t list
  -> bool

val pay_sacrifices : t -> Cr_object.t list -> graveyard_orders -> unit
val resume_zone_choice : t -> Seat.t -> Zone_frame.choice -> int list -> unit
val zone_step : t -> Zone_frame.step -> unit

val destroy_permanents
  : t -> ?bypass_indestructible:bool -> ?cause:Event.Destroy_cause.t -> Cr_object.t list -> int

val destroy_permanent
  :  t
  -> Cr_object.t
  -> bypass_indestructible:bool
  -> ?cause:Event.Destroy_cause.t
  -> unit
  -> bool

val optional_target : pending_trigger -> bool

(** Whether state-based actions or waiting triggers require a priority
    round during cleanup (CR 514.3a). *)
val check_sbas_and_flush : t -> bool
val run_sbas_and_flush : t -> unit
