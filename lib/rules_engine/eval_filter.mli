open! Core
open Quadrille_protocol
open Cr_types

(** The caller supplies a snapshot. In a layer, [battlefield] is exactly the partially
    evaluated map at that point, never a recursive evaluation. *)
type world =
  { active : Seat.t
  ; all_seats : Seat.t list
  ; in_game : Seat.t -> bool
  ; life : Seat.t -> int
  ; life_lost : Seat.t -> int
  ; life_gained : Seat.t -> int
  ; draws : Seat.t -> int
  ; casts : Seat.t -> int
  ; instants_sorceries : Seat.t -> int
  ; experience : Seat.t -> int
  ; rad : Seat.t -> int
  ; visits : Seat.t -> int
  ; level : Timestamp.t -> int
  ; phased_by : Timestamp.t -> Timestamp.t -> bool
  ; hand_size : Seat.t -> int
  ; library_size : Seat.t -> int
  ; graveyard_size : Seat.t -> int
  ; graveyard : Seat.t -> (Cr_object.t * Evaluated_characteristics.t) list
  ; graveyard_entry : Seat.t -> Ids.Card_instance_id.t -> (Cr_object.t * Evaluated_characteristics.t) option
  ; count_graveyard_cache : (Seat.t * Seat.t option * Seat.t * Object_filter.t, int) Hashtbl.t Lazy.t
  ; commander_casts : Seat.t -> int
  ; creatures_died : int
  ; noncombat_damage : Seat.t -> int
  ; player_dealt_damage : Seat.t -> bool
  ; damaged_by : Timestamp.t -> Timestamp.t -> bool
  ; attacking : Ids.Card_instance_id.t -> bool
  ; battlefield : (Cr_object.t * Evaluated_characteristics.t) list Lazy.t
  ; with_battlefield : (Cr_object.t * Evaluated_characteristics.t) list Lazy.t -> world
  }

(* CR 608.2h. Saved by one instruction for the following instruction,
   including across an intervening player choice or zone change. *)
type result =
  { count : int
  ; maximum : int
  ; excess_damage : bool
  ; controller : Seat.t option
  ; power : int
  ; mana_value : int
  ; objects : (Cr_object.t * Evaluated_characteristics.t) list
  ; decliners : Seat.t list
  }
[@@deriving sexp]

type context =
  { world : world
  ; controller : Seat.t
  ; source : Cr_object.t option
  ; affected : Seat.t option
  ; x : int
  ; trigger_amount : int
  }

val self_only : Object_filter.t -> bool
val when_casting : context -> from_zone:Zone.t -> owner:Seat.t -> context
val player : context -> Player_rel.t -> Seat.t -> bool
val compare_int : int -> Cmp.t -> int -> bool

val matches
  :  context
  -> Object_filter.t
  -> Cr_object.t
  -> Evaluated_characteristics.t
  -> bool

(** Controller quantities refer to the controller of the candidate (e.g. "the number of
    cards in its controller's graveyard"). [You] inside [Count_objects] always refers to
    the controller of the ability. *)
val quantity
  :  ?previous:result
  -> ?target_player:Seat.t
  -> ?recipient:Seat.t
  -> context
  -> controller:Seat.t
  -> Quantity.t
  -> int
