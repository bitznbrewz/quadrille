open! Core
open Quadrille_protocol
open Cr_types

(** The caller supplies a snapshot. In a layer, [battlefield] is exactly the partially
    evaluated map at that point, never a recursive evaluation. *)
type world =
  { active : Seat.t
  ; life : Seat.t -> int
  ; hand_size : Seat.t -> int
  ; graveyard_size : Seat.t -> int
  ; noncombat_damage : Seat.t -> int
  ; player_dealt_damage : Seat.t -> bool
  ; attacking : Ids.Card_instance_id.t -> bool
  ; battlefield : (Cr_object.t * Evaluated_characteristics.t) list Lazy.t
  }

type context =
  { world : world
  ; controller : Seat.t
  ; source : Cr_object.t option
  ; affected : Seat.t option
  ; x : int
  ; trigger_amount : int
  }

val player : context -> Player_rel.t -> Seat.t -> bool

val matches
  :  context
  -> Object_filter.t
  -> Cr_object.t
  -> Evaluated_characteristics.t
  -> bool

(** Controller quantities refer to the controller of the candidate (e.g. "the number of
    cards in its controller's graveyard"). [You] inside [Count_objects] always refers to
    the controller of the ability. *)
val quantity : context -> controller:Seat.t -> Quantity.t -> int
