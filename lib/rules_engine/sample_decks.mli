open! Core
open Quadrille_protocol

(** Four balanced, distinct Commander pod decks for testing and playgroup demos. *)
val azorius_control : Deck.t
val boros_aggro : Deck.t
val golgari_attrition : Deck.t
val gruul_stompy : Deck.t

val default_pod : (Seat.t * Deck.t) list
