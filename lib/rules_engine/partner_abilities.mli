open! Core
open Quadrille_protocol

val compatible
  :  Card.Oracle_card.t
  -> subtypes_a:string list
  -> Card.Oracle_card.t
  -> subtypes_b:string list
  -> bool

val partner_with : Card.Oracle_card.t -> string option
