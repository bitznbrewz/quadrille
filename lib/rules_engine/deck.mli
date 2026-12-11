open! Core
open Quadrille_protocol

type t =
  { name : string
  ; commander : Card.Oracle_card.t
  ; mainboard : Card.Oracle_card.t list
  ; primer : string
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

(** Checks Commander color identity (CR 903.4) and legendary creature commander rule. *)
val validate_commander_legality : t -> (unit, string) Result.t

(** Load a 4-deck pod JSON exported by [tools/export_playgroup_pod.py]. *)
val load_pod_json : string -> ((Seat.t * t) list, string) Result.t
