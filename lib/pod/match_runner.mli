open! Core
open Async
open Quadrille_protocol
open Quadrille_rules

module Match_result : sig
  type t =
    { game_id : Ids.Game_id.t
    ; seed : int
    ; decks : (Seat.t * string) list
    ; outcome : Event.Game_outcome.t
    ; stats : Engine_intf.Engine_stats.t
    ; events : Event.t list
    ; wall_clock_ms : float
    }
  [@@deriving sexp, yojson]
end

module Batch_summary : sig
  type t =
    { games_played : int
    ; failed_games : int
    ; total_wall_clock_ms : float
    ; wins_by_deck : (string * int) list
    ; wins_by_seat : (Seat.t * int) list
    ; draws : int
    ; avg_turns : float
    ; avg_compression_ratio : float
    ; avg_decisions_per_game : float
    ; avg_planned_steps_per_game : float
    ; avg_utterances_per_game : float
    ; total_deals_agreed : int
    ; total_deals_honored : int
    ; total_deals_broken : int
    }
  [@@deriving sexp, yojson]

  val to_pretty_string : t -> string
end

(** Functor over any [Engine_intf.S] (e.g. built-in [Core_engine] test double,
    a future OCaml CR kernel, or a Forge/XMage sidecar adapter). *)
module Make (_ : Engine_intf.S) : sig
  val run_game
    :  game_id:Ids.Game_id.t
    -> seed:int
    -> ?max_turns:int
    -> ?enable_talk:bool
    -> ?decision_timeout:Time_ns.Span.t
    -> ?max_retries:int
    -> ?live_log:bool
    -> decks:(Seat.t * Deck.t) list
    -> agents:(Seat.t * Seat_agent.t) list
    -> unit
    -> (Match_result.t, string) Result.t Deferred.t

  val run_batch
    :  num_games:int
    -> ?base_seed:int
    -> ?max_concurrency:int
    -> ?max_turns:int
    -> ?enable_talk:bool
    -> ?rotate_seats:bool
    -> ?decision_timeout:Time_ns.Span.t
    -> ?live_log:bool
    -> decks:(Seat.t * Deck.t) list
    -> make_agents:(unit -> (Seat.t * Seat_agent.t) list)
    -> unit
    -> (Batch_summary.t * Match_result.t list, string) Result.t Deferred.t
end

include module type of Make (Core_engine)
