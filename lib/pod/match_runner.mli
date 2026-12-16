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
    ; replay_journal : Replay_journal.t
    }
  [@@deriving sexp, yojson]

  type draw_reason = Turn_limit | No_survivors | Loop [@@deriving equal, sexp_of]

  val draw_reason : t -> draw_reason option
  val count_draws : t list -> draw_reason -> int

  (** List the game numbers and seeds stopped by the engine's loop detector.
      Turn-limit draws do not produce a warning. *)
  val loop_diagnostic : t list -> string option

  (** Identify draws caused by the elimination of every remaining player. *)
  val no_survivors_diagnostic : t list -> string option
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

module Engine_kind : sig
  type t =
    | Cr_engine
  [@@deriving sexp, compare, equal, enumerate, yojson]

  val to_string : t -> string
  val of_string_opt : string -> t option
end

(** Functor over any [Engine_intf.S] (e.g. the [Cr_engine] Comprehensive Rules kernel). *)
module Make (_ : Engine_intf.S) : sig
  val run_game
    :  game_id:Ids.Game_id.t
    -> seed:int
    -> ?max_turns:int
    -> ?enable_talk:bool
    -> ?extra_defs:Cr_card_dsl.Card_def.t String.Map.t
    -> ?decision_timeout:Time_ns.Span.t
    -> ?max_retries:int
    -> ?live_log:bool
    -> decks:(Seat.t * Deck.t) list
    -> agents:(Seat.t * Seat_agent.t) list
    -> unit
    -> (Match_result.t, string) Result.t Deferred.t

  (** With [verify_replays], replay every recorded game with invariants enabled
      and reject the entire batch on any game or replay error. *)
  val run_batch
    :  num_games:int
    -> ?verify_replays:bool
    -> ?base_seed:int
    -> ?max_concurrency:int
    -> ?max_turns:int
    -> ?enable_talk:bool
    -> ?extra_defs:Cr_card_dsl.Card_def.t String.Map.t
    -> ?rotate_seats:bool
    -> ?decision_timeout:Time_ns.Span.t
    -> ?live_log:bool
    -> decks:(Seat.t * Deck.t) list
    -> make_agents:(unit -> (Seat.t * Seat_agent.t) list)
    -> unit
    -> (Batch_summary.t * Match_result.t list, string) Result.t Deferred.t
end

(** Comprehensive Rules kernel runner ([Make (Cr_engine)]). *)
module Cr : module type of Make (Cr_engine)

(** Dispatch [run_game] to the selected [Engine_kind.t]. *)
val run_game_with_engine
  :  engine:Engine_kind.t
  -> game_id:Ids.Game_id.t
  -> seed:int
  -> ?max_turns:int
  -> ?enable_talk:bool
  -> ?extra_defs:Cr_card_dsl.Card_def.t String.Map.t
  -> ?decision_timeout:Time_ns.Span.t
  -> ?max_retries:int
  -> ?live_log:bool
  -> decks:(Seat.t * Deck.t) list
  -> agents:(Seat.t * Seat_agent.t) list
  -> unit
  -> (Match_result.t, string) Result.t Deferred.t

(** Dispatch [run_batch] to the selected [Engine_kind.t]. *)
val run_batch_with_engine
  :  engine:Engine_kind.t
  -> num_games:int
  -> ?verify_replays:bool
  -> ?base_seed:int
  -> ?max_concurrency:int
  -> ?max_turns:int
  -> ?enable_talk:bool
  -> ?extra_defs:Cr_card_dsl.Card_def.t String.Map.t
  -> ?rotate_seats:bool
  -> ?decision_timeout:Time_ns.Span.t
  -> ?live_log:bool
  -> decks:(Seat.t * Deck.t) list
  -> make_agents:(unit -> (Seat.t * Seat_agent.t) list)
  -> unit
  -> (Batch_summary.t * Match_result.t list, string) Result.t Deferred.t

include module type of Make (Cr_engine)
