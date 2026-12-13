open! Core
open Async
open Quadrille_protocol
open Quadrille_rules

(** Authoritative Jane Street [Async_rpc] + NDJSON TCP event/RPC server.
    Accepts remote seat agents, enforces hidden-information views, serves
    local Comprehensive Rules lookups, and runs a complete 4-player Commander
    match once all remote seats connect (filling any remaining seats with
    [fallback_agents]). *)

module Running_server : sig
  type t

  val rpc_port : t -> int
  val json_port : t -> int
  val wait_for_match_result : t -> (Match_runner.Match_result.t, string) Result.t Deferred.t
  val close : t -> unit Deferred.t
end

val start_single_match_server
  :  game_id:Ids.Game_id.t
  -> seed:int
  -> ?bind_host:string
  -> ?rpc_port:int
  -> ?json_port:int
  -> ?expected_remote_seats:int
  -> ?allowed_remote_seats:Seat.t list
  -> ?max_turns:int
  -> ?enable_talk:bool
  -> ?engine:Match_runner.Engine_kind.t
  -> ?decision_timeout:Time_ns.Span.t
  -> ?rules_index:Rules_lookup.t
  -> decks:(Seat.t * Deck.t) list
  -> ?fallback_agents:(Seat.t * Seat_agent.t) list
  -> unit
  -> Running_server.t Deferred.t

(** Native Jane Street [Async_rpc] client connecting one local [Seat_agent.t]
    to a remote [quadrille pod serve] instance over TCP. *)
val run_async_rpc_seat_client
  :  host:string
  -> port:int
  -> ?preferred_seat:Seat.t
  -> agent:Seat_agent.t
  -> unit
  -> (Event.Game_outcome.t, string) Result.t Deferred.t
