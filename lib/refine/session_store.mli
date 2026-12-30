(** Atomic on-disk JSON persistence and revision management for deck refinement sessions. *)

open! Core
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Decklist = Quadrille_core.Decklist
module Match_runner = Quadrille_pod.Match_runner

val default_store_dir : unit -> string

(** Validate that a session ID contains only safe filename characters
    ([A-Za-z0-9_-]) and is non-empty. *)
val validate_session_id : string -> (string, string) Result.t

(** Parse the current revision's decklist and re-attach any preserved session
    [primer] and [card_metadata]. *)
val current_decklist : Types.Session.t -> (Decklist.t, string) Result.t

(** Create and persist a new refinement session starting at revision [v0].
    Fails if an explicit [~id] already exists on disk. *)
val create_session
  :  store_dir:string
  -> ?id:string
  -> decklist:Decklist.t
  -> target_bracket:Bracket.Tier.t
  -> ?locked_cards:string list
  -> ?benchmark_pod_path:string
  -> ?engine:Match_runner.Engine_kind.t
  -> unit
  -> (Types.Session.t, string) Result.t

(** Loading and deleting reject a file whose embedded ID differs from its name. *)
val load : store_dir:string -> id:string -> (Types.Session.t, string) Result.t

(** Reject noncanonical embedded IDs before touching the store. *)
val save : store_dir:string -> Types.Session.t -> (unit, string) Result.t
val delete : store_dir:string -> id:string -> (unit, string) Result.t
val list : store_dir:string -> Types.Session.t list

(** Project only sessions with a valid ID, matching filename and finite JSON
    numbers. Return summaries in ID order and the first full session from that
    same scan, if any. [list] retains its legacy behavior for other files. *)
val list_summaries
  :  store_dir:string
  -> summarize:(Types.Session.t -> 'a)
  -> 'a list * Types.Session.t option

(** Replace the current revision using [f] and persist the updated session. *)
val update_current_revision
  :  store_dir:string
  -> Types.Session.t
  -> f:(Types.Revision.t -> Types.Revision.t)
  -> (Types.Session.t, string) Result.t

(** Update session configuration (target bracket, locked cards, engine, benchmark pod). *)
val update_config
  :  store_dir:string
  -> ?target_bracket:Bracket.Tier.t
  -> ?locked_cards:string list
  -> ?benchmark_pod_path:string option
  -> ?engine:Match_runner.Engine_kind.t
  -> Types.Session.t
  -> (Types.Session.t, string) Result.t

(** Apply selected proposals (or all pending proposals when [~apply_all:true])
    to the current revision's decklist, re-validating the combined post-patch
    deck against [~catalog] (when provided) and [session.target_bracket], then
    producing a new immutable revision [v+1] and saving the session. *)
val apply_proposals
  :  store_dir:string
  -> ?catalog:Catalog.t
  -> ?proposal_ids:string list
  -> ?apply_all:bool
  -> ?note:string
  -> Types.Session.t
  -> (Types.Session.t, string) Result.t
