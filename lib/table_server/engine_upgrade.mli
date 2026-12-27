(** T3 Code webhook integration for escalating genuinely unsupported MTG cards (Tier-2
    engine mechanic gaps) from the VTT lobby.

    Enforces a strict prompt-injection firewall:
    - Every card must be verified via server-side [Scryfall.resolve_names] into an
      abstract [Verified_card.t] constructed exclusively from canonical Scryfall metadata
      (never trusting client [Load_deck] fields or unresolved names).
    - Diagnostics are closed, allowlisted variants rendered into fixed server-generated
      strings (never forwarding raw LLM output, exceptions, or model-written [Partial]
      omissions).
    - Every webhook requires an HMAC-SHA256 signing secret and verified HTTPS (with
      loopback HTTP restricted to an explicit test-only parameter). *)

open! Core
open Async
open Quadrille_table

module Config : sig
  type t

  val create
    :  webhook_url:string
    -> hmac_secret:string
    -> ?hmac_header:string
    -> ?hmac_prefix:string
    -> ?allow_loopback_http_for_tests:bool
    -> unit
    -> t Or_error.t

  (** Load a trimmed value from a private regular file owned by the server user
      ([chmod 600], bounded size). *)
  val load_url_file : string -> string Or_error.t

  val load_secret_file : string -> string Or_error.t
end

module Verified_card : sig
  type t

  val name : t -> string
  val scryfall_id : t -> string
  val card_ref : t -> Card_ref.t

  (** Verify candidate cards against server-side [Scryfall.resolve_names], constructing
      abstract [Verified_card.t] values strictly from the server-resolved metadata and
      rejecting unresolved or ID-mismatched cards. *)
  val verify_batch
    :  scryfall:Scryfall.t
    -> Card_ref.t list
    -> (t list * string list) Deferred.t
end

module Diagnostic : sig
  type t =
    | Uncompiled_fallback
    | Validation_failed
    | Model_unavailable
    | Invalid_model_output
    | Partial_rules_omission
  [@@deriving sexp_of, compare, equal]

  val to_code : t -> string
  val to_description : t -> string
end

module Card_gap : sig
  type t =
    { card : Verified_card.t
    ; diagnostic : Diagnostic.t
    ; rulings : string list
    }
end

module Submit_result : sig
  type t =
    { submitted_cards : string list
    ; already_requested_cards : string list
    ; message : string
    }
end

type t

val max_batch_size : int
val max_concurrent_jobs : int
val create : ?config:Config.t -> unit -> t
val is_configured : t -> bool

(** Admit an end-to-end upgrade job (verification, rulings fetch, and webhook POST) only
    while fewer than [max_concurrent_jobs] are active across the server. Excess callers
    are rejected immediately before doing any Scryfall or network work. *)
val try_acquire_job : t -> (unit -> 'a Deferred.t) -> ('a, string) Result.t Deferred.t

(** Filter [card_names] to those confirmed as submitted (never includes failed or
    still-pending in-flight requests). *)
val requested_cards_in : t -> string list -> string list

(** Build the sanitized webhook JSON payload and its deterministic [replay_key] (SHA-256
    hex digest of sorted canonical Scryfall IDs). *)
val build_payload : Card_gap.t list -> string * Yojson.Safe.t

(** Compute [prefix ^ hex(HMAC-SHA256(secret, body))] matching T3 Code's webhook signature
    verification format. *)
val sign_payload : secret:string -> prefix:string -> body:string -> string

(** Submit verified card gaps to the configured T3 Code webhook. Shares in-flight deferred
    results across concurrent callers so a failing POST never reports as "already
    requested", and bounds batch size and concurrency. *)
val submit : t -> Card_gap.t list -> (Submit_result.t, string) Result.t Deferred.t
