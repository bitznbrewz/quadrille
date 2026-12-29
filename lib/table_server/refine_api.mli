(** HTTP JSON API exposing [Quadrille_refine] inside Quadrille Table Server
    ([/api/refine/*]) for both human VTT workbench sessions and external agents. *)

open! Core
open Async

module Owner_token : sig
  (** A digest of a random 32-byte credential encoded as 64 hex digits. *)
  type t

  val of_string : string -> t Or_error.t

  (** Read one private, owner-only file once at startup. *)
  val load : string -> t Or_error.t
end

type t

(** Without [owner_token], all refinement requests are denied. *)
val create
  :  data_dir:string
  -> ?owner_token:Owner_token.t
  -> ?catalog_path:string
  -> ?catalog_snapshot:(unit -> Quadrille_core.Catalog.t)
  -> ?extra_defs_snapshot:(unit -> Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t)
  -> ?presets:Bot_decks.Preset.t list
  -> ?sparky_config:Bot_seat.Sparky_config.t
  -> ?allow_spark_host_override:bool
  -> ?allowed_origins:string list
  -> unit
  -> t

val store_dir : t -> string

(** Returns [true] if [url_path] should be handled by [Refine_api]. *)
val handles_path : string -> bool

(** Handle an HTTP request routed to [/api/refine/*].
    [GET /api/refine/sessions] returns full sessions by default. With
    [?summary=1], [sessions] contains just [id], [deck_name], [target_bracket]
    and [current_version] for sessions addressable by ID under their canonical
    filenames. [active_session] holds the first such session in ID order, or
    JSON null if there are none. *)
val handle_request
  :  t
  -> body:Cohttp_async.Body.t
  -> Cohttp.Request.t
  -> Cohttp_async.Server.response Deferred.t
