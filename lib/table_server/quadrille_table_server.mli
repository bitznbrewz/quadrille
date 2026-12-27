(** Quadrille Table Async HTTP + WebSocket server. *)

open! Core
open Async

module Protocol = Protocol
module Scryfall = Scryfall
module Bot_macros = Bot_macros
module Bot_decks = Bot_decks
module Bot_bridge = Bot_bridge
module Bot_seat = Bot_seat
module Rules_deck = Rules_deck
module Rules_log = Rules_log
module Rules_session = Rules_session
module Card_compiler = Card_compiler
module Engine_upgrade = Engine_upgrade
module Refine_api = Refine_api
module Room = Room

type t

(** Browser requests must use the same loopback host and port or an explicitly
    allowed HTTPS origin. Non-browser requests can omit [Origin]. This is an
    additional browser safeguard only. *)
val check_origin : allowed_origins:string list -> Cohttp.Header.t -> unit Or_error.t

(** [Content-Type] used when serving a static asset, keyed on its file extension
    (e.g. [manifest.webmanifest] -> [application/manifest+json] so mobile Safari /
    Chrome accept the PWA manifest). Unknown extensions fall back to
    [application/octet-stream]. *)
val content_type_for_path : string -> string

val start
  :  ?host:string (** Default: ["127.0.0.1"] *)
  -> port:int
  -> static_dir:string
  -> data_dir:string
  -> ?allowed_origins:string list
  -> ?refine_token:Refine_api.Owner_token.t (** Default: refinement disabled *)
  -> ?playtest_invite_file:string
  (** Require an invitation and a single HTTPS [allowed_origins] entry for the
      entire host. Browser sessions expire after 24 hours or a server restart. *)
  -> ?max_rooms:int
  -> ?snapshot_interval:int
  -> ?scryfall_resolver:Scryfall.resolver
  -> ?sparky_config:Bot_seat.Sparky_config.t
  -> ?allow_spark_host_override:bool
  -> ?bot_think_delay:Time_ns.Span.t
  -> ?presets:Bot_decks.Preset.t list
  -> ?catalog_path:string
  -> ?custom_card_compiler:Card_compiler.custom_compiler
  -> ?engine_upgrade_config:Engine_upgrade.Config.t
  -> ?allow_seated_engine_upgrade:bool
  -> ?allow_playtest_engine_upgrade:bool
  -> unit
  -> t Deferred.t

val listening_port : t -> int
val listening_address : t -> Socket.Address.Inet.t
val room_manager : t -> Room.Manager.t
val close : t -> unit Deferred.t
val close_finished : t -> unit Deferred.t
