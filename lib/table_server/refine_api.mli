(** HTTP JSON API exposing [Quadrille_refine] inside Quadrille Table Server
    ([/api/refine/*]) for both human VTT workbench sessions and external agents. *)

open! Core
open Async

type t

val create
  :  data_dir:string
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

(** Handle an HTTP request routed to [/api/refine/*]. *)
val handle_request
  :  t
  -> body:Cohttp_async.Body.t
  -> Cohttp.Request.t
  -> Cohttp_async.Server.response Deferred.t
