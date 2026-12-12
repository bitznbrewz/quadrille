(** [quadrille.table] — Pure, immutable, deterministic virtual tabletop core for Commander. *)

module Rng = Rng
module Types = Types
module Seat = Types.Seat
module Viewer = Types.Viewer
module Counter_map = Types.Counter_map
module Position = Types.Position
module Card_face = Types.Card_face
module Card_ref = Types.Card_ref
module Card_catalog_entry = Types.Card_catalog_entry
module Zone = Types.Zone
module Zone_destination = Types.Zone_destination
module Target = Types.Target
module Arrow_source = Types.Arrow_source
module Arrow = Types.Arrow
module Reveal_audience = Types.Reveal_audience
module Auto_pass = Types.Auto_pass
module Step = Types.Step
module Table_object = Types.Table_object
module Stack_item_kind = Types.Stack_item_kind
module Stack_item = Types.Stack_item
module Commander_damage_entry = Types.Commander_damage_entry
module Commander_cast_entry = Types.Commander_cast_entry
module Player = Types.Player
module Log_kind = Types.Log_kind
module Visible_log_entry = Types.Visible_log_entry
module Log_entry = Types.Log_entry
module Table_event = Types.Table_event
module Command = Types.Command
module State = State
module View = View
module History = History

val apply
  :  State.t
  -> actor:Seat.t
  -> Command.t
  -> (State.t * Log_entry.t list, Core.Error.t) Result.t

val apply_with_events
  :  State.t
  -> actor:Seat.t
  -> Command.t
  -> (State.t * Log_entry.t list * Table_event.t list, Core.Error.t) Result.t
