open! Core
open Quadrille_protocol
open Cr_types

(** The caller supplies a snapshot. In a layer, [battlefield] is exactly the partially
    evaluated map at that point, never a recursive evaluation. *)
type world =
  { active : Seat.t
  ; life : Seat.t -> int
  ; hand_size : Seat.t -> int
  ; graveyard_size : Seat.t -> int
  ; noncombat_damage : Seat.t -> int
  ; player_dealt_damage : Seat.t -> bool
  ; attacking : Ids.Card_instance_id.t -> bool
  ; battlefield : (Cr_object.t * Evaluated_characteristics.t) list Lazy.t
  }

type context =
  { world : world
  ; controller : Seat.t
  ; source : Cr_object.t option
  ; affected : Seat.t option
  ; x : int
  ; trigger_amount : int
  }

let player ctx (relation : Player_rel.t) seat =
  match relation with
  | Any -> true
  | You -> Seat.equal ctx.controller seat
  | Opponent -> not (Seat.equal ctx.controller seat)
  | Owner -> Option.exists ctx.source ~f:(fun source -> Seat.equal source.owner seat)
  | Affected_player -> Option.exists ctx.affected ~f:(Seat.equal seat)
  | Active_player -> Seat.equal seat ctx.world.active
  | Seat expected -> Seat.equal expected seat
  | Dealt_damage_this_turn -> ctx.world.player_dealt_damage seat
;;

let compare_int left (op : Cmp.t) right =
  match op with
  | Eq -> left = right
  | Ne -> left <> right
  | Lt -> left < right
  | Le -> left <= right
  | Gt -> left > right
  | Ge -> left >= right
;;

let rec matches
  ctx
  (filter : Object_filter.t)
  (obj : Cr_object.t)
  (ev : Evaluated_characteristics.t)
  =
  let same = Ids.Card_instance_id.equal obj.id in
  let same_visit (other : Cr_object.t) =
    same other.id && Timestamp.equal obj.timestamp other.timestamp
  in
  (* CR 400.7. A packet can come from an earlier battlefield visit. Neither a later
     attachment nor a new pairing applies to that departed source. *)
  let linked_to id =
    same id
    && List.exists (Lazy.force ctx.world.battlefield) ~f:(fun (other, _) ->
      same_visit other)
  in
  let recur filter = matches ctx filter obj ev in
  let value cmp qty n = compare_int n cmp (quantity ctx ~controller:ev.controller qty) in
  match filter with
  | Any -> true
  | Self -> Option.exists ctx.source ~f:same_visit
  | Specific id -> same id
  | Resolved_group members ->
    Option.exists (Map.find members obj.id) ~f:(Timestamp.equal obj.timestamp)
  | Attached_to_source ->
    Option.exists ctx.source ~f:(fun source ->
      Option.exists source.attached_to ~f:linked_to)
  | Paired_with_source ->
    Option.exists ctx.source ~f:(fun source ->
      Option.exists source.paired_with ~f:linked_to)
  | In_zone zone -> Zone.equal zone obj.zone
  | Has_type ty -> List.mem ev.types ty ~equal:Card.Card_type.equal
  | Has_subtype (Creature_type kind | Artifact_creature_type kind) ->
    Evaluated_characteristics.has_creature_type ev kind
  | Has_subtype subtype -> List.mem ev.subtypes subtype ~equal:Subtype.equal
  | Has_basic_land_type ty -> Evaluated_characteristics.has_basic_land_type ev ty
  | Has_color color -> List.mem ev.colors color ~equal:Card.Color.equal
  | Colorless -> List.is_empty ev.colors
  | Monocolored -> List.length ev.colors = 1
  | Legendary -> ev.is_legendary
  | Basic -> ev.is_basic
  | Token -> obj.is_token
  | Historic -> Evaluated_characteristics.is_historic ev
  | Planeswalker -> ev.is_planeswalker
  | Permanent ->
    ev.is_planeswalker
    || List.exists ev.types ~f:(function
      | Land | Creature | Artifact | Enchantment -> true
      | Instant | Sorcery -> false)
  | Controlled_by rel -> player ctx rel ev.controller
  | Owned_by rel -> player ctx rel ev.owner
  | Tapped -> obj.tapped
  | Attacking -> ctx.world.attacking obj.id
  | Dealt_damage_this_turn -> obj.dealt_damage_this_turn
  | Has_keyword kw -> Evaluated_characteristics.has_keyword ev kw
  | Power (cmp, qty) -> Option.exists ev.power ~f:(value cmp qty)
  | Mana_value (cmp, qty) -> value cmp qty ev.mana_value
  | And filters -> List.for_all filters ~f:recur
  | Or filters -> List.exists filters ~f:recur
  | Not filter -> not (recur filter)

and quantity ctx ~controller (expr : Quantity.t) =
  match expr with
  | Const n -> n
  | X -> ctx.x
  | Trigger_amount -> ctx.trigger_amount
  | Count_objects filter ->
    List.count (Lazy.force ctx.world.battlefield) ~f:(fun (obj, ev) ->
      matches ctx filter obj ev)
  | Controller_life -> ctx.world.life controller
  | Controller_hand_size -> ctx.world.hand_size controller
  | Controller_graveyard_size -> ctx.world.graveyard_size controller
  | Source_counters kind ->
    Option.value_map ctx.source ~default:0 ~f:(fun obj ->
      Cr_object.counter_count obj kind)
  | Opponent_noncombat_damage_this_turn -> ctx.world.noncombat_damage controller
  | Attacking_creature_count ->
    List.count (Lazy.force ctx.world.battlefield) ~f:(fun (obj, _) ->
      ctx.world.attacking obj.id)
;;
