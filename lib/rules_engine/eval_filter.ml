open! Core
open Quadrille_protocol
open Cr_types

(** The caller supplies a snapshot. In a layer, [battlefield] is exactly the partially
    evaluated map at that point, never a recursive evaluation. *)
type world =
  { active : Seat.t
  ; all_seats : Seat.t list
  ; in_game : Seat.t -> bool
  ; life : Seat.t -> int
  ; life_lost : Seat.t -> int
  ; life_gained : Seat.t -> int
  ; draws : Seat.t -> int
  ; casts : Seat.t -> int
  ; instants_sorceries : Seat.t -> int
  ; experience : Seat.t -> int
  ; rad : Seat.t -> int
  ; visits : Seat.t -> int
  ; level : Timestamp.t -> int
  ; phased_by : Timestamp.t -> Timestamp.t -> bool
  ; hand_size : Seat.t -> int
  ; library_size : Seat.t -> int
  ; graveyard_size : Seat.t -> int
  ; graveyard : Seat.t -> (Cr_object.t * Evaluated_characteristics.t) list
  ; commander_casts : Seat.t -> int
  ; creatures_died : int
  ; noncombat_damage : Seat.t -> int
  ; player_dealt_damage : Seat.t -> bool
  ; damaged_by : Timestamp.t -> Timestamp.t -> bool
  ; attacking : Ids.Card_instance_id.t -> bool
  ; battlefield : (Cr_object.t * Evaluated_characteristics.t) list Lazy.t
  }

(* CR 608.2h. Saved by one instruction for the following instruction,
   including across an intervening player choice or zone change. *)
type result =
  { count : int
  ; maximum : int
  ; excess_damage : bool
  ; controller : Seat.t option
  ; power : int
  ; mana_value : int
  ; objects : (Cr_object.t * Evaluated_characteristics.t) list
  ; decliners : Seat.t list
  }
[@@deriving sexp]

type context =
  { world : world
  ; controller : Seat.t
  ; source : Cr_object.t option
  ; affected : Seat.t option
  ; x : int
  ; trigger_amount : int
  }

(* CR 113.6. A spell can modify its own casting characteristics. A
   battlefield grant that happens to match the spell does not grant
   itself the same benefit while the card is being cast. *)
let rec self_only (filter : Object_filter.t) =
  match filter with
  | Self -> true
  | And fs -> List.exists fs ~f:self_only
  | Or fs -> List.for_all fs ~f:self_only
  | _ -> false
;;

(* CR 601.2a,f. Evaluate a proposed spell without moving any cards yet.
   The player's hand or graveyard no longer includes the proposed spell. *)
let when_casting ctx ~from_zone ~owner =
  let subtract_card size seat = size seat - Bool.to_int (Seat.equal seat owner) in
  let world = ctx.world in
  match (from_zone : Zone.t) with
  | Hand -> { ctx with world = { world with hand_size = subtract_card world.hand_size } }
  | Graveyard ->
    { ctx with world = { world with graveyard_size = subtract_card world.graveyard_size } }
  | Library -> { ctx with world = { world with library_size = subtract_card world.library_size } }
  | Battlefield | Exile | Stack | Command | Outside_game | Attraction_deck | Junkyard | Wishboard -> ctx
;;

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

let rec matches ctx (filter : Object_filter.t) (obj : Cr_object.t) (ev : Evaluated_characteristics.t) =
  let same = Ids.Card_instance_id.equal obj.id in
  let same_visit (other : Cr_object.t) = same other.id && Timestamp.equal obj.timestamp other.timestamp in
  (* CR 400.7. A packet can come from an earlier battlefield visit. Neither a later attachment nor a new
     pairing applies to that departed source. *)
  let linked_to id =
    same id && List.exists (Lazy.force ctx.world.battlefield) ~f:(fun (other, _) -> same_visit other)
  in
  let recur filter = matches ctx filter obj ev in
  let value cmp qty n = compare_int n cmp (quantity ctx ~controller:ev.controller qty) in
  match filter with
  | Any -> true
  | Self -> Option.exists ctx.source ~f:same_visit
  | Specific id -> same id
  | Resolved_group members -> Option.exists (Map.find members obj.id) ~f:(Timestamp.equal obj.timestamp)
  | Attached_to_source ->
    Option.exists ctx.source ~f:(fun source -> Option.exists source.attached_to ~f:linked_to)
  | Paired_with_source ->
    Option.exists ctx.source ~f:(fun source -> Option.exists source.paired_with ~f:linked_to)
  | Named name -> String.Caseless.equal ev.name name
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
  | Attacked_this_turn -> obj.attacked_this_turn
  | Has_counter kind -> Cr_object.counter_count obj kind > 0
  | Phased_by_source ->
    Option.exists ctx.source ~f:(fun source ->
      ctx.world.phased_by source.timestamp obj.timestamp)
  | Prepared -> obj.prepared
  | Attacking -> ctx.world.attacking obj.id
  | Dealt_damage_this_turn -> obj.dealt_damage_this_turn
  | Damaged_by_source_this_turn ->
    Option.exists ctx.source ~f:(fun source -> ctx.world.damaged_by source.timestamp obj.timestamp)
  | Suspected -> obj.suspected
  | Has_keyword kw -> Evaluated_characteristics.has_keyword ev kw
  | Toughness (cmp, qty) -> Option.exists ev.toughness ~f:(value cmp qty)
  | Power (cmp, qty) -> Option.exists ev.power ~f:(value cmp qty)
  | Mana_value (cmp, qty) -> value cmp qty ev.mana_value
  | And filters -> List.for_all filters ~f:recur
  | Or filters -> List.exists filters ~f:recur
  | Not filter -> not (recur filter)

and quantity ?previous ?target_player ?recipient ctx ~controller (expr : Quantity.t) =
  let recur q = quantity ?previous ?target_player ?recipient ctx ~controller q in
  let recipient = Option.value recipient ~default:controller in
  let total rel f =
    (* An unqualified total over the turn includes events preceding a player's elimination. A current
       opponent must still be in the game. *)
    List.sum (module Int) ctx.world.all_seats ~f:(fun s ->
      if Player_rel.equal rel Any || (ctx.world.in_game s && player ctx rel s) then f s else 0)
  in
  let fold filter f =
    List.fold (Lazy.force ctx.world.battlefield) ~init:0 ~f:(fun n (obj, ev) ->
      if matches ctx filter obj ev then f n ev else n)
  in
  match expr with
  | Const n -> n
  | Half_rounded_up q ->
    let n = recur q in
    (n / 2) + Bool.to_int (n > 0 && n % 2 = 1)
  | Scale (n, q) -> n * recur q
  | Add (a, b) -> recur a + recur b
  | Max (a, b) -> Int.max (recur a) (recur b)
  | Sum_power filter -> fold filter (fun n ev -> n + Evaluated_characteristics.effective_power ev)
  | Least_toughness filter ->
    List.filter_map (Lazy.force ctx.world.battlefield) ~f:(fun (obj, ev) ->
      Option.some_if
        (matches ctx filter obj ev)
        (Evaluated_characteristics.effective_toughness ev))
    |> List.min_elt ~compare:Int.compare
    |> Option.value ~default:0
  | Greatest_power filter ->
    List.filter_map (Lazy.force ctx.world.battlefield) ~f:(fun (obj, ev) ->
      Option.some_if (matches ctx filter obj ev) (Evaluated_characteristics.effective_power ev))
    |> List.max_elt ~compare:Int.compare |> Option.value ~default:0
  | Total_mana_value filter -> fold filter (fun n ev -> n + ev.mana_value)
  | Devotion color ->
    let same = Card.Color.equal color in
    fold (Controlled_by You) (fun n ev ->
      n
      + List.count (ev.mana_cost.colored @ ev.mana_cost.phyrexian @ ev.mana_cost.colorless_hybrid) ~f:same
      + List.count ev.mana_cost.hybrid ~f:(fun (a, b) -> same a || same b))
  | Spells_cast_this_turn -> ctx.world.casts controller
  | Instants_sorceries_cast_this_turn -> ctx.world.instants_sorceries controller
  | Life_gained_this_turn -> ctx.world.life_gained controller
  | Life_lost_this_turn rel -> total rel ctx.world.life_lost
  | Cards_drawn_this_turn rel -> total rel ctx.world.draws
  | Rad_counters -> ctx.world.rad controller
  | Experience_counters -> ctx.world.experience controller
  | Recipient_hand_size -> ctx.world.hand_size recipient
  | Recipient_life_lost_this_turn -> ctx.world.life_lost recipient
  | Half_recipient_life_rounded_up -> (ctx.world.life recipient + 1) / 2
  | Target_hand_size _ -> Option.value_map target_player ~default:0 ~f:ctx.world.hand_size
  | Previous_matching filter ->
    Option.value_map previous ~default:0 ~f:(fun r ->
      List.count r.objects ~f:(fun (obj, ev) -> matches ctx filter obj ev))
  | Previous_max_count -> Option.value_map previous ~default:0 ~f:(fun r -> r.maximum)
  | Previous_count -> Option.value_map previous ~default:0 ~f:(fun r -> r.count)
  | Previous_power -> Option.value_map previous ~default:0 ~f:(fun r -> r.power)
  | Previous_mana_value -> Option.value_map previous ~default:0 ~f:(fun r -> r.mana_value)
  | Source_counter_total ->
    Option.value_map ctx.source ~default:0 ~f:(fun obj ->
      Map.fold obj.counters ~init:0 ~f:(fun ~key:_ ~data n -> n + data))
  | X -> ctx.x
  | Trigger_amount -> ctx.trigger_amount
  | Commander_casts -> ctx.world.commander_casts controller
  | Creatures_died_this_turn -> ctx.world.creatures_died
  | Smallest_hand_size ->
    List.filter ctx.world.all_seats ~f:ctx.world.in_game
    |> List.map ~f:ctx.world.hand_size
    |> List.min_elt ~compare:Int.compare |> Option.value ~default:0
  | Count_graveyard filter ->
    List.count (ctx.world.graveyard controller) ~f:(fun (obj, ev) -> matches ctx filter obj ev)
  | Count_distinct_names filter ->
    List.filter_map (Lazy.force ctx.world.battlefield) ~f:(fun (obj, ev) ->
      Option.some_if (matches ctx filter obj ev) ev.name)
    |> String.Set.of_list |> Set.length
  | Count_colors filter ->
    List.count Card.Color.all ~f:(fun color ->
      List.exists (Lazy.force ctx.world.battlefield) ~f:(fun (obj, ev) ->
        matches ctx filter obj ev && List.mem ev.colors color ~equal:Card.Color.equal))
  | Count_basic_land_types filter ->
    List.count Basic_land_type.all ~f:(fun kind ->
      List.exists (Lazy.force ctx.world.battlefield) ~f:(fun (obj, ev) ->
        matches ctx filter obj ev && Evaluated_characteristics.has_basic_land_type ev kind))
  | Count_objects filter ->
    List.count (Lazy.force ctx.world.battlefield) ~f:(fun (obj, ev) -> matches ctx filter obj ev)
  | Controller_life -> ctx.world.life controller
  | Controller_hand_size -> ctx.world.hand_size controller
  | Source_level ->
    Option.value_map ctx.source ~default:0 ~f:(fun source ->
      ctx.world.level source.timestamp)
  | Visits_this_turn -> ctx.world.visits controller
  | Controller_library_size -> ctx.world.library_size controller
  | Controller_graveyard_size -> ctx.world.graveyard_size controller
  | Source_counters kind ->
    Option.value_map ctx.source ~default:0 ~f:(fun obj -> Cr_object.counter_count obj kind)
  | Opponent_noncombat_damage_this_turn -> ctx.world.noncombat_damage controller
  | Attacking_creature_count ->
    List.count (Lazy.force ctx.world.battlefield) ~f:(fun (obj, _) -> ctx.world.attacking obj.id)
;;
