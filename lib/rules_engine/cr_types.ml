open! Core
open Quadrille_protocol

module Zone = struct
  type t =
    | Library
    | Hand
    | Battlefield
    | Graveyard
    | Stack
    | Exile
    | Command
    | Outside_game
  [@@deriving sexp, compare, equal, hash]

  let to_string = function
    | Library -> "library"
    | Hand -> "hand"
    | Battlefield -> "battlefield"
    | Graveyard -> "graveyard"
    | Stack -> "stack"
    | Exile -> "exile"
    | Command -> "command zone"
    | Outside_game -> "outside_game"
  ;;
end

module Basic_land_type = struct
  type t =
    | Plains
    | Island
    | Swamp
    | Mountain
    | Forest
  [@@deriving sexp, compare, equal, hash, enumerate]

  let color = function
    | Plains -> Card.Color.W
    | Island -> Card.Color.U
    | Swamp -> Card.Color.B
    | Mountain -> Card.Color.R
    | Forest -> Card.Color.G
  ;;

  let to_string = function
    | Plains -> "Plains"
    | Island -> "Island"
    | Swamp -> "Swamp"
    | Mountain -> "Mountain"
    | Forest -> "Forest"
  ;;
end

module Subtype = struct
  type t =
    | Basic of Basic_land_type.t
    | Treasure
    | Equipment
    | Aura
    | Vehicle
    | Artifact_creature_type of string
    | Creature_type of string
    | Food
    | Clue
  [@@deriving sexp, compare, equal, hash]
end

module Cr_keyword = struct
  type t =
    | Flying
    | First_strike
    | Double_strike
    | Deathtouch
    | Trample
    | Lifelink
    | Vigilance
    | Haste
    | Reach
    | Flash
    | Indestructible
    | Shroud
    | Attack_haste
    | Hexproof
    | Hexproof_from_instants
    | Menace
    | Defender
    | Cant_be_blocked
    | Ward of int
    | Prowess
    | Extort
    | Storm
    | Affinity_for_artifacts
    | Improvise
    | Delve
    | Convoke
    | Retrace
    | Soulbond
    | Changeling
    | Crew_power_plus_two
  [@@deriving sexp, compare, equal, hash]

  let of_protocol_keyword : Card.Keyword.t -> t = function
    | Flying -> Flying
    | First_strike -> First_strike
    | Deathtouch -> Deathtouch
    | Trample -> Trample
    | Lifelink -> Lifelink
    | Vigilance -> Vigilance
    | Haste -> Haste
    | Reach -> Reach
    | Flash -> Flash
    | Indestructible -> Indestructible
  ;;

  let to_protocol_keyword : t -> Card.Keyword.t option = function
    | Flying -> Some Flying
    | First_strike -> Some First_strike
    | Deathtouch -> Some Deathtouch
    | Trample -> Some Trample
    | Lifelink -> Some Lifelink
    | Vigilance -> Some Vigilance
    | Haste -> Some Haste
    | Reach -> Some Reach
    | Flash -> Some Flash
    | Indestructible -> Some Indestructible
    | Double_strike
    | Attack_haste
    | Shroud
    | Hexproof
    | Hexproof_from_instants
    | Menace
    | Defender
    | Cant_be_blocked
    | Ward _
    | Prowess
    | Extort
    | Storm
    | Affinity_for_artifacts
    | Improvise
    | Delve
    | Convoke
    | Retrace
    | Soulbond
    | Changeling
    | Crew_power_plus_two -> None
  ;;
end

module Counter_kind = struct
  module T = struct
    type t =
      | Plus_one
      | Minus_one
      | Charge
      | Quest
      | Blood
      | Descent
      | Stun
      | Vow
      | Loyalty
      | Generic of string
    [@@deriving sexp, compare, equal, hash]
  end

  include T
  include Comparable.Make (T)
end

module Mana_symbol = struct
  type t =
    | Color of Card.Color.t
    | Colorless
  [@@deriving sexp, compare, equal, hash]
end

module Cr_mana_cost = struct
  type t =
    { generic : int
    ; colored : Card.Color.t list
    ; colorless : int
    ; phyrexian : Card.Color.t list
    ; hybrid : (Card.Color.t * Card.Color.t) list
    ; x_count : int
    }
  [@@deriving sexp, compare, equal, hash]

  let zero =
    { generic = 0
    ; colored = []
    ; colorless = 0
    ; phyrexian = []
    ; hybrid = []
    ; x_count = 0
    }
  ;;

  let of_protocol (mc : Card.Mana_cost.t) =
    { generic = mc.generic
    ; colored = mc.colored
    ; colorless = 0
    ; phyrexian = []
    ; hybrid = []
    ; x_count = 0
    }
  ;;

  let of_core (c : Quadrille_core.Mana.Cost.t) : t =
    let repeat col n = List.init (Int.max 0 n) ~f:(fun _ -> col) in
    let extra_generic = ref (Int.max 0 c.generic + Int.max 0 c.snow) in
    let extra_colored = Queue.create () in
    let hybrid = Queue.create () in
    let phyrexian = Queue.create () in
    List.iter c.special_pips ~f:(function
      | Hybrid (a, b) -> Queue.enqueue hybrid (Card.Color.of_core a, Card.Color.of_core b)
      | Two_brid _ -> extra_generic := !extra_generic + 2
      | Colorless_hybrid a -> Queue.enqueue extra_colored (Card.Color.of_core a)
      | Phyrexian a -> Queue.enqueue phyrexian (Card.Color.of_core a)
      | Hybrid_phyrexian (a, _) -> Queue.enqueue phyrexian (Card.Color.of_core a));
    let colored =
      repeat Card.Color.W c.white
      @ repeat Card.Color.U c.blue
      @ repeat Card.Color.B c.black
      @ repeat Card.Color.R c.red
      @ repeat Card.Color.G c.green
      @ Queue.to_list extra_colored
    in
    { generic = !extra_generic
    ; colored
    ; colorless = Int.max 0 c.colorless
    ; phyrexian = Queue.to_list phyrexian
    ; hybrid = Queue.to_list hybrid
    ; x_count = Int.max 0 c.x_count
    }
  ;;

  let to_core (t : t) : Quadrille_core.Mana.Cost.t =
    let base =
      Quadrille_core.Mana.Cost.of_generic_and_colors
        ~generic:t.generic
        ~colored:(List.map t.colored ~f:Card.Color.to_core)
    in
    let special_pips =
      List.map t.hybrid ~f:(fun (a, b) ->
        Quadrille_core.Mana.Special_pip.Hybrid (Card.Color.to_core a, Card.Color.to_core b))
      @ List.map t.phyrexian ~f:(fun c ->
        Quadrille_core.Mana.Special_pip.Phyrexian (Card.Color.to_core c))
    in
    Quadrille_core.Mana.Cost.make
      ~generic:base.generic
      ~white:base.white
      ~blue:base.blue
      ~black:base.black
      ~red:base.red
      ~green:base.green
      ~colorless:t.colorless
      ~x_count:t.x_count
      ~special_pips
      ()
  ;;

  let make
    ?(generic = 0)
    ?(colorless = 0)
    ?(phyrexian = [])
    ?(hybrid = [])
    ?(x_count = 0)
    colored
    =
    { generic; colored; colorless; phyrexian; hybrid; x_count }
  ;;

  let mana_value ?(x = 0) t =
    t.generic
    + List.length t.colored
    + t.colorless
    + List.length t.phyrexian
    + List.length t.hybrid
    + (t.x_count * Int.max 0 x)
  ;;

  let has_color t color =
    let matches = Card.Color.equal color in
    List.exists t.colored ~f:matches
    || List.exists t.phyrexian ~f:matches
    || List.exists t.hybrid ~f:(fun (a, b) -> matches a || matches b)
  ;;

  let add a b =
    { generic = a.generic + b.generic
    ; colorless = a.colorless + b.colorless
    ; colored = a.colored @ b.colored
    ; phyrexian = a.phyrexian @ b.phyrexian
    ; hybrid = a.hybrid @ b.hybrid
    ; x_count = a.x_count + b.x_count
    }
  ;;

  let add_generic t n = { t with generic = Int.max 0 (t.generic + n) }
  let reduce_generic t n = { t with generic = Int.max 0 (t.generic - Int.max 0 n) }

  (* CR 601.2b, 601.2f. X is chosen before total cost reductions apply. *)
  let payable t ~x ~reduction =
    reduce_generic { t with generic = t.generic + (t.x_count * Int.max 0 x); x_count = 0 } reduction
  ;;

  let to_string t =
    let xs = List.init t.x_count ~f:(fun _ -> "{X}") |> String.concat in
    let gen = if t.generic > 0 then sprintf "{%d}" t.generic else "" in
    let colless = List.init t.colorless ~f:(fun _ -> "{C}") |> String.concat in
    let cols =
      List.map t.colored ~f:(fun c -> sprintf "{%s}" (Card.Color.to_symbol c))
      |> String.concat
    in
    let phy =
      List.map t.phyrexian ~f:(fun c -> sprintf "{%s/P}" (Card.Color.to_symbol c))
      |> String.concat
    in
    let hyb =
      List.map t.hybrid ~f:(fun (a, b) ->
        sprintf "{%s/%s}" (Card.Color.to_symbol a) (Card.Color.to_symbol b))
      |> String.concat
    in
    let s = xs ^ gen ^ colless ^ cols ^ phy ^ hyb in
    if String.is_empty s then "{0}" else s
  ;;
end

module Mana_pool = struct
  type t =
    { mutable w : int
    ; mutable u : int
    ; mutable b : int
    ; mutable r : int
    ; mutable g : int
    ; mutable c : int
    ; mutable persistent_r : int
    }
  [@@deriving sexp, compare, equal]

  let empty () = { w = 0; u = 0; b = 0; r = 0; g = 0; c = 0; persistent_r = 0 }

  let copy t =
    { w = t.w
    ; u = t.u
    ; b = t.b
    ; r = t.r
    ; g = t.g
    ; c = t.c
    ; persistent_r = t.persistent_r
    }
  ;;

  let total t = t.w + t.u + t.b + t.r + t.g + t.c + t.persistent_r

  let add t sym n =
    if n > 0
    then (
      match sym with
      | Mana_symbol.Color W -> t.w <- t.w + n
      | Color U -> t.u <- t.u + n
      | Color B -> t.b <- t.b + n
      | Color R -> t.r <- t.r + n
      | Color G -> t.g <- t.g + n
      | Colorless -> t.c <- t.c + n)
  ;;

  let add_persistent_red t n = if n > 0 then t.persistent_r <- t.persistent_r + n

  let get t = function
    | Mana_symbol.Color W -> t.w
    | Color U -> t.u
    | Color B -> t.b
    | Color R -> t.r + t.persistent_r
    | Color G -> t.g
    | Colorless -> t.c
  ;;

  let spend t sym n =
    if n <= 0
    then true
    else (
      match sym with
      | Mana_symbol.Color W ->
        if t.w >= n then (t.w <- t.w - n; true) else false
      | Color U ->
        if t.u >= n then (t.u <- t.u - n; true) else false
      | Color B ->
        if t.b >= n then (t.b <- t.b - n; true) else false
      | Color R ->
        if t.r + t.persistent_r >= n
        then (
          let from_temp = Int.min t.r n in
          t.r <- t.r - from_temp;
          t.persistent_r <- t.persistent_r - (n - from_temp);
          true)
        else false
      | Color G ->
        if t.g >= n then (t.g <- t.g - n; true) else false
      | Colorless ->
        if t.c >= n then (t.c <- t.c - n; true) else false)
  ;;

  let empty_between_steps t =
    t.w <- 0;
    t.u <- 0;
    t.b <- 0;
    t.r <- 0;
    t.g <- 0;
    t.c <- 0
  ;;

  let empty_end_of_turn t =
    empty_between_steps t;
    t.persistent_r <- 0
  ;;
end

module Timestamp = struct
  type t = int [@@deriving sexp, compare, equal, hash]
end

module Effect_id = struct
  type t = int [@@deriving sexp, compare, equal, hash]
end

module Target_spec = struct
  (** The closed subsets are the legal operands for each targeting instruction.
      [No_target] is only a result of projecting a body with no chosen target. *)
  type player = [ `Any_player | `Opponent_player ]
  [@@deriving sexp, compare, equal, hash]

  type creature =
    [ `Target_creature
    | `Target_opponent_creature
    | `Target_own_creature
    | `Target_nonartifact_creature
    | `Target_nonblack_creature
    | `Target_creature_with_defender
    | `Target_tapped_creature
    | `Target_creature_mv_le_gy
    ]
  [@@deriving sexp, compare, equal, hash]

  type damageable_permanent =
    [ creature | `Target_planeswalker | `Target_creature_or_planeswalker ]
  [@@deriving sexp, compare, equal, hash]

  type damageable =
    [ player | damageable_permanent | `Any_target | `Any_target_dealt_damage_this_turn ]
  [@@deriving sexp, compare, equal, hash]

  type permanent =
    [ damageable_permanent
    | `Target_artifact
    | `Target_enchantment
    | `Target_land
    | `Target_artifact_or_creature
    | `Target_artifact_creature_enchantment_or_planeswalker
    | `Target_artifact_or_enchantment
    | `Target_opponent_artifact_or_enchantment
    | `Target_creature_or_enchantment
    | `Target_permanent
    | `Target_nonland_permanent
    | `Target_opponent_nonland_permanent
    | `Target_own_permanent
    | `Target_own_nonland_permanent
    | `Target_other_own_permanent
    | `Target_own_artifact_creature_or_land
    | `Target_monocolored_permanent
    | `Target_permanent_mv_ge_4
    | `Target_permanent_owned_not_controlled
    | `Target_creature_land_or_planeswalker
    ]
  [@@deriving sexp, compare, equal, hash]

  type spell =
    [ `Target_spell
    | `Target_noncreature_spell
    | `Target_enchantment_instant_or_sorcery_spell
    | `Target_spell_mv_le_gy
    ]
  [@@deriving sexp, compare, equal, hash]

  type bounce = [ permanent | spell | `Target_spell_or_opponent_nonland ]
  [@@deriving sexp, compare, equal, hash]

  type own_gy_permanent =
    [ `Target_own_gy_creature | `Target_own_gy_artifact | `Target_own_gy_enchantment ]
  [@@deriving sexp, compare, equal, hash]

  type gy_permanent = [ own_gy_permanent | `Target_gy_creature ]
  [@@deriving sexp, compare, equal, hash]

  type own_gy_card =
    [ own_gy_permanent | `Target_own_gy_card | `Target_own_gy_instant_or_sorcery ]
  [@@deriving sexp, compare, equal, hash]

  type gy_card = [ own_gy_card | `Target_gy_card | `Target_gy_creature ]
  [@@deriving sexp, compare, equal, hash]

  type chosen =
    [ player
    | bounce
    | gy_card
    | `Any_target
    | `Any_target_dealt_damage_this_turn
    | `Target_single_target_spell_or_ability
    ]
  [@@deriving sexp, compare, equal, hash]

  type t = [ chosen | `No_target ]
  [@@deriving sexp, compare, equal, hash]
end

module Duration = struct
  type t =
    | While_source_on_battlefield
    | Until_end_of_turn
    | Until_controllers_next_turn
    | Permanent_indefinite
  [@@deriving sexp, compare, equal, hash]
end

module Evaluated_characteristics = struct
  type t =
    { name : string
    ; controller : Seat.t
    ; owner : Seat.t
    ; types : Card.Card_type.t list
    ; subtypes : Subtype.t list
    ; is_planeswalker : bool [@default false] [@sexp_drop_default.equal]
    ; all_creature_types : bool [@default false] [@sexp_drop_default.equal]
    ; colors : Card.Color.t list
    ; keywords : Cr_keyword.t list
    ; base_power : int option
    ; base_toughness : int option
    ; power : int option
    ; toughness : int option
    ; abilities_removed : bool
    ; basic_land_mana_removed : bool [@default false] [@sexp_drop_default.equal]
    ; is_basic : bool [@default false] [@sexp_drop_default.equal]
    ; is_legendary : bool
    ; mana_value : int
    ; cant_attack_seats : Seat.t list
    ; cant_block : bool
    ; extra_mana_ability_colorless : bool
    ; sokratic_dialogue : bool [@default false] [@sexp_drop_default.equal]
    ; can_switch_pt : bool [@default false] [@sexp_drop_default.equal]
    }
  [@@deriving sexp, compare, equal]

  let is_creature t = List.mem t.types Creature ~equal:Card.Card_type.equal
  let is_land t = List.mem t.types Land ~equal:Card.Card_type.equal
  let is_artifact t = List.mem t.types Artifact ~equal:Card.Card_type.equal
  let is_enchantment t = List.mem t.types Enchantment ~equal:Card.Card_type.equal
  let is_historic t = is_artifact t || t.is_legendary
  let is_creature_or_planeswalker t = is_creature t || t.is_planeswalker

  let has_keyword t kw = List.mem t.keywords kw ~equal:Cr_keyword.equal

  let has_creature_type t kind =
    t.all_creature_types
    || List.exists t.subtypes ~f:(function
      | Creature_type s | Artifact_creature_type s -> String.Caseless.equal s kind
      | _ -> false)
  ;;

  let has_basic_land_type t blt =
    List.mem t.subtypes (Subtype.Basic blt) ~equal:Subtype.equal
  ;;

  let effective_power t = Option.value t.power ~default:0
  let effective_toughness t = Option.value t.toughness ~default:0

  let to_protocol_oracle ~(base : Card.Oracle_card.t) (t : t) : Card.Oracle_card.t =
    let keywords = List.filter_map t.keywords ~f:Cr_keyword.to_protocol_keyword in
    { base with
      name = t.name
    ; types = t.types
    ; is_legendary = t.is_legendary
    ; power = t.power
    ; toughness = t.toughness
    ; keywords
    }
  ;;
end

module Cr_object = struct
  type stack_exit =
    | Normal
    | Exile_instead_of_graveyard
    | Exile_on_exit
  [@@deriving sexp]

  type exile_duration =
    | This_turn
    | Through_next_turn
    | Indefinite
  [@@deriving sexp]

  type t =
    { id : Ids.Card_instance_id.t
    ; oracle : Card.Oracle_card.t
    ; owner : Seat.t
    ; mutable controller : Seat.t
    ; mutable control_origin : Seat.t option [@sexp.option]
    ; mutable zone : Zone.t
    ; mutable timestamp : Timestamp.t
    ; mutable refreshed_timestamp : Timestamp.t option [@sexp.option]
    ; is_commander : bool
    ; is_token : bool
    ; intrinsic_keywords : Cr_keyword.t list [@default []] [@sexp_drop_default.equal]
    ; mutable visibility : Card.Visibility.t
    ; mutable tapped : bool
    ; mutable summoning_sick : bool
    ; mutable phased_out : bool
    ; mutable face_down : bool
    ; mutable counters : int Counter_kind.Map.t
    ; mutable damage_marked : int
    ; mutable deathtouch_damage_marked : bool
    ; mutable last_noncombat_damage_source :
        (Seat.t * string * Ids.Stack_item_id.t option) option
    ; mutable attached_to : Ids.Card_instance_id.t option
    ; mutable last_lore : int
    ; mutable paired_with : Ids.Card_instance_id.t option
    ; mutable exiled_by : Ids.Card_instance_id.t option
    ; mutable exiled_playable_by : (Seat.t * exile_duration) option
    ; mutable entered_this_turn : bool
    ; mutable cast_from_hand : bool
    ; mutable mana_spent_colors : Card.Color.t list
    ; mutable mana_spent_total : int
    ; mutable chosen_label : string option
    ; mutable subtypes : Subtype.t list
    ; mutable copy_of : Card.Oracle_card.t option
    ; mutable triggered_this_turn : int
    ; mutable activated_this_turn : int
    ; mutable used_abilities : string list
    ; mutable dealt_damage_this_turn : bool
    ; mutable suspected : bool
    ; mutable goaded_by : Seat.Set.t
    ; mutable stack_exit : stack_exit
    ; mutable cant_be_blocked_this_turn : bool
    ; mutable cant_block_this_turn : bool
    }
  [@@deriving sexp]

  let layer_timestamp t = Option.value t.refreshed_timestamp ~default:t.timestamp
  let current_face t = Option.value t.copy_of ~default:t.oracle
  let base_controller t = Option.value t.control_origin ~default:t.controller
  let counter_count t kind = Map.find t.counters kind |> Option.value ~default:0

  let add_counters t kind n =
    if n > 0
    then (
      let cur = counter_count t kind in
      t.counters <- Map.set t.counters ~key:kind ~data:(cur + n))
  ;;

  let remove_counters t kind n =
    if n <= 0
    then 0
    else (
      let cur = counter_count t kind in
      let removed = Int.min cur n in
      let next = cur - removed in
      t.counters
      <- (if next <= 0
          then Map.remove t.counters kind
          else Map.set t.counters ~key:kind ~data:next);
      removed)
  ;;

  let reset_for_zone_change t ~new_zone ~new_timestamp =
    t.control_origin <- None;
    t.zone <- new_zone;
    t.timestamp <- new_timestamp;
    t.refreshed_timestamp <- None;
    t.tapped <- false;
    t.summoning_sick <- false;
    t.phased_out <- false;
    t.face_down <- false;
    t.counters <- Counter_kind.Map.empty;
    t.damage_marked <- 0;
    t.deathtouch_damage_marked <- false;
    t.last_noncombat_damage_source <- None;
    t.attached_to <- None;
    t.last_lore <- 0;
    t.paired_with <- None;
    t.exiled_by <- None;
    t.exiled_playable_by <- None;
    t.copy_of <- None;
    t.chosen_label <- None;
    t.stack_exit <- Normal;
    t.entered_this_turn <- false;
    t.triggered_this_turn <- 0;
    t.activated_this_turn <- 0;
    t.used_abilities <- [];
    t.dealt_damage_this_turn <- false;
    t.suspected <- false;
    t.goaded_by <- Seat.Set.empty;
    t.cant_be_blocked_this_turn <- false;
    t.cant_block_this_turn <- false;
    (match new_zone with
     | Battlefield | Graveyard | Exile | Stack | Command -> t.visibility <- Public
     | Hand -> t.visibility <- Only [ t.owner ]
     | Library | Outside_game -> t.visibility <- Hidden_from_all);
    if not (Zone.equal new_zone Battlefield) then t.controller <- t.owner
  ;;
end
