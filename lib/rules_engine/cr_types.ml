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
    | Attraction_deck
    | Junkyard
    | Wishboard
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
    | Attraction_deck -> "Attraction deck"
    | Junkyard -> "junkyard"
    | Wishboard -> "wishboard"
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
    | Planeswalker_type of string
    | Creature_type of string
    | Food
    | Clue
    | Adventure
    | Town
    | Planet
    | Cave
    | Lander
    | Book
    | Lesson
    | Blood
    | Saga
    | Attraction
    | Class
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
    | Ward_life of int
    | Prowess
    | Extort
    | Storm
    | Gravestorm
    | Cascade
    | Casualty of int
    | Affinity_for_artifacts
    | Improvise
    | Delve
    | Convoke
    | Retrace
    | Soulbond
    | Changeling
    | Devoid
    | Horsemanship
    | Protection_from_creature_type of string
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
    | Double_strike -> Double_strike
    | Menace -> Menace
    | Horsemanship -> Horsemanship
    | Cant_be_blocked -> Cant_be_blocked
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
    | Double_strike -> Some Double_strike
    | Menace -> Some Menace
    | Horsemanship -> Some Horsemanship
    | Cant_be_blocked -> Some Cant_be_blocked
    | Attack_haste
    | Shroud
    | Hexproof
    | Hexproof_from_instants
    | Defender
    | Ward _ | Ward_life _
    | Prowess
    | Extort
    | Storm
    | Gravestorm
    | Cascade
    | Casualty _
    | Affinity_for_artifacts
    | Improvise
    | Delve
    | Convoke
    | Retrace
    | Soulbond
    | Changeling
    | Devoid
    | Protection_from_creature_type _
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
    ; colorless_hybrid : Card.Color.t list [@default []] [@sexp_drop_default.equal]
    ; x_count : int
    }
  [@@deriving sexp, compare, equal, hash]

  let zero =
    { generic = 0
    ; colored = []
    ; colorless = 0
    ; phyrexian = []
    ; hybrid = []
    ; colorless_hybrid = []
    ; x_count = 0
    }
  ;;

  let of_protocol (mc : Card.Mana_cost.t) =
    { generic = mc.generic
    ; colored = mc.colored
    ; colorless = 0
    ; phyrexian = []
    ; hybrid = []
    ; colorless_hybrid = []
    ; x_count = 0
    }
  ;;

  let of_core (c : Quadrille_core.Mana.Cost.t) : t =
    let repeat col n = List.init (Int.max 0 n) ~f:(fun _ -> col) in
    let extra_generic = ref (Int.max 0 c.generic + Int.max 0 c.snow) in
    let colorless_hybrid = Queue.create () in
    let hybrid = Queue.create () in
    let phyrexian = Queue.create () in
    List.iter c.special_pips ~f:(function
      | Hybrid (a, b) -> Queue.enqueue hybrid (Card.Color.of_core a, Card.Color.of_core b)
      | Two_brid _ -> extra_generic := !extra_generic + 2
      | Colorless_hybrid a -> Queue.enqueue colorless_hybrid (Card.Color.of_core a)
      | Phyrexian a -> Queue.enqueue phyrexian (Card.Color.of_core a)
      | Hybrid_phyrexian (a, _) -> Queue.enqueue phyrexian (Card.Color.of_core a));
    let colored =
      repeat Card.Color.W c.white
      @ repeat Card.Color.U c.blue
      @ repeat Card.Color.B c.black
      @ repeat Card.Color.R c.red
      @ repeat Card.Color.G c.green
    in
    { generic = !extra_generic
    ; colored
    ; colorless = Int.max 0 c.colorless
    ; phyrexian = Queue.to_list phyrexian
    ; hybrid = Queue.to_list hybrid
    ; colorless_hybrid = Queue.to_list colorless_hybrid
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
      @ List.map t.colorless_hybrid ~f:(fun c ->
        Quadrille_core.Mana.Special_pip.Colorless_hybrid (Card.Color.to_core c))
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
    ?(colorless_hybrid = [])
    ?(x_count = 0)
    colored
    =
    { generic; colored; colorless; phyrexian; hybrid; colorless_hybrid; x_count }
  ;;

  let mana_value ?(x = 0) t =
    t.generic
    + List.length t.colored
    + t.colorless
    + List.length t.phyrexian
    + List.length t.hybrid
    + List.length t.colorless_hybrid
    + (t.x_count * Int.max 0 x)
  ;;

  let has_color t color =
    let matches = Card.Color.equal color in
    List.exists t.colored ~f:matches
    || List.exists t.phyrexian ~f:matches
    || List.exists t.colorless_hybrid ~f:matches
    || List.exists t.hybrid ~f:(fun (a, b) -> matches a || matches b)
  ;;

  let add a b =
    { generic = a.generic + b.generic
    ; colorless = a.colorless + b.colorless
    ; colored = a.colored @ b.colored
    ; phyrexian = a.phyrexian @ b.phyrexian
    ; hybrid = a.hybrid @ b.hybrid
    ; colorless_hybrid = a.colorless_hybrid @ b.colorless_hybrid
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
    let colorless_hybrid =
      List.map t.colorless_hybrid ~f:(fun c -> sprintf "{C/%s}" (Card.Color.to_symbol c))
      |> String.concat
    in
    let s = xs ^ gen ^ colless ^ cols ^ phy ^ hyb ^ colorless_hybrid in
    if String.is_empty s then "{0}" else s
  ;;
end

module Mana_pool = struct
  type retention =
    | Until_step_end
    | Until_turn_end
  [@@deriving sexp, compare, equal]

  type t =
    { mutable w : int
    ; mutable u : int
    ; mutable b : int
    ; mutable r : int
    ; mutable g : int
    ; mutable c : int
    ; mutable retained : (Mana_symbol.t * int) list
    }
  [@@deriving sexp, compare, equal, fields ~iterators:map_poly]

  let restore t ~from =
    ignore
      (Fields.map_poly
         { f = (fun field ->
             Option.iter (Field.setter field) ~f:(fun set -> set t (Field.get field from)))
         }
       : unit list)
  ;;

  let empty () = { w = 0; u = 0; b = 0; r = 0; g = 0; c = 0; retained = [] }
  let copy t = { t with retained = t.retained }
  let total t = t.w + t.u + t.b + t.r + t.g + t.c + List.sum (module Int) t.retained ~f:snd

  let temporary t = function
    | Mana_symbol.Color W -> t.w
    | Color U -> t.u
    | Color B -> t.b
    | Color R -> t.r
    | Color G -> t.g
    | Colorless -> t.c
  ;;

  let set_temporary t sym n =
    match sym with
    | Mana_symbol.Color W -> t.w <- n
    | Color U -> t.u <- n
    | Color B -> t.b <- n
    | Color R -> t.r <- n
    | Color G -> t.g <- n
    | Colorless -> t.c <- n
  ;;

  let retained t sym = List.Assoc.find t.retained sym ~equal:Mana_symbol.equal |> Option.value ~default:0

  let set_retained t sym n =
    let rest = List.Assoc.remove t.retained sym ~equal:Mana_symbol.equal in
    t.retained
    <- (if n = 0
        then rest
        else List.sort ((sym, n) :: rest) ~compare:(fun (a, _) (b, _) -> Mana_symbol.compare a b))
  ;;

  let add ?(retention = Until_step_end) t sym n =
    if n > 0
    then (
      match retention with
      | Until_step_end -> set_temporary t sym (temporary t sym + n)
      | Until_turn_end -> set_retained t sym (retained t sym + n))
  ;;

  let get t sym = temporary t sym + retained t sym

  (* Spend mana with the earliest expiry first. An unsuccessful payment is atomic. *)
  let spend t sym n =
    if n <= 0
    then true
    else if get t sym < n
    then false
    else (
      let current = temporary t sym in
      set_temporary t sym (Int.max 0 (current - n));
      if current < n then set_retained t sym (retained t sym - (n - current));
      true)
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
    t.retained <- []
  ;;
end

module Timestamp = struct
  type t = int [@@deriving sexp, compare, equal, hash]
end

module Effect_id = struct
  type t = int [@@deriving sexp, compare, equal, hash]
end

module Player_rel = struct
  type t =
    | Any
    | You
    | Opponent
    | Owner
    | Affected_player
    | Seat of Seat.t
    | Active_player
    | Dealt_damage_this_turn
  [@@deriving sexp, compare, equal]
end

module Cmp = struct
  type t = Eq | Ne | Lt | Le | Gt | Ge [@@deriving sexp, compare, equal]
end

module Object_filter = struct
  type t =
    | Any
    | Self
    | Attached_to_source
    | Paired_with_source
    | Named of string
    | In_zone of Zone.t
    | Has_type of Card.Card_type.t
    | Has_subtype of Subtype.t
    | Has_basic_land_type of Basic_land_type.t
    | Has_color of Card.Color.t
    | Colorless
    | Monocolored
    | Legendary
    | Basic
    | Token
    | Historic
    | Planeswalker
    | Permanent
    | Controlled_by of Player_rel.t
    | Owned_by of Player_rel.t
    | Tapped
    | Attacking
    | Attacked_this_turn
    | Prepared
    | Damaged_by_source_this_turn
    | Phased_by_source
    | Dealt_damage_this_turn
    | Suspected
    | Has_counter of Counter_kind.t
    | Has_keyword of Cr_keyword.t
    | Power of Cmp.t * quantity
    | Toughness of Cmp.t * quantity
    | Mana_value of Cmp.t * quantity
    | And of t list
    | Or of t list
    | Not of t
    (** Runtime object identities, never accepted from a card definition. CR 611.2c fixes group membership
        and CR 400.7 distinguishes a return. *)
    | Specific of Ids.Card_instance_id.t
    | Resolved_group of Timestamp.t Ids.Card_instance_id.Map.t

  and quantity =
    | Const of int
    | X
    | Trigger_amount
    | Count_objects of t
    | Count_colors of t
    | Count_basic_land_types of t
    | Count_distinct_names of t
    | Count_graveyard of t
    | Commander_casts
    | Creatures_died_this_turn
    | Smallest_hand_size
    | Controller_life
    | Controller_hand_size
    | Source_level
    | Visits_this_turn
    | Controller_library_size
    | Controller_graveyard_size
    | Source_counters of Counter_kind.t
    | Opponent_noncombat_damage_this_turn
    | Half_rounded_up of quantity
    | Scale of int * quantity
    | Add of quantity * quantity
    | Max of quantity * quantity
    | Sum_power of t
    | Greatest_power of t
    | Least_toughness of t
    | Total_mana_value of t
    | Devotion of Card.Color.t
    | Source_counter_total
    | Spells_cast_this_turn
    | Instants_sorceries_cast_this_turn
    | Life_gained_this_turn
    | Life_lost_this_turn of Player_rel.t
    | Cards_drawn_this_turn of Player_rel.t
    | Experience_counters
    | Rad_counters
    | Recipient_hand_size
    | Recipient_life_lost_this_turn
    | Half_recipient_life_rounded_up
    | Target_hand_size of [ `Player of Player_rel.t ]
    | Previous_max_count
    | Previous_count
    | Previous_matching of t
    | Previous_power
    | Previous_mana_value
    | Attacking_creature_count
  [@@deriving sexp, compare, equal]
end

module Quantity = struct
  type t = Object_filter.quantity =
    | Const of int
    | X
    | Trigger_amount
    | Count_objects of Object_filter.t
    | Count_colors of Object_filter.t
    | Count_basic_land_types of Object_filter.t
    | Count_distinct_names of Object_filter.t
    | Count_graveyard of Object_filter.t
    | Commander_casts
    | Creatures_died_this_turn
    | Smallest_hand_size
    | Controller_life
    | Controller_hand_size
    | Source_level
    | Visits_this_turn
    | Controller_library_size
    | Controller_graveyard_size
    | Source_counters of Counter_kind.t
    | Opponent_noncombat_damage_this_turn
    | Half_rounded_up of t
    | Scale of int * t
    | Add of t * t
    | Max of t * t
    | Sum_power of Object_filter.t
    | Greatest_power of Object_filter.t
    | Least_toughness of Object_filter.t
    | Total_mana_value of Object_filter.t
    | Devotion of Card.Color.t
    | Source_counter_total
    | Spells_cast_this_turn
    | Instants_sorceries_cast_this_turn
    | Life_gained_this_turn
    | Life_lost_this_turn of Player_rel.t
    | Cards_drawn_this_turn of Player_rel.t
    | Experience_counters
    | Rad_counters
    | Recipient_hand_size
    | Recipient_life_lost_this_turn
    | Half_recipient_life_rounded_up
    | Target_hand_size of [ `Player of Player_rel.t ]
    | Previous_max_count
    | Previous_count
    | Previous_matching of Object_filter.t
    | Previous_power
    | Previous_mana_value
    | Attacking_creature_count
  [@@deriving sexp, compare, equal]
end

module Target_spec = struct
  (** A domain supplies a mandatory predicate in addition to the caller's filter. Even [`Creature Any]
      cannot select a noncreature. The closed rows are also the S-expression decoders for each effect
      operand. *)
  type player = [ `Player of Player_rel.t ] [@@deriving sexp, compare, equal]

  type creature = [ `Creature of Object_filter.t ] [@@deriving sexp, compare, equal]

  type damageable_permanent =
    [ creature
    | `Damageable_permanent of Object_filter.t
    ]
  [@@deriving sexp, compare, equal]

  type damageable =
    [ player
    | damageable_permanent
    | `Damageable of Player_rel.t * Object_filter.t
    ]
  [@@deriving sexp, compare, equal]

  type permanent =
    [ damageable_permanent
    | `Permanent of Object_filter.t
    ]
  [@@deriving sexp, compare, equal]

  type spell = [ `Spell of Object_filter.t ] [@@deriving sexp, compare, equal]

  type bounce =
    [ permanent
    | spell
    | `Spell_or_permanent of Object_filter.t * Object_filter.t
    ]
  [@@deriving sexp, compare, equal]

  type own_gy_permanent = [ `Own_gy_permanent of Object_filter.t ] [@@deriving sexp, compare, equal]

  type gy_permanent =
    [ own_gy_permanent
    | `Gy_permanent of Object_filter.t
    ]
  [@@deriving sexp, compare, equal]

  type own_gy_card =
    [ own_gy_permanent
    | `Own_gy_card of Object_filter.t
    ]
  [@@deriving sexp, compare, equal]

  type gy_card =
    [ own_gy_card
    | `Gy_card of Object_filter.t
    | `Gy_permanent of Object_filter.t
    ]
  [@@deriving sexp, compare, equal]

  type chosen =
    [ player
    | bounce
    | gy_card
    | `Damageable of Player_rel.t * Object_filter.t
    | `Single_target_stack_item
    | `Stack_item
    ]
  [@@deriving sexp, compare, equal]

  type t =
    [ chosen
    | `No_target
    ]
  [@@deriving sexp, compare, equal]

  let uses_x (spec : t) =
    let rec filter (f : Object_filter.t) =
      match f with
      | And fs | Or fs -> List.exists fs ~f:filter
      | Not f -> filter f
      | Mana_value (_, q) | Power (_, q) | Toughness (_, q) -> quantity q
      | Any
      | Self
      | Attached_to_source
      | Paired_with_source
      | Named _ | In_zone _
      | Has_type _
      | Has_subtype _
      | Has_basic_land_type _
      | Has_color _
      | Colorless
      | Monocolored
      | Legendary
      | Basic
      | Token
      | Historic
      | Planeswalker
      | Permanent
      | Tapped
      | Attacking
      | Attacked_this_turn
      | Phased_by_source
      | Has_counter _
      | Prepared
      | Damaged_by_source_this_turn
      | Dealt_damage_this_turn
      | Suspected
      | Has_keyword _
      | Specific _
      | Resolved_group _
      | Controlled_by _
      | Owned_by _ -> false
    and quantity (q : Quantity.t) =
      match q with
      | X -> true
      | Count_objects f | Count_colors f | Count_basic_land_types f | Count_distinct_names f | Count_graveyard f | Previous_matching f | Sum_power f | Least_toughness f | Greatest_power f | Total_mana_value f ->
        filter f
      | Half_rounded_up q | Scale (_, q) -> quantity q
      | Add (a, b) | Max (a, b) -> quantity a || quantity b
      | Const _
      | Trigger_amount
      | Controller_life
      | Controller_hand_size
      | Source_level
      | Visits_this_turn
      | Controller_library_size
    | Commander_casts | Creatures_died_this_turn | Smallest_hand_size
      | Controller_graveyard_size
      | Source_counters _
      | Opponent_noncombat_damage_this_turn
      | Attacking_creature_count
      | Devotion _
      | Source_counter_total
      | Spells_cast_this_turn
      | Instants_sorceries_cast_this_turn
      | Life_gained_this_turn
      | Life_lost_this_turn _
      | Cards_drawn_this_turn _
      | Experience_counters
      | Rad_counters
      | Recipient_hand_size
      | Recipient_life_lost_this_turn
      | Half_recipient_life_rounded_up
      | Target_hand_size _
      | Previous_max_count
      | Previous_count
      | Previous_power
      | Previous_mana_value -> false
    in
    match spec with
    | `No_target | `Player _ | `Single_target_stack_item | `Stack_item -> false
    | `Spell_or_permanent (spell, permanent) -> filter spell || filter permanent
    | `Creature f
    | `Permanent f
    | `Damageable_permanent f
    | `Damageable (_, f)
    | `Spell f
    | `Own_gy_card f
    | `Own_gy_permanent f
    | `Gy_card f
    | `Gy_permanent f -> filter f
  ;;
end

module Duration = struct
  type t =
    | While_source_on_battlefield
    | Until_end_of_turn
    | Until_end_of_turn_or_roll of int
    | Until_controllers_next_turn
    | Permanent_indefinite
  [@@deriving sexp, compare, equal, hash]
end

(* Layer 6 grants may be static or temporary. The parameters describe
   the granted rules, independently of which card produced them. *)
module Predefined_token = struct
  type t = Treasure | Clue | Food | Blood [@@deriving sexp, compare, equal]
end

module Granted_ability = struct
  type t =
    | Tap_for_mana of Mana_symbol.t
    | Tap_for_any_color
    | Tap_for_spells of
        { amount : int
        ; types : Card.Card_type.t list
        }
    | Must_be_blocked
    | Sacrifice_for_any_color
    | Clue_draw
    | Create_on_attack of Predefined_token.t
    | Equip_zero
    | Switch_power_toughness
    | Untap_and_modify_pt of
        { mana : Cr_mana_cost.t
        ; power : int
        ; toughness : int
        }
    | Draw_on_damage_to_player of
        { label : string
        ; count : int
        }
    | Prevent_combat_damage_and_draw of string
  [@@deriving sexp, compare, equal]
end

module Static_condition = struct
  type t =
    | Always
    | Your_turn
    | Untapped
    | Attached
    | Paired
    | Compare of Quantity.t * Cmp.t * Quantity.t
  [@@deriving sexp, compare, equal]
end

(* Card definitions contain expressions, never runtime layer effects (which
   already have identities, timestamps, controllers and concrete values). *)
module Restriction = struct
  type t = Activate | Untap_step | Be_blocked [@@deriving sexp, compare, equal]
end

module Static_mod = struct
  type t =
    | Add_legendary
    | Remove_legendary
    | Add_type of Card.Card_type.t
    | Add_subtype of Subtype.t
    | Set_types_and_subtypes of
        { types : Card.Card_type.t list
        ; subtypes : Subtype.t list
        }
    | Become_basic_land of Basic_land_type.t
    | Add_basic_land_type of Basic_land_type.t
    | Set_colors of Card.Color.t list
    | Add_color of Card.Color.t
    | Remove_all_abilities
    | Add_keyword of Cr_keyword.t
    | Grant_ability of Granted_ability.t
    | Restrict of Restriction.t
    | Cant_block
    | Set_cda_pt of Quantity.t * Quantity.t
    | Set_base_pt of Quantity.t * Quantity.t
    | Set_base_stat of [ `Power | `Toughness ] * Quantity.t
    | Modify_pt of Quantity.t * Quantity.t
    | Switch_pt
  [@@deriving sexp, compare, equal]
end

(* Static rules are copiable values on cards and non-copy tokens alike. *)
module Continuous_grant = struct
  type t =
    { cond : Static_condition.t
    ; filter : Object_filter.t
    ; mods : Static_mod.t list
    }
  [@@deriving sexp, compare, equal]
end

module Token_ability = struct
  type t =
    | Treasure_mana
    | Sacrifice_for_mana of Mana_symbol.t
    | Food_life
    | Clue_draw
    | Blood_filter
    | Dies_create of Predefined_token.t
    | Triggered of
        [ `Dies | `Attacks | `Cast of Object_filter.t ]
        * [ `Gain_life of int | `Damage_opponents of int ]
    | Search_land of { mana : Cr_mana_cost.t; filter : Object_filter.t; tapped : bool }
    | Continuous_grant of Continuous_grant.t
  [@@deriving sexp, compare, equal]
end

module Printed_characteristics = struct
  type t =
    { oracle : Card.Oracle_card.t
    ; subtypes : Subtype.t list option
    ; basic : bool
    ; token_text : (Cr_keyword.t list * Token_ability.t list) option
    ; reverse_of : string option
    }
  [@@deriving sexp, compare, equal]

  (* The protocol has no supertype or subtype field. Recover missing metadata once at import, before any
     copy, text or type changes. *)
  let of_oracle ?subtypes (oracle : Card.Oracle_card.t) =
    let metadata =
      if not (Card.Oracle_card.is_land oracle)
      then None
      else (
        match Quadrille_core.Card_metadata.basic_land_info oracle.name with
        | Some (_, types) -> Some (true, types)
        | None -> Printed_land_types.find oracle.name)
    in
    let basic, subtypes =
      match metadata with
      | None -> false, subtypes
      | Some (basic, names) ->
        let types =
          List.filter_map names ~f:(fun name ->
            List.find_map Basic_land_type.all ~f:(fun ty ->
              Option.some_if
                (String.Caseless.equal name (Basic_land_type.to_string ty))
                (Subtype.Basic ty)))
        in
        let subtypes =
          match subtypes with
          | Some (_ :: _) -> subtypes
          | None | Some [] -> Some types
        in
        basic, subtypes
    in
    { oracle; subtypes; basic; token_text = None; reverse_of = None }
  ;;

  let token ~subtypes ~keywords ~abilities oracle =
    { oracle
    ; basic = false
    ; subtypes = Some subtypes
    ; token_text = Some (keywords, abilities)
    ; reverse_of = None
    }
  ;;

  let legendary t = { t with oracle = { t.oracle with is_legendary = true } }
  let without_legendary t = { t with oracle = { t.oracle with is_legendary = false } }

  let with_power_toughness t power toughness =
    { t with oracle = { t.oracle with power = Some power; toughness = Some toughness } }
  ;;

  let name t = t.oracle.name

  module For_layers_and_view = struct
    let to_oracle t = t.oracle
    let is_basic t = t.basic
    let subtypes t = t.subtypes
    let token_text t = t.token_text
    let reverse_of t = t.reverse_of

    (* A reverse face carries its own text even when its name is also printed on an unrelated card. Copies
       retain this provenance. *)
    let reverse ~front ~subtypes oracle =
      { (of_oracle ~subtypes oracle) with reverse_of = Some (name front) }
    ;;
  end
end

module Evaluated_characteristics = struct
  type t =
    { name : string
    ; face : Printed_characteristics.t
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
    ; mana_cost : Cr_mana_cost.t
    ; granted_abilities : Granted_ability.t list
    ; cant_attack_seats : Seat.t list
    ; restrictions : Restriction.t list
    ; cant_block : bool
    }
  [@@deriving sexp, compare, equal]

  let is_creature t = List.mem t.types Creature ~equal:Card.Card_type.equal
  let is_land t = List.mem t.types Land ~equal:Card.Card_type.equal
  let is_artifact t = List.mem t.types Artifact ~equal:Card.Card_type.equal
  let is_enchantment t = List.mem t.types Enchantment ~equal:Card.Card_type.equal
  let is_historic t = is_artifact t || t.is_legendary || List.mem t.subtypes Saga ~equal:Subtype.equal
  let is_creature_or_planeswalker t = is_creature t || t.is_planeswalker

  let has_grant t grant = List.mem t.granted_abilities grant ~equal:Granted_ability.equal
  let has_keyword t kw = List.mem t.keywords kw ~equal:Cr_keyword.equal
  let restricted t action = List.mem t.restrictions action ~equal:Restriction.equal

  let can_be_blocked t =
    not (restricted t Be_blocked || has_keyword t Cant_be_blocked)
  ;;

  let has_creature_type t kind =
    t.all_creature_types
    || List.exists t.subtypes ~f:(function
      | Creature_type s | Artifact_creature_type s -> String.Caseless.equal s kind
      | _ -> false)
  ;;

  let protected_from t other =
    List.exists t.keywords ~f:(function
      | Protection_from_creature_type ty -> has_creature_type other ty
      | _ -> false)
  ;;

  let has_basic_land_type t blt =
    List.mem t.subtypes (Subtype.Basic blt) ~equal:Subtype.equal
  ;;

  let effective_power t = Option.value t.power ~default:0
  let effective_toughness t = Option.value t.toughness ~default:0

  let to_protocol_oracle (t : t) : Card.Oracle_card.t =
    let base = Printed_characteristics.For_layers_and_view.to_oracle t.face in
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
  [@@deriving sexp, compare, equal]

  type t =
    { id : Ids.Card_instance_id.t
    ; printed : Printed_characteristics.t
    ; owner : Seat.t
    ; mutable controller : Seat.t
    ; mutable control_origin : Seat.t option [@sexp.option]
    ; mutable zone : Zone.t
    ; mutable timestamp : Timestamp.t
    ; mutable refreshed_timestamp : Timestamp.t option [@sexp.option]
    ; is_commander : bool
    ; is_token : bool
    ; mutable visibility : Card.Visibility.t
    ; mutable tapped : bool
    ; mutable summoning_sick : bool
    ; mutable phased_out : bool
    ; mutable face_down : bool
    ; mutable public_id : Ids.Card_instance_id.t option [@sexp.option]
    ; mutable prepared : bool
    ; mutable prepared_from : Printed_characteristics.t option [@sexp.option]
    ; mutable counters : int Counter_kind.Map.t
    ; mutable damage_marked : int
    ; mutable deathtouch_damage_marked : bool
    ; mutable last_noncombat_damage_source :
        (Seat.t * string * Ids.Stack_item_id.t option) option
    ; mutable attached_to : Ids.Card_instance_id.t option
    ; mutable last_lore : int
    ; mutable paired_with : Ids.Card_instance_id.t option
    ; mutable exiled_by : Ids.Card_instance_id.t option
    ; mutable entered_this_turn : bool
    ; mutable cast_from_hand : bool
    ; mutable mana_spent_colors : Card.Color.t list
    ; mutable mana_spent_total : int
    ; mutable chosen_mode : int option
    ; mutable copy_of : Printed_characteristics.t option
    ; mutable triggered_this_turn : Int.Set.t
    ; mutable activated_this_turn : int
    ; mutable attacked_this_turn : bool
    ; mutable used_abilities : int list
    ; mutable dealt_damage_this_turn : bool
    ; mutable suspected : bool
    ; mutable goaded_by : Seat.Set.t
    ; mutable stack_exit : stack_exit
    }
  [@@deriving sexp, fields ~iterators:map_poly]

  let restore t ~from =
    ignore
      (Fields.map_poly
         { f = (fun field ->
             Option.iter (Field.setter field) ~f:(fun set -> set t (Field.get field from)))
         }
       : unit list)
  ;;

  let layer_timestamp t = Option.value t.refreshed_timestamp ~default:t.timestamp
  let current_face t = Option.value t.copy_of ~default:t.printed
  let name t = Printed_characteristics.name (current_face t)
  let physical_name t = Printed_characteristics.name t.printed

  let is_attraction_card t =
    (not t.is_token) && not (List.is_empty (Deck.attraction_lights (physical_name t)))
  ;;

  module For_view = struct
    let oracle t = Printed_characteristics.For_layers_and_view.to_oracle t.printed
    let face t = Printed_characteristics.For_layers_and_view.to_oracle (current_face t)
  end

  let base_controller t = Option.value t.control_origin ~default:t.controller

  let public_id_for_viewer ~viewer t =
    match t.public_id with
    | Some pid when not (Option.exists viewer ~f:(Seat.equal t.owner)) -> pid
    | _ -> t.id
  ;;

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
    t.public_id <- None;
    t.prepared <- false;
    t.prepared_from <- None;
    t.counters <- Counter_kind.Map.empty;
    t.damage_marked <- 0;
    t.deathtouch_damage_marked <- false;
    t.last_noncombat_damage_source <- None;
    t.attached_to <- None;
    t.last_lore <- 0;
    t.paired_with <- None;
    t.exiled_by <- None;
    t.copy_of <- None;
    t.chosen_mode <- None;
    t.stack_exit <- Normal;
    t.entered_this_turn <- false;
    t.triggered_this_turn <- Int.Set.empty;
    t.activated_this_turn <- 0;
    t.attacked_this_turn <- false;
    t.used_abilities <- [];
    t.dealt_damage_this_turn <- false;
    t.suspected <- false;
    t.goaded_by <- Seat.Set.empty;
    (match new_zone with
     | Battlefield | Graveyard | Exile | Stack | Command | Junkyard ->
       t.visibility <- Public
     | Hand | Wishboard -> t.visibility <- Only [ t.owner ]
     | Library | Attraction_deck | Outside_game -> t.visibility <- Hidden_from_all);
    if not (Zone.equal new_zone Battlefield) then t.controller <- t.owner
  ;;
end
