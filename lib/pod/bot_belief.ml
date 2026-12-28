open! Core
open Quadrille_protocol
open Quadrille_rules

module Opponent_belief = struct
  type t =
    { seat : Seat.t
    ; alive : bool
    ; inferred_colors : Card.Color.Set.t
    ; open_mana_sources : int
    ; open_blue_sources : int
    ; total_mana_sources : int
    ; unknown_hand_count : int
    ; revealed_hand_cards : View.Hand_card_view.t list
    ; revealed_library_top : View.Hand_card_view.t option
    ; revealed_library_other : View.Hand_card_view.t list
    ; p_counterspell : float
    ; p_instant_removal : float
    ; p_board_wipe_next_turn : float
    ; unseen_role_weights : (Bot_state_eval.Card_role.t * float) list
    }
  [@@deriving sexp, compare, equal]
end

module Table_belief = struct
  type t =
    { for_seat : Seat.t
    ; opponents : Opponent_belief.t Seat.Map.t
    ; max_counterspell_prob : float
    ; max_instant_removal_prob : float
    ; max_board_wipe_prob : float
    }
  [@@deriving sexp, compare, equal]
end

let pat s = String.Search_pattern.create s
let has_pat p text = String.Search_pattern.matches p text

let p_add_space = pat "add "
let p_cmdr_color_ascii = pat "commander's color"
let p_cmdr_color_utf8 = pat "commander\xE2\x80\x99s color"
let p_enters_tapped = pat "enters tapped"
let p_enters_bf_tapped = pat "enters the battlefield tapped"
let p_comma_tap_add = pat ", {t}: add"
let p_two_tap = pat "{2}, {t}:"
let p_any_color = pat "any color"
let p_tap_add = pat "{t}: add"
let p_add_cc = pat "add {c}{c}"

let hypergeometric_at_least_one ~population ~successes ~draws =
  if population <= 0 || successes <= 0 || draws <= 0
  then 0.0
  else if successes >= population || draws > population - successes
  then 1.0
  else (
    let p_zero = ref 1.0 in
    for i = 0 to draws - 1 do
      let num = Float.of_int (population - successes - i) in
      let den = Float.of_int (population - i) in
      p_zero := !p_zero *. (num /. den)
    done;
    Float.clamp_exn (1.0 -. !p_zero) ~min:0.0 ~max:1.0)
;;

let bayes_update ~prior ~likelihood_ratio =
  if Float.(prior <= 0.0)
  then 0.0
  else if Float.(prior >= 1.0)
  then 1.0
  else (
    let num = prior *. likelihood_ratio in
    let den = num +. (1.0 -. prior) in
    Float.clamp_exn (num /. den) ~min:0.0 ~max:1.0)
;;

(* Parse explicit color symbols appearing after "add " in a mana ability clause (preserves
   duplicates like "[{u}][{u}]" and bundles like "[{u}][{r}]"). *)
let parse_added_color_symbols (text : string) : Card.Color.t list =
  let lower = String.lowercase text in
  let clause =
    match String.Search_pattern.index p_add_space ~in_:lower with
    | None -> lower
    | Some idx -> String.drop_prefix lower (idx + 4)
  in
  let clause =
    match String.index clause '.' with
    | None -> clause
    | Some dot -> String.prefix clause dot
  in
  let len = String.length clause in
  let acc = ref [] in
  let i = ref 0 in
  while !i + 2 < len do
    if Char.equal clause.[!i] '{' && Char.equal clause.[!i + 2] '}'
    then (
      let col =
        match clause.[!i + 1] with
        | 'w' -> Some Card.Color.W
        | 'u' -> Some U
        | 'b' -> Some B
        | 'r' -> Some R
        | 'g' -> Some G
        | _ -> None
      in
      Option.iter col ~f:(fun c -> acc := c :: !acc);
      i := !i + 3)
    else incr i
  done;
  List.rev !acc
;;

let is_commander_identity_mana (o : Card.Oracle_card.t) =
  let txt = String.lowercase o.oracle_text in
  has_pat p_cmdr_color_ascii txt || has_pat p_cmdr_color_utf8 txt
;;

let basic_land_types_of_oracle (o : Card.Oracle_card.t) : Cr_types.Basic_land_type.t list =
  match Cr_card_dsl.lookup_by_name o.name with
  | Some def ->
    List.filter_map def.subtypes ~f:(function
      | Cr_types.Subtype.Basic blt -> Some blt
      | _ -> None)
  | None ->
    (match String.lowercase o.name with
     | "plains" -> [ Plains ]
     | "island" -> [ Island ]
     | "swamp" -> [ Swamp ]
     | "mountain" -> [ Mountain ]
     | "forest" -> [ Forest ]
     | _ -> [])
;;

let is_basic_land_oracle (o : Card.Oracle_card.t) =
  match String.lowercase o.name with
  | "plains" | "island" | "swamp" | "mountain" | "forest" | "wastes" -> true
  | _ -> false
;;

let enters_tapped_in_context
  ~controlled_lands
  ~controlled_basic_types
  ~controlled_basic_land_count
  ~num_alive_opponents
  ~turn
  ~life
  (o : Card.Oracle_card.t)
  =
  match Cr_card_dsl.lookup_by_name o.name with
  | Some def ->
    (match def.land_etb with
     | Always_untapped -> false
     | Always_tapped -> true
     | Shock_pay_2_life -> life <= 2
     | Bolt_pay_3_life -> life <= 3
     | Untapped_first_turns n -> turn > n
     | Untapped_if_two_or_more_opponents -> num_alive_opponents < 2
     | Untapped_if_two_or_more_other_lands -> controlled_lands < 2
     | Untapped_if_two_or_fewer_other_lands -> controlled_lands > 2
     | Untapped_if_controls_basic_type reqs ->
       not
         (List.exists reqs ~f:(fun req ->
            List.mem controlled_basic_types req ~equal:Cr_types.Basic_land_type.equal))
     | Untapped_if_reveal _ -> true
     | Untapped_if_two_or_more_basic_lands -> controlled_basic_land_count < 2
     | Untapped_if_control (Has_basic_land_type req, n) ->
       List.count controlled_basic_types ~f:(Cr_types.Basic_land_type.equal req) < n
     | Untapped_if_control (Has_type Land, n) -> controlled_lands < n
     | Untapped_if_control _ -> true)
  | None ->
    let txt = String.lowercase o.oracle_text in
    has_pat p_enters_tapped txt || has_pat p_enters_bf_tapped txt
;;

let mana_modes_of_dsl_spec
  ~(commander_colors : Card.Color.t list)
  ~(has_commander : bool)
  (spec : Cr_card_dsl.Mana_ability_spec.t)
  : Cr_mana.Mana_mode.t list
  =
  let open Cr_mana.Mana_mode in
  let open Cr_types in
  let mk_choice
    ?(amount = 1)
    ?(life_cost = 0)
    ?(self_damage = 0)
    ?(sacrifice_self = false)
    options
    =
    Produce_choice
      { options; amount; life_cost; self_damage; sacrifice_self; tap_self = true }
  in
  match spec with
  | Simple_colors cols ->
    if List.is_empty cols
    then []
    else [ mk_choice (List.map cols ~f:(fun c -> Mana_symbol.Color c)) ]
  | Colorless { amount; self_damage } ->
    if amount <= 0 then [] else [ mk_choice ~amount ~self_damage [ Colorless ] ]
  | Pain cols ->
    mk_choice [ Colorless ]
    ::
    (if List.is_empty cols
     then []
     else [ mk_choice ~self_damage:1 (List.map cols ~f:(fun c -> Mana_symbol.Color c)) ])
  | Horizon cols ->
    if List.is_empty cols
    then []
    else [ mk_choice ~life_cost:1 (List.map cols ~f:(fun c -> Mana_symbol.Color c)) ]
  | Signet (first, second) ->
    [ Produce_pair { first; second; activation_generic = 1; tap_self = true } ]
  | Fixed_pair (first, second) ->
    [ Produce_pair { first; second; activation_generic = 0; tap_self = true } ]
  | Filter (color_a, color_b) ->
    [ mk_choice [ Colorless ]; Filter_pair { color_a; color_b; tap_self = true } ]
  | Produce_colors { colors; all; activation_generic } ->
    let symbols = List.map colors ~f:(fun c -> Mana_symbol.Color c) in
    if List.is_empty symbols
    then []
    else if activation_generic > 0
    then
      [ Convert
          { activation_generic; output = (if all then `All symbols else `One symbols) }
      ]
    else if all
    then
      [ Produce_bundle
          { symbols
          ; choice = []
          ; life_cost = 0
          ; self_damage = 0
          ; sacrifice_self = false
          ; remove_counters = None
          }
      ]
    else [ mk_choice symbols ]
  | Command_tower | Commander_color_scry _ ->
    (* CR 903.4 / cr_engine_eval.ml:1102: produces zero mana for a colorless commander. *)
    if has_commander
    then
      if List.is_empty commander_colors
      then []
      else [ mk_choice (List.map commander_colors ~f:(fun c -> Mana_symbol.Color c)) ]
    else (
      let cols =
        if List.is_empty commander_colors then Card.Color.all else commander_colors
      in
      [ mk_choice (List.map cols ~f:(fun c -> Mana_symbol.Color c)) ])
  | Any_color | Forbidden_orchard ->
    [ mk_choice (List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)) ]
  | Exotic_orchard | Chosen_color | Colors_among _ ->
    let cols =
      if List.is_empty commander_colors then Card.Color.all else commander_colors
    in
    [ mk_choice (List.map cols ~f:(fun c -> Mana_symbol.Color c)) ]
  | Verge { always; conditional = _; requires = _ } ->
    [ mk_choice [ Mana_symbol.Color always ] ]
  | Tainted { colors = _; requires = _ } -> [ mk_choice [ Colorless ] ]
  | River_of_tears -> [ mk_choice [ Mana_symbol.Color U; Mana_symbol.Color B ] ]
  | Spire_of_industry -> [ mk_choice [ Colorless ] ]
  | Treasure_sac ->
    [ mk_choice
        ~sacrifice_self:true
        (List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c))
    ]
  | Colored_amount { colors; amount; any_color; life_cost; sacrifice_self } ->
    let cols = if any_color then Card.Color.all else colors in
    if amount <= 0 || List.is_empty cols
    then []
    else
      [ mk_choice
          ~amount
          ~life_cost
          ~sacrifice_self
          (List.map cols ~f:(fun c -> Mana_symbol.Color c))
      ]
  | Counted _ | Restricted _ | Vivi_power_mana -> []
;;

let mana_source_of_oracle
  ~source_id
  ~(commander_identity : Card.Color.Set.t)
  ~(has_commander : bool)
  (o : Card.Oracle_card.t)
  : Cr_mana.Mana_source.t option
  =
  let open Cr_mana.Mana_mode in
  let open Cr_types in
  let commander_colors = Set.to_list commander_identity in
  let mk_choice ?(amount = 1) options =
    Produce_choice
      { options
      ; amount
      ; life_cost = 0
      ; self_damage = 0
      ; sacrifice_self = false
      ; tap_self = true
      }
  in
  let modes =
    match Cr_card_dsl.lookup_by_name o.name with
    | Some def ->
      (* Distinguish registered cards with zero mana abilities (e.g. Imprisoned in the
         Moon, Scalding Tarn) from unregistered cards so quoted tap abilities or exported
         tags never invent fake immediate mana sources (#15). *)
      List.concat_map
        def.mana_abilities
        ~f:(mana_modes_of_dsl_spec ~commander_colors ~has_commander)
    | None ->
      let txt = String.lowercase o.oracle_text in
      if is_commander_identity_mana o && has_commander && List.is_empty commander_colors
      then []
      else if has_pat p_comma_tap_add txt
      then (
        let parsed_bundle = parse_added_color_symbols txt in
        let bundle =
          if not (List.is_empty parsed_bundle)
          then parsed_bundle
          else (
            match o.effect_spec with
            | Mana_rock { produces; _ } -> produces
            | _ -> [])
        in
        let activation_generic = if has_pat p_two_tap txt then 2 else 1 in
        match bundle with
        | [ first; second ] ->
          [ Produce_pair { first; second; activation_generic; tap_self = true } ]
        | _ :: _ ->
          [ Convert
              { activation_generic
              ; output = `All (List.map bundle ~f:(fun c -> Mana_symbol.Color c))
              }
          ]
        | [] -> [])
      else (
        let restrict_if_cmd cols =
          if is_commander_identity_mana o && has_commander then commander_colors else cols
        in
        let modes_of_cols ~amount cols =
          if is_commander_identity_mana o && has_commander && List.is_empty cols
          then []
          else if List.is_empty cols
          then [ mk_choice ~amount [ Colorless ] ]
          else [ mk_choice ~amount (List.map cols ~f:(fun c -> Mana_symbol.Color c)) ]
        in
        match o.effect_spec with
        | Basic_or_dual_land cols -> modes_of_cols ~amount:1 (restrict_if_cmd cols)
        | Mana_rock { produces; amount } when amount > 0 ->
          modes_of_cols ~amount (restrict_if_cmd produces)
        | _ ->
          if Card.Oracle_card.is_land o
          then (
            let cols =
              if is_commander_identity_mana o
              then if has_commander then commander_colors else Card.Color.all
              else if has_pat p_any_color txt
              then Card.Color.all
              else (
                let parsed = parse_added_color_symbols txt in
                if List.is_empty parsed then o.color_identity else parsed)
            in
            modes_of_cols ~amount:1 cols)
          else if has_pat p_tap_add txt
          then (
            let amt = if has_pat p_add_cc txt then 2 else 1 in
            let cols =
              if is_commander_identity_mana o
              then if has_commander then commander_colors else Card.Color.all
              else if has_pat p_any_color txt
              then Card.Color.all
              else parse_added_color_symbols txt
            in
            modes_of_cols ~amount:amt cols)
          else [])
  in
  if List.is_empty modes
  then None
  else Some { Cr_mana.Mana_source.source_id; name = o.name; modes }
;;

let mana_source_of_capabilities ~source_id ~name (caps : Card.Mana_capability.t list)
  : Cr_mana.Mana_source.t option
  =
  let open Cr_mana.Mana_mode in
  let open Cr_types in
  let modes =
    List.filter_map caps ~f:(function
      | Card.Mana_capability.Choice
          { colors; colorless; amount; activation_generic; life_cost; sacrifice_self } ->
        let opts =
          List.map colors ~f:(fun c -> Mana_symbol.Color c)
          @ if colorless then [ Mana_symbol.Colorless ] else []
        in
        if List.is_empty opts || amount <= 0
        then None
        else if activation_generic > 0
        then Some (Convert { activation_generic; output = `One opts })
        else
          Some
            (Produce_choice
               { options = opts
               ; amount
               ; life_cost
               ; self_damage = 0
               ; sacrifice_self
               ; tap_self = true
               })
      | Pair { first; second; activation_generic } ->
        Some (Produce_pair { first; second; activation_generic; tap_self = true })
      | Filter { color_a; color_b } ->
        Some (Filter_pair { color_a; color_b; tap_self = true })
      | Bundle { colors; colorless_count; activation_generic } ->
        let syms =
          List.map colors ~f:(fun c -> Mana_symbol.Color c)
          @ List.init (Int.max 0 colorless_count) ~f:(fun _ -> Mana_symbol.Colorless)
        in
        if List.is_empty syms
        then None
        else if activation_generic > 0
        then Some (Convert { activation_generic; output = `All syms })
        else
          Some
            (Produce_bundle
               { symbols = syms
               ; choice = []
               ; life_cost = 0
               ; self_damage = 0
               ; sacrifice_self = false
               ; remove_counters = None
               }))
  in
  if List.is_empty modes
  then None
  else Some { Cr_mana.Mana_source.source_id; name; modes }
;;

let mana_source_of_permanent
  ~commander_identity
  ~has_commander
  (perm : Card.Permanent_view.t)
  : Cr_mana.Mana_source.t option
  =
  match perm.evaluated_mana with
  | Some caps ->
    mana_source_of_capabilities ~source_id:perm.instance_id ~name:perm.oracle.name caps
  | None ->
    mana_source_of_oracle
      ~source_id:perm.instance_id
      ~commander_identity
      ~has_commander
      perm.oracle
;;

let is_untapped_usable (perm : Card.Permanent_view.t) =
  (not perm.tapped)
  && not
       (Card.Oracle_card.is_creature perm.oracle
        && perm.summoning_sick
        && not (List.mem perm.oracle.keywords Haste ~equal:Card.Keyword.equal))
;;

let mana_pool_of_floating (floating : (Card.Color.t option * int) list)
  : Cr_types.Mana_pool.t
  =
  let pool = Cr_types.Mana_pool.empty () in
  List.iter floating ~f:(fun (col_opt, count) ->
    if count > 0
    then (
      let sym =
        match col_opt with
        | Some c -> Cr_types.Mana_symbol.Color c
        | None -> Colorless
      in
      Cr_types.Mana_pool.add pool sym count));
  pool
;;

let can_pay_cr_cost_authoritative
  ~max_mana
  ~life_available
  ~pool
  ~sources
  (cost : Cr_types.Cr_mana_cost.t)
  : bool
  =
  let mv = Cr_types.Cr_mana_cost.mana_value cost in
  if mv > max_mana
  then false
  else if mv = 0
  then true
  else
    Option.is_some (Cr_mana.solve_payment ~pool ~sources ~cost ~life_available ())
;;

let can_pay_cost_authoritative
  ~max_mana
  ~life_available
  ~pool
  ~sources
  (cost : Card.Mana_cost.t)
  : bool
  =
  can_pay_cr_cost_authoritative
    ~max_mana
    ~life_available
    ~pool
    ~sources
    (Cr_types.Cr_mana_cost.of_protocol cost)
;;

(* Count how many simultaneous [{U}] pips are payable from [pool] + [sources], capped by
   [open_mana] and 3 (sufficient for all counterspell pips). Handles floating [{U}],
   chained Signets, Filter lands, Command Tower restrictions, and opponent life limits
   identically to [Cr_engine]. *)
let count_open_blue_pips ~open_mana ~life_available ~pool ~sources =
  if open_mana <= 0
  then 0
  else (
    let cap = Int.min open_mana 3 in
    let rec loop k =
      if k > cap
      then k - 1
      else (
        let cost =
          Cr_types.Cr_mana_cost.of_protocol
            (Card.Mana_cost.make (List.init k ~f:(fun _ -> Card.Color.U)))
        in
        match Cr_mana.solve_payment ~pool ~sources ~cost ~life_available () with
        | Some _ -> loop (k + 1)
        | None -> k - 1)
    in
    loop 1)
;;

(* Separate commander color identity (CR 903.4) from battlefield mana production so
   5-color Command Tower / Arcane Signet never inflate a mono-colored deck's identity. *)
let infer_opponent_colors
  (view : View.Seat_view.t)
  (player : View.Public_player_summary.t)
  (revealed_all : Card.Oracle_card.t list)
  : Card.Color.Set.t * bool
  =
  if player.has_commander_identity
  then Card.Color.Set.of_list player.commander_color_identity, true
  else (
    let add_cols acc cols = List.fold cols ~init:acc ~f:Set.add in
    let cmd_cards_on_bf =
      List.filter_map view.battlefield ~f:(fun p ->
        Option.some_if (p.is_commander && Seat.equal p.owner player.seat) p.oracle)
    in
    let cmd_cards =
      List.map player.command_zone ~f:(fun c -> c.oracle) @ cmd_cards_on_bf
    in
    if not (List.is_empty cmd_cards)
    then (
      let identity =
        List.fold cmd_cards ~init:Card.Color.Set.empty ~f:(fun acc o ->
          add_cols acc o.color_identity)
      in
      identity, true)
    else (
      let from_owned_bf =
        List.fold view.battlefield ~init:Card.Color.Set.empty ~f:(fun acc p ->
          if Seat.equal p.owner player.seat && not p.is_token
          then add_cols acc p.oracle.color_identity
          else acc)
      in
      let from_gy =
        List.fold player.graveyard_top_cards ~init:from_owned_bf ~f:(fun acc o ->
          add_cols acc o.color_identity)
      in
      let from_rev =
        List.fold revealed_all ~init:from_gy ~f:(fun acc o ->
          add_cols acc o.color_identity)
      in
      from_rev, false))
;;

(* Prior Commander deck role counts for a 99-card deck based on inferred colors. *)
let prior_role_counts (colors : Card.Color.Set.t) =
  let has c = Set.mem colors c in
  let counters = if has U then 8 else 0 in
  let wipes =
    if Set.is_empty colors
    then 2
    else
      ((if has W then 3 else 0) + (if has B then 2 else 0) + if has R then 1 else 0)
      |> Int.clamp_exn ~min:1 ~max:5
  in
  let spot_rem =
    (3
     + (if has W then 3 else 0)
     + (if has B then 3 else 0)
     + (if has R then 2 else 0)
     + (if has U then 1 else 0)
     + if has G then 1 else 0)
    |> Int.clamp_exn ~min:4 ~max:10
  in
  let ramp = if has G then 12 else 9 in
  let draw = if has U || has B then 10 else 7 in
  let lands = 36 in
  let engines = 6 in
  let creatures =
    Int.max 10 (99 - lands - counters - wipes - spot_rem - ramp - draw - engines)
  in
  counters, spot_rem, wipes, ramp, draw, lands, creatures, engines
;;

let classify_role_bucket (o : Card.Oracle_card.t) : Bot_state_eval.Card_role.t =
  match Bot_state_eval.Card_role.classify_oracle o with
  | Direct_burn -> Spot_removal
  | Combat_pump | Utility -> Creature_threat
  | r -> r
;;

let role_of_stack_spell ?(overloaded = false) (def : Cr_card_dsl.Card_def.t)
  : Bot_state_eval.Card_role.t
  =
  let has_creature_subtype =
    List.exists def.subtypes ~f:(function
      | Cr_types.Subtype.Creature_type _ | Artifact_creature_type _ -> true
      | Basic _ | Treasure | Equipment | Aura | Vehicle | Planeswalker_type _ | Food
      | Clue | Adventure | Town | Planet | Cave | Lander | Book | Lesson | Blood | Saga
      | Attraction | Class -> false)
  in
  let is_permanent =
    match def.spell with
    | Permanent_aura _ -> true
    | Resolve (Core Nop) ->
      has_creature_subtype
      || (not (List.is_empty def.triggers))
      || (not (List.is_empty def.statics))
      || (not (List.is_empty def.activated))
      || not (List.is_empty def.mana_abilities)
    | Resolve _ -> false
  in
  let is_creature = is_permanent && has_creature_subtype in
  let role =
    Bot_state_eval.Card_role.classify_card_def
      ~overloaded
      ~is_creature
      ~is_land:false
      ~is_permanent
      def
  in
  match role with
  | Direct_burn -> Spot_removal
  | Combat_pump | Utility -> Creature_threat
  | r -> r
;;

let split_revealed_by_zone (view : View.Seat_view.t) (seat : Seat.t) =
  let zone_map =
    List.fold
      view.revealed_card_zones
      ~init:Ids.Card_instance_id.Map.empty
      ~f:(fun acc (id, z) -> Map.set acc ~key:id ~data:z)
  in
  let has_zone_table = not (Map.is_empty zone_map) in
  let hand_rev = ref [] in
  let lib_top = ref None in
  let lib_other = ref [] in
  List.iter view.privately_revealed_to_me ~f:(fun (owner, card) ->
    if Seat.equal owner seat
    then (
      let zone =
        match Map.find zone_map card.instance_id with
        | Some z -> z
        | None -> if has_zone_table then View.Revealed_zone.Library_other else Hand
      in
      match zone with
      | Hand -> hand_rev := card :: !hand_rev
      | Library_top -> if Option.is_none !lib_top then lib_top := Some card
      | Library_other -> lib_other := card :: !lib_other));
  List.rev !hand_rev, !lib_top, List.rev !lib_other
;;

let infer_opponent (view : View.Seat_view.t) (player : View.Public_player_summary.t)
  : Opponent_belief.t
  =
  let seat = player.seat in
  if (not player.alive) || player.life <= 0
  then
    { seat
    ; alive = false
    ; inferred_colors = Card.Color.Set.empty
    ; open_mana_sources = 0
    ; open_blue_sources = 0
    ; total_mana_sources = 0
    ; unknown_hand_count = 0
    ; revealed_hand_cards = []
    ; revealed_library_top = None
    ; revealed_library_other = []
    ; p_counterspell = 0.0
    ; p_instant_removal = 0.0
    ; p_board_wipe_next_turn = 0.0
    ; unseen_role_weights = []
    }
  else (
    let revealed_hand_cards, revealed_library_top, revealed_library_other =
      split_revealed_by_zone view seat
    in
    let revealed_lib_cards =
      Option.to_list revealed_library_top @ revealed_library_other
    in
    let revealed_all_oracles =
      List.map (revealed_hand_cards @ revealed_lib_cards) ~f:(fun c -> c.oracle)
    in
    let inferred_colors, has_seen_commander =
      infer_opponent_colors view player revealed_all_oracles
    in
    let controlled_bf =
      List.filter view.battlefield ~f:(fun p -> Seat.equal p.controller seat)
    in
    let all_mana_sources =
      List.filter_map controlled_bf ~f:(fun p ->
        mana_source_of_permanent
          ~commander_identity:inferred_colors
          ~has_commander:has_seen_commander
          p)
    in
    let untapped_sources =
      List.filter_map controlled_bf ~f:(fun p ->
        if is_untapped_usable p
        then
          mana_source_of_permanent
            ~commander_identity:inferred_colors
            ~has_commander:has_seen_commander
            p
        else None)
    in
    let floating_pool = mana_pool_of_floating player.floating_mana in
    (* Strictly trust authoritative engine-reported [open_mana_sources]. *)
    let open_mana = Int.max 0 player.open_mana_sources in
    let empty_pool = Cr_types.Mana_pool.empty () in
    let total_mana_sources =
      Cr_mana.total_available_mana ~pool:empty_pool ~sources:all_mana_sources
    in
    let life_available = Int.max 0 player.life in
    let open_blue_sources =
      count_open_blue_pips
        ~open_mana
        ~life_available
        ~pool:floating_pool
        ~sources:untapped_sources
    in
    let unknown_hand_count =
      Int.max 0 (player.hand_count - List.length revealed_hand_cards)
    in
    let unknown_library_count =
      Int.max 0 (player.library_count - List.length revealed_lib_cards)
    in
    let unseen_population = unknown_hand_count + unknown_library_count in
    let ( prior_cs
        , prior_rem
        , prior_wipes
        , prior_ramp
        , prior_draw
        , prior_lands
        , prior_crea
        , prior_eng )
      =
      prior_role_counts inferred_colors
    in
    let commander_names =
      List.map player.commander_casts ~f:fst
      @ List.map player.command_zone ~f:(fun c -> c.oracle.name)
      |> String.Set.of_list
    in
    (* Account strictly for physical non-token, non-commander mainboard cards OWNED by
       [seat] across battlefield, reveals, public graveyard_top_cards, and non-copy
       non-commander stack spells. *)
    let owned_bf_oracles =
      List.filter_map view.battlefield ~f:(fun p ->
        Option.some_if
          (Seat.equal p.owner seat && (not p.is_commander) && not p.is_token)
          p.oracle)
    in
    let gy_oracles =
      List.filter player.graveyard_top_cards ~f:(fun o ->
        not (Set.mem commander_names o.name))
    in
    let stack_roles =
      List.filter_map view.stack ~f:(fun s ->
        let owned_by_seat = Option.exists s.owner ~f:(Seat.equal seat) in
        if owned_by_seat && (not s.is_copy) && not s.is_commander
        then (
          let overloaded =
            String.is_substring
              (String.lowercase (View.Stack_entry_view.label s))
              ~substring:"overload"
          in
          Option.map
            (Cr_card_dsl.lookup_by_name s.card_name)
            ~f:(role_of_stack_spell ~overloaded))
        else None)
    in
    let all_seen_roles =
      List.map
        (owned_bf_oracles @ revealed_all_oracles @ gy_oracles)
        ~f:classify_role_bucket
      @ stack_roles
    in
    let seen_counts =
      List.fold all_seen_roles ~init:[] ~f:(fun acc r ->
        let prev =
          List.Assoc.find acc r ~equal:Bot_state_eval.Card_role.equal
          |> Option.value ~default:0
        in
        List.Assoc.add acc r (prev + 1) ~equal:Bot_state_eval.Card_role.equal)
    in
    let seen_of role =
      List.Assoc.find seen_counts role ~equal:Bot_state_eval.Card_role.equal
      |> Option.value ~default:0
    in
    let rem_cs = Int.max 0 (prior_cs - seen_of Counterspell) in
    let rem_rem = Int.max 0 (prior_rem - seen_of Spot_removal) in
    let rem_wipes = Int.max 0 (prior_wipes - seen_of Board_wipe) in
    let rem_ramp = Int.max 0 (prior_ramp - seen_of Mana_ramp) in
    let rem_draw = Int.max 0 (prior_draw - seen_of Card_draw) in
    let rem_lands = Int.max 0 (prior_lands - seen_of Land) in
    let rem_crea = Int.max 0 (prior_crea - seen_of Creature_threat) in
    let rem_eng = Int.max 0 (prior_eng - seen_of Noncreature_engine) in
    let raw_rem_total =
      rem_cs + rem_rem + rem_wipes + rem_ramp + rem_draw + rem_lands + rem_crea + rem_eng
    in
    (* Marginalize over unprojected exile / deep graveyard entries by evaluating draws
       against [effective_pop = max unseen_population raw_rem_total] with exact integer
       remaining role counts — zero rounding discontinuities, zero artificial certainty. *)
    let effective_pop = Int.max unseen_population raw_rem_total in
    (* 1. Counterspell probability (only revealed HAND cards grant certainty!) *)
    let known_castable_cs =
      List.exists revealed_hand_cards ~f:(fun c ->
        Bot_state_eval.Card_role.equal
          (Bot_state_eval.Card_role.classify_oracle c.oracle)
          Counterspell
        && can_pay_cost_authoritative
             ~max_mana:open_mana
             ~life_available
             ~pool:floating_pool
             ~sources:untapped_sources
             c.oracle.mana_cost)
    in
    let p_counterspell =
      if known_castable_cs
      then 1.0
      else if open_mana < 1 || open_blue_sources < 1 || unknown_hand_count = 0
      then 0.0
      else (
        let effective_cs = if open_mana = 1 then Int.max 0 (rem_cs / 3) else rem_cs in
        let base_p =
          hypergeometric_at_least_one
            ~population:effective_pop
            ~successes:effective_cs
            ~draws:unknown_hand_count
        in
        let holding_up_mana =
          (not (Seat.equal view.active_seat seat))
          && open_mana >= 2
          && open_blue_sources >= 1
          && view.turn >= 2
        in
        if holding_up_mana
        then bayes_update ~prior:base_p ~likelihood_ratio:1.65
        else base_p)
    in
    (* 2. Instant-speed spot removal probability (only revealed HAND cards grant
       certainty) *)
    let known_castable_rem =
      List.exists revealed_hand_cards ~f:(fun c ->
        Card.Oracle_card.is_instant_speed c.oracle
        && (Bot_state_eval.Card_role.equal
              (Bot_state_eval.Card_role.classify_oracle c.oracle)
              Spot_removal
            || Bot_state_eval.Card_role.equal
                 (Bot_state_eval.Card_role.classify_oracle c.oracle)
                 Direct_burn)
        && can_pay_cost_authoritative
             ~max_mana:open_mana
             ~life_available
             ~pool:floating_pool
             ~sources:untapped_sources
             c.oracle.mana_cost)
    in
    let p_instant_removal =
      if known_castable_rem
      then 1.0
      else if open_mana < 1 || unknown_hand_count = 0
      then 0.0
      else (
        let effective_rem = if open_mana = 1 then Int.max 0 (rem_rem / 2) else rem_rem in
        let base_p =
          hypergeometric_at_least_one
            ~population:effective_pop
            ~successes:effective_rem
            ~draws:unknown_hand_count
        in
        let holding_up =
          (not (Seat.equal view.active_seat seat)) && open_mana >= 2 && view.turn >= 2
        in
        if holding_up then bayes_update ~prior:base_p ~likelihood_ratio:1.35 else base_p)
    in
    (* 3. Board wipe probability on opponent's upcoming turn:
       - Uses actual mana abilities & enters-tapped checks for revealed lands.
       - Applies probabilistic fixing ONLY to unknown upcoming draws.
       - Accounts for upcoming draw even when hand is empty (unless top card is known). *)
    let next_turn_unknown_draws =
      unknown_hand_count
      + if Option.is_none revealed_library_top && player.library_count > 0 then 1 else 0
    in
    let known_next_turn_cards =
      List.map
        (revealed_hand_cards @ Option.to_list revealed_library_top)
        ~f:(fun c -> c.oracle)
    in
    let controlled_lands =
      List.count controlled_bf ~f:(fun p -> Card.Oracle_card.is_land p.oracle)
    in
    let controlled_basic_types =
      List.concat_map controlled_bf ~f:(fun p ->
        if Card.Oracle_card.is_land p.oracle
        then basic_land_types_of_oracle p.oracle
        else [])
    in
    let controlled_basic_land_count =
      List.count controlled_bf ~f:(fun p ->
        Card.Oracle_card.is_land p.oracle && is_basic_land_oracle p.oracle)
    in
    let num_alive_opponents =
      List.count view.players ~f:(fun p ->
        (not (Seat.equal p.seat seat)) && p.alive && p.life > 0)
    in
    let known_untapped_land_sources =
      List.filter_mapi known_next_turn_cards ~f:(fun i o ->
        let source_id = Ids.Card_instance_id.of_int (-9000 - i) in
        if Card.Oracle_card.is_land o
           && not
                (enters_tapped_in_context
                   ~controlled_lands
                   ~controlled_basic_types
                   ~controlled_basic_land_count
                   ~num_alive_opponents
                   ~turn:(view.turn + 1)
                   ~life:player.life
                   o)
        then
          Option.map
            (mana_source_of_oracle
               ~source_id
               ~commander_identity:inferred_colors
               ~has_commander:has_seen_commander
               o)
            ~f:(fun src ->
              let etb_life_cost =
                match Cr_card_dsl.lookup_by_name o.name with
                | Some { land_etb = Shock_pay_2_life; _ } -> 2
                | Some { land_etb = Bolt_pay_3_life; _ } -> 3
                | Some _ | None -> 0
              in
              src, etb_life_cost)
        else (
          (* Also account for known MDFC boltlands/modal lands (e.g. Sink into Stupor //
             Soporific Springs) whose front face is a spell rather than a land. *)
          match Cr_card_dsl.lookup_by_name o.name with
          | Some { faces = Cr_card_dsl.Face_def.Modal_land lf; _ } ->
            let etb_life_cost_opt =
              match lf.etb with
              | Always_untapped -> Some 0
              | Shock_pay_2_life -> if player.life > 2 then Some 2 else None
              | Bolt_pay_3_life -> if player.life > 3 then Some 3 else None
              | Always_tapped -> None
              | Untapped_first_turns n -> if view.turn + 1 <= n then Some 0 else None
              | Untapped_if_two_or_more_opponents ->
                if num_alive_opponents >= 2 then Some 0 else None
              | Untapped_if_two_or_more_other_lands ->
                if controlled_lands >= 2 then Some 0 else None
              | Untapped_if_two_or_fewer_other_lands ->
                if controlled_lands <= 2 then Some 0 else None
              | Untapped_if_controls_basic_type reqs ->
                if List.exists reqs ~f:(fun req ->
                     List.mem
                       controlled_basic_types
                       req
                       ~equal:Cr_types.Basic_land_type.equal)
                then Some 0
                else None
              | Untapped_if_control (Has_basic_land_type req, n) ->
                if List.count controlled_basic_types ~f:(Cr_types.Basic_land_type.equal req)
                   >= n
                then Some 0
                else None
              | Untapped_if_control (Has_type Land, n) ->
                if controlled_lands >= n then Some 0 else None
              | Untapped_if_control _ | Untapped_if_reveal _ -> None
              | Untapped_if_two_or_more_basic_lands ->
                if controlled_basic_land_count >= 2 then Some 0 else None
            in
            Option.map etb_life_cost_opt ~f:(fun etb_life_cost ->
              let cols =
                List.dedup_and_sort
                  (lf.colors @ List.map lf.land_types ~f:Cr_types.Basic_land_type.color)
                  ~compare:Card.Color.compare
              in
              let src =
                if List.is_empty cols
                then Cr_mana.Mana_source.colorless_source source_id ~name:lf.name ~amount:1 ()
                else Cr_mana.Mana_source.simple_land source_id ~name:lf.name cols
              in
              src, etb_life_cost)
          | Some _ | None -> None))
    in
    let p_hit_unknown_land ~draws ~color_fraction =
      if draws <= 0 || Float.(color_fraction <= 0.0)
      then 0.0
      else (
        let p_any_land =
          hypergeometric_at_least_one
            ~population:effective_pop
            ~successes:rem_lands
            ~draws
        in
        Float.clamp_exn (p_any_land *. color_fraction) ~min:0.0 ~max:1.0)
    in
    let inferred_col_list = Set.to_list inferred_colors in
    let synthetic_land_id = Ids.Card_instance_id.of_int (-9999) in
    let p_known_wipe =
      List.fold known_next_turn_cards ~init:0.0 ~f:(fun acc o ->
        let wipe_cost_opt =
          if Bot_state_eval.Card_role.equal
               (Bot_state_eval.Card_role.classify_oracle o)
               Board_wipe
          then Some (Cr_types.Cr_mana_cost.of_protocol o.mana_cost)
          else Bot_state_eval.Card_role.overload_wipe_cost o
        in
        match wipe_cost_opt with
        | None -> acc
        | Some wipe_cost ->
          if can_pay_cr_cost_authoritative
               ~max_mana:total_mana_sources
               ~life_available
               ~pool:empty_pool
               ~sources:all_mana_sources
               wipe_cost
          then 1.0
          else if List.exists known_untapped_land_sources ~f:(fun (land_src, etb_life_cost) ->
                    let rem_life = life_available - etb_life_cost in
                    if rem_life <= 0 && etb_life_cost > 0
                    then false
                    else (
                      let sources' = land_src :: all_mana_sources in
                      let total' =
                        Cr_mana.total_available_mana ~pool:empty_pool ~sources:sources'
                      in
                      can_pay_cr_cost_authoritative
                        ~max_mana:total'
                        ~life_available:(Int.max 0 rem_life)
                        ~pool:empty_pool
                        ~sources:sources'
                        wipe_cost))
          then 1.0
          else if next_turn_unknown_draws <= 0
          then acc
          else (
            (* Only unknown draws can supply an unrevealed untapped land of a color in
               [inferred_colors] (or colorless if colorless identity). *)
            let candidate_lands =
              if List.is_empty inferred_col_list
              then
                [ Cr_mana.Mana_source.colorless_source
                    synthetic_land_id
                    ~name:"Wastes"
                    ~amount:1
                    ()
                ]
              else
                List.map inferred_col_list ~f:(fun c ->
                  Cr_mana.Mana_source.simple_land synthetic_land_id ~name:"Land" [ c ])
            in
            let n_matching =
              List.count candidate_lands ~f:(fun land_src ->
                let sources' = land_src :: all_mana_sources in
                let total' =
                  Cr_mana.total_available_mana ~pool:empty_pool ~sources:sources'
                in
                can_pay_cr_cost_authoritative
                  ~max_mana:total'
                  ~life_available
                  ~pool:empty_pool
                  ~sources:sources'
                  wipe_cost)
            in
            if n_matching = 0
            then acc
            else (
              let frac =
                Float.of_int n_matching /. Float.of_int (List.length candidate_lands)
              in
              Float.max
                acc
                (p_hit_unknown_land ~draws:next_turn_unknown_draws ~color_fraction:frac))))
    in
    let max_total_with_known_land =
      List.fold
        known_untapped_land_sources
        ~init:total_mana_sources
        ~f:(fun acc (src, etb_life_cost) ->
          if etb_life_cost > 0 && life_available - etb_life_cost <= 0
          then acc
          else
            Int.max
              acc
              (Cr_mana.total_available_mana
                 ~pool:empty_pool
                 ~sources:(src :: all_mana_sources)))
    in
    let p_unknown_wipe =
      if Float.(p_known_wipe >= 1.0)
         || rem_wipes <= 0
         || next_turn_unknown_draws <= 0
         || total_mana_sources < 3
      then 0.0
      else (
        let base_wipe =
          hypergeometric_at_least_one
            ~population:effective_pop
            ~successes:rem_wipes
            ~draws:next_turn_unknown_draws
        in
        if max_total_with_known_land >= 4
        then base_wipe
        else if next_turn_unknown_draws < 2
        then 0.0
        else
          base_wipe
          *. p_hit_unknown_land ~draws:(next_turn_unknown_draws - 1) ~color_fraction:1.0)
    in
    let p_board_wipe_next_turn =
      Float.clamp_exn
        (1.0 -. ((1.0 -. p_known_wipe) *. (1.0 -. p_unknown_wipe)))
        ~min:0.0
        ~max:1.0
    in
    (* Conditioned & normalized Bayesian role weights for Phase 3 Determinizer sampling.
       Separate behavioral open-mana evidence from known-card certainty so revealing a
       Counterspell in hand never increases the weight of remaining UNSEEN Counterspells! *)
    let holding_up_blue_unrevealed =
      (not known_castable_cs)
      && unknown_hand_count > 0
      && (not (Seat.equal view.active_seat seat))
      && open_mana >= 2
      && open_blue_sources >= 1
      && view.turn >= 2
      && Float.(p_counterspell > 0.25)
    in
    let holding_up_rem_unrevealed =
      (not known_castable_rem)
      && unknown_hand_count > 0
      && (not (Seat.equal view.active_seat seat))
      && open_mana >= 2
      && view.turn >= 2
      && Float.(p_instant_removal > 0.25)
    in
    let raw_weights =
      let cs_w = Float.of_int rem_cs *. if holding_up_blue_unrevealed then 1.5 else 1.0 in
      let rem_w =
        Float.of_int rem_rem *. if holding_up_rem_unrevealed then 1.3 else 1.0
      in
      [ Bot_state_eval.Card_role.Land, Float.of_int rem_lands
      ; Counterspell, cs_w
      ; Spot_removal, rem_w
      ; Board_wipe, Float.of_int rem_wipes
      ; Mana_ramp, Float.of_int rem_ramp
      ; Card_draw, Float.of_int rem_draw
      ; Creature_threat, Float.of_int rem_crea
      ; Noncreature_engine, Float.of_int rem_eng
      ]
    in
    let total_w = List.sum (module Float) raw_weights ~f:snd in
    let unseen_role_weights =
      if Float.(total_w <= 0.0)
      then [ Bot_state_eval.Card_role.Creature_threat, 1.0 ]
      else
        List.filter_map raw_weights ~f:(fun (r, w) ->
          if Float.(w > 0.0) then Some (r, w /. total_w) else None)
    in
    { Opponent_belief.seat
    ; alive = true
    ; inferred_colors
    ; open_mana_sources = open_mana
    ; open_blue_sources
    ; total_mana_sources
    ; unknown_hand_count
    ; revealed_hand_cards
    ; revealed_library_top
    ; revealed_library_other
    ; p_counterspell
    ; p_instant_removal
    ; p_board_wipe_next_turn
    ; unseen_role_weights
    })
;;

let infer (view : View.Seat_view.t) : Table_belief.t =
  let opponents =
    List.fold view.players ~init:Seat.Map.empty ~f:(fun acc p ->
      if Seat.equal p.seat view.for_seat
      then acc
      else Map.set acc ~key:p.seat ~data:(infer_opponent view p))
  in
  let max_of f =
    Map.fold opponents ~init:0.0 ~f:(fun ~key:_ ~data:ob acc -> Float.max acc (f ob))
  in
  { Table_belief.for_seat = view.for_seat
  ; opponents
  ; max_counterspell_prob = max_of (fun o -> o.p_counterspell)
  ; max_instant_removal_prob = max_of (fun o -> o.p_instant_removal)
  ; max_board_wipe_prob = max_of (fun o -> o.p_board_wipe_next_turn)
  }
;;

let oracle_for_choice (view : View.Seat_view.t) card_id =
  match
    List.find_map view.my_hand ~f:(fun c ->
      Option.some_if (Ids.Card_instance_id.equal c.instance_id card_id) c.oracle)
  with
  | Some _ as hit -> hit
  | None ->
    List.find_map view.players ~f:(fun p ->
      if Seat.equal p.seat view.for_seat
      then
        List.find_map p.command_zone ~f:(fun c ->
          Option.some_if (Ids.Card_instance_id.equal c.instance_id card_id) c.oracle)
      else None)
;;

let play_around_adjustment
  (belief : Table_belief.t)
  (view : View.Seat_view.t)
  ~(choices : Action.Legal_choice.t list)
  (choice : Action.Legal_choice.t)
  : float
  =
  match choice with
  | Pass | Play_land _ | Special_action _ -> 0.0
  | Cast_spell { card_id; from_command_zone; effective_mana_value; _ } ->
    (match oracle_for_choice view card_id with
     | None -> 0.0
     | Some o ->
       let role = Bot_state_eval.Card_role.classify_oracle o in
       let wipe_penalty =
         let p_wipe = belief.max_board_wipe_prob in
         if Float.(p_wipe < 0.15)
            || from_command_zone
            || not (Bot_state_eval.Card_role.equal role Creature_threat)
         then 0.0
         else (
           let has_haste_or_ind =
             List.mem o.keywords Haste ~equal:Card.Keyword.equal
             || List.mem o.keywords Indestructible ~equal:Card.Keyword.equal
           in
           let has_etb_value =
             match o.effect_spec with
             | Etb_draw _ | Etb_destroy_target_creature | Etb_damage_each_opponent _ ->
               true
             | _ -> false
           in
           if has_haste_or_ind || has_etb_value
           then 0.0
           else (
             let my_creatures =
               List.count view.battlefield ~f:(fun p ->
                 Seat.equal p.controller view.for_seat
                 && Card.Oracle_card.is_creature p.oracle)
             in
             let max_opp_creatures =
               Seat.opponents view.for_seat
               |> List.fold ~init:0 ~f:(fun acc s ->
                 let c =
                   List.count view.battlefield ~f:(fun p ->
                     Seat.equal p.controller s && Card.Oracle_card.is_creature p.oracle)
                 in
                 Int.max acc c)
             in
             if my_creatures >= 3 && my_creatures >= max_opp_creatures + 1
             then (
               let scale =
                 if Float.(p_wipe >= 0.70)
                 then 55.0
                 else if Float.(p_wipe >= 0.45)
                 then 38.0
                 else 22.0
               in
               scale *. p_wipe)
             else 0.0))
       in
       let counter_bait_penalty =
         if Float.(belief.max_counterspell_prob < 0.35)
            || effective_mana_value < 5
            || Bot_state_eval.Card_role.equal role Counterspell
            || Bot_state_eval.Card_role.equal role Spot_removal
         then 0.0
         else (
           let has_cheaper_bait =
             List.exists choices ~f:(function
               | Cast_spell { card_id = cid2; effective_mana_value = mv2; _ }
                 when (not (Ids.Card_instance_id.equal cid2 card_id)) && mv2 <= 3 ->
                 (match oracle_for_choice view cid2 with
                  | Some o2 ->
                    (match Bot_state_eval.Card_role.classify_oracle o2 with
                     | Card_draw | Mana_ramp | Creature_threat | Noncreature_engine ->
                       true
                     | _ -> false)
                  | None -> false)
               | _ -> false)
           in
           if has_cheaper_bait then 9.0 *. belief.max_counterspell_prob else 0.0)
       in
       -.(wipe_penalty +. counter_bait_penalty))
;;

module For_testing = struct
  let role_of_stack_spell = role_of_stack_spell
end
