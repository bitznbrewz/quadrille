open! Core
open Quadrille_protocol
open Quadrille_rules

module Config = struct
  type t =
    { keep_rollouts : int
    ; mull_samples : int
    ; rollouts_per_mull_sample : int
    ; max_mulligans : int
    }
  [@@deriving sexp, compare, equal]

  let default =
    { keep_rollouts = 36
    ; mull_samples = 24
    ; rollouts_per_mull_sample = 6
    ; max_mulligans = 3
    }
  ;;
end

module Hand_evaluation = struct
  type t =
    { keep_ev : float
    ; best_bottom_indices : int list
    ; expected_mull_ev : float
    ; should_keep : bool
    }
  [@@deriving sexp, compare, equal]
end

let p_draw_three = String.Search_pattern.create "draw three"
let p_draw_3 = String.Search_pattern.create "draw 3"
let p_draw_two = String.Search_pattern.create "draw two"
let p_draw_2 = String.Search_pattern.create "draw 2"
let p_draw_a_card = String.Search_pattern.create "draw a card"
let p_enters_tapped = String.Search_pattern.create "enters tapped"
let p_enters_bf_tapped = String.Search_pattern.create "enters the battlefield tapped"

let has_pat p text = String.Search_pattern.matches p text

type sim_source =
  { mana_source : Cr_mana.Mana_source.t
  ; mana_colors : Card.Color.t list
  ; simple_opts : Cr_types.Mana_symbol.t list option
  ; max_mana_out : int
  ; mutable tapped : bool
  ; mutable summoning_sick : bool
  ; mutable sacrificed : bool
  }

let colors_of_mana_modes (modes : Cr_mana.Mana_mode.t list) : Card.Color.t list =
  let sym_col = function
    | Cr_types.Mana_symbol.Color c -> Some c
    | Colorless -> None
  in
  List.concat_map modes ~f:(function
    | Produce_choice { options; _ } | Nontapping { options; _ } ->
      List.filter_map options ~f:sym_col
    | Produce_bundle { symbols; choice; _ } ->
      List.filter_map (symbols @ choice) ~f:sym_col
    | Convert { output = `All syms | `One syms; _ } -> List.filter_map syms ~f:sym_col
    | Produce_pair { first; second; _ } -> [ first; second ]
    | Filter_pair { color_a; color_b; _ } -> [ color_a; color_b ]
    | Conditional { options; _ } -> List.filter_map options ~f:sym_col
    | Tap_without_symbol sym -> Option.to_list (sym_col sym))
;;

let simple_opts_of_modes (modes : Cr_mana.Mana_mode.t list)
  : Cr_types.Mana_symbol.t list option
  =
  match modes with
  | [ Produce_choice
        { options
        ; amount = 1
        ; life_cost = 0
        ; self_damage = 0
        ; sacrifice_self = false
        ; tap_self = true
        }
    ] -> Some options
  | _ -> None
;;

let max_mana_out_of_modes (modes : Cr_mana.Mana_mode.t list) : int =
  List.fold modes ~init:0 ~f:(fun acc -> function
    | Cr_mana.Mana_mode.Produce_choice { amount; _ } -> Int.max acc amount
    | Produce_bundle { symbols; choice; _ } ->
      Int.max acc (List.length symbols + if List.is_empty choice then 0 else 1)
    | Convert { output = `All syms; _ } -> Int.max acc (List.length syms)
    | Convert { output = `One _; _ } -> Int.max acc 1
    | Nontapping { amount; uses; _ } -> acc + (amount * uses)
    | Produce_pair _ | Filter_pair _ | Conditional _ | Tap_without_symbol _ ->
      Int.max acc 2)
;;

type fetch_target_info =
  { name : string
  ; colors : Card.Color.t list
  ; basic_types : Cr_types.Basic_land_type.t list
  ; etb_rule : Cr_card_dsl.Land_etb_condition.t
  ; is_basic : bool
  }

type card_info =
  { oracle : Card.Oracle_card.t
  ; is_land : bool
  ; is_creature : bool
  ; has_haste : bool
  ; mv : int
  ; cr_cost : Cr_types.Cr_mana_cost.t
  ; role : Bot_state_eval.Card_role.t
  ; mana_modes : Cr_mana.Mana_mode.t list
  ; mana_colors : Card.Color.t list
  ; simple_opts : Cr_types.Mana_symbol.t list option
  ; max_mana_out : int
  ; is_ramp : bool
  ; prio_hand : int
  ; prio_cmd : int
  ; draw_count : int
  ; perm_enters_tapped : bool
  ; basic_land_types : Cr_types.Basic_land_type.t list
  ; is_basic_land : bool
  ; land_etb_rule : Cr_card_dsl.Land_etb_condition.t option
  ; fetch_targets : (bool * fetch_target_info list) option
  }

(* Explicit fetch-land heuristic (#15): inspect registered activated abilities for
   sacrifice-to-search land abilities and restrict produced colors and entry conditions
   strictly to eligible targets actually present in [deck_lands] (never inventing 5-color
   or unconditionally untapped sources). *)
let rec filter_matches_deck_land
  ~(basic_types : Cr_types.Basic_land_type.t list)
  ~(is_basic : bool)
  (filter : Cr_types.Object_filter.t)
  : bool
  =
  match filter with
  | Any | Has_type Land | Permanent -> true
  | Basic -> is_basic
  | Has_basic_land_type blt ->
    List.mem basic_types blt ~equal:Cr_types.Basic_land_type.equal
  | And fs ->
    List.for_all fs ~f:(filter_matches_deck_land ~basic_types ~is_basic)
  | Or fs ->
    List.exists fs ~f:(filter_matches_deck_land ~basic_types ~is_basic)
  | Not f -> not (filter_matches_deck_land ~basic_types ~is_basic f)
  | Self | Attached_to_source | Paired_with_source | Named _ | In_zone _
  | Has_type _ | Has_subtype _ | Has_color _ | Colorless | Monocolored | Legendary
  | Token | Historic | Planeswalker | Controlled_by _ | Owned_by _ | Tapped
  | Attacking | Attacked_this_turn | Prepared | Damaged_by_source_this_turn
  | Phased_by_source | Dealt_damage_this_turn | Suspected | Has_counter _
  | Has_keyword _ | Power _ | Toughness _ | Mana_value _ | Specific _
  | Resolved_group _ -> false
;;

let fetch_land_modes_from_deck
  ~commander_identity
  ~has_commander
  ~(deck_lands : Card.Oracle_card.t list)
  (def : Cr_card_dsl.Card_def.t)
  : (Cr_mana.Mana_mode.t list * Cr_types.Basic_land_type.t list * bool * fetch_target_info list) option
  =
  let fetch_spec =
    List.find_map def.activated ~f:(fun ab ->
      if not ab.cost.sacrifice_self
      then None
      else (
        let rec find_search (ce : Cr_card_dsl.Core_effect.t) =
          match ce with
          | Search_library { to_zone = Battlefield; filter; tapped; _ } ->
            Some (filter, tapped)
          | Sequence xs -> List.find_map xs ~f:find_search
          | May e -> find_search e
          | Up_to_one_target { chosen; declined; _ } ->
            Option.first_some (find_search chosen) (find_search declined)
          | If { then_; else_; _ } ->
            Option.first_some (find_search then_) (find_search else_)
          | Nop | Require_target _ | Choose_in_turn _ | Modal _ | Draw _ | Discard _
          | Mill _ | Gain_life _ | Lose_life _ | Deal_damage _ | Deal_damage_each _
          | Move_object _ | Move_matching _ | Choose_cards _ | Sacrifice_choice _
          | Counter_spell _ | Create_token _ | Create_copy _ | Search_library _
          | Exile_impulse _ | Grant_play_permission _ | Schedule_delayed_trigger _
          | Counters _ | Set_status _ | Apply_continuous _ | Change_control _
          | Attach_self _ | Add_mana _ | Copy_spell _ | Prevent _
          | Reflexive_sacrifice _ | Extra _ | Grant_next_cast_keyword _ | Win_game _
          | Randomize _ | Player_rule _ | Look_at _ | Cast_now _ | Redirect _
          | Transform _ | Pair _ -> None
        in
        match ab.body with
        | Core ce -> find_search ce
        | Special _ -> None))
  in
  Option.map fetch_spec ~f:(fun (filter, search_tapped) ->
    let eligible =
      List.filter_map deck_lands ~f:(fun land_o ->
        if not (Card.Oracle_card.is_land land_o)
        then None
        else (
          let dsl_opt = Cr_card_dsl.lookup_by_name land_o.name in
          let basic_types =
            match dsl_opt with
            | Some d ->
              List.filter_map d.subtypes ~f:(function
                | Cr_types.Subtype.Basic blt -> Some blt
                | _ -> None)
            | None ->
              (match String.lowercase land_o.name with
               | "plains" -> [ Plains ]
               | "island" -> [ Island ]
               | "swamp" -> [ Swamp ]
               | "mountain" -> [ Mountain ]
               | "forest" -> [ Forest ]
               | _ -> [])
          in
          let is_basic =
            match String.lowercase land_o.name with
            | "plains" | "island" | "swamp" | "mountain" | "forest" | "wastes" -> true
            | _ -> false
          in
          if not (filter_matches_deck_land ~basic_types ~is_basic filter)
          then None
          else (
            let dummy_id = Ids.Card_instance_id.of_int 0 in
            match
              Bot_belief.mana_source_of_oracle
                ~source_id:dummy_id
                ~commander_identity
                ~has_commander
                land_o
            with
            | None -> None
            | Some src ->
              let etb_rule =
                match dsl_opt with
                | Some d -> d.land_etb
                | None ->
                  let txt = String.lowercase land_o.oracle_text in
                  if has_pat p_enters_tapped txt || has_pat p_enters_bf_tapped txt
                  then Always_tapped
                  else Always_untapped
              in
              Some
                { name = land_o.name
                ; colors =
                    colors_of_mana_modes src.modes
                    |> List.dedup_and_sort ~compare:Card.Color.compare
                ; basic_types
                ; etb_rule
                ; is_basic
                })))
    in
    if List.is_empty eligible
    then [], [], true, []
    else (
      let cols =
        List.concat_map eligible ~f:(fun ft -> ft.colors)
        |> List.dedup_and_sort ~compare:Card.Color.compare
      in
      let fetched_basics =
        List.concat_map eligible ~f:(fun ft -> ft.basic_types)
        |> List.dedup_and_sort ~compare:Cr_types.Basic_land_type.compare
      in
      let modes =
        if List.is_empty cols
        then []
        else
          [ Cr_mana.Mana_mode.Produce_choice
              { options = List.map cols ~f:(fun c -> Cr_types.Mana_symbol.Color c)
              ; amount = 1
              ; life_cost = 0
              ; self_damage = 0
              ; sacrifice_self = false
              ; tap_self = true
              }
          ]
      in
      modes, fetched_basics, search_tapped, eligible))
;;

let build_card_info
  ~commander_identity
  ~has_commander
  ?(deck_lands = [])
  (o : Card.Oracle_card.t)
  : card_info
  =
  let is_land = Card.Oracle_card.is_land o in
  let is_creature = Card.Oracle_card.is_creature o in
  let has_haste = List.mem o.keywords Haste ~equal:Card.Keyword.equal in
  let mv = Card.Oracle_card.mana_value o in
  let cr_cost = Cr_types.Cr_mana_cost.of_protocol o.mana_cost in
  let role = Bot_state_eval.Card_role.classify_oracle o in
  let dummy_id = Ids.Card_instance_id.of_int 0 in
  let dsl_opt = Cr_card_dsl.lookup_by_name o.name in
  let direct_modes =
    match
      Bot_belief.mana_source_of_oracle
        ~source_id:dummy_id
        ~commander_identity
        ~has_commander
        o
    with
    | Some src -> src.modes
    | None -> []
  in
  let fetch_opt =
    if is_land && List.is_empty direct_modes
    then
      Option.bind
        dsl_opt
        ~f:(fetch_land_modes_from_deck ~commander_identity ~has_commander ~deck_lands)
    else None
  in
  let mana_modes =
    match fetch_opt with
    | Some (modes, _, _, _) -> modes
    | None -> direct_modes
  in
  let has_mana_ability = not (List.is_empty mana_modes) in
  let mana_colors = colors_of_mana_modes mana_modes in
  let simple_opts = simple_opts_of_modes mana_modes in
  let max_mana_out = max_mana_out_of_modes mana_modes in
  let is_ramp =
    Bot_state_eval.Card_role.equal role Mana_ramp || (is_creature && has_mana_ability)
  in
  let role_prio =
    match role with
    | Mana_ramp -> 100 - (mv * 8)
    | Card_draw -> 75 - (mv * 3)
    | Creature_threat when has_mana_ability -> 95 - (mv * 8)
    | Creature_threat | Noncreature_engine -> 45 + (mv * 4)
    | Spot_removal | Counterspell | Direct_burn | Board_wipe | Combat_pump | Utility ->
      25 + (mv * 2)
    | Land -> 0
  in
  let lower_txt = lazy (String.lowercase o.oracle_text) in
  let draw_count =
    match o.effect_spec with
    | Draw_cards n | Etb_draw n -> Int.max 0 n
    | _ ->
      let txt = force lower_txt in
      if has_pat p_draw_three txt || has_pat p_draw_3 txt
      then 3
      else if has_pat p_draw_two txt || has_pat p_draw_2 txt
      then 2
      else if has_pat p_draw_a_card txt
      then 1
      else 0
  in
  let perm_enters_tapped =
    let txt = force lower_txt in
    has_pat p_enters_tapped txt || has_pat p_enters_bf_tapped txt
  in
  let basic_land_types =
    match fetch_opt with
    | Some (_, fetched_basics, _, _) -> List.take fetched_basics 1
    | None ->
      (match dsl_opt with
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
          | _ -> []))
  in
  let is_basic_land =
    match String.lowercase o.name with
    | "plains" | "island" | "swamp" | "mountain" | "forest" | "wastes" -> true
    | _ -> false
  in
  let land_etb_rule, fetch_targets =
    match fetch_opt with
    | Some (_, _, search_tapped, targets) ->
      None, Some (search_tapped, targets)
    | None -> Option.map dsl_opt ~f:(fun def -> def.land_etb), None
  in
  { oracle = o
  ; is_land
  ; is_creature
  ; has_haste
  ; mv
  ; cr_cost
  ; role
  ; mana_modes
  ; mana_colors
  ; simple_opts
  ; max_mana_out
  ; is_ramp
  ; prio_hand = role_prio
  ; prio_cmd = role_prio + 30
  ; draw_count
  ; perm_enters_tapped
  ; basic_land_types
  ; is_basic_land
  ; land_etb_rule
  ; fetch_targets
  }
;;

let etb_rule_enters_tapped
  ~controlled_lands
  ~controlled_basic_types
  ~controlled_basic_land_count
  ~num_alive_opponents
  ~turn
  (rule : Cr_card_dsl.Land_etb_condition.t)
  =
  match rule with
  | Always_untapped -> false
  | Always_tapped -> true
  | Shock_pay_2_life | Bolt_pay_3_life -> false
  | Untapped_first_turns n -> turn > n
  | Untapped_if_two_or_more_opponents -> num_alive_opponents < 2
  | Untapped_if_two_or_more_other_lands -> controlled_lands < 2
  | Untapped_if_two_or_fewer_other_lands -> controlled_lands > 2
  | Untapped_if_controls_basic_type reqs ->
    not
      (List.exists reqs ~f:(fun req ->
         List.mem controlled_basic_types req ~equal:Cr_types.Basic_land_type.equal))
  | Untapped_if_reveal _ -> true
  | Untapped_if_control (Has_basic_land_type req, n) ->
    List.count controlled_basic_types ~f:(Cr_types.Basic_land_type.equal req) < n
  | Untapped_if_control (Has_type Land, n) -> controlled_lands < n
  | Untapped_if_control _ -> true
  | Untapped_if_two_or_more_basic_lands -> controlled_basic_land_count < 2
;;

let land_enters_tapped_fast
  ~controlled_lands
  ~controlled_basic_types
  ~controlled_basic_land_count
  ~num_alive_opponents
  ~turn
  (c : card_info)
  =
  match c.fetch_targets with
  | Some (search_tapped, targets) ->
    if search_tapped || List.is_empty targets
    then true
    else
      List.for_all targets ~f:(fun ft ->
        etb_rule_enters_tapped
          ~controlled_lands
          ~controlled_basic_types
          ~controlled_basic_land_count
          ~num_alive_opponents
          ~turn
          ft.etb_rule)
  | None ->
    (match c.land_etb_rule with
     | Some rule ->
       etb_rule_enters_tapped
         ~controlled_lands
         ~controlled_basic_types
         ~controlled_basic_land_count
         ~num_alive_opponents
         ~turn
         rule
     | None -> c.perm_enters_tapped)
;;

let sim_source_of_info ~next_id ~enters_tapped (c : card_info) : sim_source option =
  if List.is_empty c.mana_modes
  then None
  else (
    let id = Ids.Card_instance_id.of_int !next_id in
    incr next_id;
    let mana_source : Cr_mana.Mana_source.t =
      { source_id = id; name = c.oracle.name; modes = c.mana_modes }
    in
    Some
      { mana_source
      ; mana_colors = c.mana_colors
      ; simple_opts = c.simple_opts
      ; max_mana_out = c.max_mana_out
      ; tapped = enters_tapped
      ; summoning_sick = c.is_creature && not c.has_haste
      ; sacrificed = false
      })
;;

let source_available (s : sim_source) =
  (not s.sacrificed) && (not s.tapped) && not s.summoning_sick
;;

let net_mana_of_sources ~(pool : Cr_types.Mana_pool.t) (sources : sim_source list) =
  let all_simple = ref true in
  let simple_count = ref 0 in
  List.iter sources ~f:(fun s ->
    if not s.sacrificed
    then
      if Option.is_some s.simple_opts
      then incr simple_count
      else all_simple := false);
  if !all_simple
  then Cr_types.Mana_pool.total pool + !simple_count
  else (
    let active =
      List.filter_map sources ~f:(fun s -> Option.some_if (not s.sacrificed) s.mana_source)
    in
    Cr_mana.total_available_mana ~pool ~sources:active)
;;

(* Narrow internal payment result for 4-turn mulligan rollouts: strictly unambiguous
   simple-source payments record only the sources to tap without fabricating synthetic
   [Cr_mana.Payment_plan.t] metadata; all other payments defer to [Cr_mana.solve_payment]. *)
type sim_payment =
  | Tap_simple of sim_source list
  | Full_plan of Cr_mana.Payment_plan.t

let try_pay_simple_sources (avail : sim_source list) (c : card_info)
  : sim_source list option option
  =
  let mv = c.mv in
  if mv = 0
  then Some (Some [])
  else if List.length avail < mv
  then Some None
  else (
    let colored = c.oracle.mana_cost.colored in
    let generic = c.oracle.mana_cost.generic in
    if generic + List.length colored <> mv
    then None
    else (
      let source_len (s : sim_source) =
        Option.value_map s.simple_opts ~default:99 ~f:List.length
      in
      let is_used used (s : sim_source) =
        List.exists used ~f:(fun u ->
          Ids.Card_instance_id.equal s.mana_source.source_id u.mana_source.source_id)
      in
      let same_simple_opts (a : sim_source) (b : sim_source) =
        Option.equal
          (List.equal Cr_types.Mana_symbol.equal)
          a.simple_opts
          b.simple_opts
      in
      (* Pick [need] least-flexible unused sources ONLY when the choice is strictly
         unambiguous (all unused sources are needed, there is a strict flexibility gap
         between the picked and unpicked sources, or all unused sources at the boundary
         flexibility tier produce the exact same mana options). Any remaining ambiguity
         defers to Cr_mana.solve_payment so tie-breaking and remaining mana colors remain
         100% identical. *)
      let pick_generic_unique ~used ~need =
        if need = 0
        then Some []
        else (
          let unused = List.filter avail ~f:(fun s -> not (is_used used s)) in
          let n_unused = List.length unused in
          if n_unused < need
          then None
          else if n_unused = need
          then Some unused
          else (
            let sorted =
              List.sort unused ~compare:(fun a b -> Int.compare (source_len a) (source_len b))
            in
            let last_picked = List.nth_exn sorted (need - 1) in
            let first_unpicked = List.nth_exn sorted need in
            let boundary_len = source_len last_picked in
            if boundary_len < source_len first_unpicked
               || List.for_all sorted ~f:(fun s ->
                    source_len s <> boundary_len || same_simple_opts s last_picked)
            then Some (List.take sorted need)
            else None))
      in
      let n_avail = List.length avail in
      match colored with
      | [] ->
        (match pick_generic_unique ~used:[] ~need:generic with
         | Some tapped -> Some (Some tapped)
         | None -> None)
      | [ col ] ->
        let target = Cr_types.Mana_symbol.Color col in
        let best_src = ref None in
        let best_len = ref Int.max_value in
        let best_count = ref 0 in
        let all_best_same = ref true in
        List.iter avail ~f:(fun s ->
          match s.simple_opts with
          | Some opts when List.mem opts target ~equal:Cr_types.Mana_symbol.equal ->
            let len = List.length opts in
            if len < !best_len
            then (
              best_len := len;
              best_src := Some s;
              best_count := 1;
              all_best_same := true)
            else if len = !best_len
            then (
              incr best_count;
              match !best_src with
              | Some first ->
                if not (same_simple_opts s first) then all_best_same := false
              | None -> ())
          | _ -> ());
        (match !best_src with
         | None -> Some None
         | Some _ when n_avail = mv -> Some (Some avail)
         | Some s when !best_count = 1 || !all_best_same ->
           (match pick_generic_unique ~used:[ s ] ~need:generic with
            | Some gen_tapped -> Some (Some (s :: gen_tapped))
            | None -> None)
         | Some _ -> None)
      | _ ->
        (* Quick necessary reject if any required color has zero producers *)
        let missing_color =
          List.exists colored ~f:(fun col ->
            let target = Cr_types.Mana_symbol.Color col in
            not
              (List.exists avail ~f:(fun s ->
                 match s.simple_opts with
                 | Some opts -> List.mem opts target ~equal:Cr_types.Mana_symbol.equal
                 | None -> false)))
        in
        if missing_color
        then Some None
        else (
          (* Try exact mono-color match first; defer to MCMF on any ambiguity *)
          let rec match_monos used = function
            | [] -> Some used
            | col :: rest ->
              let target = Cr_types.Mana_symbol.Color col in
              let mono_opt =
                List.find avail ~f:(fun s ->
                  (not (is_used used s))
                  &&
                  match s.simple_opts with
                  | Some [ single ] -> Cr_types.Mana_symbol.equal single target
                  | _ -> false)
              in
              (match mono_opt with
               | None -> None
               | Some s -> match_monos (s :: used) rest)
          in
          match match_monos [] colored with
          | None -> None
          | Some used ->
            if n_avail = mv
            then Some (Some avail)
            else (
              match pick_generic_unique ~used ~need:generic with
              | Some gen_tapped -> Some (Some (used @ gen_tapped))
              | None -> None))))
;;

type avail_snapshot =
  { upper : int
  ; all_simple : bool
  ; avail_sim : sim_source list
  ; avail_mana_sources : Cr_mana.Mana_source.t list Lazy.t
  }

let snapshot_available ~(pool : Cr_types.Mana_pool.t) (sources : sim_source list)
  : avail_snapshot
  =
  let pool_total = Cr_types.Mana_pool.total pool in
  let upper = ref pool_total in
  let all_simple = ref (pool_total = 0) in
  let avail_sim_rev = ref [] in
  List.iter sources ~f:(fun s ->
    if source_available s
    then (
      upper := !upper + s.max_mana_out;
      if Option.is_none s.simple_opts then all_simple := false;
      avail_sim_rev := s :: !avail_sim_rev));
  let avail_sim = List.rev !avail_sim_rev in
  let avail_mana_sources = lazy (List.map avail_sim ~f:(fun s -> s.mana_source)) in
  { upper = !upper; all_simple = !all_simple; avail_sim; avail_mana_sources }
;;

let try_pay_cost_with_avail
  ~(pool : Cr_types.Mana_pool.t)
  (avail : avail_snapshot)
  (c : card_info)
  : sim_payment option
  =
  if avail.upper < c.mv
  then None
  else if avail.all_simple
  then (
    match try_pay_simple_sources avail.avail_sim c with
    | Some (Some tapped) -> Some (Tap_simple tapped)
    | Some None -> None
    | None ->
      Option.map
        (Cr_mana.solve_payment
           ~pool
           ~sources:(Lazy.force avail.avail_mana_sources)
           ~cost:c.cr_cost
           ())
        ~f:(fun plan -> Full_plan plan))
  else
    Option.map
      (Cr_mana.solve_payment
         ~pool
         ~sources:(Lazy.force avail.avail_mana_sources)
         ~cost:c.cr_cost
         ())
      ~f:(fun plan -> Full_plan plan)
;;

let try_pay_cost ~(pool : Cr_types.Mana_pool.t) (sources : sim_source list) (c : card_info)
  : sim_payment option
  =
  try_pay_cost_with_avail ~pool (snapshot_available ~pool sources) c
;;

let apply_payment_plan
  ~(pool : Cr_types.Mana_pool.t)
  (sources : sim_source list)
  (payment : sim_payment)
  =
  match payment with
  | Tap_simple tapped -> List.iter tapped ~f:(fun s -> s.tapped <- true)
  | Full_plan plan ->
    List.iter plan.pool_spent ~f:(fun sym ->
      ignore (Cr_types.Mana_pool.spend pool sym 1 : bool));
    List.iter plan.activations ~f:(fun act ->
      Option.iter
        (List.find sources ~f:(fun s ->
           Ids.Card_instance_id.equal s.mana_source.source_id act.source_id))
        ~f:(fun s ->
          (match act.tap_cost with
           | Tap_symbol | Tap_and_remove _ | Tap_without_symbol -> s.tapped <- true
           | No_tap -> ());
          if act.sacrifice_self then s.sacrificed <- true));
    List.iter plan.leftover_to_pool ~f:(fun sym -> Cr_types.Mana_pool.add pool sym 1)
;;

let land_counts_of_cards (cards : card_info list) : int String.Map.t =
  List.fold cards ~init:String.Map.empty ~f:(fun acc c ->
    if c.is_land
    then Map.update acc c.oracle.name ~f:(fun prev -> Option.value prev ~default:0 + 1)
    else acc)
;;

let simulate_hand_4_turns
  ~(skip_turn1_draw : bool)
  ~(num_alive_opponents : int)
  ~(kept_hand : card_info list)
  ~(commanders : card_info list)
  ~(draws : card_info list)
  ~(initial_library_land_counts : int String.Map.t)
  : float
  =
  let hand = ref kept_hand in
  let cmd_zone = ref commanders in
  let draw_pile = ref draws in
  let lib_land_counts = ref initial_library_land_counts in
  let decrement_lib_land name =
    match Map.find !lib_land_counts name with
    | Some n when n > 1 -> lib_land_counts := Map.set !lib_land_counts ~key:name ~data:(n - 1)
    | Some _ -> lib_land_counts := Map.remove !lib_land_counts name
    | None -> ()
  in
  let available_fetch_targets (targets : fetch_target_info list) =
    List.filter targets ~f:(fun ft -> Map.mem !lib_land_counts ft.name)
  in
  let sources : sim_source list ref = ref [] in
  let lands_played = ref 0 in
  let basic_types_in_play : Cr_types.Basic_land_type.t list ref = ref [] in
  let basic_lands_in_play = ref 0 in
  let next_id = ref 1 in
  let draw_one () =
    match !draw_pile with
    | [] -> ()
    | c :: rest ->
      draw_pile := rest;
      if c.is_land then decrement_lib_land c.oracle.name;
      hand := c :: !hand
  in
  let score = ref 0.0 in
  let spells_cast_by_t3 = ref 0 in
  let spells_cast_total = ref 0 in
  let ramp_cast_early = ref 0 in
  let commander_cast = ref false in
  let mana_by_t3 = ref 0 in
  let empty_pool = Cr_types.Mana_pool.empty () in
  for turn = 1 to 4 do
    (* Untap, clear summoning sickness, and empty floating mana pool at start of turn *)
    List.iter !sources ~f:(fun s ->
      s.tapped <- false;
      s.summoning_sick <- false);
    let turn_pool = Cr_types.Mana_pool.empty () in
    (* CR 103.8a: in a 2-player duel the starting player skips Turn 1 draw; in 3+ player
       Commander everyone draws on Turn 1. *)
    if turn > 1 || not skip_turn1_draw then draw_one ();
    let land_etb_tapped l =
      match l.fetch_targets with
      | Some (search_tapped, targets) ->
        let live_targets = available_fetch_targets targets in
        if search_tapped || List.is_empty live_targets
        then true
        else
          List.for_all live_targets ~f:(fun ft ->
            etb_rule_enters_tapped
              ~controlled_lands:!lands_played
              ~controlled_basic_types:!basic_types_in_play
              ~controlled_basic_land_count:!basic_lands_in_play
              ~num_alive_opponents
              ~turn
              ft.etb_rule)
      | None ->
        land_enters_tapped_fast
          ~controlled_lands:!lands_played
          ~controlled_basic_types:!basic_types_in_play
          ~controlled_basic_land_count:!basic_lands_in_play
          ~num_alive_opponents
          ~turn
          l
    in
    (* 1. Choose best land to play this turn: prioritize missing colors required by hand /
          commander, then untapped vs tapped sequencing. *)
    let lands_in_hand = List.filter !hand ~f:(fun c -> c.is_land) in
    (match lands_in_hand with
     | [] -> ()
     | _ ->
       let needed_colors =
         List.concat_map (!hand @ !cmd_zone) ~f:(fun c ->
           if c.is_land then [] else c.oracle.mana_cost.colored)
       in
       let have_play_this_turn =
         let cur_mana = net_mana_of_sources ~pool:turn_pool !sources + 1 in
         List.exists (!hand @ !cmd_zone) ~f:(fun c -> (not c.is_land) && c.mv <= cur_mana)
       in
       let produced_counts =
         List.fold !sources ~init:Card.Color.Map.empty ~f:(fun acc s ->
           if s.sacrificed
           then acc
           else
             List.fold s.mana_colors ~init:acc ~f:(fun m c ->
               Map.update m c ~f:(fun prev -> Option.value prev ~default:0 + 1)))
       in
       let max_needed_per_color =
         List.fold (!hand @ !cmd_zone) ~init:Card.Color.Map.empty ~f:(fun acc c ->
           if c.is_land
           then acc
           else (
             let per_card =
               List.fold c.oracle.mana_cost.colored ~init:Card.Color.Map.empty ~f:(fun m col ->
                 Map.update m col ~f:(fun prev -> Option.value prev ~default:0 + 1))
             in
             Map.fold per_card ~init:acc ~f:(fun ~key:col ~data:req m ->
               Map.update m col ~f:(fun prev ->
                 Int.max req (Option.value prev ~default:0)))))
       in
       let score_land (l : card_info) =
         let et = land_etb_tapped l in
         let cols, is_dead =
           match l.fetch_targets with
           | Some (_, targets) ->
             let live = available_fetch_targets targets in
             if List.is_empty live
             then [], true
             else
               ( List.concat_map live ~f:(fun ft -> ft.colors)
                 |> List.dedup_and_sort ~compare:Card.Color.compare
               , false )
           | None -> l.mana_colors, List.is_empty l.mana_modes
         in
         let dead_penalty = if is_dead then -50 else 0 in
         let missing_hits =
           List.count cols ~f:(fun col ->
             let req = Map.find max_needed_per_color col |> Option.value ~default:0 in
             let have = Map.find produced_counts col |> Option.value ~default:0 in
             have < req)
         in
         let color_hits =
           List.count needed_colors ~f:(fun nc ->
             List.mem cols nc ~equal:Card.Color.equal)
         in
         let tap_term =
           if have_play_this_turn then if et then -20 else 15 else if et then 10 else 0
         in
         dead_penalty
         + (missing_hits * 25)
         + (color_hits * 3)
         + (List.length cols * 3)
         + tap_term
       in
       let best_land =
         List.max_elt lands_in_hand ~compare:(fun a b ->
           Int.compare (score_land a) (score_land b))
         |> Option.value_exn
       in
       let removed = ref false in
       hand
       := List.filter !hand ~f:(fun c ->
            if (not !removed) && Card.Oracle_card.equal c.oracle best_land.oracle
            then (
              removed := true;
              false)
            else true);
       let et = land_etb_tapped best_land in
       let chosen_fetch_target =
         match best_land.fetch_targets with
         | None -> None
         | Some (search_tapped, targets) ->
           let live_targets = available_fetch_targets targets in
           let pool =
             if search_tapped || et
             then live_targets
             else (
               let untapped =
                 List.filter live_targets ~f:(fun ft ->
                   not
                     (etb_rule_enters_tapped
                        ~controlled_lands:!lands_played
                        ~controlled_basic_types:!basic_types_in_play
                        ~controlled_basic_land_count:!basic_lands_in_play
                        ~num_alive_opponents
                        ~turn
                        ft.etb_rule))
               in
               if List.is_empty untapped then live_targets else untapped)
           in
           List.max_elt pool ~compare:(fun a b ->
             let score_ft (ft : fetch_target_info) =
               let missing =
                 List.count ft.colors ~f:(fun col ->
                   let req = Map.find max_needed_per_color col |> Option.value ~default:0 in
                   let have = Map.find produced_counts col |> Option.value ~default:0 in
                   have < req)
               in
               let hits =
                 List.count needed_colors ~f:(fun nc ->
                   List.mem ft.colors nc ~equal:Card.Color.equal)
               in
               (missing * 25) + (hits * 3) + List.length ft.colors
             in
             Int.compare (score_ft a) (score_ft b))
       in
       let resolved_land =
         match best_land.fetch_targets, chosen_fetch_target with
         | None, _ -> best_land
         | Some _, None ->
           (* Depleted fetch land: no eligible targets left in library. *)
           { best_land with
             mana_modes = []
           ; mana_colors = []
           ; simple_opts = None
           ; basic_land_types = []
           ; is_basic_land = false
           }
         | Some _, Some ft ->
           decrement_lib_land ft.name;
           let left_in_lib = Map.find !lib_land_counts ft.name |> Option.value ~default:0 in
           let in_pile =
             List.count !draw_pile ~f:(fun c -> String.equal c.oracle.name ft.name)
           in
           if in_pile > left_in_lib
           then (
             let dropped = ref false in
             draw_pile
             := List.filter !draw_pile ~f:(fun c ->
                  if (not !dropped) && String.equal c.oracle.name ft.name
                  then (
                    dropped := true;
                    false)
                  else true));
           let modes =
             if List.is_empty ft.colors
             then []
             else
               [ Cr_mana.Mana_mode.Produce_choice
                   { options =
                       List.map ft.colors ~f:(fun c -> Cr_types.Mana_symbol.Color c)
                   ; amount = 1
                   ; life_cost = 0
                   ; self_damage = 0
                   ; sacrifice_self = false
                   ; tap_self = true
                   }
               ]
           in
           { best_land with
             mana_modes = modes
           ; mana_colors = ft.colors
           ; simple_opts = simple_opts_of_modes modes
           ; basic_land_types = ft.basic_types
           ; is_basic_land = ft.is_basic
           }
       in
       incr lands_played;
       basic_types_in_play := resolved_land.basic_land_types @ !basic_types_in_play;
       if resolved_land.is_basic_land then incr basic_lands_in_play;
       Option.iter
         (sim_source_of_info ~next_id ~enters_tapped:et resolved_land)
         ~f:(fun s -> sources := s :: !sources));
    (* 2. Greedily cast playable spells in priority order (ramp -> draw -> commander ->
       threats), preserving leftover floating mana within the turn. Check candidates in
       descending priority order (breaking ties identically to [List.max_elt] on
       [hand @ cmd_zone]) so we never invoke the mana solver for spells that cannot
       outscore an already-affordable play. *)
    let rec cast_loop () =
      let avail = snapshot_available ~pool:turn_pool !sources in
      let candidates = ref [] in
      let hand_len = List.length !hand in
      List.iteri !hand ~f:(fun i c ->
        if (not c.is_land) && c.mv <= avail.upper
        then (
          match c.role with
          | Counterspell | Board_wipe -> ()
          | _ -> candidates := (`Hand i, c, c.prio_hand, i) :: !candidates));
      List.iteri !cmd_zone ~f:(fun i c ->
        if c.mv <= avail.upper
        then candidates := (`Cmd i, c, c.prio_cmd, hand_len + i) :: !candidates);
      let sorted =
        List.sort !candidates ~compare:(fun (_, _, p1, idx1) (_, _, p2, idx2) ->
          match Int.compare p2 p1 with
          | 0 -> Int.compare idx1 idx2
          | c -> c)
      in
      let best =
        List.find_map sorted ~f:(fun (loc, c, prio, _) ->
          Option.map (try_pay_cost_with_avail ~pool:turn_pool avail c) ~f:(fun plan ->
            loc, c, plan, prio))
      in
      match best with
      | None -> ()
      | Some (loc, c, plan, _) ->
        apply_payment_plan ~pool:turn_pool !sources plan;
        (match loc with
         | `Hand idx -> hand := List.filteri !hand ~f:(fun i _ -> i <> idx)
         | `Cmd idx ->
           cmd_zone := List.filteri !cmd_zone ~f:(fun i _ -> i <> idx);
           commander_cast := true);
        let turn_weight = Float.of_int (6 - turn) *. 0.45 in
        if c.is_ramp && turn <= 2 then incr ramp_cast_early;
        if turn <= 3 then incr spells_cast_by_t3;
        incr spells_cast_total;
        let ramp_bonus = if c.is_ramp && turn <= 2 then 8.5 else 0.0 in
        let cmd_bonus =
          match loc with
          | `Cmd _ -> 14.0
          | `Hand _ -> 0.0
        in
        score
        := !score
           +. (Float.of_int (Int.max 1 c.mv) *. 3.2 *. turn_weight)
           +. ramp_bonus
           +. cmd_bonus;
        Option.iter
          (sim_source_of_info ~next_id ~enters_tapped:c.perm_enters_tapped c)
          ~f:(fun s -> sources := s :: !sources);
        for _ = 1 to c.draw_count do
          draw_one ()
        done;
        cast_loop ()
    in
    cast_loop ();
    if turn = 3 then mana_by_t3 := net_mana_of_sources ~pool:empty_pool !sources
  done;
  let final_mana = net_mana_of_sources ~pool:empty_pool !sources in
  (* Bonus for holding live reactive interaction when we have the colors to cast it *)
  List.iter !sources ~f:(fun s ->
    s.tapped <- false;
    s.summoning_sick <- false);
  let final_avail = snapshot_available ~pool:empty_pool !sources in
  let castable_interaction_in_hand =
    List.count !hand ~f:(fun c ->
      match c.role with
      | Counterspell | Spot_removal | Board_wipe ->
        Option.is_some (try_pay_cost_with_avail ~pool:empty_pool final_avail c)
      | _ -> false)
  in
  let interaction_bonus = Float.of_int (Int.min castable_interaction_in_hand 2) *. 4.5 in
  let mana_dev_bonus = Float.of_int (Int.min final_mana 7) *. 2.4 in
  let screw_penalty =
    if !mana_by_t3 < 2
    then -30.0
    else if !mana_by_t3 = 2 && !spells_cast_by_t3 = 0
    then -18.0
    else 0.0
  in
  let no_action_penalty =
    if !spells_cast_by_t3 = 0 && castable_interaction_in_hand = 0
    then -24.0
    else if !spells_cast_total = 0
    then -16.0
    else 0.0
  in
  let flood_penalty =
    let lands_left = List.count !hand ~f:(fun c -> c.is_land) in
    if lands_left >= 4 && !spells_cast_total <= 1 then -14.0 else 0.0
  in
  let residual_hand_bonus =
    List.fold !hand ~init:0.0 ~f:(fun acc c ->
      if c.is_land
      then acc
      else if c.mv <= final_mana + 1
      then acc +. 1.2
      else if c.mv >= final_mana + 2
      then acc -. 1.5
      else acc)
  in
  !score
  +. mana_dev_bonus
  +. interaction_bonus
  +. residual_hand_bonus
  +. screw_penalty
  +. no_action_penalty
  +. flood_penalty
;;

let synthetic_prior_deck ~(colors : Card.Color.t list) ~(target_size : int)
  : Card.Oracle_card.t list
  =
  let is_colorless = List.is_empty colors in
  let n_cols = List.length colors in
  let col_at i = List.nth_exn colors (i mod n_cols) in
  let mk_land i : Card.Oracle_card.t =
    if is_colorless
    then
      { name = sprintf "Prior Wastes %d" i
      ; mana_cost = Card.Mana_cost.zero
      ; types = [ Land ]
      ; is_legendary = false
      ; color_identity = []
      ; oracle_text = "{T}: Add {C}."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = Basic_or_dual_land []
      }
    else (
      let c = col_at i in
      { name = sprintf "Prior Land %d" i
      ; mana_cost = Card.Mana_cost.zero
      ; types = [ Land ]
      ; is_legendary = false
      ; color_identity = [ c ]
      ; oracle_text = sprintf "{T}: Add %s." (Card.Color.to_symbol c)
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = Basic_or_dual_land [ c ]
      })
  in
  let mk_rock i : Card.Oracle_card.t =
    { name = sprintf "Prior Rock %d" i
    ; mana_cost = Card.Mana_cost.make ~generic:2 []
    ; types = [ Artifact ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text =
        (if is_colorless then "{T}: Add {C}." else "{T}: Add one mana of any color.")
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Mana_rock { produces = colors; amount = 1 }
    }
  in
  let mk_spell i ~mv ~role : Card.Oracle_card.t =
    let colored = if is_colorless || mv < 1 then [] else [ col_at i ] in
    let generic = Int.max 0 (mv - List.length colored) in
    match role with
    | `Draw ->
      { name = sprintf "Prior Draw %d" i
      ; mana_cost = Card.Mana_cost.make ~generic colored
      ; types = [ Sorcery ]
      ; is_legendary = false
      ; color_identity = colored
      ; oracle_text = "Draw two cards."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = Draw_cards 2
      }
    | `Creature ->
      { name = sprintf "Prior Threat %d" i
      ; mana_cost = Card.Mana_cost.make ~generic colored
      ; types = [ Creature ]
      ; is_legendary = false
      ; color_identity = colored
      ; oracle_text = ""
      ; power = Some mv
      ; toughness = Some mv
      ; keywords = []
      ; effect_spec = Vanilla_creature
      }
  in
  let n_lands = Int.min target_size (Int.max 1 (target_size * 37 / 100)) in
  let n_rocks = Int.min (target_size - n_lands) 9 in
  let n_draws = Int.min (target_size - n_lands - n_rocks) 8 in
  let n_rest = Int.max 0 (target_size - n_lands - n_rocks - n_draws) in
  let lands = List.init n_lands ~f:mk_land in
  let rocks = List.init n_rocks ~f:mk_rock in
  let draws =
    List.init n_draws ~f:(fun i -> mk_spell i ~mv:(2 + (i mod 2)) ~role:`Draw)
  in
  let threats =
    List.init n_rest ~f:(fun i ->
      let mv =
        match i mod 6 with
        | 0 -> 2
        | 1 | 2 -> 3
        | 3 | 4 -> 4
        | _ -> 5
      in
      mk_spell i ~mv ~role:`Creature)
  in
  lands @ rocks @ draws @ threats
;;

let subtract_cards_by_name
  (deck : Card.Oracle_card.t list)
  (remove : Card.Oracle_card.t list)
  =
  let counts = String.Table.create () in
  List.iter remove ~f:(fun c ->
    Hashtbl.update counts c.name ~f:(fun prev -> Option.value prev ~default:0 + 1));
  List.filter deck ~f:(fun c ->
    match Hashtbl.find counts c.name with
    | Some n when n > 0 ->
      Hashtbl.set counts ~key:c.name ~data:(n - 1);
      false
    | _ -> true)
;;

let subtract_cards_by_role_for_synthetic
  (prior : Card.Oracle_card.t list)
  (remove : Card.Oracle_card.t list)
  =
  let remove_one_matching pred xs =
    let removed = ref false in
    let out =
      List.filter xs ~f:(fun x ->
        if (not !removed) && pred x
        then (
          removed := true;
          false)
        else true)
    in
    !removed, out
  in
  let bucket_of (o : Card.Oracle_card.t) =
    match Bot_state_eval.Card_role.classify_oracle o with
    | Land -> `Land
    | Mana_ramp -> `Ramp
    | Card_draw -> `Draw
    | _ -> `Spell
  in
  List.fold remove ~init:prior ~f:(fun deck card ->
    let b = bucket_of card in
    let ok, deck' =
      match b with
      | `Land ->
        let ok_col, d1 =
          remove_one_matching
            (fun c ->
              Card.Oracle_card.is_land c
              && List.exists c.color_identity ~f:(fun col ->
                List.mem card.color_identity col ~equal:Card.Color.equal))
            deck
        in
        if ok_col then true, d1 else remove_one_matching Card.Oracle_card.is_land deck
      | `Ramp -> remove_one_matching (fun c -> Poly.equal (bucket_of c) `Ramp) deck
      | `Draw -> remove_one_matching (fun c -> Poly.equal (bucket_of c) `Draw) deck
      | `Spell -> remove_one_matching (fun c -> Poly.equal (bucket_of c) `Spell) deck
    in
    if ok
    then deck'
    else (
      match deck' with
      | _ :: rest -> rest
      | [] -> []))
;;

let sample_k_without_replacement (rng : Splittable_random.t) (pool : 'a array) ~k
  : 'a list
  =
  let n = Array.length pool in
  let take = Int.min k n in
  if take <= 0
  then []
  else (
    let copy = Array.copy pool in
    let out = ref [] in
    for i = 0 to take - 1 do
      let j = Splittable_random.int rng ~lo:i ~hi:(n - 1) in
      let tmp = copy.(i) in
      copy.(i) <- copy.(j);
      copy.(j) <- tmp;
      out := copy.(i) :: !out
    done;
    List.rev !out)
;;

let index_combinations ~n ~k : int list list =
  let k = Int.clamp_exn k ~min:0 ~max:n in
  if k = 0
  then [ [] ]
  else (
    let out = ref [] in
    let rec go start rem acc =
      if List.length !out >= 64
      then ()
      else if rem = 0
      then out := List.rev acc :: !out
      else
        for i = start to n - rem do
          go (i + 1) (rem - 1) (i :: acc)
        done
    in
    go 0 k [];
    List.rev !out)
;;

let deduped_bottom_combos ~(hand : card_info array) ~(bottom_count : int) : int list list =
  let n = Array.length hand in
  let b = Int.clamp_exn bottom_count ~min:0 ~max:n in
  let raw_combos = index_combinations ~n ~k:b in
  (* Deduplicate bottom combinations with identical sorted bottomed card names so hands
     with repeated basics/cards never simulate identical kept hands multiple times. *)
  let seen = ref [] in
  List.filter raw_combos ~f:(fun idxs ->
    let sig_names =
      List.map idxs ~f:(fun i -> hand.(i).oracle.name) |> List.sort ~compare:String.compare
    in
    if List.mem !seen sig_names ~equal:(List.equal String.equal)
    then false
    else (
      seen := sig_names :: !seen;
      true))
;;

let eval_bottom_combo
  ~(skip_turn1_draw : bool)
  ~(num_alive_opponents : int)
  ~(hand : card_info array)
  ~(commanders : card_info list)
  ~(rollout_draws : card_info list array)
  ~(library_land_counts : int String.Map.t)
  (bottom_idxs : int list)
  : float
  =
  let n = Array.length hand in
  let bottom_set = Int.Set.of_list bottom_idxs in
  let kept = ref [] in
  let initial_library_land_counts = ref library_land_counts in
  for i = 0 to n - 1 do
    if Set.mem bottom_set i
    then (
      let c = hand.(i) in
      if c.is_land
      then
        initial_library_land_counts
        := Map.update !initial_library_land_counts c.oracle.name ~f:(fun prev ->
             Option.value prev ~default:0 + 1))
    else kept := hand.(i) :: !kept
  done;
  let kept_hand = List.rev !kept in
  let initial_library_land_counts = !initial_library_land_counts in
  let n_rollouts = Array.length rollout_draws in
  if n_rollouts = 0
  then
    simulate_hand_4_turns
      ~skip_turn1_draw
      ~num_alive_opponents
      ~kept_hand
      ~commanders
      ~draws:[]
      ~initial_library_land_counts
  else (
    let sum = ref 0.0 in
    for r = 0 to n_rollouts - 1 do
      sum
      := !sum
         +. simulate_hand_4_turns
              ~skip_turn1_draw
              ~num_alive_opponents
              ~kept_hand
              ~commanders
              ~draws:rollout_draws.(r)
              ~initial_library_land_counts
    done;
    !sum /. Float.of_int n_rollouts)
;;

let best_bottom_for_hand
  ~(skip_turn1_draw : bool)
  ~(num_alive_opponents : int)
  ~(hand : card_info array)
  ~(commanders : card_info list)
  ~(bottom_count : int)
  ~(rollout_draws : card_info list array)
  ~(library_land_counts : int String.Map.t)
  : int list * float
  =
  let combos = deduped_bottom_combos ~hand ~bottom_count in
  let best_idxs = ref [] in
  let best_ev = ref Float.neg_infinity in
  List.iter combos ~f:(fun idxs ->
    let ev =
      eval_bottom_combo
        ~skip_turn1_draw
        ~num_alive_opponents
        ~hand
        ~commanders
        ~rollout_draws
        ~library_land_counts
        idxs
    in
    if Float.(ev > !best_ev)
    then (
      best_ev := ev;
      best_idxs := idxs));
  !best_idxs, !best_ev
;;

let subtract_card_infos_by_name (deck : card_info list) (removed : card_info list)
  : card_info list
  =
  let counts =
    List.fold removed ~init:String.Map.empty ~f:(fun acc c ->
      Map.update acc c.oracle.name ~f:(fun prev -> Option.value prev ~default:0 + 1))
  in
  let rem = ref counts in
  List.filter deck ~f:(fun c ->
    match Map.find !rem c.oracle.name with
    | Some n when n > 0 ->
      rem := Map.set !rem ~key:c.oracle.name ~data:(n - 1);
      false
    | _ -> true)
;;

let deterministic_seed (view : View.Seat_view.t) ~mulligans_taken ~hand_card_ids =
  let h =
    ref (Ids.Game_id.to_int view.game_id * 1000003 lxor (Seat.to_int view.for_seat * 97))
  in
  h := !h * 31 lxor mulligans_taken;
  List.iter hand_card_ids ~f:(fun id -> h := !h * 131 lxor Ids.Card_instance_id.to_int id);
  !h
;;

(* Draw horizon: 4 natural draws + up to 8 supplemental card-draw spells. *)
let draw_prefix_len = 12

module Session = struct
  type running =
    { config : Config.t
    ; skip_turn1_draw : bool
    ; num_alive_opponents : int
    ; commanders : card_info list
    ; full_deck : card_info list
    ; full_arr : card_info array
    ; hand_arr : card_info array
    ; keep_library_land_counts : int String.Map.t
    ; keep_draws : card_info list array
    ; keep_combos : int list array
    ; next_bottom : int
    ; can_mulligan : bool
    ; mulligans_taken : int
    ; hand_len : int
    ; mull_rng : Splittable_random.t
    ; mutable keep_combo_idx : int
    ; mutable keep_done : bool
    ; mutable best_bottom_indices : int list
    ; mutable keep_ev : float
    ; mutable mull_samples_done : int
    ; mutable mull_ev_sum : float
    }

  type t = running

  let should_sample_mull (r : running) =
    r.can_mulligan
    && r.mulligans_taken < r.config.max_mulligans
    && Array.length r.full_arr >= 7
    && r.next_bottom < 7
    && r.config.mull_samples > 0
  ;;

  let create
    ?(config = Config.default)
    ?known_deck
    ?(bottomed_cards = [])
    ?next_mulligan_free
    (view : View.Seat_view.t)
    ~mulligans_taken
    ~bottom_if_keep
    ~can_mulligan
    ~hand_card_ids
    : t
    =
    let oracle_by_id =
      List.fold
        view.my_hand
        ~init:Ids.Card_instance_id.Map.empty
        ~f:(fun acc (c : View.Hand_card_view.t) ->
          Map.set acc ~key:c.instance_id ~data:c.oracle)
    in
    let dummy_card : Card.Oracle_card.t =
      { name = "Unknown"
      ; mana_cost = Card.Mana_cost.make ~generic:3 []
      ; types = [ Creature ]
      ; is_legendary = false
      ; color_identity = []
      ; oracle_text = ""
      ; power = Some 2
      ; toughness = Some 2
      ; keywords = []
      ; effect_spec = Vanilla_creature
      }
    in
    let hand_list =
      List.map hand_card_ids ~f:(fun id ->
        Map.find oracle_by_id id |> Option.value ~default:dummy_card)
    in
    let me_opt = List.find view.players ~f:(fun p -> Seat.equal p.seat view.for_seat) in
    let commanders_raw =
      Option.value_map me_opt ~default:[] ~f:(fun me ->
        List.map me.command_zone ~f:(fun c -> c.oracle))
    in
    let has_commander = not (List.is_empty commanders_raw) in
    let commander_identity =
      List.fold commanders_raw ~init:Card.Color.Set.empty ~f:(fun acc c ->
        List.fold c.color_identity ~init:acc ~f:Set.add)
    in
    let lib_count = Option.value_map me_opt ~default:92 ~f:(fun me -> me.library_count) in
    let inferred_colors =
      if has_commander
      then Set.to_list commander_identity
      else
        List.concat_map hand_list ~f:(fun o -> o.color_identity)
        |> List.dedup_and_sort ~compare:Card.Color.compare
    in
    let excluded_from_keep_draws = hand_list @ bottomed_cards in
    let full_deck_raw, remaining_library_raw =
      match known_deck with
      | Some deck when not (List.is_empty deck) ->
        deck, subtract_cards_by_name deck excluded_from_keep_draws
      | _ ->
        let full =
          synthetic_prior_deck
            ~colors:inferred_colors
            ~target_size:(Int.max 60 (lib_count + List.length hand_list))
        in
        let rem = subtract_cards_by_role_for_synthetic full excluded_from_keep_draws in
        full, rem
    in
    let deck_lands = List.filter full_deck_raw ~f:Card.Oracle_card.is_land in
    (* Precompute card_info once per distinct oracle card in this mulligan session;
       per-rollout fetch availability and depletion are tracked accurately via
       [library_land_counts] (for both keep rollouts and fresh mulligan samples). *)
    let info_cache = Hashtbl.Poly.create ~size:128 () in
    let info_of (o : Card.Oracle_card.t) : card_info =
      match Hashtbl.find info_cache o with
      | Some ci -> ci
      | None ->
        let ci = build_card_info ~commander_identity ~has_commander ~deck_lands o in
        Hashtbl.set info_cache ~key:o ~data:ci;
        ci
    in
    let hand_arr = Array.of_list_map hand_list ~f:info_of in
    let commanders = List.map commanders_raw ~f:info_of in
    let full_deck = List.map full_deck_raw ~f:info_of in
    let rem_list = List.map remaining_library_raw ~f:info_of in
    let keep_library_land_counts = land_counts_of_cards rem_list in
    let rem_arr = Array.of_list rem_list in
    let full_arr = Array.of_list full_deck in
    let seed = deterministic_seed view ~mulligans_taken ~hand_card_ids in
    let rng = Splittable_random.of_int seed in
    let keep_draws =
      Array.init config.keep_rollouts ~f:(fun _ ->
        sample_k_without_replacement rng rem_arr ~k:draw_prefix_len)
    in
    let keep_combos =
      deduped_bottom_combos ~hand:hand_arr ~bottom_count:bottom_if_keep |> Array.of_list
    in
    let alive_players =
      let n = List.count view.players ~f:(fun p -> p.alive && p.life > 0) in
      if n > 0 then n else Int.max 2 (List.length view.players)
    in
    let num_alive_opponents = Int.max 1 (alive_players - 1) in
    let skip_turn1_draw =
      alive_players <= 2 && Seat.equal view.for_seat view.active_seat
    in
    let is_next_free = Option.value next_mulligan_free ~default:(mulligans_taken = 0) in
    let already_bottomed = Int.max 0 (7 - List.length hand_card_ids) in
    let next_bottom =
      if is_next_free
      then already_bottomed + bottom_if_keep
      else already_bottomed + bottom_if_keep + 1
    in
    let mull_rng = Splittable_random.split rng in
    { config
    ; skip_turn1_draw
    ; num_alive_opponents
    ; commanders
    ; full_deck
    ; full_arr
    ; hand_arr
    ; keep_library_land_counts
    ; keep_draws
    ; keep_combos
    ; next_bottom
    ; can_mulligan
    ; mulligans_taken
    ; hand_len = List.length hand_card_ids
    ; mull_rng
    ; keep_combo_idx = 0
    ; keep_done = Array.length keep_combos = 0
    ; best_bottom_indices = []
    ; keep_ev = Float.neg_infinity
    ; mull_samples_done = 0
    ; mull_ev_sum = 0.0
    }
  ;;

  let is_done (r : t) =
    r.keep_done
    && ((not (should_sample_mull r)) || r.mull_samples_done >= r.config.mull_samples)
  ;;

  let step_batch (r : t) ~max_samples =
    if not r.keep_done
    then (
      let n_combos = Array.length r.keep_combos in
      let chunk = Int.max 1 (max_samples * 2) in
      let stop = Int.min n_combos (r.keep_combo_idx + chunk) in
      while r.keep_combo_idx < stop do
        let idxs = r.keep_combos.(r.keep_combo_idx) in
        let ev =
          eval_bottom_combo
            ~skip_turn1_draw:r.skip_turn1_draw
            ~num_alive_opponents:r.num_alive_opponents
            ~hand:r.hand_arr
            ~commanders:r.commanders
            ~rollout_draws:r.keep_draws
            ~library_land_counts:r.keep_library_land_counts
            idxs
        in
        if Float.(ev > r.keep_ev)
        then (
          r.keep_ev <- ev;
          r.best_bottom_indices <- idxs);
        r.keep_combo_idx <- r.keep_combo_idx + 1
      done;
      if r.keep_combo_idx >= n_combos then r.keep_done <- true)
    else if should_sample_mull r
    then (
      let to_run =
        Int.min (Int.max 0 max_samples) (r.config.mull_samples - r.mull_samples_done)
      in
      for _ = 1 to to_run do
        let sampled =
          sample_k_without_replacement r.mull_rng r.full_arr ~k:(7 + draw_prefix_len)
        in
        let fresh_hand_list = List.take sampled 7 in
        let fresh_hand = Array.of_list fresh_hand_list in
        let tail = List.drop sampled 7 in
        let fresh_rem_list = subtract_card_infos_by_name r.full_deck fresh_hand_list in
        let fresh_library_land_counts = land_counts_of_cards fresh_rem_list in
        let fresh_rem =
          if r.config.rollouts_per_mull_sample > 1
          then Array.of_list fresh_rem_list
          else [||]
        in
        let sample_draws =
          Array.init r.config.rollouts_per_mull_sample ~f:(fun i ->
            if i = 0
            then tail
            else sample_k_without_replacement r.mull_rng fresh_rem ~k:draw_prefix_len)
        in
        let _, ev =
          best_bottom_for_hand
            ~skip_turn1_draw:r.skip_turn1_draw
            ~num_alive_opponents:r.num_alive_opponents
            ~hand:fresh_hand
            ~commanders:r.commanders
            ~bottom_count:r.next_bottom
            ~rollout_draws:sample_draws
            ~library_land_counts:fresh_library_land_counts
        in
        r.mull_ev_sum <- r.mull_ev_sum +. ev;
        r.mull_samples_done <- r.mull_samples_done + 1
      done)
  ;;

  let finish_evaluation (r : t) : Hand_evaluation.t =
    while not (is_done r) do
      step_batch r ~max_samples:(Int.max 1 r.config.mull_samples)
    done;
    let expected_mull_ev =
      if (not (should_sample_mull r)) || r.mull_samples_done = 0
      then Float.neg_infinity
      else r.mull_ev_sum /. Float.of_int r.mull_samples_done
    in
    let should_keep =
      (not r.can_mulligan)
      || r.mulligans_taken >= r.config.max_mulligans
      || Float.(r.keep_ev >= expected_mull_ev -. 0.5)
    in
    { Hand_evaluation.keep_ev = r.keep_ev
    ; best_bottom_indices = r.best_bottom_indices
    ; expected_mull_ev
    ; should_keep
    }
  ;;

  let finish_action (r : t) stage : Action.t =
    let eval = finish_evaluation r in
    match stage with
    | `Keep_or_mull ->
      Action.Choose_option_indices [ (if eval.should_keep then 0 else 1) ]
    | `Bottom n ->
      let n_clamped = Int.clamp_exn n ~min:0 ~max:r.hand_len in
      let chosen =
        if List.length eval.best_bottom_indices = n_clamped
        then eval.best_bottom_indices
        else List.init n_clamped ~f:Fn.id
      in
      Action.Choose_option_indices chosen
  ;;
end

let evaluate_opening_hand
  ?(config = Config.default)
  ?known_deck
  ?(bottomed_cards = [])
  ?next_mulligan_free
  (view : View.Seat_view.t)
  ~mulligans_taken
  ~bottom_if_keep
  ~can_mulligan
  ~hand_card_ids
  : Hand_evaluation.t
  =
  let sess =
    Session.create
      ~config
      ?known_deck
      ~bottomed_cards
      ?next_mulligan_free
      view
      ~mulligans_taken
      ~bottom_if_keep
      ~can_mulligan
      ~hand_card_ids
  in
  Session.finish_evaluation sess
;;

let decide_opening_hand
  ?(config = Config.default)
  ?known_deck
  ?(bottomed_cards = [])
  ?next_mulligan_free
  (view : View.Seat_view.t)
  ~mulligans_taken
  ~bottom_if_keep
  ~can_mulligan
  ~hand_card_ids
  stage
  : Action.t
  =
  let bottom_if_keep, can_mulligan, next_mulligan_free =
    match stage with
    | `Keep_or_mull -> bottom_if_keep, can_mulligan, next_mulligan_free
    | `Bottom n -> n, false, Some false
  in
  let sess =
    Session.create
      ~config
      ?known_deck
      ~bottomed_cards
      ?next_mulligan_free
      view
      ~mulligans_taken
      ~bottom_if_keep
      ~can_mulligan
      ~hand_card_ids
  in
  Session.finish_action sess stage
;;

module For_testing = struct
  let can_pay_from_oracles ?commander_identity oracles cost =
    let has_commander, commander_identity =
      match commander_identity with
      | Some cols -> true, cols
      | None -> false, Card.Color.Set.empty
    in
    let sources =
      List.filter_mapi oracles ~f:(fun i o ->
        Bot_belief.mana_source_of_oracle
          ~source_id:(Ids.Card_instance_id.of_int (i + 1))
          ~commander_identity
          ~has_commander
          o)
    in
    Option.is_some
      (Cr_mana.solve_payment
         ~pool:(Cr_types.Mana_pool.empty ())
         ~sources
         ~cost:(Cr_types.Cr_mana_cost.of_protocol cost)
         ())
  ;;

  let check_payment_equivalence ?commander_identity ?followup oracles cost =
    let has_commander, commander_identity =
      match commander_identity with
      | Some cols -> true, cols
      | None -> false, Card.Color.Set.empty
    in
    let mk_sources () =
      let next_id = ref 1 in
      List.filter_map oracles ~f:(fun o ->
        let info = build_card_info ~commander_identity ~has_commander o in
        Option.map (sim_source_of_info ~next_id ~enters_tapped:false info) ~f:(fun s ->
          s.summoning_sick <- false;
          s))
    in
    let dummy_card (mc : Card.Mana_cost.t) : card_info =
      let o : Card.Oracle_card.t =
        { name = "Probe"
        ; mana_cost = mc
        ; types = [ Sorcery ]
        ; is_legendary = false
        ; color_identity = []
        ; oracle_text = ""
        ; power = None
        ; toughness = None
        ; keywords = []
        ; effect_spec = External
        }
      in
      build_card_info ~commander_identity ~has_commander o
    in
    let ids_of_sim_payment =
      Option.map ~f:(function
        | Tap_simple tapped ->
          List.map tapped ~f:(fun s -> Ids.Card_instance_id.to_int s.mana_source.source_id)
          |> List.sort ~compare:Int.compare
        | Full_plan p ->
          List.map p.activations ~f:(fun a -> Ids.Card_instance_id.to_int a.source_id)
          |> List.sort ~compare:Int.compare)
    in
    let ids_of_plan =
      Option.map ~f:(fun (p : Cr_mana.Payment_plan.t) ->
        List.map p.activations ~f:(fun a -> Ids.Card_instance_id.to_int a.source_id)
        |> List.sort ~compare:Int.compare)
    in
    let c_info = dummy_card cost in
    let fast_sources = mk_sources () in
    let fast_pool = Cr_types.Mana_pool.empty () in
    let fast_plan = try_pay_cost ~pool:fast_pool fast_sources c_info in
    let fast_followup =
      match fast_plan, followup with
      | Some p, Some fu ->
        apply_payment_plan ~pool:fast_pool fast_sources p;
        Option.is_some (try_pay_cost ~pool:fast_pool fast_sources (dummy_card fu))
      | Some _, None -> true
      | None, _ -> false
    in
    let ref_sources = mk_sources () in
    let ref_pool = Cr_types.Mana_pool.empty () in
    let ref_plan =
      Cr_mana.solve_payment
        ~pool:ref_pool
        ~sources:(List.map ref_sources ~f:(fun s -> s.mana_source))
        ~cost:c_info.cr_cost
        ()
    in
    let ref_followup =
      match ref_plan, followup with
      | Some p, Some fu ->
        apply_payment_plan ~pool:ref_pool ref_sources (Full_plan p);
        let rem =
          List.filter_map ref_sources ~f:(fun s ->
            Option.some_if (source_available s) s.mana_source)
        in
        Option.is_some
          (Cr_mana.solve_payment
             ~pool:ref_pool
             ~sources:rem
             ~cost:(Cr_types.Cr_mana_cost.of_protocol fu)
             ())
      | Some _, None -> true
      | None, _ -> false
    in
    ids_of_sim_payment fast_plan, ids_of_plan ref_plan, fast_followup, ref_followup
  ;;

  let card_info_summary
    ?(commander_identity = Card.Color.Set.empty)
    ?(deck_lands = [])
    (o : Card.Oracle_card.t)
    =
    let has_commander = not (Set.is_empty commander_identity) in
    let ci = build_card_info ~commander_identity ~has_commander ~deck_lands o in
    ci.prio_hand, ci.mana_colors, not (List.is_empty ci.mana_modes)
  ;;

  let land_enters_tapped
    ~controlled_lands
    ~controlled_basic_types
    ~controlled_basic_land_count
    ~num_alive_opponents
    ~turn
    ?(deck_lands = [])
    (o : Card.Oracle_card.t)
    =
    let ci =
      build_card_info
        ~commander_identity:Card.Color.Set.empty
        ~has_commander:false
        ~deck_lands
        o
    in
    land_enters_tapped_fast
      ~controlled_lands
      ~controlled_basic_types
      ~controlled_basic_land_count
      ~num_alive_opponents
      ~turn
      ci
  ;;
end
