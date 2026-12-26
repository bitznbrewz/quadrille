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

let contains_sub ~sub text = String.is_substring text ~substring:sub

type sim_source =
  { mana_source : Cr_mana.Mana_source.t
  ; mutable tapped : bool
  ; mutable summoning_sick : bool
  ; mutable sacrificed : bool
  }

let sim_source_of_oracle
  ~next_id
  ~commander_identity
  ~has_commander
  ~enters_tapped
  (o : Card.Oracle_card.t)
  : sim_source option
  =
  let id = Ids.Card_instance_id.of_int !next_id in
  incr next_id;
  Option.map
    (Bot_belief.mana_source_of_oracle ~source_id:id ~commander_identity ~has_commander o)
    ~f:(fun mana_source ->
      let is_creature = Card.Oracle_card.is_creature o in
      let has_haste = List.mem o.keywords Haste ~equal:Card.Keyword.equal in
      { mana_source
      ; tapped = enters_tapped
      ; summoning_sick = is_creature && not has_haste
      ; sacrificed = false
      })
;;

let source_available (s : sim_source) =
  (not s.sacrificed) && (not s.tapped) && not s.summoning_sick
;;

let colors_of_mana_source (src : Cr_mana.Mana_source.t) : Card.Color.t list =
  let sym_col = function
    | Cr_types.Mana_symbol.Color c -> Some c
    | Colorless -> None
  in
  List.concat_map src.modes ~f:(function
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

let net_mana_of_sources ~(pool : Cr_types.Mana_pool.t) (sources : sim_source list) =
  let active =
    List.filter_map sources ~f:(fun s -> Option.some_if (not s.sacrificed) s.mana_source)
  in
  Cr_mana.total_available_mana ~pool ~sources:active
;;

let try_pay_cost
  ~(pool : Cr_types.Mana_pool.t)
  (sources : sim_source list)
  (cost : Card.Mana_cost.t)
  : Cr_mana.Payment_plan.t option
  =
  let avail =
    List.filter_map sources ~f:(fun s ->
      Option.some_if (source_available s) s.mana_source)
  in
  Cr_mana.solve_payment
    ~pool
    ~sources:avail
    ~cost:(Cr_types.Cr_mana_cost.of_protocol cost)
    ()
;;

let apply_payment_plan
  ~(pool : Cr_types.Mana_pool.t)
  (sources : sim_source list)
  (plan : Cr_mana.Payment_plan.t)
  =
  List.iter plan.pool_spent ~f:(fun sym ->
    ignore (Cr_types.Mana_pool.spend pool sym 1 : bool));
  let by_id =
    List.fold sources ~init:Ids.Card_instance_id.Map.empty ~f:(fun acc s ->
      Map.set acc ~key:s.mana_source.source_id ~data:s)
  in
  List.iter plan.activations ~f:(fun act ->
    Option.iter (Map.find by_id act.source_id) ~f:(fun s ->
      (match act.tap_cost with
       | Tap_symbol | Tap_and_remove _ | Tap_without_symbol -> s.tapped <- true
       | No_tap -> ());
      if act.sacrifice_self then s.sacrificed <- true));
  List.iter plan.leftover_to_pool ~f:(fun sym -> Cr_types.Mana_pool.add pool sym 1)
;;

let spell_goldfish_priority
  ~commander_identity
  ~has_commander
  (o : Card.Oracle_card.t)
  ~is_commander
  =
  let mv = Card.Oracle_card.mana_value o in
  let role = Bot_state_eval.Card_role.classify_oracle o in
  let dummy_id = Ids.Card_instance_id.of_int 0 in
  let has_mana_ability () =
    Option.is_some
      (Bot_belief.mana_source_of_oracle
         ~source_id:dummy_id
         ~commander_identity
         ~has_commander
         o)
  in
  let role_prio =
    match role with
    | Mana_ramp -> 100 - (mv * 8)
    | Card_draw -> 75 - (mv * 3)
    | Creature_threat when has_mana_ability () -> 95 - (mv * 8)
    | Creature_threat | Noncreature_engine -> 45 + (mv * 4)
    | Spot_removal | Counterspell | Direct_burn | Board_wipe | Combat_pump | Utility ->
      25 + (mv * 2)
    | Land -> 0
  in
  role_prio + if is_commander then 30 else 0
;;

let draw_count_of_spell (o : Card.Oracle_card.t) =
  match o.effect_spec with
  | Draw_cards n | Etb_draw n -> Int.max 0 n
  | _ ->
    let txt = String.lowercase o.oracle_text in
    if contains_sub txt ~sub:"draw three" || contains_sub txt ~sub:"draw 3"
    then 3
    else if contains_sub txt ~sub:"draw two" || contains_sub txt ~sub:"draw 2"
    then 2
    else if contains_sub txt ~sub:"draw a card"
    then 1
    else 0
;;

(* Fast 4-turn solitaire goldfish rollout for a kept hand + commanders + draw queue,
   backed by [Cr_mana.solve_payment] (chained Signets, leftover floating mana, exact color
   fixing, and [Cr_card_dsl] mana definitions). *)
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

let simulate_hand_4_turns
  ~(commander_identity : Card.Color.Set.t)
  ~(has_commander : bool)
  ~(skip_turn1_draw : bool)
  ~(num_alive_opponents : int)
  ~(kept_hand : Card.Oracle_card.t list)
  ~(commanders : Card.Oracle_card.t list)
  ~(draws : Card.Oracle_card.t list)
  : float
  =
  let hand = ref kept_hand in
  let cmd_zone = ref commanders in
  let draw_pile = ref draws in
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
      Bot_belief.enters_tapped_in_context
        ~controlled_lands:!lands_played
        ~controlled_basic_types:!basic_types_in_play
        ~controlled_basic_land_count:!basic_lands_in_play
        ~num_alive_opponents
        ~turn
        ~life:40
        l
    in
    (* 1. Choose best land to play this turn: prioritize missing colors required by hand /
          commander, then untapped vs tapped sequencing. *)
    let needed_colors =
      List.concat_map (!hand @ !cmd_zone) ~f:(fun c ->
        if Card.Oracle_card.is_land c then [] else c.mana_cost.colored)
    in
    let lands_in_hand = List.filter !hand ~f:Card.Oracle_card.is_land in
    (match lands_in_hand with
     | [] -> ()
     | _ ->
       let have_play_this_turn =
         let cur_mana = net_mana_of_sources ~pool:turn_pool !sources + 1 in
         List.exists (!hand @ !cmd_zone) ~f:(fun c ->
           (not (Card.Oracle_card.is_land c)) && Card.Oracle_card.mana_value c <= cur_mana)
       in
       let produced_counts =
         List.fold !sources ~init:Card.Color.Map.empty ~f:(fun acc s ->
           if s.sacrificed
           then acc
           else
             List.fold (colors_of_mana_source s.mana_source) ~init:acc ~f:(fun m c ->
               Map.update m c ~f:(fun prev -> Option.value prev ~default:0 + 1)))
       in
       let max_needed_per_color =
         List.fold (!hand @ !cmd_zone) ~init:Card.Color.Map.empty ~f:(fun acc c ->
           if Card.Oracle_card.is_land c
           then acc
           else (
             let per_card =
               List.fold c.mana_cost.colored ~init:Card.Color.Map.empty ~f:(fun m col ->
                 Map.update m col ~f:(fun prev -> Option.value prev ~default:0 + 1))
             in
             Map.fold per_card ~init:acc ~f:(fun ~key:col ~data:req m ->
               Map.update m col ~f:(fun prev ->
                 Int.max req (Option.value prev ~default:0)))))
       in
       let dummy_id = Ids.Card_instance_id.of_int 0 in
       let score_land (l : Card.Oracle_card.t) =
         let et = land_etb_tapped l in
         let src_opt =
           Bot_belief.mana_source_of_oracle
             ~source_id:dummy_id
             ~commander_identity
             ~has_commander
             l
         in
         let cols = Option.value_map src_opt ~default:[] ~f:colors_of_mana_source in
         let dead_penalty = if Option.is_none src_opt then -50 else 0 in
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
            if (not !removed) && Card.Oracle_card.equal c best_land
            then (
              removed := true;
              false)
            else true);
       let et = land_etb_tapped best_land in
       incr lands_played;
       basic_types_in_play := basic_land_types_of_oracle best_land @ !basic_types_in_play;
       if is_basic_land_oracle best_land then incr basic_lands_in_play;
       Option.iter
         (sim_source_of_oracle
            ~next_id
            ~commander_identity
            ~has_commander
            ~enters_tapped:et
            best_land)
         ~f:(fun s -> sources := s :: !sources));
    (* 2. Greedily cast playable spells in priority order (ramp -> draw -> commander ->
       threats), preserving leftover floating mana within the turn. *)
    let rec cast_loop () =
      let hand_cands =
        List.filter_mapi !hand ~f:(fun i o ->
          if Card.Oracle_card.is_land o
          then None
          else (
            match Bot_state_eval.Card_role.classify_oracle o with
            | Counterspell | Board_wipe -> None
            | _ ->
              Option.map
                (try_pay_cost ~pool:turn_pool !sources o.mana_cost)
                ~f:(fun plan ->
                  ( `Hand i
                  , o
                  , plan
                  , spell_goldfish_priority
                      ~commander_identity
                      ~has_commander
                      o
                      ~is_commander:false ))))
      in
      let cmd_cands =
        List.filter_mapi !cmd_zone ~f:(fun i o ->
          Option.map (try_pay_cost ~pool:turn_pool !sources o.mana_cost) ~f:(fun plan ->
            ( `Cmd i
            , o
            , plan
            , spell_goldfish_priority
                ~commander_identity
                ~has_commander
                o
                ~is_commander:true )))
      in
      let best =
        List.max_elt (hand_cands @ cmd_cands) ~compare:(fun (_, _, _, p1) (_, _, _, p2) ->
          Int.compare p1 p2)
      in
      match best with
      | None -> ()
      | Some (loc, o, plan, _) ->
        apply_payment_plan ~pool:turn_pool !sources plan;
        (match loc with
         | `Hand idx -> hand := List.filteri !hand ~f:(fun i _ -> i <> idx)
         | `Cmd idx ->
           cmd_zone := List.filteri !cmd_zone ~f:(fun i _ -> i <> idx);
           commander_cast := true);
        let mv = Card.Oracle_card.mana_value o in
        let turn_weight = Float.of_int (6 - turn) *. 0.45 in
        let role = Bot_state_eval.Card_role.classify_oracle o in
        let is_ramp =
          let dummy_id = Ids.Card_instance_id.of_int 0 in
          Bot_state_eval.Card_role.equal role Mana_ramp
          || (Card.Oracle_card.is_creature o
              && Option.is_some
                   (Bot_belief.mana_source_of_oracle
                      ~source_id:dummy_id
                      ~commander_identity
                      ~has_commander
                      o))
        in
        if is_ramp && turn <= 2 then incr ramp_cast_early;
        if turn <= 3 then incr spells_cast_by_t3;
        incr spells_cast_total;
        let ramp_bonus = if is_ramp && turn <= 2 then 8.5 else 0.0 in
        let cmd_bonus =
          match loc with
          | `Cmd _ -> 14.0
          | `Hand _ -> 0.0
        in
        score
        := !score
           +. (Float.of_int (Int.max 1 mv) *. 3.2 *. turn_weight)
           +. ramp_bonus
           +. cmd_bonus;
        let perm_et =
          let txt = String.lowercase o.oracle_text in
          contains_sub txt ~sub:"enters tapped"
          || contains_sub txt ~sub:"enters the battlefield tapped"
        in
        Option.iter
          (sim_source_of_oracle
             ~next_id
             ~commander_identity
             ~has_commander
             ~enters_tapped:perm_et
             o)
          ~f:(fun s -> sources := s :: !sources);
        let dc = draw_count_of_spell o in
        for _ = 1 to dc do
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
  let castable_interaction_in_hand =
    List.count !hand ~f:(fun o ->
      match Bot_state_eval.Card_role.classify_oracle o with
      | Counterspell | Spot_removal | Board_wipe ->
        Option.is_some (try_pay_cost ~pool:empty_pool !sources o.mana_cost)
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
    let lands_left = List.count !hand ~f:Card.Oracle_card.is_land in
    if lands_left >= 4 && !spells_cast_total <= 1 then -14.0 else 0.0
  in
  let residual_hand_bonus =
    List.fold !hand ~init:0.0 ~f:(fun acc o ->
      if Card.Oracle_card.is_land o
      then acc
      else (
        let mv = Card.Oracle_card.mana_value o in
        if mv <= final_mana + 1
        then acc +. 1.2
        else if mv >= final_mana + 2
        then acc -. 1.5
        else acc))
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

let best_bottom_for_hand
  ~(commander_identity : Card.Color.Set.t)
  ~(has_commander : bool)
  ~(skip_turn1_draw : bool)
  ~(num_alive_opponents : int)
  ~(hand : Card.Oracle_card.t array)
  ~(commanders : Card.Oracle_card.t list)
  ~(bottom_count : int)
  ~(rollout_draws : Card.Oracle_card.t list array)
  : int list * float
  =
  let n = Array.length hand in
  let b = Int.clamp_exn bottom_count ~min:0 ~max:n in
  let raw_combos = index_combinations ~n ~k:b in
  (* Deduplicate bottom combinations with identical sorted bottomed card names so hands
     with repeated basics/cards never simulate identical kept hands multiple times. *)
  let combos =
    let seen = ref [] in
    List.filter raw_combos ~f:(fun idxs ->
      let sig_names =
        List.map idxs ~f:(fun i -> hand.(i).name) |> List.sort ~compare:String.compare
      in
      if List.mem !seen sig_names ~equal:(List.equal String.equal)
      then false
      else (
        seen := sig_names :: !seen;
        true))
  in
  let n_rollouts = Array.length rollout_draws in
  let eval_combo bottom_idxs =
    let bottom_set = Int.Set.of_list bottom_idxs in
    let kept = ref [] in
    for i = 0 to n - 1 do
      if not (Set.mem bottom_set i) then kept := hand.(i) :: !kept
    done;
    let kept_hand = List.rev !kept in
    if n_rollouts = 0
    then
      simulate_hand_4_turns
        ~commander_identity
        ~has_commander
        ~skip_turn1_draw
        ~num_alive_opponents
        ~kept_hand
        ~commanders
        ~draws:[]
    else (
      let sum = ref 0.0 in
      for r = 0 to n_rollouts - 1 do
        sum
        := !sum
           +. simulate_hand_4_turns
                ~commander_identity
                ~has_commander
                ~skip_turn1_draw
                ~num_alive_opponents
                ~kept_hand
                ~commanders
                ~draws:rollout_draws.(r)
      done;
      !sum /. Float.of_int n_rollouts)
  in
  let best_idxs = ref [] in
  let best_ev = ref Float.neg_infinity in
  List.iter combos ~f:(fun idxs ->
    let ev = eval_combo idxs in
    if Float.(ev > !best_ev)
    then (
      best_ev := ev;
      best_idxs := idxs));
  !best_idxs, !best_ev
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
    ; commander_identity : Card.Color.Set.t
    ; has_commander : bool
    ; skip_turn1_draw : bool
    ; num_alive_opponents : int
    ; commanders : Card.Oracle_card.t list
    ; full_deck : Card.Oracle_card.t list
    ; full_arr : Card.Oracle_card.t array
    ; hand_arr : Card.Oracle_card.t array
    ; keep_draws : Card.Oracle_card.t list array
    ; bottom_if_keep : int
    ; next_bottom : int
    ; can_mulligan : bool
    ; mulligans_taken : int
    ; hand_len : int
    ; mull_rng : Splittable_random.t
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
    let hand_arr = Array.of_list hand_list in
    let me_opt = List.find view.players ~f:(fun p -> Seat.equal p.seat view.for_seat) in
    let commanders =
      Option.value_map me_opt ~default:[] ~f:(fun me ->
        List.map me.command_zone ~f:(fun c -> c.oracle))
    in
    let has_commander = not (List.is_empty commanders) in
    let commander_identity =
      List.fold commanders ~init:Card.Color.Set.empty ~f:(fun acc c ->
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
    let full_deck, remaining_library =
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
    let rem_arr = Array.of_list remaining_library in
    let full_arr = Array.of_list full_deck in
    let seed = deterministic_seed view ~mulligans_taken ~hand_card_ids in
    let rng = Splittable_random.of_int seed in
    let keep_draws =
      Array.init config.keep_rollouts ~f:(fun _ ->
        sample_k_without_replacement rng rem_arr ~k:draw_prefix_len)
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
    ; commander_identity
    ; has_commander
    ; skip_turn1_draw
    ; num_alive_opponents
    ; commanders
    ; full_deck
    ; full_arr
    ; hand_arr
    ; keep_draws
    ; bottom_if_keep
    ; next_bottom
    ; can_mulligan
    ; mulligans_taken
    ; hand_len = List.length hand_card_ids
    ; mull_rng
    ; keep_done = false
    ; best_bottom_indices = []
    ; keep_ev = 0.0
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
      let idxs, ev =
        best_bottom_for_hand
          ~commander_identity:r.commander_identity
          ~has_commander:r.has_commander
          ~skip_turn1_draw:r.skip_turn1_draw
          ~num_alive_opponents:r.num_alive_opponents
          ~hand:r.hand_arr
          ~commanders:r.commanders
          ~bottom_count:r.bottom_if_keep
          ~rollout_draws:r.keep_draws
      in
      r.best_bottom_indices <- idxs;
      r.keep_ev <- ev;
      r.keep_done <- true)
    else if should_sample_mull r
    then (
      let to_run =
        Int.min (Int.max 0 max_samples) (r.config.mull_samples - r.mull_samples_done)
      in
      for _ = 1 to to_run do
        let sampled =
          sample_k_without_replacement r.mull_rng r.full_arr ~k:(7 + draw_prefix_len)
        in
        let fresh_hand = Array.of_list (List.take sampled 7) in
        let tail = List.drop sampled 7 in
        let fresh_rem =
          if r.config.rollouts_per_mull_sample > 1
          then
            subtract_cards_by_name r.full_deck (Array.to_list fresh_hand) |> Array.of_list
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
            ~commander_identity:r.commander_identity
            ~has_commander:r.has_commander
            ~skip_turn1_draw:r.skip_turn1_draw
            ~num_alive_opponents:r.num_alive_opponents
            ~hand:fresh_hand
            ~commanders:r.commanders
            ~bottom_count:r.next_bottom
            ~rollout_draws:sample_draws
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
end
