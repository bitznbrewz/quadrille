(** Multiplayer-ready game state for Commander (EDH) simulations, built with
    Jane Street's [Core] and [Splittable_random]. *)

open! Core

module Player_id = Int

module Phase = struct
  type t =
    | Untap
    | Upkeep
    | Draw
    | Main1
    | Combat
    | Main2
    | End
  [@@deriving sexp, compare, equal]
end

module Permanent = struct
  type t = {
    instance_id : int;
    card : Card.t;
    tapped : bool;
    summoning_sick : bool;
    turn_entered : int;
    controller : Player_id.t;
    owner : Player_id.t;
  }
  [@@deriving sexp, compare, equal]
end

module Player = struct
  type t = {
    id : Player_id.t;
    name : string;
    commander_name : string;
    library : Card.t list;
    hand : Card.t list;
    graveyard : Card.t list;
    exile : Card.t list;
    command_zone : Card.t list;
    commander_tax : int;
    commander_casts : int;
    mana_pool : Mana.Pool.t;
    life : int;
    lands_played_this_turn : int;
    mulligans_taken : int;
  }
  [@@deriving sexp, compare, equal]
end

type t = {
  players : Player.t array;
  active_player : Player_id.t;
  turn_order : Player_id.t list;
  battlefield : Permanent.t list;
  turn_number : int;
  phase : Phase.t;
  rng_seed : int;
  rng : (Splittable_random.t[@sexp.opaque]);
  next_instance_id : int;
  priority_tutor_targets : string list list;
}
[@@deriving sexp_of]

let shuffle_list rng xs =
  match xs with
  | [] | [ _ ] -> xs
  | first :: _ ->
      let len = List.length xs in
      let local_ arr = Array.create_local ~len (Modes.Global.wrap first) in
      let rec fill i = function
        | [] -> ()
        | x :: tl ->
            arr.(i) <- Modes.Global.wrap x;
            fill (i + 1) tl
      in
      fill 0 xs;
      for i = len - 1 downto 1 do
        let j = Splittable_random.int rng ~lo:0 ~hi:i in
        let tmp = arr.(i) in
        arr.(i) <- arr.(j);
        arr.(j) <- tmp
      done;
      let rec to_list i acc =
        if i < 0 then acc else to_list (i - 1) ((arr.(i)).global :: acc)
      in
      (to_list (len - 1) []) [@nontail]

let make_player ~id ~starting_life (deck : Deck.t) : Player.t =
  {
    id;
    name = deck.name;
    commander_name = deck.commander.name;
    library = deck.mainboard;
    hand = [];
    graveyard = [];
    exile = [];
    command_zone = [ deck.commander ];
    commander_tax = 0;
    commander_casts = 0;
    mana_pool = Mana.Pool.empty;
    life = starting_life;
    lands_played_this_turn = 0;
    mulligans_taken = 0;
  }

let init_multiplayer ~seed ?(starting_life = 40) ?(priority_tutor_targets = []) decks =
  if List.is_empty decks then
    invalid_arg "Game_state.init_multiplayer: empty decks list";
  let rng = Splittable_random.of_int seed in
  let players =
    List.mapi decks ~f:(fun id deck ->
        let p = make_player ~id ~starting_life deck in
        { p with library = shuffle_list rng p.library })
    |> Array.of_list
  in
  let turn_order = List.init (Array.length players) ~f:Fn.id in
  {
    players;
    active_player = 0;
    turn_order;
    battlefield = [];
    turn_number = 0;
    phase = Untap;
    rng_seed = seed;
    rng;
    next_instance_id = 1;
    priority_tutor_targets;
  }

let init_solitaire ~seed ?(starting_life = 40) ?(priority_tutor_targets = []) deck =
  init_multiplayer ~seed ~starting_life ~priority_tutor_targets [ deck ]

(* === Player / zone accessors === *)

let player state pid = state.players.(pid)
let active_player_state state = state.players.(state.active_player)

let update_player state pid ~f =
  let players = Array.copy state.players in
  players.(pid) <- f players.(pid);
  { state with players }

let player_permanents state pid =
  List.filter state.battlefield ~f:(fun perm -> Player_id.equal perm.controller pid)

let player_lands state pid =
  List.filter state.battlefield ~f:(fun perm ->
      Player_id.equal perm.controller pid && Card.is_land perm.card)

let max_lands_per_turn state pid =
  let rec loop acc = function
    | [] -> 1 + acc
    | (perm : Permanent.t) :: tl ->
        if Player_id.equal perm.controller pid then
          loop (acc + Card.extra_land_drops perm.card) tl
        else loop acc tl
  in
  loop 0 state.battlefield

let can_play_land state pid =
  let p = player state pid in
  p.lands_played_this_turn < max_lands_per_turn state pid

let commander_on_battlefield state pid =
  let p = player state pid in
  List.exists state.battlefield ~f:(fun perm ->
      Player_id.equal perm.controller pid
      && String.equal perm.card.name p.commander_name)

(* === Library & hand operations === *)

let shuffle_library state pid =
  update_player state pid ~f:(fun p ->
      { p with library = shuffle_list state.rng p.library })

let draw_one state pid =
  let p = player state pid in
  match p.library with
  | [] -> state
  | top :: rest ->
      update_player state pid ~f:(fun pl ->
          { pl with library = rest; hand = pl.hand @ [ top ] })

let draw_cards state pid n =
  let rec loop st k =
    if k <= 0 then st else loop (draw_one st pid) (k - 1)
  in
  loop state n

let return_hand_to_library_and_shuffle state pid =
  update_player state pid ~f:(fun p ->
      let combined = p.hand @ p.library in
      { p with hand = []; library = shuffle_list state.rng combined })

let remove_index target_idx xs =
  let rec loop i acc = function
    | [] -> List.rev acc
    | _ :: tl when Int.equal i target_idx -> List.rev_append acc tl
    | x :: tl -> loop (i + 1) (x :: acc) tl
  in
  loop 0 [] xs

let remove_indices indices xs =
  match indices with
  | [] -> (xs, [])
  | _ ->
      let len = List.length xs in
      let local_ mark = Array.create_local ~len false in
      List.iter indices ~f:(fun idx ->
          if idx >= 0 && idx < len then mark.(idx) <- true);
      let rec partition i kept removed = function
        | [] -> (List.rev kept, List.rev removed)
        | x :: tl ->
            if mark.(i) then partition (i + 1) kept (x :: removed) tl
            else partition (i + 1) (x :: kept) removed tl
      in
      (partition 0 [] [] xs) [@nontail]

let put_hand_indices_on_bottom state pid indices =
  update_player state pid ~f:(fun p ->
      let kept, bottomed = remove_indices indices p.hand in
      { p with hand = kept; library = p.library @ bottomed })

(* === Mana source modeling === *)

let permanent_can_tap_now (perm : Permanent.t) =
  (not perm.tapped)
  && ((not perm.summoning_sick)
     || (not (Card.is_creature perm.card))
     || Card.has_haste perm.card)

let permanent_can_tap_for_mana (perm : Permanent.t) =
  permanent_can_tap_now perm && Card.is_mana_producer perm.card

let perm_has_choice_mana (perm : Permanent.t) =
  List.exists perm.card.abilities ~f:(function
      | Card.Ability.Mana_producer { produces = Mana.Production.Choice _; amount }
        when amount > 0 ->
          true
      | _ -> false)

let add_permanent_mana pool (perm : Permanent.t) =
  if perm_has_choice_mana perm then
    let perm_pool =
      List.fold perm.card.abilities ~init:Mana.Pool.empty ~f:(fun acc -> function
          | Card.Ability.Mana_producer { produces; amount } ->
              Mana.Pool.add ~amount produces acc
          | _ -> acc)
    in
    Mana.Pool.merge pool perm_pool
  else
    List.fold perm.card.abilities ~init:pool ~f:(fun pool -> function
        | Card.Ability.Mana_producer { produces; amount } ->
            Mana.Pool.add ~amount produces pool
        | _ -> pool)

let potential_mana_pool state pid =
  let p = player state pid in
  let local_ w = ref 0 in
  let local_ u = ref 0 in
  let local_ b = ref 0 in
  let local_ r = ref 0 in
  let local_ g = ref 0 in
  let local_ c = ref 0 in
  let local_ a = ref 0 in
  let local_ rev_perm_choices = ref [] in
  let rec scan_abilities perm_choices = function
    | [] -> perm_choices
    | Card.Ability.Mana_producer { produces; amount } :: tl when amount > 0 ->
        let norm = Mana.Production.normalize produces in
        let perm_choices =
          match norm with
          | Fixed White ->
              w := !w + amount;
              perm_choices
          | Fixed Blue ->
              u := !u + amount;
              perm_choices
          | Fixed Black ->
              b := !b + amount;
              perm_choices
          | Fixed Red ->
              r := !r + amount;
              perm_choices
          | Fixed Green ->
              g := !g + amount;
              perm_choices
          | Colorless ->
              c := !c + amount;
              perm_choices
          | Any_color ->
              a := !a + amount;
              perm_choices
          | Choice cs -> (cs, amount) :: perm_choices
        in
        scan_abilities perm_choices tl
    | _ :: tl -> scan_abilities perm_choices tl
  in
  List.iter state.battlefield ~f:(fun perm ->
      if Player_id.equal perm.controller pid && permanent_can_tap_now perm
      then
        match scan_abilities [] perm.card.abilities with
        | [] -> ()
        | perm_choices ->
            rev_perm_choices := perm_choices :: !rev_perm_choices);
  let pool = p.mana_pool in
  let pool = if !w > 0 then Mana.Pool.add ~amount:!w (Fixed White) pool else pool in
  let pool = if !u > 0 then Mana.Pool.add ~amount:!u (Fixed Blue) pool else pool in
  let pool = if !b > 0 then Mana.Pool.add ~amount:!b (Fixed Black) pool else pool in
  let pool = if !r > 0 then Mana.Pool.add ~amount:!r (Fixed Red) pool else pool in
  let pool = if !g > 0 then Mana.Pool.add ~amount:!g (Fixed Green) pool else pool in
  let pool = if !c > 0 then Mana.Pool.add ~amount:!c Colorless pool else pool in
  let pool = if !a > 0 then Mana.Pool.add ~amount:!a Any_color pool else pool in
  match !rev_perm_choices with
  | [] -> pool
  | rev_groups ->
      let choice_pool =
        List.fold rev_groups ~init:Mana.Pool.empty ~f:(fun acc group ->
            List.fold (List.rev group) ~init:acc ~f:(fun acc (cs, amount) ->
                Mana.Pool.add ~amount (Choice cs) acc))
      in
      Mana.Pool.merge pool choice_pool

let total_mana_capacity state pid =
  let rec sum_abilities acc = function
    | [] -> acc
    | Card.Ability.Mana_producer { amount; _ } :: tl when amount > 0 ->
        sum_abilities (acc + amount) tl
    | _ :: tl -> sum_abilities acc tl
  in
  let rec loop acc = function
    | [] -> acc
    | (perm : Permanent.t) :: tl ->
        if
          Player_id.equal perm.controller pid
          && ((not perm.summoning_sick)
             || (not (Card.is_creature perm.card))
             || Card.has_haste perm.card)
        then loop (sum_abilities acc perm.card.abilities) tl
        else loop acc tl
  in
  loop 0 state.battlefield

let color_bit = function
  | Mana.Color.White -> 1 lsl 0
  | Blue -> 1 lsl 1
  | Black -> 1 lsl 2
  | Red -> 1 lsl 3
  | Green -> 1 lsl 4

let cost_needed_colors_mask (cost : Mana.Cost.t) =
  let m =
    (if cost.white > 0 then 1 lsl 0 else 0)
    lor (if cost.blue > 0 then 1 lsl 1 else 0)
    lor (if cost.black > 0 then 1 lsl 2 else 0)
    lor (if cost.red > 0 then 1 lsl 3 else 0)
    lor (if cost.green > 0 then 1 lsl 4 else 0)
  in
  let rec add_special acc = function
    | [] -> acc
    | Mana.Special_pip.Hybrid (a, b) :: tl
    | Hybrid_phyrexian (a, b) :: tl ->
        add_special (acc lor color_bit a lor color_bit b) tl
    | (Two_brid c | Colorless_hybrid c | Phyrexian c) :: tl ->
        add_special (acc lor color_bit c) tl
  in
  add_special m cost.special_pips

let tap_permanent_ids state (tapped_ids : int array @ local) ~count =
  let rec is_tapped id i =
    if i >= count then false
    else if Int.equal tapped_ids.(i) id then true
    else is_tapped id (i + 1)
  in
  let battlefield =
    List.map state.battlefield ~f:(fun perm ->
        if is_tapped perm.instance_id 0 then { perm with tapped = true }
        else perm)
  in
  { state with battlefield }

let pay_cost state pid (cost : Mana.Cost.t) =
  let p = player state pid in
  match Mana.Pool.pay p.mana_pool cost with
  | Some remaining ->
      Some (update_player state pid ~f:(fun pl -> { pl with mana_pool = remaining }))
  | None ->
      let full_potential = potential_mana_pool state pid in
      if not (Mana.Pool.can_pay full_potential cost) then None
      else
        let spell_cmc = Mana.Cost.cmc cost in
        let needed_mask = cost_needed_colors_mask cost in
        let needs_colorless = cost.colorless > 0 in
        let score_perm (perm : Permanent.t) =
          let rec scan has_mana pn flex total_amt = function
            | [] ->
                if not has_mana then None
                else
                  let waste_penalty =
                    if total_amt > spell_cmc then (total_amt - spell_cmc) * 25
                    else 0
                  in
                  Some (perm, pn, flex + waste_penalty)
            | Card.Ability.Mana_producer { produces; amount } :: tl ->
                let ok, w =
                  match produces with
                  | Mana.Production.Colorless -> (needs_colorless, 1)
                  | Fixed c -> (needed_mask land color_bit c <> 0, 10)
                  | Choice cs ->
                      ( List.exists cs ~f:(fun c ->
                            needed_mask land color_bit c <> 0),
                        20 + List.length cs )
                  | Any_color -> (needed_mask <> 0, 40)
                in
                scan true (pn || ok)
                  (flex + (w * amount))
                  (total_amt + amount) tl
            | _ :: tl -> scan has_mana pn flex total_amt tl
          in
          scan false false 0 0 perm.card.abilities
        in
        let scored =
          List.filter_map state.battlefield ~f:(fun perm ->
              if Player_id.equal perm.controller pid && permanent_can_tap_now perm
              then score_perm perm
              else None)
        in
        let sorted =
          List.sort scored ~compare:(fun (_, pn_a, f_a) (_, pn_b, f_b) ->
              match (pn_a, pn_b) with
              | true, false -> -1
              | false, true -> 1
              | _ -> Int.compare f_a f_b)
        in
        let n_sources = List.length sorted in
        let local_ tapped_ids = Array.create_local ~len:n_sources 0 in
        let rec tap_until pool count = function
          | [] -> None
          | (perm, _, _) :: rest -> (
              let next_pool = add_permanent_mana pool perm in
              tapped_ids.(count) <- perm.instance_id;
              let next_count = count + 1 in
              match Mana.Pool.pay next_pool cost with
              | Some remaining ->
                  let next_st = tap_permanent_ids state tapped_ids ~count:next_count in
                  Some
                    (update_player next_st pid ~f:(fun pl ->
                         { pl with mana_pool = remaining }))
              | None -> tap_until next_pool next_count rest)
        in
        (tap_until p.mana_pool 0 sorted) [@nontail]

(* === Battlefield entry & Landfall triggers === *)

let enters_tapped state pid (card : Card.t) =
  List.exists card.abilities ~f:(function
    | Enters_tapped -> true
    | Enters_tapped_after n -> List.length (player_lands state pid) > n
    | Enters_tapped_unless_reveal types ->
      (* The solitaire pilot always reveals an eligible card. Check subtypes,
         since a dual land need not have the basic supertype. *)
      not (List.exists (player state pid).hand ~f:(fun c ->
        Card.is_land c && List.exists c.subtypes ~f:(fun ty ->
          List.mem types ty ~equal:String.Caseless.equal)))
    | _ -> false)

let return_land state pid (entering : Permanent.t) =
  (* Return an earlier land where possible, preferring tapped sources with
     the least output. Float available mana before picking up an untapped land. *)
  let others =
    List.filter (player_lands state pid) ~f:(fun p ->
      p.instance_id <> entering.instance_id)
  in
  let returned =
    List.min_elt others ~compare:(fun a b ->
      match Bool.compare b.tapped a.tapped with
      | 0 -> Int.compare (Card.max_mana_produced a.card) (Card.max_mana_produced b.card)
      | n -> n)
    |> Option.value ~default:entering
  in
  let state =
    { state with battlefield = List.filter state.battlefield ~f:(fun p ->
        p.instance_id <> returned.instance_id) }
  in
  let state =
    if permanent_can_tap_for_mana returned then
      update_player state pid ~f:(fun p ->
        { p with mana_pool = add_permanent_mana p.mana_pool returned })
    else state
  in
  update_player state returned.owner ~f:(fun p -> { p with hand = returned.card :: p.hand })

let enter_battlefield ?tapped_override state pid (card : Card.t) =
  let tapped =
    match tapped_override with
    | Some tapped -> tapped
    | None -> enters_tapped state pid card
  in
  let perm : Permanent.t =
    {
      instance_id = state.next_instance_id;
      card;
      tapped;
      summoning_sick = Card.is_creature card;
      turn_entered = state.turn_number;
      controller = pid;
      owner = pid;
    }
  in
  let st =
    {
      state with
      battlefield = state.battlefield @ [ perm ];
      next_instance_id = state.next_instance_id + 1;
    }
  in
  if Card.is_land card then
    let st =
      if Card.returns_land_on_entry card
      then return_land st pid perm
      else st
    in
    let rec sum_draws acc = function
      | [] -> acc
      | (p : Permanent.t) :: tl ->
          if Player_id.equal p.controller pid then
            sum_draws (acc + Card.landfall_draws p.card) tl
          else sum_draws acc tl
    in
    let draws = sum_draws 0 state.battlefield in
    if draws > 0 then draw_cards st pid draws else st
  else st

let play_land_from_hand state pid hand_idx =
  if not (can_play_land state pid) then None
  else
    let p = player state pid in
    match List.nth p.hand hand_idx with
    | Some card when Card.is_land card ->
        let kept = remove_index hand_idx p.hand in
        let st =
          update_player state pid ~f:(fun pl ->
              {
                pl with
                hand = kept;
                lands_played_this_turn = pl.lands_played_this_turn + 1;
              })
        in
        Some (enter_battlefield st pid card)
    | _ -> None

(* === Ability resolution === *)

let extract_first ~f xs =
  let rec loop acc = function
    | [] -> None
    | x :: tl -> if f x then Some (x, List.rev_append acc tl) else loop (x :: acc) tl
  in
  loop [] xs

let resolve_ramp state pid ~lands_fetched ~tapped ~basic_only ~to_hand =
  let matches_land (c : Card.t) =
    if basic_only then Card.is_basic_land c else Card.is_land c
  in
  let rec fetch_to_bf st k =
    if k <= 0 then st
    else
      let p = player st pid in
      match extract_first ~f:matches_land p.library with
      | None -> st
      | Some (land_card, rest_lib) ->
          let st = update_player st pid ~f:(fun pl -> { pl with library = rest_lib }) in
          (* A ramp effect may require a tapped land. Otherwise apply its own
             entry condition, including any condition on the current hand. *)
          let st =
            enter_battlefield ?tapped_override:(Option.some_if tapped true) st pid land_card
          in
          fetch_to_bf st (k - 1)
  in
  let rec fetch_to_hand st k =
    if k <= 0 then st
    else
      let p = player st pid in
      match extract_first ~f:matches_land p.library with
      | None -> st
      | Some (land_card, rest_lib) ->
          let st =
            update_player st pid ~f:(fun pl ->
                { pl with library = rest_lib; hand = pl.hand @ [ land_card ] })
          in
          fetch_to_hand st (k - 1)
  in
  let st = fetch_to_bf state lands_fetched in
  let st = fetch_to_hand st to_hand in
  shuffle_library st pid

let tutor_matches (target : Card.Tutor_target.t) (c : Card.t) =
  match target with
  | Any -> not (Card.is_land c)
  | Land -> Card.is_land c
  | Creature -> Card.is_creature c
  | Artifact -> Card.is_artifact c
  | Instant_or_sorcery -> Card.is_instant c || Card.is_sorcery c
  | Mana_rock -> Card.is_mana_rock c

let legal_for_tutor (target : Card.Tutor_target.t) (c : Card.t) =
  match target with
  | Any -> true
  | _ -> tutor_matches target c

let card_matches_slot slot (c : Card.t) =
  let rec matches name = function
    | [] -> false
    | target :: rest ->
        let target = String.strip target in
        (* A split-card alias must share the first character. Most library
           cards can skip searching for and parsing split faces entirely. *)
        (not (String.is_empty target)
        && (String.Caseless.equal name target
           || (Char.Caseless.equal name.[0] target.[0]
              && (String.contains name '/' || String.contains target '/')
              && Card.names_match name target)))
        || matches name rest
  in
  let name = String.strip c.name in
  not (String.is_empty name) && matches name slot

let missing_combo_slots state pid slots =
  let p = player state pid in
  let bf_cards = List.map (player_permanents state pid) ~f:(fun perm -> perm.card) in
  let rec loop available acc = function
    | [] -> List.rev acc
    | slot :: rest -> (
        match extract_first ~f:(card_matches_slot slot) available with
        | Some (_, remaining) -> loop remaining acc rest
        | None -> loop available (slot :: acc) rest)
  in
  loop (p.hand @ bf_cards) [] slots

let resolve_tutor ?priority_tutor_targets state pid ~target ~to_hand =
  let p = player state pid in
  let priority_targets =
    Option.value priority_tutor_targets ~default:state.priority_tutor_targets
  in
  let combo_best =
    if List.is_empty priority_targets then None
    else
      let missing = missing_combo_slots state pid priority_targets in
      if List.is_empty missing then None
      else
        List.filter_mapi p.library ~f:(fun idx c ->
            if not (legal_for_tutor target c) then None
            else
              List.findi missing ~f:(fun _ slot -> card_matches_slot slot c)
              |> Option.map ~f:(fun (slot_idx, _) -> (idx, c, slot_idx)))
        |> List.min_elt ~compare:(fun (i1, c1, s1) (i2, c2, s2) ->
               match Int.compare c1.Card.cmc c2.Card.cmc with
               | 0 -> (
                   match Int.compare s1 s2 with
                   | 0 -> Int.compare i1 i2
                   | cmp -> cmp)
               | cmp -> cmp)
        |> Option.map ~f:(fun (idx, c, _) -> (idx, c))
  in
  let best =
    match combo_best with
    | Some _ as hit -> hit
    | None ->
        let land_count = List.length (player_lands state pid) in
        let candidates =
          List.filter_mapi p.library ~f:(fun idx c ->
              let ok =
                match target with
                | Card.Tutor_target.Any
                  when land_count < 3 && not (List.exists p.hand ~f:Card.is_land) ->
                    Card.is_land c
                | _ -> tutor_matches target c
              in
              Option.some_if ok (idx, c))
        in
        let score (c : Card.t) =
          if Card.is_land c then 10 + if enters_tapped state pid c then 0 else 5
          else if state.turn_number <= 3 && Card.is_ramp c && c.cmc <= 2 then
            100 - c.cmc
          else if Card.is_card_draw c then 60 - c.cmc
          else 40 + c.cmc
        in
        List.max_elt candidates ~compare:(fun (_, a) (_, b) ->
            Int.compare (score a) (score b))
  in
  match best with
  | None -> shuffle_library state pid
  | Some (idx, card) ->
      let rest_lib = remove_index idx p.library in
      if to_hand then
        update_player state pid ~f:(fun pl ->
            { pl with library = rest_lib; hand = pl.hand @ [ card ] })
        |> Fn.flip shuffle_library pid
      else
        let st =
          update_player state pid ~f:(fun pl -> { pl with library = rest_lib })
          |> Fn.flip shuffle_library pid
        in
        update_player st pid ~f:(fun pl -> { pl with library = card :: pl.library })

let resolve_spell_abilities state pid (card : Card.t) =
  List.fold card.abilities ~init:state ~f:(fun st ability ->
      match ability with
      | Card.Ability.Ramp { lands_fetched; tapped; basic_only; to_hand } ->
          resolve_ramp st pid ~lands_fetched ~tapped ~basic_only ~to_hand
      | Card_draw n -> draw_cards st pid n
      | Tutor { target; to_hand } -> resolve_tutor st pid ~target ~to_hand
      | Mana_producer { produces; amount } when not (Card.is_permanent card) ->
          update_player st pid ~f:(fun pl ->
              { pl with mana_pool = Mana.Pool.add ~amount produces pl.mana_pool })
      | Mana_producer _
      | Interaction _
      | Extra_land_drop _
      | Landfall_draw _
      | Enters_tapped
      | Enters_tapped_after _
      | Enters_tapped_unless_reveal _
      | Return_land_on_entry
      | Haste -> st)

let cast_from_hand state pid hand_idx =
  let open Option.Let_syntax in
  let p = player state pid in
  let%bind card = List.nth p.hand hand_idx in
  if Card.is_land card then None
  else
    let%map st = pay_cost state pid card.mana_cost in
    let kept = remove_index hand_idx (player st pid).hand in
    let st = update_player st pid ~f:(fun pl -> { pl with hand = kept }) in
    let st =
      if Card.is_permanent card then enter_battlefield st pid card
      else
        update_player st pid ~f:(fun pl ->
            { pl with graveyard = card :: pl.graveyard })
    in
    resolve_spell_abilities st pid card

let cast_from_command_zone state pid cmd_idx =
  let open Option.Let_syntax in
  let p = player state pid in
  let%bind card = List.nth p.command_zone cmd_idx in
  let effective_cost =
    Card.effective_cost_with_tax ~commander_tax:p.commander_tax card
  in
  let%map st = pay_cost state pid effective_cost in
  let kept = remove_index cmd_idx (player st pid).command_zone in
  let st =
    update_player st pid ~f:(fun pl ->
        {
          pl with
          command_zone = kept;
          commander_tax = pl.commander_tax + 1;
          commander_casts = pl.commander_casts + 1;
        })
  in
  let st =
    if Card.is_permanent card then enter_battlefield st pid card
    else
      update_player st pid ~f:(fun pl ->
          { pl with command_zone = card :: pl.command_zone })
  in
  resolve_spell_abilities st pid card

(* === Turn phase transitions === *)

let start_turn state =
  let pid = state.active_player in
  let battlefield =
    List.map state.battlefield ~f:(fun perm ->
        if Player_id.equal perm.controller pid then
          { perm with tapped = false; summoning_sick = false }
        else perm)
  in
  let st =
    { state with turn_number = state.turn_number + 1; phase = Untap; battlefield }
  in
  update_player st pid ~f:(fun pl ->
      { pl with lands_played_this_turn = 0; mana_pool = Mana.Pool.empty })

let cleanup_step state =
  let pid = state.active_player in
  let st = { state with phase = End } in
  update_player st pid ~f:(fun pl ->
      let hand, discarded =
        if List.length pl.hand <= 7 then (pl.hand, [])
        else
          let excess = List.length pl.hand - 7 in
          let disc_indices =
            List.mapi pl.hand ~f:(fun i c -> (i, c))
            |> List.sort ~compare:(fun (_, a) (_, b) -> Int.compare b.Card.cmc a.Card.cmc)
            |> Fn.flip List.take excess
            |> List.map ~f:fst
          in
          remove_indices disc_indices pl.hand
      in
      {
        pl with
        hand;
        graveyard = discarded @ pl.graveyard;
        mana_pool = Mana.Pool.empty;
      })

let advance_active_player state =
  match state.turn_order with
  | [] -> state
  | first :: _ ->
      let rec next = function
        | [] | [ _ ] -> first
        | cur :: nxt :: _ when Player_id.equal cur state.active_player -> nxt
        | _ :: tl -> next tl
      in
      { state with active_player = next state.turn_order }
