open! Core
open Quadrille_table
module P_seat = Quadrille_protocol.Seat
module P_card = Quadrille_protocol.Card
module P_phase = Quadrille_protocol.Phase
module P_view = Quadrille_protocol.View
module P_action = Quadrille_protocol.Action
module P_ids = Quadrille_protocol.Ids
module P_talk = Quadrille_protocol.Table_talk

module Seat_mapping = struct
  type t =
    { my_proto : P_seat.t
    ; to_proto_map : P_seat.t Int.Map.t
    ; of_proto_map : Seat.t P_seat.Map.t
    }

  let stable_proto_seat_for (seat : Seat.t) : P_seat.t =
    match P_seat.of_int seat with
    | Some ps -> ps
    | None -> P_seat.Seat_0
  ;;

  let clockwise_distance ~total ~from_seat ~to_seat =
    if total <= 0 then to_seat else (to_seat - from_seat + total) mod total
  ;;

  let create ?previous ~my_seat ~(players : View.Player_view.t list) () =
    let my_proto = stable_proto_seat_for my_seat in
    let all_fit_directly =
      my_seat >= 0
      && my_seat <= 3
      && List.for_all players ~f:(fun p -> p.seat >= 0 && p.seat <= 3)
    in
    if all_fit_directly
    then (
      let pairs =
        List.filter_map players ~f:(fun p ->
          Option.map (P_seat.of_int p.seat) ~f:(fun ps -> p.seat, ps))
      in
      let to_proto_map = Int.Map.of_alist_reduce pairs ~f:(fun a _ -> a) in
      let of_proto_map =
        Map.to_alist to_proto_map
        |> List.map ~f:(fun (s, ps) -> ps, s)
        |> P_seat.Map.of_alist_reduce ~f:(fun a _ -> a)
      in
      { my_proto; to_proto_map; of_proto_map })
    else (
      (* 5-6 player pod: [my_seat] keeps its permanent [my_proto] slot, and up to 3
         opponents occupy [P_seat.opponents my_proto]. Any living opponent already
         pinned in [previous] retains its exact protocol slot so deals/grudges never
         reshuffle mid-game. Vacated slots fill in stable clockwise seat order. *)
      let opp_slots = P_seat.opponents my_proto in
      let n_seats =
        List.fold players ~init:(my_seat + 1) ~f:(fun acc p -> Int.max acc (p.seat + 1))
      in
      let alive_opp_seats =
        List.filter_map players ~f:(fun p ->
          if p.seat <> my_seat && p.life > 0 then Some p.seat else None)
        |> Int.Set.of_list
      in
      let all_opp_seats =
        List.filter_map players ~f:(fun p ->
          if p.seat <> my_seat then Some p.seat else None)
      in
      let sticky_pairs =
        match previous with
        | None -> []
        | Some prev ->
          List.filter_map opp_slots ~f:(fun ps ->
            match Map.find prev.of_proto_map ps with
            | Some opp_seat when Set.mem alive_opp_seats opp_seat -> Some (opp_seat, ps)
            | _ -> None)
      in
      let used_opps =
        List.map sticky_pairs ~f:fst |> Int.Set.of_list
      in
      let used_slots =
        List.map sticky_pairs ~f:snd |> P_seat.Set.of_list
      in
      let free_slots =
        List.filter opp_slots ~f:(fun ps -> not (Set.mem used_slots ps))
      in
      let remaining_candidates =
        let alive_remaining =
          List.filter all_opp_seats ~f:(fun s ->
            Set.mem alive_opp_seats s && not (Set.mem used_opps s))
          |> List.sort ~compare:(fun a b ->
            Int.compare
              (clockwise_distance ~total:n_seats ~from_seat:my_seat ~to_seat:a)
              (clockwise_distance ~total:n_seats ~from_seat:my_seat ~to_seat:b))
        in
        let dead_remaining =
          List.filter all_opp_seats ~f:(fun s ->
            (not (Set.mem alive_opp_seats s)) && not (Set.mem used_opps s))
          |> List.sort ~compare:(fun a b ->
            Int.compare
              (clockwise_distance ~total:n_seats ~from_seat:my_seat ~to_seat:a)
              (clockwise_distance ~total:n_seats ~from_seat:my_seat ~to_seat:b))
        in
        alive_remaining @ dead_remaining
      in
      let filled_pairs =
        List.zip_with_remainder remaining_candidates free_slots
        |> fst
      in
      let pairs = (my_seat, my_proto) :: (sticky_pairs @ filled_pairs) in
      let to_proto_map = Int.Map.of_alist_reduce pairs ~f:(fun a _ -> a) in
      let of_proto_map =
        Map.to_alist to_proto_map
        |> List.map ~f:(fun (s, ps) -> ps, s)
        |> P_seat.Map.of_alist_reduce ~f:(fun a _ -> a)
      in
      { my_proto; to_proto_map; of_proto_map })
  ;;

  let to_proto t seat = Map.find t.to_proto_map seat
  let of_proto t ps = Map.find t.of_proto_map ps
  let my_proto_seat t = t.my_proto

  let fallback_opponent_proto_seat t =
    List.hd_exn (P_seat.opponents t.my_proto)
  ;;
end

let parse_pt_opt (s : string option) : int option =
  match s with
  | None -> None
  | Some raw ->
    let clean = String.strip raw in
    if String.is_empty clean
    then None
    else (
      match Int.of_string_opt clean with
      | Some n -> Some n
      | None -> Some 2)
;;

let extract_keywords (oracle : string) : P_card.Keyword.t list =
  (* CR 113.2c, 207.2a. Only read keyword lines. A sentence can grant
     a list of abilities, and the reminder for reach mentions flying. *)
  let entries =
    String.split_lines oracle
    |> List.concat_map ~f:(fun raw ->
      let line = String.strip raw |> String.lowercase in
      (* Preserve the timing shortcut for Necromancy and similar cards.
         The period excludes conditional permissions and extra costs. *)
      if String.is_prefix line ~prefix:"you may cast this spell as though it had flash."
      then [ "flash" ]
      else (
        let line =
          String.take_while line ~f:(fun c -> not (Char.equal c '(')) |> String.strip
        in
        if String.exists line ~f:(function '.' | ':' | '|' | '"' -> true | _ -> false)
           || String.is_substring line ~substring:"—"
        then []
        else String.split_on_chars line ~on:[ ','; ';' ] |> List.map ~f:String.strip))
  in
  let base =
    [ "flying", P_card.Keyword.Flying
    ; "first strike", P_card.Keyword.First_strike
    ; "double strike", P_card.Keyword.Double_strike
    ; "deathtouch", P_card.Keyword.Deathtouch
    ; "trample", P_card.Keyword.Trample
    ; "lifelink", P_card.Keyword.Lifelink
    ; "vigilance", P_card.Keyword.Vigilance
    ; "haste", P_card.Keyword.Haste
    ; "reach", P_card.Keyword.Reach
    ; "flash", P_card.Keyword.Flash
    ; "indestructible", P_card.Keyword.Indestructible
    ; "menace", P_card.Keyword.Menace
    ; "horsemanship", P_card.Keyword.Horsemanship
    ]
    |> List.filter_map ~f:(fun (kw, v) ->
      Option.some_if (List.mem entries kw ~equal:String.equal) v)
  in
  let lower = String.lowercase oracle in
  if String.is_substring lower ~substring:"can't be blocked."
     || String.is_substring lower ~substring:"is unblockable"
  then P_card.Keyword.Cant_be_blocked :: base
  else base
;;

let infer_effect_spec ~is_land ~is_creature ~type_line ~oracle_text : P_card.Effect_spec.t =
  let o = String.lowercase oracle_text in
  let tl = String.lowercase type_line in
  if is_land
  then (
    let cols =
      [ "plains", P_card.Color.W
      ; "island", P_card.Color.U
      ; "swamp", P_card.Color.B
      ; "mountain", P_card.Color.R
      ; "forest", P_card.Color.G
      ]
      |> List.filter_map ~f:(fun (sub, c) ->
        if String.is_substring tl ~substring:sub then Some c else None)
    in
    let cols =
      if not (List.is_empty cols)
      then cols
      else if String.is_substring o ~substring:"any color"
              || String.is_substring o ~substring:"commander's color"
      then [ W; U; B; R; G ]
      else
        [ "{w}", P_card.Color.W
        ; "{u}", P_card.Color.U
        ; "{b}", P_card.Color.B
        ; "{r}", P_card.Color.R
        ; "{g}", P_card.Color.G
        ]
        |> List.filter_map ~f:(fun (sym, c) ->
          if String.is_substring o ~substring:sym then Some c else None)
    in
    P_card.Effect_spec.Basic_or_dual_land cols)
  else if String.is_substring o ~substring:"counter target"
  then (
    let noncreature_only = String.is_substring o ~substring:"noncreature" in
    P_card.Effect_spec.Counter_target_spell { noncreature_only })
  else if String.is_substring o ~substring:"destroy all creatures"
          || String.is_substring o ~substring:"exile all creatures"
  then P_card.Effect_spec.Board_wipe_creatures
  else if String.is_substring o ~substring:"destroy target creature"
          || String.is_substring o ~substring:"exile target creature"
  then
    P_card.Effect_spec.Destroy_target_permanent
      { nonland_only = true; creatures_only = true }
  else if String.is_substring o ~substring:"destroy target"
          || String.is_substring o ~substring:"exile target"
  then
    P_card.Effect_spec.Destroy_target_permanent
      { nonland_only = true; creatures_only = false }
  else if String.is_substring o ~substring:"{t}: add" && not is_creature
  then (
    let amount = if String.is_substring o ~substring:"add {c}{c}" then 2 else 1 in
    let produces =
      if String.is_substring o ~substring:"any color"
         || String.is_substring o ~substring:"commander's color"
      then [ P_card.Color.W; U; B; R; G ]
      else
        [ "{w}", P_card.Color.W
        ; "{u}", P_card.Color.U
        ; "{b}", P_card.Color.B
        ; "{r}", P_card.Color.R
        ; "{g}", P_card.Color.G
        ]
        |> List.filter_map ~f:(fun (sym, c) ->
          if String.is_substring o ~substring:sym then Some c else None)
    in
    P_card.Effect_spec.Mana_rock { produces; amount })
  else if (String.is_substring o ~substring:"deals "
           || String.is_substring o ~substring:"deal ")
          && String.is_substring o ~substring:" damage to "
  then (
    let amount =
      let start_opt =
        match String.substr_index o ~pattern:"deals " with
        | Some idx -> Some (idx + String.length "deals ")
        | None ->
          Option.map (String.substr_index o ~pattern:"deal ") ~f:(fun idx ->
            idx + String.length "deal ")
      in
      match start_opt with
      | None -> 3
      | Some start ->
        let rest = String.sub o ~pos:start ~len:(String.length o - start) in
        (match String.lsplit2 rest ~on:' ' with
         | Some (num_str, _) ->
           Int.of_string_opt (String.strip num_str) |> Option.value ~default:3
         | None -> 3)
    in
    let can_target_player =
      String.is_substring o ~substring:"any target"
      || String.is_substring o ~substring:"target player"
      || String.is_substring o ~substring:"target opponent"
    in
    P_card.Effect_spec.Direct_damage { amount; can_target_player })
  else if String.is_substring o ~substring:"draw two cards"
          || String.is_substring o ~substring:"draw 2 cards"
  then P_card.Effect_spec.Draw_cards 2
  else if String.is_substring o ~substring:"draw three cards"
          || String.is_substring o ~substring:"draw 3 cards"
  then P_card.Effect_spec.Draw_cards 3
  else if is_creature
  then P_card.Effect_spec.Vanilla_creature
  else P_card.Effect_spec.External
;;

let card_ref_to_oracle ?(active_face = 0) (card : Card_ref.t) : P_card.Oracle_card.t =
  let face =
    List.nth card.faces active_face
    |> Option.value
         ~default:
           { Card_face.name = card.name
           ; image_uri = None
           ; image_uri_small = None
           ; image_uri_large = None
           ; art_crop_uri = None
           ; type_line = card.type_line
           ; mana_cost = card.mana_cost
           ; oracle_text = card.oracle_text
           ; power = card.power
           ; toughness = card.toughness
           ; loyalty = card.loyalty
           }
  in
  let tl = String.lowercase face.type_line in
  let types =
    [ "land", P_card.Card_type.Land
    ; "creature", P_card.Card_type.Creature
    ; "artifact", P_card.Card_type.Artifact
    ; "enchantment", P_card.Card_type.Enchantment
    ; "instant", P_card.Card_type.Instant
    ; "sorcery", P_card.Card_type.Sorcery
    ]
    |> List.filter_map ~f:(fun (sub, ty) ->
      if String.is_substring tl ~substring:sub then Some ty else None)
  in
  let types =
    if not (List.is_empty types)
    then types
    else if card.is_land
    then [ P_card.Card_type.Land ]
    else [ P_card.Card_type.Artifact ]
  in
  let is_legendary = String.is_substring tl ~substring:"legendary" in
  let parsed_mana_cost =
    Quadrille_core.Mana.Cost.of_string (String.strip face.mana_cost)
  in
  let mana_cost : P_card.Mana_cost.t =
    match parsed_mana_cost with
    | Error _ -> P_card.Mana_cost.make ~generic:card.cmc []
    | Ok c -> P_card.Mana_cost.of_core c
  in
  let color_identity =
    match parsed_mana_cost with
    | Ok c -> Quadrille_core.Mana.Cost.colors c |> List.map ~f:P_card.Color.of_core
    | Error _ -> []
  in
  let is_creature = List.mem types P_card.Card_type.Creature ~equal:P_card.Card_type.equal in
  { P_card.Oracle_card.name = face.name
  ; mana_cost
  ; types
  ; is_legendary
  ; color_identity
  ; oracle_text = face.oracle_text
  ; power = parse_pt_opt face.power
  ; toughness = parse_pt_opt face.toughness
  ; keywords = extract_keywords face.oracle_text
  ; effect_spec =
      infer_effect_spec
        ~is_land:card.is_land
        ~is_creature
        ~type_line:face.type_line
        ~oracle_text:face.oracle_text
  }
;;

let step_to_phase : Step.t -> P_phase.t = function
  | Untap -> Untap
  | Upkeep -> Upkeep
  | Draw -> Draw
  | First_main -> Precombat_main
  | Beginning_of_combat -> Begin_combat
  | Declare_attackers -> Declare_attackers
  | Declare_blockers -> Declare_blockers
  | Combat_damage -> Combat_damage
  | End_of_combat -> End_combat
  | Second_main -> Postcombat_main
  | End_step -> End_step
  | Cleanup -> Cleanup
;;

let unknown_face_down_oracle : P_card.Oracle_card.t =
  { name = "Face-down Permanent"
  ; mana_cost = P_card.Mana_cost.zero
  ; types = [ Creature ]
  ; is_legendary = false
  ; color_identity = []
  ; oracle_text = ""
  ; power = Some 2
  ; toughness = Some 2
  ; keywords = []
  ; effect_spec = Vanilla_creature
  }
;;

let visible_obj_to_permanent
      ~mapping
      ~summoning_sick_ids
      (obj : View.Visible_object.t)
  : P_card.Permanent_view.t option
  =
  let open Option.Let_syntax in
  let%bind owner = Seat_mapping.to_proto mapping obj.owner in
  let%bind controller = Seat_mapping.to_proto mapping obj.controller in
  let oracle =
    match obj.card with
    | Some c -> card_ref_to_oracle ~active_face:obj.active_face c
    | None -> unknown_face_down_oracle
  in
  let plus_one = Counter_map.get obj.counters "+1/+1" in
  let minus_one = Counter_map.get obj.counters "-1/-1" in
  Some
    { P_card.Permanent_view.instance_id = P_ids.Card_instance_id.of_int obj.id
    ; oracle
    ; owner
    ; controller
    ; is_commander = obj.is_commander
    ; is_token = Option.exists obj.card ~f:(fun c -> c.is_token)
    ; tapped = obj.tapped
    ; prepared_spell = obj.prepared_spell
    ; rules_status = obj.rules_status
    ; evaluated_mana = None
    ; summoning_sick = Set.mem summoning_sick_ids obj.id
    ; plus_one_counters = plus_one - minus_one
    ; damage_marked = 0
    }
;;

let visible_obj_to_hand_card (obj : View.Visible_object.t) : P_view.Hand_card_view.t option =
  Option.map obj.card ~f:(fun c ->
    { P_view.Hand_card_view.instance_id = P_ids.Card_instance_id.of_int obj.id
    ; oracle = card_ref_to_oracle ~active_face:obj.active_face c
    })
;;

let strip_speaker_prefix (text : string) : string =
  match String.lsplit2 text ~on:':' with
  | Some (_, rest) -> String.strip rest
  | None -> String.strip text
;;

let build_seat_view
      ~game_id
      ~mapping
      ~my_seat
      ~deck_name
      ~summoning_sick_ids
      ~(log : Visible_log_entry.t list)
      (view : View.t)
  : P_view.Seat_view.t
  =
  let for_seat = Seat_mapping.my_proto_seat mapping in
  let fallback_opp = Seat_mapping.fallback_opponent_proto_seat mapping in
  let active_seat =
    if view.active_player = my_seat
    then for_seat
    else Seat_mapping.to_proto mapping view.active_player |> Option.value ~default:fallback_opp
  in
  let priority_seat =
    match view.priority with
    | Some s when s = my_seat -> for_seat
    | Some s -> Seat_mapping.to_proto mapping s |> Option.value ~default:fallback_opp
    | None -> fallback_opp
  in
  let player_by_proto =
    List.filter_map view.players ~f:(fun p ->
      Option.map (Seat_mapping.to_proto mapping p.seat) ~f:(fun ps -> ps, p))
    |> P_seat.Map.of_alist_reduce ~f:(fun a _ -> a)
  in
  let players : P_view.Public_player_summary.t list =
    List.map P_seat.all ~f:(fun ps ->
      match Map.find player_by_proto ps with
      | None ->
        { P_view.Public_player_summary.seat = ps
        ; deck_name = "(Empty Seat)"
        ; alive = false
        ; life = 0
        ; hand_count = 0
        ; library_count = 0
        ; graveyard_top = []
        ; graveyard_top_cards = []
        ; command_zone = []
        ; commander_color_identity = []
        ; has_commander_identity = false
        ; commander_casts = []
        ; emblems = []
        ; rules_status = None
        ; commander_damage_taken = []
        ; open_mana_sources = 0
        ; floating_mana = []
        }
      | Some p ->
        let open_mana_sources =
          Bot_macros.infer_mana_sources ~battlefield:p.battlefield ~summoning_sick_ids
          |> List.length
        in
        let commander_casts =
          List.map p.commander_casts ~f:(fun c -> c.commander_name, c.count)
        in
        let commander_damage_taken =
          List.filter_map p.commander_damage ~f:(fun entry ->
            Option.map (Seat_mapping.to_proto mapping entry.from_seat) ~f:(fun from_ps ->
              from_ps, entry.commander_name, entry.damage))
        in
        let graveyard_top =
          List.take p.graveyard 5
          |> List.filter_map ~f:(fun o -> Option.map o.card ~f:(fun c -> c.name))
        in
        let graveyard_top_cards =
          List.take p.graveyard 5
          |> List.filter_map ~f:(fun o ->
            Option.bind o.card ~f:(fun c ->
              Option.some_if
                (not c.is_token)
                (card_ref_to_oracle ~active_face:o.active_face c)))
        in
        let command_zone = List.filter_map p.command ~f:visible_obj_to_hand_card in
        let p_deck_name =
          if p.seat = my_seat
          then deck_name
          else (
            match List.filter_map p.command ~f:(fun obj -> obj.card) with
            | [] -> p.name
            | cards -> sprintf "%s (%s)" p.name (Bot_decks.commander_label cards))
        in
        { P_view.Public_player_summary.seat = ps
        ; deck_name = p_deck_name
        ; alive = p.life > 0
        ; life = p.life
        ; hand_count = p.hand_count
        ; library_count = p.library_count
        ; graveyard_top
        ; graveyard_top_cards
        ; command_zone
        ; commander_color_identity =
            List.concat_map command_zone ~f:(fun c -> c.oracle.color_identity)
            |> List.dedup_and_sort ~compare:P_card.Color.compare
        ; has_commander_identity = not (List.is_empty command_zone)
        ; commander_casts
        ; emblems = p.emblems
        ; rules_status = p.rules_status
        ; commander_damage_taken
        ; open_mana_sources
        ; floating_mana = []
        })
  in
  let battlefield =
    List.concat_map view.players ~f:(fun p ->
      List.filter_map p.battlefield ~f:(visible_obj_to_permanent ~mapping ~summoning_sick_ids))
  in
  let stack =
    List.filter_map view.stack ~f:(fun item ->
      let controller =
        if item.controller = my_seat
        then for_seat
        else Seat_mapping.to_proto mapping item.controller |> Option.value ~default:fallback_opp
      in
      let source_card_id =
        match item.kind with
        | Stack_item_kind.Card oid -> P_ids.Card_instance_id.of_int oid
        | Stack_item_kind.Placeholder { source_object_id; _ } ->
          P_ids.Card_instance_id.of_int (Option.value source_object_id ~default:item.id)
      in
      let oracle_text =
        Option.value_map item.card ~default:item.label ~f:(fun c -> c.oracle_text)
      in
      let targets =
        List.filter_map item.targets ~f:(function
          | Target.Player s ->
            Option.map (Seat_mapping.to_proto mapping s) ~f:(fun ps ->
              P_action.Target.Player ps)
          | Target.Object oid ->
            Some (P_action.Target.Permanent (P_ids.Card_instance_id.of_int oid))
          | Target.Stack_item sid ->
            Some (P_action.Target.Stack_item (P_ids.Stack_item_id.of_int sid)))
      in
      let is_copy =
        match item.kind with
        | Stack_item_kind.Card _ -> false
        | Stack_item_kind.Placeholder _ -> true
      in
      Some
        { P_view.Stack_entry_view.stack_id = P_ids.Stack_item_id.of_int item.id
        ; source_card_id
        ; controller
        ; owner = if is_copy then None else Some controller
        ; is_copy
        ; is_commander = false
        ; card_name = item.label
        ; oracle_text
        ; target = List.hd targets
        ; additional_targets = List.drop targets 1
        ; announcements = []
        })
  in
  let my_hand =
    List.find view.players ~f:(fun p -> p.seat = my_seat)
    |> Option.value_map ~default:[] ~f:(fun p ->
      List.filter_map p.hand ~f:visible_obj_to_hand_card)
  in
  let recent_entries = List.rev log |> fun l -> List.take l 24 |> List.rev in
  let recent_talk =
    List.filter_map recent_entries ~f:(fun entry ->
      match entry.kind, entry.actor with
      | Log_kind.Chat, Some actor ->
        Option.map (Seat_mapping.to_proto mapping actor) ~f:(fun speaker ->
          { P_talk.Public_utterance.seq = P_ids.Event_seq.of_int entry.id
          ; turn = view.turn_number
          ; speaker
          ; trigger = P_talk.Trigger.Start_of_turn { active = active_seat }
          ; text = strip_speaker_prefix entry.text
          })
      | _ -> None)
  in
  let recent_public_log =
    List.filter_map recent_entries ~f:(fun entry ->
      match entry.kind with
      | Log_kind.Chat -> None
      | _ -> Some (sprintf "#%d %s" entry.id entry.text))
  in
  let revealed_entries =
    List.concat_map view.players ~f:(fun p ->
      if p.seat = my_seat
      then []
      else (
        match Seat_mapping.to_proto mapping p.seat with
        | None -> []
        | Some opp_ps ->
          let base_id = -(((P_seat.to_int opp_ps + 1) * 1000) + 1) in
          List.mapi p.revealed_hand_cards ~f:(fun i card ->
            let iid = P_ids.Card_instance_id.of_int (base_id - i) in
            let hc : P_view.Hand_card_view.t =
              { instance_id = iid; oracle = card_ref_to_oracle ~active_face:0 card }
            in
            (opp_ps, hc), (iid, P_view.Revealed_zone.Hand))))
  in
  let privately_revealed_to_me = List.map revealed_entries ~f:fst in
  let revealed_card_zones = List.map revealed_entries ~f:snd in
  { P_view.Seat_view.game_id
  ; for_seat
  ; turn = view.turn_number
  ; active_seat
  ; priority_seat
  ; phase = step_to_phase view.step
  ; players
  ; battlefield
  ; stack
  ; my_hand
  ; privately_revealed_to_me
  ; revealed_card_zones
  ; recent_talk
  ; recent_public_log
  }
;;

let is_main_step = function
  | Step.First_main | Step.Second_main -> true
  | _ -> false
;;

let commander_tax_for (player : View.Player_view.t) (card_name : string) =
  List.find player.commander_casts ~f:(fun c -> String.equal c.commander_name card_name)
  |> Option.value_map ~default:0 ~f:(fun c -> c.count * 2)
;;

let opponent_threat_object_score (obj : View.Visible_object.t) =
  match Bot_macros.active_face_opt obj with
  | None -> 5
  | Some face ->
    let p = parse_pt_opt face.power |> Option.value ~default:0 in
    let cmd = if obj.is_commander then 20 else 0 in
    let tl = String.lowercase face.type_line in
    let o = String.lowercase face.oracle_text in
    let engine_bonus =
      let b = ref 0 in
      if String.is_substring o ~substring:"you win the game"
         || String.is_substring o ~substring:"pay 50 life"
         || String.is_substring o ~substring:"50 damage"
      then b := !b + 60;
      if String.is_substring o ~substring:"opponent loses life"
         || String.is_substring o ~substring:"you gain life"
      then b := !b + 25;
      if String.is_substring o ~substring:"whenever an opponent draws"
         || String.is_substring o ~substring:"whenever an opponent casts"
         || String.is_substring o ~substring:"treasure token"
      then b := !b + 22;
      !b
    in
    let ty =
      if String.is_substring tl ~substring:"creature"
      then 15 + (p * 3)
      else if String.is_substring tl ~substring:"planeswalker"
      then 22
      else if String.is_substring tl ~substring:"artifact"
              || String.is_substring tl ~substring:"enchantment"
      then 14
      else 1
    in
    cmd + ty + engine_bonus
;;

let candidate_spell_targets
  ?(max_targets = 8)
  ~mapping
  ~my_seat
  ~(view : View.t)
  (oracle : P_card.Oracle_card.t)
  : [ `No_target | `Targets of (P_action.Target.t * Target.t) list | `No_valid_target ]
  =
  (* Allocate up to 2 top slots per opponent seat first so a pact-protected ally
     with many permanents can never crowd out unprotected seats, then fill any
     remaining budget up to [max_targets] by global threat score. *)
  let top_opponent_permanents ~filter =
    let by_seat =
      List.filter_map view.players ~f:(fun p ->
        if p.seat = my_seat
        then None
        else (
          let sorted =
            List.filter p.battlefield ~f:filter
            |> List.sort ~compare:(fun a b ->
              match
                Int.compare
                  (opponent_threat_object_score b)
                  (opponent_threat_object_score a)
              with
              | 0 -> Int.compare a.id b.id
              | c -> c)
          in
          if List.is_empty sorted then None else Some sorted))
    in
    let per_seat_reserved =
      List.concat_map by_seat ~f:(fun objs -> List.take objs 2)
    in
    let reserved_ids =
      List.map per_seat_reserved ~f:(fun o -> o.id) |> Int.Set.of_list
    in
    let extras =
      List.concat by_seat
      |> List.filter ~f:(fun o -> not (Set.mem reserved_ids o.id))
      |> List.sort ~compare:(fun a b ->
        match
          Int.compare (opponent_threat_object_score b) (opponent_threat_object_score a)
        with
        | 0 -> Int.compare a.id b.id
        | c -> c)
    in
    let combined =
      (List.sort per_seat_reserved ~compare:(fun a b ->
         match
           Int.compare (opponent_threat_object_score b) (opponent_threat_object_score a)
         with
         | 0 -> Int.compare a.id b.id
         | c -> c))
      @ extras
    in
    List.take combined max_targets
  in
  match oracle.effect_spec with
  | P_card.Effect_spec.Counter_target_spell { noncreature_only } ->
    let candidates =
      List.filter view.stack ~f:(fun item ->
        item.controller <> my_seat
        &&
        if not noncreature_only
        then true
        else
          Option.value_map item.card ~default:true ~f:(fun c ->
            not (String.is_substring (String.lowercase c.type_line) ~substring:"creature")))
      |> fun l -> List.take l max_targets
    in
    (match candidates with
     | [] -> `No_valid_target
     | items ->
       let mapped =
         List.map items ~f:(fun item ->
           let proto_t = P_action.Target.Stack_item (P_ids.Stack_item_id.of_int item.id) in
           (* Preserve exact stack-item identity instead of coercing to Object/Player *)
           let table_t = Target.Stack_item item.id in
           proto_t, table_t)
       in
       `Targets mapped)
  | P_card.Effect_spec.Destroy_target_permanent { nonland_only; creatures_only } ->
    let filter (obj : View.Visible_object.t) =
      match obj.card with
      | None -> not creatures_only
      | Some c ->
        let tl = String.lowercase c.type_line in
        let is_creature = String.is_substring tl ~substring:"creature" in
        if creatures_only
        then is_creature
        else if nonland_only
        then not c.is_land
        else true
    in
    (match top_opponent_permanents ~filter with
     | [] -> `No_valid_target
     | objs ->
       `Targets
         (List.map objs ~f:(fun obj ->
            ( P_action.Target.Permanent (P_ids.Card_instance_id.of_int obj.id)
            , Target.Object obj.id ))))
  | P_card.Effect_spec.Direct_damage { amount; can_target_player } ->
    let creature_filter (obj : View.Visible_object.t) =
      Option.value_map obj.card ~default:false ~f:(fun c ->
        String.is_substring (String.lowercase c.type_line) ~substring:"creature")
    in
    let alive_opps =
      if not can_target_player
      then []
      else
        List.filter view.players ~f:(fun p ->
          p.seat <> my_seat
          && p.life > 0
          && Option.is_some (Seat_mapping.to_proto mapping p.seat))
        |> List.sort ~compare:(fun a b -> Int.compare a.life b.life)
    in
    let to_player_target (opp : View.Player_view.t) =
      Option.map (Seat_mapping.to_proto mapping opp.seat) ~f:(fun ps ->
        P_action.Target.Player ps, Target.Player opp.seat)
    in
    (* Always reserve priority slots for lethal player targets + lowest-life opponent *)
    let lethal_players, other_players =
      List.partition_tf alive_opps ~f:(fun p -> p.life <= amount)
    in
    let guaranteed_players =
      (lethal_players @ List.take other_players 1) |> List.filter_map ~f:to_player_target
    in
    let extra_players =
      List.drop other_players 1 |> List.filter_map ~f:to_player_target
    in
    let creature_slots = Int.max 0 (max_targets - List.length guaranteed_players) in
    let perm_targets =
      top_opponent_permanents ~filter:creature_filter
      |> (fun l -> List.take l creature_slots)
      |> List.map ~f:(fun obj ->
           ( P_action.Target.Permanent (P_ids.Card_instance_id.of_int obj.id)
           , Target.Object obj.id ))
    in
    let all = List.take (guaranteed_players @ perm_targets @ extra_players) max_targets in
    if List.is_empty all then `No_valid_target else `Targets all
  | _ -> `No_target
;;

let legal_priority_choices
      ~mapping
      ~my_seat
      ~land_played_this_turn
      ~summoning_sick_ids
      (view : View.t)
  : (P_action.Legal_choice.t * Bot_macros.Macro.t) list
  =
  let pass_entry = P_action.Legal_choice.Pass, Bot_macros.Macro.Pass_priority in
  match List.find view.players ~f:(fun p -> p.seat = my_seat) with
  | None -> [ pass_entry ]
  | Some me ->
    let sorcery_window =
      view.active_player = my_seat
      && is_main_step view.step
      && List.is_empty view.stack
    in
    let land_choices =
      if (not sorcery_window) || land_played_this_turn
      then []
      else
        List.filter_map me.hand ~f:(fun obj ->
          match obj.card, Bot_macros.active_face_opt obj with
          | Some card, Some face when card.is_land ->
            let choice =
              P_action.Legal_choice.Play_land
                { card_id = P_ids.Card_instance_id.of_int obj.id
                ; card_name = face.name
                }
            in
            let macro =
              Bot_macros.Macro.Play_land { object_id = obj.id; card_name = face.name }
            in
            Some (choice, macro)
          | _ -> None)
    in
    let cast_from_zone ~from_command_zone (objs : View.Visible_object.t list) =
      List.concat_map objs ~f:(fun obj ->
        match obj.card, Bot_macros.active_face_opt obj with
        | Some card, Some face when not card.is_land ->
          let oracle = card_ref_to_oracle ~active_face:obj.active_face card in
          let is_instant = P_card.Oracle_card.is_instant_speed oracle in
          if (not is_instant) && not sorcery_window
          then []
          else (
            let tax =
              if from_command_zone && obj.is_commander
              then commander_tax_for me card.name
              else 0
            in
            match
              Bot_macros.solve_mana_payment
                ~battlefield:me.battlefield
                ~summoning_sick_ids
                ~mana_cost:face.mana_cost
                ~extra_generic:tax
            with
            | None -> []
            | Some tap_ids ->
              let target_res = candidate_spell_targets ~mapping ~my_seat ~view oracle in
              (match target_res with
               | `No_valid_target -> []
               | `No_target ->
                 let choice =
                   P_action.Legal_choice.Cast_spell
                     { card_id = P_ids.Card_instance_id.of_int obj.id
                     ; card_name = face.name
                     ; from_command_zone
                     ; effective_mana_value = card.cmc + tax
                     ; target = None
                     }
                 in
                 let macro =
                   Bot_macros.Macro.Cast_from_hand
                     { object_id = obj.id
                     ; card_name = face.name
                     ; from_command_zone
                     ; tap_ids
                     ; targets = []
                     }
                 in
                 [ choice, macro ]
               | `Targets pairs ->
                 List.map pairs ~f:(fun (proto_t, table_t) ->
                   let choice =
                     P_action.Legal_choice.Cast_spell
                       { card_id = P_ids.Card_instance_id.of_int obj.id
                       ; card_name = face.name
                       ; from_command_zone
                       ; effective_mana_value = card.cmc + tax
                       ; target = Some proto_t
                       }
                   in
                   let macro =
                     Bot_macros.Macro.Cast_from_hand
                       { object_id = obj.id
                       ; card_name = face.name
                       ; from_command_zone
                       ; tap_ids
                       ; targets = [ table_t ]
                       }
                   in
                   choice, macro)))
        | _ -> [])
    in
    let hand_casts = cast_from_zone ~from_command_zone:false me.hand in
    let cmd_casts = cast_from_zone ~from_command_zone:true me.command in
    pass_entry :: (land_choices @ hand_casts @ cmd_casts)
;;

let has_castable_instant_response ~mapping ~my_seat ~summoning_sick_ids (view : View.t) =
  match List.find view.players ~f:(fun p -> p.seat = my_seat) with
  | None -> false
  | Some me ->
    let check_zone ~from_command_zone (objs : View.Visible_object.t list) =
      List.exists objs ~f:(fun obj ->
        match obj.card, Bot_macros.active_face_opt obj with
        | Some card, Some face when not card.is_land ->
          let oracle = card_ref_to_oracle ~active_face:obj.active_face card in
          if not (P_card.Oracle_card.is_instant_speed oracle)
          then false
          else (
            let tax =
              if from_command_zone && obj.is_commander
              then commander_tax_for me card.name
              else 0
            in
            match
              Bot_macros.solve_mana_payment
                ~battlefield:me.battlefield
                ~summoning_sick_ids
                ~mana_cost:face.mana_cost
                ~extra_generic:tax
            with
            | None -> false
            | Some _ ->
              (match candidate_spell_targets ~max_targets:1 ~mapping ~my_seat ~view oracle with
               | `No_valid_target -> false
               | `No_target | `Targets _ -> true))
        | _ -> false)
    in
    check_zone ~from_command_zone:false me.hand
    || check_zone ~from_command_zone:true me.command
;;

let effective_pt (obj : View.Visible_object.t) (face : Card_face.t) =
  let base_p = parse_pt_opt face.power |> Option.value ~default:0 in
  let base_t = parse_pt_opt face.toughness |> Option.value ~default:0 in
  let delta =
    Counter_map.get obj.counters "+1/+1" - Counter_map.get obj.counters "-1/-1"
  in
  Int.max 0 (base_p + delta), Int.max 0 (base_t + delta)
;;

let eligible_attackers ~mapping ~my_seat ~summoning_sick_ids (view : View.t) =
  let defenders =
    List.filter_map view.players ~f:(fun p ->
      if p.seat <> my_seat && p.life > 0
      then Seat_mapping.to_proto mapping p.seat
      else None)
  in
  let attackers =
    match List.find view.players ~f:(fun p -> p.seat = my_seat) with
    | None -> []
    | Some me ->
      List.filter_map me.battlefield ~f:(fun obj ->
        if obj.tapped || obj.face_down
        then None
        else (
          match Bot_macros.active_face_opt obj with
          | None -> None
          | Some face ->
            let tl = String.lowercase face.type_line in
            let o = String.lowercase face.oracle_text in
            let is_creature = String.is_substring tl ~substring:"creature" in
            let has_defender = String.is_substring o ~substring:"defender" in
            let has_haste = String.is_substring o ~substring:"haste" in
            let power, _ = effective_pt obj face in
            if is_creature
               && (not has_defender)
               && power > 0
               && (has_haste || not (Set.mem summoning_sick_ids obj.id))
            then Some (P_ids.Card_instance_id.of_int obj.id)
            else None))
  in
  attackers, defenders
;;

let attack_assignments_to_macro
      ~mapping
      ~my_seat
      ?(summoning_sick_ids = Int.Set.empty)
      (view : View.t)
      (assignments : P_action.Attack_assignment.t list)
  : Bot_macros.Macro.t option
  =
  let eligible_ids, legal_defenders =
    eligible_attackers ~mapping ~my_seat ~summoning_sick_ids view
  in
  let eligible_id_set =
    List.map eligible_ids ~f:P_ids.Card_instance_id.to_int |> Int.Set.of_list
  in
  let legal_defender_set = P_seat.Set.of_list legal_defenders in
  let my_bf =
    List.find view.players ~f:(fun p -> p.seat = my_seat)
    |> Option.value_map ~default:[] ~f:(fun p -> p.battlefield)
  in
  let player_name seat =
    List.find view.players ~f:(fun p -> p.seat = seat)
    |> Option.value_map ~default:(sprintf "Seat %d" (seat + 1)) ~f:(fun p -> p.name)
  in
  let seen_attackers = Int.Hash_set.create () in
  let mapped =
    List.filter_map assignments ~f:(fun a ->
      let oid = P_ids.Card_instance_id.to_int a.attacker in
      if (not (Set.mem eligible_id_set oid))
         || Hash_set.mem seen_attackers oid
         || not (Set.mem legal_defender_set a.defender)
      then None
      else (
        let open Option.Let_syntax in
        let%bind defender_seat = Seat_mapping.of_proto mapping a.defender in
        if defender_seat = my_seat
        then None
        else (
          let%bind obj = List.find my_bf ~f:(fun o -> o.id = oid && not o.tapped) in
          let%bind face = Bot_macros.active_face_opt obj in
          let power, toughness = effective_pt obj face in
          let vigilance =
            String.is_substring (String.lowercase face.oracle_text) ~substring:"vigilance"
          in
          Hash_set.add seen_attackers oid;
          Some
            { Bot_macros.Attack_assignment.object_id = oid
            ; card_name = face.name
            ; power
            ; toughness
            ; vigilance
            ; defender_seat
            ; defender_name = player_name defender_seat
            })))
  in
  if List.is_empty mapped
  then None
  else
    Some
      (Bot_macros.Macro.Declare_attack
         { assignments = mapped
         ; combat_summary = Bot_macros.format_combat_summary mapped
         })
;;

module Deed_extractor = struct
  let of_events
        ~mapping
        ~seq
        ~(view : View.t)
        (events : Table_event.t list)
    : P_talk.Public_deed.t list
    =
    let owner_of_object oid =
      List.find_map view.players ~f:(fun p ->
        if List.exists p.battlefield ~f:(fun o -> o.id = oid)
           || List.exists p.graveyard ~f:(fun o -> o.id = oid)
           || List.exists p.exile ~f:(fun o -> o.id = oid)
        then Some p.seat
        else None)
    in
    let card_name_of_object oid =
      List.find_map view.players ~f:(fun p ->
        List.find_map (p.battlefield @ p.graveyard @ p.exile) ~f:(fun o ->
          if o.id = oid then Option.map o.card ~f:(fun c -> c.name) else None))
      |> Option.value ~default:"a permanent"
    in
    let fallback_counter_move =
      List.find_map events ~f:(function
        | Table_event.Moved
            { from_zone = Zone.Stack
            ; to_zone = Zone.Graveyard owner
            ; seat = actor
            ; _
            }
          when actor <> owner -> Some (actor, owner)
        | _ -> None)
    in
    let last_stack_to_gy = ref None in
    List.concat_map events ~f:(fun ev ->
      match ev with
      | Table_event.Moved
          { from_zone = Zone.Stack
          ; to_zone = Zone.Graveyard owner
          ; seat = actor
          ; _
          } ->
        last_stack_to_gy := Some (actor, owner);
        []
      | Table_event.Attackers_declared { seat; attacker_ids; target_seat } ->
        (match
           Seat_mapping.to_proto mapping seat, Seat_mapping.to_proto mapping target_seat
         with
         | Some attacker, Some victim when not (P_seat.equal attacker victim) ->
           let amount = Int.max 2 (List.length attacker_ids * 2) in
           [ P_talk.Public_deed.Combat_damage { seq; attacker; victim; amount } ]
         | _ -> [])
      | Table_event.Spell_cast { stack_item_id = _; object_id = _; seat; label; targets } ->
        (match Seat_mapping.to_proto mapping seat with
         | None -> []
         | Some actor ->
           List.filter_map targets ~f:(function
             | Target.Player target_seat when target_seat <> seat ->
               Option.map (Seat_mapping.to_proto mapping target_seat) ~f:(fun victim ->
                 P_talk.Public_deed.Spell_damage
                   { seq; actor; victim; amount = 3; spell_name = label })
             | Target.Object oid ->
               (match owner_of_object oid with
                | Some victim_seat when victim_seat <> seat ->
                  Option.map (Seat_mapping.to_proto mapping victim_seat) ~f:(fun victim ->
                    P_talk.Public_deed.Destroyed_permanent
                      { seq
                      ; actor
                      ; victim
                      ; card_name = card_name_of_object oid
                      ; spell_name = label
                      })
                | _ -> None)
             | Target.Stack_item sid ->
               (match List.find view.stack ~f:(fun s -> s.id = sid) with
                | Some item when item.controller <> seat ->
                  Option.map (Seat_mapping.to_proto mapping item.controller) ~f:(fun victim ->
                    P_talk.Public_deed.Countered_spell
                      { seq; actor; victim; card_name = item.label })
                | _ -> None)
             | _ -> None))
      | Table_event.Stack_countered { stack_item_id = _; label } ->
        let attribution =
          match !last_stack_to_gy with
          | Some pair ->
            last_stack_to_gy := None;
            Some pair
          | None -> fallback_counter_move
        in
        (match attribution with
         | Some (actor_seat, owner_seat) when actor_seat <> owner_seat ->
           (match
              Seat_mapping.to_proto mapping actor_seat
            , Seat_mapping.to_proto mapping owner_seat
            with
            | Some actor, Some victim when not (P_seat.equal actor victim) ->
              [ P_talk.Public_deed.Countered_spell
                  { seq; actor; victim; card_name = label }
              ]
            | _ -> [])
         | _ -> [])
      | Table_event.Life_changed _
      | Table_event.Moved _
      | Table_event.Tapped _
      | Table_event.Stack_resolved _
      | Table_event.Turn_changed _
      | Table_event.Priority_changed _
      | Table_event.Token_created _
      | Table_event.Counter_changed _
      | Table_event.Arrow_added _
      | Table_event.Chat_posted _ -> [])
  ;;

  let of_visible_log
        ~mapping
        ~(players : View.Player_view.t list)
        (entries : Visible_log_entry.t list)
    : P_talk.Public_deed.t list
    =
    let find_victim_in_text ~actor_seat text =
      List.find_map players ~f:(fun p ->
        if p.seat <> actor_seat && String.is_substring text ~substring:p.name
        then Seat_mapping.to_proto mapping p.seat
        else None)
    in
    List.filter_map entries ~f:(fun entry ->
      match entry.actor with
      | None -> None
      | Some actor_seat ->
        (match Seat_mapping.to_proto mapping actor_seat with
         | None -> None
         | Some actor_proto ->
           if String.is_substring entry.text ~substring:" counters "
           then (
             match find_victim_in_text ~actor_seat entry.text with
             | Some victim ->
               Some
                 (P_talk.Public_deed.Countered_spell
                    { seq = entry.id
                    ; actor = actor_proto
                    ; victim
                    ; card_name = "a spell"
                    })
             | None -> None)
           else if String.is_substring entry.text ~substring:"Attacking "
           then (
             match find_victim_in_text ~actor_seat entry.text with
             | Some victim ->
               Some
                 (P_talk.Public_deed.Combat_damage
                    { seq = entry.id
                    ; attacker = actor_proto
                    ; victim
                    ; amount = 3
                    })
             | None -> None)
           else None))
  ;;
end
