open! Core
open Quadrille_table
open Quadrille_table_server
module S = Rules_session
module P = Protocol
module R = Quadrille_rules
module C = R.Cr_types.Cr_mana_cost
module D = R.Cr_card_dsl
module Deck = R.Deck

let decks =
  [ "ulalek_fused_atrocity", "Ulalek, Fused Atrocity"
  ; "zhulodok_void_gorger", "Zhulodok, Void Gorger"
  ; "silverquill_the_disputant", "Silverquill, the Disputant"
  ; "slimefoot_the_stowaway", "Slimefoot, the Stowaway"
  ]
;;

(* No overlay or remote card lookup. All front faces and rules have to be available to the
   same loader the rules-enforced lobby uses. *)
let presets () =
  let open Async in
  let custom_resolver _ = return (String.Map.empty, []) in
  let scryfall = Scryfall.create ~cache_dir:"." ~custom_resolver () in
  let presets = Bot_decks.load_presets ~repo_root:"../.." () in
  Deferred.List.map decks ~how:`Sequential ~f:(fun (key, name) ->
    let preset =
      List.find_exn presets ~f:(fun preset -> String.equal preset.id ("deck_" ^ key))
    in
    [%test_eq: string] name preset.commander;
    let%map prepared = Rules_deck.of_preset ~scryfall preset >>| Result.ok_or_failwith in
    [%test_eq: string] name prepared.commander_name;
    prepared)
;;

let state t viewer = S.project_rules_state t ~viewer ~seats_readiness:[]

let project t viewer =
  S.project_view_interned t ~catalog:(View.Card_catalog.create ()) ~viewer
;;

let apply t seat action =
  let decision_id = Option.value_exn (state t (Seat seat)).decision_id in
  S.apply_human_action t ~seat ~decision_id action |> Result.ok_or_failwith
;;

let on_update ~new_logs:_ = ()
let on_bots_changed () = ()
let room_code = "clash"

let create prepared =
  let open Async in
  let seats =
    List.mapi prepared ~f:(fun seat deck ->
      { S.Seat_setup.seat; name = sprintf "Player%d" seat; deck; bot = None })
  in
  S.create ~room_code ~seed:19012 ~seats ~on_update ~on_bots_changed ()
  >>| Result.ok_or_failwith
;;

let restore t =
  let open Async in
  let persisted =
    S.export_persisted_state t
    |> S.Persisted_state.yojson_of_t
    |> S.Persisted_state.t_of_yojson
  in
  S.close t;
  S.restore ~room_code ~persisted ~on_update ~on_bots_changed () >>| Result.ok_or_failwith
;;

let verify t =
  ignore
    (S.verify_replay_journal ~check_invariants:true (S.export_replay_journal t)
     |> Result.ok_or_failwith);
  S.close t
;;

(* The external compiler rejects free, repeatable activations and graveyard activations
   even when a built-in has native support. Check that its remaining validation rules
   agree with the registered coverage. *)
let%test_unit "All distinct Clash cards have full built-in rules, including three \
               outside the overlay sandbox"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%map prepared = presets () in
    let cards =
      List.concat_map prepared ~f:(fun p -> Deck.cards p.deck)
      |> List.dedup_and_sort ~compare:(fun a b -> String.compare a.name b.name)
    in
    [%test_eq: int] 280 (List.length cards);
    let restricted =
      List.filter_map cards ~f:(fun oracle ->
        match D.resolve oracle with
        | Builtin def ->
          [%test_eq: D.Coverage_tier.t] Full def.coverage;
          (match R.Cr_engine.validate_card_def ~oracle def with
           | Ok (checked, []) ->
             [%test_eq: D.Coverage_tier.t] Full checked.coverage;
             None
           | Error errors | Ok (_, errors) -> Some (oracle.name, errors))
        | Compiled _ | Fallback _ ->
          failwithf "Expected built-in rules for %s" oracle.name ())
    in
    let free =
      [ "activated[0] is a repeatable zero-cost activated ability (infinite loop risk)" ]
    in
    [%test_eq: (string * string list) list]
      [ "Ghost Town", free
      ; "Lightning Greaves", free
      ; ( "Metalwork Colossus"
        , [ "activated[0] has unsupported from_zone graveyard (only Battlefield is \
             supported)"
          ] )
      ]
      restricted)
;;

let%test_unit "Four offline Clash presets have 400 full rules cards, exact printed \
               costs, private hands and restorable sessions"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%bind prepared = presets () in
    List.iter prepared ~f:(fun prepared ->
      let deck = prepared.deck in
      [%test_eq: string list] [] (R.Deck_support.unsupported_names deck);
      let report = D.Coverage_report.compute [ Seat_0, deck ] in
      [%test_eq: int * int * int * int]
        (100, 100, 0, 0)
        ( report.total_cards
        , report.full_cards
        , report.partial_cards
        , report.fallback_cards );
      let leaders, board = Rules_deck.preview_cards prepared in
      [%test_eq: int * int] (1, 99) (List.length leaders, List.length board);
      List.iter (leaders @ board) ~f:(fun card ->
        assert (Option.is_some card.scryfall_id && not (String.is_empty card.type_line));
        let oracle = Rules_deck.card_ref_to_enriched_oracle card in
        let def = D.lookup_by_name oracle.name |> Option.value_exn ~message:oracle.name in
        let printed =
          if String.is_empty card.mana_cost
          then C.zero
          else Rules_deck.parse_cr_mana_cost_str card.mana_cost |> Result.ok_or_failwith
        in
        let cost =
          Option.value def.mana_cost_override ~default:(C.of_protocol oracle.mana_cost)
        in
        let normalized c = C.of_core (C.to_core c) in
        if not (C.equal (normalized cost) (normalized printed))
        then raise_s [%message "VTT mana mismatch" card.name (cost : C.t) (printed : C.t)]);
      let replay =
        Rules_deck.of_card_refs
          ~name:prepared.deck_name
          ~commanders:leaders
          ~mainboard:board
          ()
        |> Result.ok_or_failwith
      in
      [%test_eq: string list]
        (List.map (Deck.cards deck) ~f:(fun c -> c.name))
        (List.map (Deck.cards replay.deck) ~f:(fun c -> c.name)));
    let%bind t = create prepared in
    List.iter [ Viewer.Spectator; Seat 0; Seat 1; Seat 2; Seat 3 ] ~f:(fun viewer ->
      let view, entries = project t viewer in
      [%test_eq: int] 4 (List.length view.players);
      List.iter view.players ~f:(fun player ->
        let mine = Viewer.equal viewer (Seat player.seat) in
        [%test_eq: int * int * int]
          (92, 7, 1)
          (player.library_count, player.hand_count, List.length player.command);
        [%test_eq: int]
          (if mine then 7 else 0)
          (List.count player.hand ~f:(fun c -> Option.is_some c.card_id));
        let commander = List.hd_exn player.command in
        assert commander.is_commander;
        let entry =
          List.find_exn entries ~f:(fun c ->
            c.card_id = Option.value_exn commander.card_id)
        in
        [%test_eq: string] (snd (List.nth_exn decks player.seat)) entry.card.name;
        if player.seat = 0
        then [%test_eq: string] "{C/W}{C/U}{C/B}{C/R}{C/G}" entry.card.mana_cost));
    List.iteri prepared ~f:(fun seat _ ->
      S.set_hold_priority t ~seat true |> Result.ok_or_failwith;
      apply t seat (Choose_option_indices { indices = [ 0 ] }));
    let%bind () = S.advance_until_human_or_done t in
    let before = fst (project t Spectator) in
    let%bind t = restore t in
    let%map () = S.advance_until_human_or_done t in
    [%test_eq: View.t] before (fst (project t Spectator));
    verify t)
;;

(* Use a repeatable draw pile of cards from each admitted list so all four human seats can
   demonstrate their central interaction in one short game. All decisions go through the
   same projected choices as a web client. *)
let scripted_game draws =
  let open Async in
  let%bind prepared = presets () in
  let seats =
    List.map2_exn prepared draws ~f:(fun p cards ->
      let mainboard =
        List.concat_map cards ~f:(fun (name, n) ->
          let card =
            List.find_exn p.deck.mainboard ~f:(fun c -> String.equal c.name name)
          in
          List.init n ~f:(fun _ -> card))
      in
      { p with deck = { p.deck with mainboard } })
  in
  let%map t = create seats in
  List.iteri seats ~f:(fun seat _ ->
    S.set_hold_priority t ~seat true |> Result.ok_or_failwith;
    apply t seat (Choose_option_indices { indices = [ 0 ] }));
  t
;;

let play ~permanent =
  let open Async in
  let eldrazi = if permanent then "Eldrazi Devastator" else "Skittering Invasion" in
  let%bind t =
    scripted_game
      [ [ "Wastes", 10; "Sol Ring", 6; eldrazi, 5 ]
      ; [ "Wastes", 10; "Sol Ring", 6; "Eldrazi Devastator", 5 ]
      ; [ "Command Tower", 13; "Raise the Alarm", 8 ]
      ; [ "Command Tower", 14; "High Market", 7 ]
      ]
  in
  let cast = Array.create ~len:4 false in
  let paid = ref false
  and hits = ref 0
  and copied = ref false
  and sacrificed = ref false in
  let made = ref false
  and used_market = ref false
  and raised = ref 0
  and large = ref false
  and copied_spell = ref false in
  let rec play t fuel =
    let%bind () = S.advance_until_human_or_done t in
    let spectator = state t Spectator in
    assert (Option.is_none spectator.pending_prompt);
    let seat = Option.value_exn spectator.awaiting_seat in
    let s = state t (Seat seat) in
    let next action =
      apply t seat action;
      play t (fuel - 1)
    in
    let view, entries = project t Spectator in
    let names seat =
      let player = List.find_exn view.players ~f:(fun p -> p.seat = seat) in
      List.map player.battlefield ~f:(fun obj ->
        (List.find_exn entries ~f:(fun e -> e.card_id = Option.value_exn obj.card_id))
          .card
          .name)
    in
    let tokens seat token =
      List.count (names seat) ~f:(String.is_substring ~substring:token)
    in
    if fuel = 0 || view.turn_number > 12
    then
      raise_s
        [%message
          "Missing commander interaction"
            (!paid : bool)
            (!hits : int)
            (!copied : bool)
            (!sacrificed : bool)
            (cast : bool array)
            (List.map (List.range 0 4) ~f:names : string list list)];
    let can_float =
      seat = 0
      &&
      match s.pending_prompt with
      | Some (Priority _) -> true
      | _ -> false
    in
    if !paid
       && !hits = 2
       && !copied
       && !sacrificed
       && List.is_empty view.stack
       && (permanent || can_float)
    then (
      assert (Array.for_all cast ~f:Fn.id);
      if permanent
      then (
        let cards =
          List.filter_map (List.hd_exn view.players).battlefield ~f:(fun obj ->
            let card =
              (List.find_exn entries ~f:(fun e ->
                 e.card_id = Option.value_exn obj.card_id))
                .card
            in
            Option.some_if (String.equal card.name eldrazi) (obj.id, card))
        in
        [%test_eq: int] 2 (List.length cards);
        let original, copy =
          List.partition_tf cards ~f:(fun (_, card) -> not card.is_token)
        in
        let id, card = List.hd_exn original
        and token_id, token = List.hd_exn copy in
        assert (id <> token_id);
        assert (Option.is_some card.scryfall_id);
        [%test_eq: string option] card.scryfall_id token.scryfall_id)
      else (
        [%test_eq: int] 10 (tokens 0 "Spawn");
        let spawned =
          List.filter entries ~f:(fun e ->
            String.is_substring e.card.name ~substring:"Spawn Token")
        in
        [%test_eq: int] 1 (List.length spawned);
        let spawn = (List.hd_exn spawned).card in
        [%test_eq: string] "Token Creature — Eldrazi Spawn" spawn.type_line;
        [%test_eq: string] "Sacrifice this token: Add {C}.\nColorless" spawn.oracle_text;
        [%test_eq: string] spawn.oracle_text (List.hd_exn spawn.faces).oracle_text;
        let choices =
          match s.pending_prompt with
          | Some (Priority { choices }) -> choices
          | _ -> failwith "Expected priority for a voluntary mana sacrifice"
        in
        let sacrifices =
          List.filter_map choices ~f:(fun choice ->
            match choice.kind with
            | Cast_spell { card_id; card_name; target = None; _ }
              when String.is_substring card_name ~substring:"Sacrifice: Add {C}" ->
              assert (List.mem s.playable_card_ids card_id ~equal:Int.equal);
              Some (choice.index, card_id)
            | _ -> None)
        in
        [%test_eq: int] 10 (List.length sacrifices);
        let index, id = List.hd_exn sacrifices in
        let floating (st : P.Rules_state_view.t) =
          let meta = List.find_exn st.players_meta ~f:(fun p -> p.seat = 0) in
          List.Assoc.find meta.mana_pool ~equal:String.equal "C"
          |> Option.value ~default:0
        in
        let before = floating s in
        apply t 0 (Choose_legal_index { index });
        let after, _ = project t Spectator in
        assert (List.is_empty after.stack);
        [%test_eq: int] (before + 1) (floating (state t (Seat 0)));
        assert (
          not
            (List.exists (List.hd_exn after.players).battlefield ~f:(fun o -> o.id = id))));
      [%test_eq: int] 1 (tokens 1 "Eldrazi Devastator");
      [%test_eq: int] 5 (tokens 2 "Soldier");
      [%test_eq: int] 0 (tokens 3 "Saproling");
      [%test_eq: int list] [ 39; 39; 39; 42 ] (List.map view.players ~f:(fun p -> p.life));
      verify t;
      return ())
    else (
      match s.pending_prompt with
      | Some (Priority { choices }) ->
        let find f =
          List.find_map choices ~f:(fun c -> Option.some_if (f c.kind) c.index)
        in
        let named name =
          find (function
            | Cast_spell { card_name; _ } -> String.equal name card_name
            | _ -> false)
        in
        let first =
          find (function
            | Play_land _ -> true
            | _ -> false)
        in
        let leader =
          find (function
            | Cast_spell { from_command_zone = true; _ } -> true
            | _ -> false)
        in
        let play_one index = next (Choose_legal_index { index }) in
        let attempt choice on_cast =
          match choice with
          | Some index ->
            on_cast ();
            play_one index
          | None -> next (Pass { standing_yield = None })
        in
        let cast_one name on_cast = attempt (named name) on_cast in
        (match Option.first_some first (named "Sol Ring") with
         | Some index -> play_one index
         | None when not cast.(seat) -> attempt leader (fun () -> cast.(seat) <- true)
         | None when (not (List.is_empty view.stack)) || view.active_player <> seat ->
           next (Pass { standing_yield = None })
         | None when seat = 0 && (not !copied_spell) && List.length (names seat) >= 10 ->
           cast_one eldrazi (fun () -> copied_spell := true)
         | None when seat = 1 && not !large ->
           cast_one "Eldrazi Devastator" (fun () -> large := true)
         | None when seat = 2 && !raised < 2 ->
           cast_one "Raise the Alarm" (fun () -> Int.incr raised)
         | None when seat = 3 && not !made ->
           cast_one "Activate: Slimefoot, the Stowaway — Create a Saproling" (fun () ->
             made := true)
         | None when seat = 3 && not !used_market ->
           cast_one "Activate: High Market — Sacrifice to gain 1 life" (fun () ->
             used_market := true)
         | None -> next (Pass { standing_yield = None }))
      | Some (Declare_attackers _) -> next (Declare_attackers { assignments = [] })
      | Some (Declare_blockers _) -> next (Declare_blockers { assignments = [] })
      | Some (Choose_options { header; options; min_choices; _ }) ->
        let find text =
          List.findi options ~f:(fun _ s -> String.is_substring s ~substring:text)
          |> Option.map ~f:fst
        in
        let pick text =
          Option.value_exn (find text) ~message:(String.concat ~sep:" / " options)
        in
        let answer indices = next (Choose_option_indices { indices }) in
        if String.is_substring header ~substring:"Ulalek"
        then (
          [%test_eq: int] 0 seat;
          paid := true;
          let%bind restored = restore t in
          let%bind () = S.advance_until_human_or_done restored in
          [%test_eq: P.Rules_prompt.t option]
            s.pending_prompt
            (state restored (Seat seat)).pending_prompt;
          apply restored seat (Choose_option_indices { indices = [ pick "Pay {C}{C}" ] });
          play restored (fuel - 1))
        else if String.is_substring header ~substring:"Casualty"
        then (
          [%test_eq: int] 2 seat;
          [%test_eq: int] 0 min_choices;
          match find "Soldier" with
          | None -> answer []
          | Some index ->
            copied := true;
            answer [ index ])
        else if String.is_substring header ~substring:"Cast without paying"
        then (
          [%test_eq: int] 1 seat;
          Int.incr hits;
          answer [ pick "Cast Sol Ring" ])
        else if String.is_substring header ~substring:"High Market"
        then (
          [%test_eq: int] 3 seat;
          sacrificed := true;
          answer [ pick "Saproling" ])
        else if String.is_prefix header ~prefix:"Order your triggers"
        then (
          [%test_eq: int] 2 min_choices;
          assert (List.for_all options ~f:(String.is_substring ~substring:"Cascade"));
          answer [ 1; 0 ])
        else raise_s [%message "Unexpected choice" header (options : string list)]
      | prompt ->
        raise_s [%message "Unexpected prompt" (prompt : P.Rules_prompt.t option)])
  in
  play t 1600
;;

let%test_unit "Human seats use hybrid mana, copy a Kindred spell, cast both cascades, \
               pay casualty and drain on a Saproling sacrifice"
  =
  Async.Thread_safe.block_on_async_exn (fun () -> play ~permanent:false)
;;

let%test_unit "An Ulalek permanent copy has independent token status and retains the \
               original artwork"
  =
  Async.Thread_safe.block_on_async_exn (fun () -> play ~permanent:true)
;;

(* The two artifacts create tokens of the same name, cost, size and type with distinct
   abilities. Check the catalog used by real clients and a reconnect while an opponent
   could still respond to announced modes. *)
let split_tokens artifact creature keywords =
  let open Async in
  let connections = "Black Market Connections" in
  let%bind t =
    scripted_game
      [ [ "Wastes", 21 ]
      ; [ "Phyrexia's Core", 10; "Sol Ring", 6; artifact, 5 ]
      ; [ "Swamp", 14; connections, 7 ]
      ; [ "Forest", 21 ]
      ]
  in
  let announced = ref false
  and cast = ref false
  and used = ref false
  and built = ref false in
  let check_modes t =
    List.iter [ Viewer.Spectator; Seat 0; Seat 1; Seat 2; Seat 3 ] ~f:(fun viewer ->
      let view, _ = project t viewer in
      let label = (List.hd_exn view.stack).label in
      List.iter [ "Sell Contraband"; "Hire a Mercenary" ] ~f:(fun substring ->
        if not (String.is_substring label ~substring)
        then raise_s [%message label substring]);
      assert (not (String.is_substring label ~substring:"Buy Information"));
      [%test_eq: int] 40 (List.nth_exn view.players 2).life)
  in
  let rec loop t fuel =
    let%bind () = S.advance_until_human_or_done t in
    let view, entries = project t Spectator in
    let board seat =
      List.map (List.nth_exn view.players seat).battlefield ~f:(fun obj ->
        List.find_exn entries ~f:(fun entry ->
          entry.card_id = Option.value_exn obj.card_id))
    in
    let tokens = List.filter (board 1) ~f:(fun e -> e.card.is_token) in
    if fuel = 0 || view.turn_number > 12
    then
      raise_s
        [%message
          "Missing artifact or token"
            artifact
            (!announced : bool)
            (!cast : bool)
            (!used : bool)
            (!built : bool)
            (List.map (board 1) ~f:(fun e -> e.card.name) : string list)];
    if !announced && !used && List.is_empty view.stack && not (List.is_empty tokens)
    then (
      let num = List.length keywords in
      [%test_eq: int] num (List.length tokens);
      [%test_eq: int]
        num
        (List.length
           (List.dedup_and_sort
              (List.map tokens ~f:(fun e -> e.card_id))
              ~compare:Int.compare));
      let lines =
        List.map tokens ~f:(fun e ->
          let card = e.card in
          [%test_eq: int] 1 (List.length card.faces);
          let face = List.hd_exn card.faces in
          [%test_eq: string] (creature ^ " Token") card.name;
          [%test_eq: string] "token" card.layout;
          [%test_eq: string] ("Token Artifact Creature — " ^ creature) card.type_line;
          [%test_eq: string] card.type_line face.type_line;
          [%test_eq: string] card.oracle_text face.oracle_text;
          [%test_eq: string option] (Some "3") face.power;
          [%test_eq: string option] (Some "3") face.toughness;
          face.oracle_text)
      in
      let sort = List.sort ~compare:String.compare in
      [%test_eq: string list]
        (sort (List.map keywords ~f:(fun k -> k ^ "\nColorless")))
        (sort lines);
      let mercenary =
        List.find_exn (board 2) ~f:(fun e ->
          String.is_substring e.card.name ~substring:"Shapeshifter")
      in
      assert (String.is_substring mercenary.card.oracle_text ~substring:"Changeling");
      verify t;
      return ())
    else (
      let seat = Option.value_exn (state t Spectator).awaiting_seat in
      let next action =
        apply t seat action;
        loop t (fuel - 1)
      in
      match (state t (Seat seat)).pending_prompt with
      | Some (Priority { choices }) ->
        let find f =
          List.find_map choices ~f:(fun c -> Option.some_if (f c.kind) c.index)
        in
        let named name =
          find (function
            | Cast_spell { card_name; _ } -> String.equal name card_name
            | _ -> false)
        in
        let land_index =
          find (function
            | Play_land _ -> true
            | _ -> false)
        in
        let pass () = next (Pass { standing_yield = None }) in
        let take index = next (Choose_legal_index { index }) in
        let once flag name =
          match named name with
          | Some i ->
            flag := true;
            take i
          | None -> pass ()
        in
        if (not (List.is_empty view.stack)) || view.active_player <> seat
        then pass ()
        else (
          match Option.first_some land_index (named "Sol Ring") with
          | Some index -> take index
          | None when seat = 2 && not !built -> once built connections
          | None when seat = 1 && not !cast -> once cast artifact
          | None when seat = 1 && !cast && not !used ->
            once used "Activate: Phyrexia's Core — Sacrifice to gain 1 life"
          | None -> pass ())
      | Some (Declare_attackers _) -> next (Declare_attackers { assignments = [] })
      | Some (Declare_blockers _) -> next (Declare_blockers { assignments = [] })
      | Some (Choose_options { header; options; min_choices; _ }) ->
        let answer indices = next (Choose_option_indices { indices }) in
        if String.is_substring header ~substring:connections && not !announced
        then (
          announced := true;
          [%test_eq: int] 2 seat;
          apply t seat (Choose_option_indices { indices = [ 2; 0 ] });
          let%bind () = S.advance_until_human_or_done t in
          check_modes t;
          let%bind restored = restore t in
          let%bind () = S.advance_until_human_or_done restored in
          check_modes restored;
          loop restored (fuel - 1))
        else if String.is_substring header ~substring:connections
        then answer [ 0 ]
        else if String.is_substring header ~substring:"Phyrexia's Core"
        then (
          let index, _ =
            List.findi_exn options ~f:(fun _ s ->
              String.is_substring s ~substring:artifact)
          in
          answer [ index ])
        else if String.is_substring (String.lowercase header) ~substring:"discard"
        then answer (List.range 0 min_choices)
        else
          raise_s
            [%message "Unexpected split token choice" header (options : string list)]
      | prompt ->
        raise_s
          [%message "Unexpected split token prompt" (prompt : P.Rules_prompt.t option)])
  in
  loop t 2200
;;

let%test_unit "Wurmcoil tokens have distinct faces and public chosen modes survive a \
               reconnect"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    split_tokens "Wurmcoil Engine" "Phyrexian Wurm" [ "Deathtouch"; "Lifelink" ])
;;

let%test_unit "Triplicate Titan's flying, vigilance and trample Golems stay distinct" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    split_tokens "Triplicate Titan" "Golem" [ "Flying"; "Vigilance"; "Trample" ])
;;
