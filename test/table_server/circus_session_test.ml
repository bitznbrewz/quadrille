open! Core
open Quadrille_table
open Quadrille_table_server
module S = Rules_session
module P = Protocol
module Deck = Quadrille_rules.Deck

let check_printings (prepared : Rules_deck.prepared_deck) =
  let open Yojson.Safe.Util in
  let pins = Yojson.Safe.from_file "../../data/preset_attractions.json" |> to_list in
  let bundle = Yojson.Safe.from_string Quadrille_rules.Preset_oracle.json |> to_list in
  [%test_eq: int] 22 (List.length pins);
  List.iter pins ~f:(fun pin ->
    let name = member "name" pin |> to_string in
    let uuid = member "id" pin |> to_string in
    let row =
      List.find_exn bundle ~f:(fun c -> String.equal uuid (member "id" c |> to_string))
    in
    let card = Map.find_exn prepared.card_art (String.lowercase name) in
    [%test_eq: string option] (Some uuid) card.scryfall_id;
    [%test_eq: string]
      (member "collector_number" pin |> to_string)
      (member "collector_number" row |> to_string);
    let face = List.hd_exn card.faces in
    [%test_eq: string] (member "oracle_text" pin |> to_string) face.oracle_text;
    assert (String.is_substring (Option.value_exn face.image_uri) ~substring:uuid);
    [%test_eq: int list]
      (member "attraction_lights" pin |> to_list |> List.map ~f:to_int)
      (Deck.attraction_lights card.name))
;;

let offline_import () =
  let open Async in
  (* Simulate an unrelated printing from the name resolver. All other metadata, including
     the alternate costs, must come from the bundle. *)
  let custom_resolver _ =
    let wrong = Card_ref.simple ~scryfall_id:"wrong-variant" "Balloon Stand" in
    return (String.Map.singleton "balloon stand" wrong, [])
  in
  let scryfall = Scryfall.create ~cache_dir:"." ~custom_resolver () in
  let%map prepared =
    Rules_protocol_test.import_example ~scryfall "circus_of_value.txt"
  in
  [%test_eq: string] "Myra the Magnificent" prepared.commander_name;
  prepared
;;

let state t viewer = S.project_rules_state t ~viewer ~seats_readiness:[]

let project t viewer =
  S.project_view_interned t ~catalog:(View.Card_catalog.create ()) ~viewer
;;

let seat_zero (v : View.t) = List.find_exn v.players ~f:(fun player -> player.seat = 0)

let check_private t =
  List.iter [ Viewer.Spectator; Seat 0; Seat 1 ] ~f:(fun viewer ->
    let self = Viewer.equal viewer (Seat 0) in
    let s = state t viewer in
    let p = List.find_exn s.players_meta ~f:(fun pm -> pm.seat = 0) in
    [%test_eq: int] (if self then 23 else 0) (List.length p.wishboard);
    [%test_eq: bool] self (List.mem p.wishboard "Inevitable Betrayal" ~equal:String.equal);
    let v, entries = project t viewer in
    [%test_eq: int] 23 (Option.value_exn (seat_zero v).rules_status).wishboard_count;
    assert (
      not
        (List.exists entries ~f:(fun c -> String.equal c.card.name "Inevitable Betrayal"))))
;;

let seats prepared =
  List.init 2 ~f:(fun seat ->
    { S.Seat_setup.seat; name = sprintf "Player%d" seat; deck = prepared; bot = None })
;;

let on_update ~new_logs:_ = ()
let on_bots_changed () = ()

let create room_code prepared =
  let open Async in
  S.create ~room_code ~seed:42 ~seats:(seats prepared) ~on_update ~on_bots_changed ()
  >>| Result.ok_or_failwith
;;

let%test_unit "Myra import admits the complete deck offline with all 22 pinned \
               variants"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%bind prepared = offline_import () in
    let deck = prepared.deck in
    [%test_eq: string list] [] (Quadrille_rules.Deck_support.unsupported_names deck);
    let report = Quadrille_rules.Cr_card_dsl.Coverage_report.compute [ Seat_0, deck ] in
    [%test_eq: int * int * int * int]
      (145, 143, 2, 0)
      (report.total_cards, report.full_cards, report.partial_cards, report.fallback_cards);
    let commanders, mainboard = Rules_deck.preview_cards prepared in
    [%test_eq: int * int * int * int]
      (1, 99, 22, 23)
      ( List.length commanders
      , List.length mainboard
      , List.length deck.attractions
      , List.length deck.wishboard );
    check_printings prepared;
    let%map t = create "circus" prepared in
    check_private t;
    [%test_eq: int]
      22
      (Option.value_exn (seat_zero (fst (project t Spectator))).rules_status)
        .attraction_deck_count;
    S.close t)
;;

let apply t seat action =
  let decision_id = Option.value_exn (state t (Seat seat)).decision_id in
  S.apply_human_action t ~seat ~decision_id action |> Result.ok_or_failwith
;;

(* Keep both auxiliary decks exactly as imported. A short, deterministic main deck lets
   the human seat reach the relevant plays in a few turns. *)
let scenario room_code cards =
  let open Async in
  let%bind prepared = offline_import () in
  let card name =
    List.find_exn prepared.deck.mainboard ~f:(fun card -> String.equal card.name name)
  in
  let mainboard =
    List.concat_map cards ~f:(fun (name, n) -> List.init n ~f:(fun _ -> card name))
  in
  let prepared = { prepared with deck = { prepared.deck with mainboard } } in
  let%map t = create room_code prepared in
  List.iter [ 0; 1 ] ~f:(fun seat ->
    S.set_hold_priority t ~seat true |> Result.ok_or_failwith;
    apply t seat (Choose_option_indices { indices = [ 0 ] }));
  t
;;

let%test_unit "A human can foretell privately, open an Attraction, then visit across \
               session restore"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let room_code = "visit" in
    let%bind t =
      scenario
        room_code
        [ "Island", 12; "Delayed Blast Fireball", 6; "Command Performance", 6 ]
    in
    let foretell_id = ref None in
    let rec play fuel =
      if fuel = 0 then failwith "No Visit occurred";
      let%bind () = S.advance_until_human_or_done t in
      let p = seat_zero (fst (project t Spectator)) in
      let status = Option.value_exn p.rules_status in
      if Option.is_some status.last_visit
      then return ()
      else (
        let seat = Option.value_exn (state t (Seat 0)).awaiting_seat in
        let s = state t (Seat seat) in
        let next action =
          apply t seat action;
          play (fuel - 1)
        in
        match s.pending_prompt with
        | Some (Priority { choices }) ->
          let find f =
            List.find_map choices ~f:(fun c ->
              if seat = 0 && f c.kind then Some c.index else None)
          in
          let special =
            find (function
              | Special_action { action = `Foretell; card_id; cost; _ }
                when Option.is_none !foretell_id ->
                assert (List.mem s.playable_card_ids card_id ~equal:Int.equal);
                [%test_eq: string] "{2}" cost;
                foretell_id := Some card_id;
                true
              | _ -> false)
          in
          let play_land =
            find (function
              | Play_land _ -> true
              | _ -> false)
          in
          let command =
            find (function
              | Cast_spell { card_name = "Command Performance"; _ } ->
                Option.is_some !foretell_id && status.attraction_deck_count = 22
              | _ -> false)
          in
          (match Option.first_some special (Option.first_some play_land command) with
           | Some index -> next (Choose_legal_index { index })
           | None -> next (Pass { standing_yield = None }))
        | Some (Declare_attackers _) -> next (Declare_attackers { assignments = [] })
        | Some (Declare_blockers _) -> next (Declare_blockers { assignments = [] })
        | Some (Choose_options { options; min_choices; _ }) ->
          let indices =
            if List.mem options "Open an Attraction" ~equal:String.equal
            then
              List.filter_mapi options ~f:(fun i opt ->
                Option.some_if
                  (String.equal opt "Open an Attraction"
                   || String.equal opt "Get two tickets")
                  i)
            else List.take (List.range 0 (List.length options)) min_choices
          in
          next (Choose_option_indices { indices })
        | prompt ->
          raise_s [%message "Unexpected prompt" (prompt : P.Rules_prompt.t option)])
    in
    let%bind () = play 800 in
    let id = Option.value_exn !foretell_id in
    let check t =
      check_private t;
      List.iter [ Viewer.Spectator; Seat 0; Seat 1 ] ~f:(fun viewer ->
        let v, entries = project t viewer in
        let p = seat_zero v in
        let obj =
          List.find_exn p.exile ~f:(fun obj ->
            obj.face_down
            && Option.exists obj.rules_status ~f:(fun rs -> rs.foretold))
        in
        if Viewer.equal viewer (Seat 0)
        then [%test_eq: int] id obj.id
        else assert (obj.id <> id && obj.id >= 1_000_000);
        assert (obj.face_down && (Option.value_exn obj.rules_status).foretold);
        [%test_eq: bool] (Viewer.equal viewer (Seat 0)) (Option.is_some obj.card_id);
        let ride =
          List.find_exn p.battlefield ~f:(fun obj -> Option.is_some obj.rules_status)
        in
        let name =
          (List.find_exn entries ~f:(fun c -> c.card_id = Option.value_exn ride.card_id))
            .card
            .name
        in
        let lights = (Option.value_exn ride.rules_status).attraction_lights in
        [%test_eq: int list] (Deck.attraction_lights name) lights;
        assert (not (List.is_empty lights));
        let status = Option.value_exn p.rules_status in
        [%test_eq: int * int] (21, 2) (status.attraction_deck_count, status.tickets);
        let visit = Option.value_exn status.last_visit in
        [%test_eq: int list] [ visit.result ] visit.rolls;
        [%test_eq: string list]
          (if List.mem lights visit.result ~equal:Int.equal then [ name ] else [])
          visit.attractions;
        let logs = List.map (S.full_log_for_viewer t viewer) ~f:(fun log -> log.text) in
        let contains substring = List.exists logs ~f:(String.is_substring ~substring) in
        assert (contains "foretells a card face down" && contains "rolls a d6");
        if Viewer.equal viewer Spectator
        then assert (not (contains "Delayed Blast Fireball")))
    in
    check t;
    let persisted =
      S.export_persisted_state t
      |> S.Persisted_state.yojson_of_t
      |> S.Persisted_state.t_of_yojson
    in
    S.close t;
    let%bind restored =
      S.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let%map () = S.advance_until_human_or_done restored in
    check restored;
    ignore
      (S.verify_replay_journal ~check_invariants:true (S.export_replay_journal restored)
       |> Result.ok_or_failwith);
    S.close restored)
;;

let%test_unit "Burning Wish prompts only its owner, reveals the chosen card and offers \
               Suspend"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%bind t = scenario "wish" [ "Island", 10; "Mountain", 10; "Burning Wish", 10 ] in
    let chosen = ref false in
    let suspended_id = ref None in
    let rec play fuel =
      if fuel = 0 then failwith "Expected to Wish and suspend";
      let%bind () = S.advance_until_human_or_done t in
      let seat = Option.value_exn (state t (Seat 0)).awaiting_seat in
      let s = state t (Seat seat) in
      let next action =
        apply t seat action;
        play (fuel - 1)
      in
      if Option.is_some !suspended_id
      then return ()
      else (
        match s.pending_prompt with
        | Some (Priority { choices }) ->
          let find f =
            List.find_map choices ~f:(fun c ->
              Option.some_if (seat = 0 && f c.kind) c.index)
          in
          let suspend =
            find (function
              | Special_action
                  { action = `Suspend 4; card_id; card_name = "Ancestral Vision"; cost }
                ->
                assert !chosen;
                [%test_eq: string] "{U}" cost;
                assert (List.mem s.playable_card_ids card_id ~equal:Int.equal);
                suspended_id := Some card_id;
                true
              | _ -> false)
          in
          let land_play =
            find (function
              | Play_land _ -> true
              | _ -> false)
          in
          let wish =
            find (function
              | Cast_spell { card_name = "Burning Wish"; _ } -> not !chosen
              | _ -> false)
          in
          (match Option.first_some suspend (Option.first_some land_play wish) with
           | Some index -> next (Choose_legal_index { index })
           | None -> next (Pass { standing_yield = None }))
        | Some (Declare_attackers _) -> next (Declare_attackers { assignments = [] })
        | Some (Declare_blockers _) -> next (Declare_blockers { assignments = [] })
        | Some (Choose_options { header; options; _ })
          when String.is_substring header ~substring:"wishboard" ->
          [%test_eq: int] 0 seat;
          assert (not (List.mem options "Big Score" ~equal:String.equal));
          List.iter [ Viewer.Spectator; Seat 1 ] ~f:(fun viewer ->
            assert (Option.is_none (state t viewer).pending_prompt));
          let index, _ =
            List.findi_exn options ~f:(fun _ -> String.equal "Ancestral Vision")
          in
          chosen := true;
          next (Choose_option_indices { indices = [ index ] })
        | Some (Choose_options { min_choices; _ }) ->
          next (Choose_option_indices { indices = List.range 0 min_choices })
        | prompt ->
          raise_s [%message "Unexpected prompt" (prompt : P.Rules_prompt.t option)])
    in
    let%map () = play 800 in
    List.iter [ Viewer.Spectator; Seat 1; Seat 0 ] ~f:(fun viewer ->
      let v, entries = project t viewer in
      let p = seat_zero v in
      [%test_eq: int] 22 (Option.value_exn p.rules_status).wishboard_count;
      let card =
        List.find_exn p.exile ~f:(fun obj -> obj.id = Option.value_exn !suspended_id)
      in
      [%test_eq: int option] (Some 4) (Option.value_exn card.rules_status).suspended;
      let actual =
        (List.find_exn entries ~f:(fun c -> c.card_id = Option.value_exn card.card_id))
          .card
      in
      [%test_eq: string] "Ancestral Vision" actual.name;
      let log = S.full_log_for_viewer t viewer in
      let contains substring =
        List.exists log ~f:(fun l -> String.is_substring l.text ~substring)
      in
      assert (contains "Revealed Ancestral Vision" && contains "suspends Ancestral Vision");
      assert (not (contains "Inevitable Betrayal")));
    ignore
      (S.verify_replay_journal ~check_invariants:true (S.export_replay_journal t)
       |> Result.ok_or_failwith);
    S.close t)
;;
