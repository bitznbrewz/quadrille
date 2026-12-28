open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module Dsl = Cr_card_dsl
module E = Evaluated_characteristics
module Journal = Quadrille_pod.Replay_journal

let eval t (obj : Cr_object.t) = I.evaluated_object t obj.id |> Option.value_exn
let printed () = from_catalog "Shapeshifter"

let%test_unit "Printed Shapeshifter's number choices are unsupported" =
  let oracle = printed () in
  assert (not (Dsl.has_builtin oracle.name || Dsl.has_compiled oracle.name));
  [%test_eq: Dsl.Coverage_tier.t] Fallback (Dsl.lookup oracle).coverage;
  let t = engine () in
  let ev = eval t (I.put_on_battlefield t ~owner:Seat_0 oracle) in
  assert (E.is_artifact ev && E.is_creature ev);
  assert (not (E.has_keyword ev Changeling || E.has_creature_type ev "Soldier"))
;;

let hire options =
  let index =
    List.findi_exn options ~f:(fun _ label ->
      String.is_prefix label ~prefix:"Hire a Mercenary")
    |> fst
  in
  Action.Choose_option_indices [ index ]
;;

let check_token (token : Cr_object.t) ev =
  assert token.is_token;
  [%test_eq: string] "Shapeshifter Token" (Cr_object.physical_name token);
  [%test_eq: Card.Color.t list] [] ev.E.colors;
  [%test_eq: int * int] (3, 2) (E.effective_power ev, E.effective_toughness ev);
  assert (E.has_keyword ev Changeling && E.has_creature_type ev "Soldier");
  assert (not (E.is_artifact ev || E.has_keyword ev Flying))
;;

let%test_unit "CR 111.3–4, 702.73a and 613.1d,f: changeling acts before ability loss" =
  let t = engine ~phase:Draw () in
  let put = I.put_on_battlefield t ~owner:Seat_0 in
  ignore (put (card "Black Market Connections") : Cr_object.t);
  (match until t (fun () -> false) with
   | Seat_0, Choose_options { options; _ } -> act t Seat_0 (hire options)
   | _, prompt ->
     raise_s [%message "Expected the market's modes" (prompt : Action.Prompt_kind.t)]);
  settle t;
  let token = List.find_exn (I.battlefield t) ~f:(fun obj -> obj.is_token) in
  check_token token (eval t token);
  let copycat = put { (printed ()) with name = Cr_object.physical_name token } in
  assert (not (E.has_keyword (eval t copycat) Changeling));
  ignore (put (from_catalog "Captain of the Watch") : Cr_object.t);
  let soldier = eval t token in
  assert (E.has_keyword soldier Vigilance && E.effective_power soldier = 4);
  ignore (put (from_catalog "Dress Down") : Cr_object.t);
  let stripped = eval t token in
  assert (not (E.has_keyword stripped Changeling));
  assert (E.has_creature_type stripped "Soldier" && E.has_creature_type stripped "Wizard");
  let mutation = put (from_catalog "Darksteel Mutation") in
  I.attach_to t ~attachment_id:mutation.id ~target_id:token.id;
  let insect = eval t token in
  assert (
    E.has_creature_type insect "Insect" && not (E.has_creature_type insect "Soldier"))
;;

(* Play from the opening hand, without any state edits that the saved game would miss. The
   only nonland spells in hand are the two cards under test. *)
let record_game () =
  let swamps = List.init 14 ~f:(fun _ -> card "Swamp") in
  let deck : Deck.t =
    { name = "Tokens"
    ; commander = card "Liesa, Shroud of Dusk"
    ; partner = None
  ; attractions = []
  ; wishboard = []
    ; mainboard = swamps
    ; primer = ""
    }
  in
  let mainboard = printed () :: card "Black Market Connections" :: swamps in
  let decks = [ Seat.Seat_0, { deck with mainboard }; Seat_1, deck ] in
  let overlay =
    { (Dsl.Card_def.default
         ~name:"Shapeshifter"
         ~coverage:(Partial "Test grants flying only"))
      with
      extra_keywords = [ Flying ]
    }
  in
  let extra_defs = String.Map.singleton overlay.name overlay in
  let seed = 808 in
  let t = Cr_rules_test.make_test_engine ~decks ~seed ~extra_defs () in
  Cr_engine.set_check_invariants t true;
  let log =
    Journal.Recorder.create
      ~game_id:(Cr_engine.game_id t)
      ~seed
      ~max_turns:25
      ~enable_talk:false
      ~decks
      ()
  in
  let rec play remaining =
    if remaining = 0 then failwith "Did not reach the token and printed card";
    let seat, prompt = decision t in
    let action =
      match prompt with
      | Priority choices ->
        (match
           Cr_rules_test.find_choice_idx choices ~f:(function
             | Play_land _ | Cast_spell { from_command_zone = false; _ } -> true
             | _ -> false)
         with
         | Some index -> Action.Choose_legal_index { index; mana_constraint = None }
         | None -> Pass { standing_yield = None })
      | Choose_options { options; _ } -> hire options
      | Declare_attackers _ -> Declare_attackers []
      | Declare_blockers _ -> Declare_blockers []
    in
    act t seat action;
    Journal.Recorder.record_action log ~seat ~action ~expected_ok:true;
    let battlefield = I.battlefield t in
    if not
         (List.exists battlefield ~f:(fun obj -> obj.is_token)
          && List.exists battlefield ~f:(fun obj ->
            (not obj.is_token) && String.equal (Cr_object.physical_name obj) "Shapeshifter"))
    then play (remaining - 1)
  in
  play 300;
  ( t
  , Journal.Recorder.finalize
      ~extra_defs:(Map.to_alist extra_defs)
      ~events:(Cr_engine.events t)
      log )
;;

let%test_unit "A printed-card overlay stays separate from the token across save and \
               reload"
  =
  let check t =
    let printed =
      List.find_exn (I.battlefield t) ~f:(fun obj ->
        (not obj.is_token) && String.equal (Cr_object.physical_name obj) "Shapeshifter")
      |> eval t
    in
    assert (E.has_keyword printed Flying && not (E.has_keyword printed Changeling));
    let token = List.find_exn (I.battlefield t) ~f:(fun obj -> obj.is_token) in
    check_token token (eval t token)
  in
  let t, journal = record_game () in
  check t;
  let path = Stdlib.Filename.temp_file "quadrille_tokens_" ".sexp" in
  let saved =
    Exn.protect
      ~finally:(fun () -> Stdlib.Sys.remove path)
      ~f:(fun () ->
        Journal.save_file path journal;
        match Journal.load_file path |> Result.ok_or_failwith with
        | Journal.Loaded_file.Journal saved -> saved
        | Legacy_events _ -> failwith "Expected a replay journal")
  in
  ignore (Journal.verify saved |> Result.ok_or_failwith : Journal.Verify_report.t);
  let restored =
    Cr_rules_test.make_test_engine
      ~decks:saved.decks
      ~seed:saved.seed
      ~extra_defs:(String.Map.of_alist_exn saved.extra_defs)
      ()
  in
  Cr_engine.set_check_invariants restored true;
  let in_talk_window = ref false in
  List.iteri saved.steps ~f:(fun idx step ->
    Journal.apply_recorded_step
      ~round_mulligans:saved.round_mulligans
      restored
      ~in_talk_window
      ~idx
      step
    |> Result.ok_or_failwith);
  check restored
;;

let%test_unit "CR 704.5d / #28: departed-token tracking clears tokens in graveyard, \
               exile, hand, and library and preserves rollback"
  =
  let t = engine ~phase:Draw () in
  Cr_engine.set_check_invariants t true;
  ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Black Market Connections") : Cr_object.t);
  (match until t (fun () -> false) with
   | Seat_0, Choose_options { options; _ } -> act t Seat_0 (hire options)
   | _, prompt ->
     raise_s [%message "Expected Black Market Connections" (prompt : Action.Prompt_kind.t)]);
  settle t;
  let token = List.find_exn (I.battlefield t) ~f:(fun obj -> obj.is_token) in
  (* 1. Rollback via with_saved_state must restore exact gameplay_snapshot even when a
        token departs and ceases to exist inside the speculative branch. *)
  I.set_phase t ~active:Seat_0 Precombat_main;
  let snap_before = I.gameplay_snapshot t in
  let exiled_in_probe =
    I.with_saved_state t ~f:(fun t ->
      ignore (I.put_in_hand t ~owner:Seat_0 (card "Swords to Plowshares") : Cr_object.t);
      I.add_mana t Seat_0 (Color W) 1;
      I.set_phase t ~active:Seat_0 Precombat_main;
      let seat, prompt = decision t in
      match prompt with
      | Priority choices ->
        let idx =
          Cr_rules_test.find_choice_idx choices ~f:(function
            | Cast_spell { card_name = "Swords to Plowshares"; target = Some (Permanent id); _ } ->
              Ids.Card_instance_id.equal id token.id
            | _ -> false)
          |> Option.value_exn
        in
        act t seat (Choose_legal_index { index = idx; mana_constraint = None });
        settle t;
        Zone.equal token.zone Outside_game
        && not (List.exists (I.exile t Seat_0) ~f:(fun o -> o.is_token))
      | _ -> false)
  in
  assert exiled_in_probe;
  assert (Zone.equal token.zone Battlefield);
  assert (Sexp.equal snap_before (I.gameplay_snapshot t));
  (* 2. Tucking a token into library (Chaos Warp) must remove it on the next SBA check. *)
  ignore (I.put_in_hand t ~owner:Seat_0 (card "Chaos Warp") : Cr_object.t);
  I.add_mana t Seat_0 (Color R) 1;
  I.add_mana t Seat_0 Colorless 2;
  I.set_phase t ~active:Seat_0 Precombat_main;
  let seat, prompt = decision t in
  (match prompt with
   | Priority choices ->
     let idx =
       Cr_rules_test.find_choice_idx choices ~f:(function
         | Cast_spell { card_name = "Chaos Warp"; target = Some (Permanent id); _ } ->
           Ids.Card_instance_id.equal id token.id
         | _ -> false)
       |> Option.value_exn
     in
     act t seat (Choose_legal_index { index = idx; mana_constraint = None });
     settle t
   | prompt -> raise_s [%message "Expected priority for Chaos Warp" (prompt : Action.Prompt_kind.t)]);
  [%test_eq: Zone.t] Outside_game token.zone;
  assert (not (List.exists (I.library t Seat_0) ~f:(fun o -> o.is_token)));
  assert (not (List.exists (I.graveyard t Seat_0) ~f:(fun o -> o.is_token)));
  assert (not (List.exists (I.exile t Seat_0) ~f:(fun o -> o.is_token)));
  assert (not (List.exists (I.hand t Seat_0) ~f:(fun o -> o.is_token)))
;;
