open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Commander_zones_test

let draw_choice t =
  match until t (fun () -> List.is_empty (I.stack_entries t)) with
  | ( Seat_1
    , Choose_options
        { header
        ; min_choices = 1
        ; max_choices = 1
        ; options = [ "Draw normally"; "Command zone" ]
        } ) as pending ->
    assert (String.is_substring header ~substring:"your commander");
    pending
  | _, prompt ->
    raise_s [%message "Expected private draw replacement" (prompt : Action.Prompt_kind.t)]
;;

let drawn t =
  List.filter_map (Cr_engine.events t) ~f:(fun ev ->
    match ev.payload with
    | Card_drawn { seat = Seat_1; card_name_private } -> Some card_name_private
    | _ -> None)
;;

let%test_unit "CR 121.1, 903.9b: no prompt or opponent view discloses the commander's \
               library position"
  =
  let branch top =
    let t, liesa = setup () in
    tuck t liesa ~top ~return:false;
    I.set_phase t ~active:Seat_1 Draw;
    List.iter (I.seats t) ~f:(fun seat -> I.set_hold_priority t seat false);
    let initial = drawn t in
    let prompt = draw_choice t in
    [%test_eq: Phase.t] Draw (I.phase t);
    [%test_eq: string list] initial (drawn t);
    [%test_eq: Zone.t] Library liesa.zone;
    let view = Cr_engine.project_for_seat t Seat_0 in
    assert (
      Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 1 ])));
    assert (Result.is_error (Cr_engine.apply_action t Seat_1 (Choose_option_indices [])));
    [%test_eq: Seat.t * Action.Prompt_kind.t] prompt (decision t);
    act t Seat_1 (Choose_option_indices [ 1 ]);
    [%test_eq: Zone.t] (if top then Command else Library) liesa.zone;
    [%test_eq: int] (List.length initial + if top then 0 else 1) (List.length (drawn t));
    prompt, view
  in
  let first, first_view = branch true in
  let second, second_view = branch false in
  [%test_eq: Seat.t * Action.Prompt_kind.t] first second;
  assert (View.Seat_view.equal first_view second_view)
;;

let%test_unit "CR 121.2, 614.6: replacing the first draw skips its triggers but not \
               Night's Whisper's second draw or life loss"
  =
  List.iter [ false; true ] ~f:(fun return ->
    let t, liesa = setup () in
    tuck t liesa ~top:true ~return:false;
    I.set_phase t ~active:Seat_1 Precombat_main;
    let next = List.nth_exn (I.library t Seat_1) 1 in
    let mastermind =
      I.put_on_battlefield t ~owner:Seat_2 (from_catalog "Faerie Mastermind")
    in
    let whisper = I.put_in_hand t ~owner:Seat_1 (card "Night's Whisper") in
    I.add_mana t Seat_1 (Color B) 2;
    let before = List.length (drawn t) in
    cast t Seat_1 whisper;
    ignore (draw_choice t : Seat.t * Action.Prompt_kind.t);
    [%test_eq: Zone.t] Stack whisper.zone;
    [%test_eq: Zone.t] Library next.zone;
    [%test_eq: int] 40 (I.life t Seat_1);
    act t Seat_1 (Choose_option_indices [ (if return then 1 else 0) ]);
    [%test_eq: Zone.t] (if return then Command else Hand) liesa.zone;
    if not return
    then (
      ignore (draw_choice t : Seat.t * Action.Prompt_kind.t);
      act t Seat_1 (Choose_option_indices [ 0 ]));
    [%test_eq: Zone.t] Hand next.zone;
    [%test_eq: int] 38 (I.life t Seat_1);
    [%test_eq: int] (before + if return then 1 else 2) (List.length (drawn t));
    [%test_eq: Ids.Card_instance_id.t list]
      (if return then [] else [ mastermind.id ])
      (List.map (I.stack_entries t) ~f:(fun i -> i.source_card_id));
    [%test_eq: int] 1 (resolved t "Night's Whisper");
    settle t)
;;

let%test_unit "A second draw cannot reveal that the first card went from library to hand \
               as a commander"
  =
  let branch top =
    let t, liesa = setup () in
    tuck t liesa ~top ~return:false;
    I.set_phase t ~active:Seat_1 Precombat_main;
    let whisper = I.put_in_hand t ~owner:Seat_1 (card "Night's Whisper") in
    I.add_mana t Seat_1 (Color B) 2;
    cast t Seat_1 whisper;
    ignore (draw_choice t : Seat.t * Action.Prompt_kind.t);
    act t Seat_1 (Choose_option_indices [ 0 ]);
    let prompt = draw_choice t in
    let view = Cr_engine.project_for_seat t Seat_0 in
    [%test_eq: int] 40 (I.life t Seat_1);
    [%test_eq: Zone.t] Stack whisper.zone;
    act t Seat_1 (Choose_option_indices [ 0 ]);
    settle t;
    [%test_eq: int] 38 (I.life t Seat_1);
    prompt, view
  in
  let first, first_view = branch true in
  let second, second_view = branch false in
  [%test_eq: Seat.t * Action.Prompt_kind.t] first second;
  assert (View.Seat_view.equal first_view second_view)
;;

let%test_unit "Kwain collects choices before drawing and only rewards players who drew" =
  List.iter [ false; true ] ~f:(fun return ->
    let t, liesa = setup () in
    tuck t liesa ~top:true ~return:false;
    let kwain =
      I.put_on_battlefield
        t
        ~owner:Seat_0
        ~summoning_sick:false
        (from_catalog "Kwain, Itinerant Meddler")
    in
    I.set_phase t ~active:Seat_0 Precombat_main;
    let top = List.hd_exn (I.library t Seat_0) in
    Cr_rules_test.Activation_test.activate t kwain "Each player";
    List.iter Seat.all ~f:(fun seat ->
      match until t (fun () -> false) with
      | s, Choose_options { options = [ "Draw"; "Decline" ]; _ } ->
        [%test_eq: Seat.t] seat s;
        [%test_eq: Zone.t] Library top.zone;
        act t seat (Choose_option_indices [ (if Seat.to_int s < 2 then 0 else 1) ])
      | _, prompt ->
        raise_s [%message "Expected Kwain choice" (prompt : Action.Prompt_kind.t)]);
    ignore (draw_choice t : Seat.t * Action.Prompt_kind.t);
    [%test_eq: Zone.t] Hand top.zone;
    [%test_eq: int] 40 (I.life t Seat_0);
    act t Seat_1 (Choose_option_indices [ (if return then 1 else 0) ]);
    settle t;
    [%test_eq: int] 41 (I.life t Seat_0);
    [%test_eq: int] (if return then 40 else 41) (I.life t Seat_1);
    [%test_eq: int] 40 (I.life t Seat_2);
    [%test_eq: int] 40 (I.life t Seat_3))
;;

let%test_unit "Brainstorm keeps both hand selections private and waits for the optional \
               replacement"
  =
  let branch select_commander =
    let t, liesa = setup () in
    tuck t liesa ~top:true ~return:false;
    I.set_phase t ~active:Seat_1 Precombat_main;
    let spell = I.put_in_hand t ~owner:Seat_1 (from_catalog "Brainstorm") in
    I.add_mana t Seat_1 (Color U) 1;
    cast t Seat_1 spell;
    for _ = 1 to 3 do
      ignore (draw_choice t : Seat.t * Action.Prompt_kind.t);
      act t Seat_1 (Choose_option_indices [ 0 ])
    done;
    let a, b =
      match I.hand t Seat_1 with
      | a :: b :: _ -> a, b
      | _ -> assert false
    in
    (match decision t with
     | Seat_1, Choose_options { min_choices = 2; max_choices = 2; options; _ } ->
       let index (o : Cr_object.t) =
         List.findi_exn options ~f:(fun _ s ->
           String.is_suffix s ~suffix:(sprintf "(#%d)" (Ids.Card_instance_id.to_int o.id)))
         |> fst
       in
       act
         t
         Seat_1
         (Choose_option_indices [ index (if select_commander then liesa else a); index b ])
     | _, prompt ->
       raise_s [%message "Expected Brainstorm selection" (prompt : Action.Prompt_kind.t)]);
    let prompt = decision t in
    let view = Cr_engine.project_for_seat t Seat_0 in
    [%test_eq: Zone.t] Stack spell.zone;
    List.iter [ a; b; liesa ] ~f:(fun obj -> [%test_eq: Zone.t] Hand obj.zone);
    act t Seat_1 (Choose_option_indices [ 0 ]);
    settle t;
    [%test_eq: Zone.t] (if select_commander then Command else Hand) liesa.zone;
    [%test_eq: Zone.t] (if select_commander then Hand else Library) a.zone;
    [%test_eq: Ids.Card_instance_id.t]
      (if select_commander then b.id else a.id)
      (List.hd_exn (I.library t Seat_1)).id;
    [%test_eq: int] 1 (resolved t "Brainstorm");
    prompt, view
  in
  let first, first_view = branch true in
  let second, second_view = branch false in
  [%test_eq: Seat.t * Action.Prompt_kind.t] first second;
  assert (View.Seat_view.equal first_view second_view)
;;
