open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod
open Cr_types
module I = Cr_engine.Inspect
module R = Replay_journal

let%test_unit "CR 404.3. Rejoin a simultaneous mill between the two owners' answers" =
  let game_id = Ids.Game_id.of_int 4043
  and seed = 42
  and max_turns = 2
  and enable_talk = false in
  let base = Sample_decks.azorius_control in
  let name = "Folio replay" in
  let commander =
    { base.commander with
      name
    ; mana_cost = Card.Mana_cost.zero
    ; keywords = []
    ; effect_spec = Vanilla_creature
    ; oracle_text = ""
    }
  in
  let mainboard = List.filter base.mainboard ~f:(fun c -> String.equal c.name "Plains") in
  let deck = { base with commander; mainboard } in
  let decks = [ Seat.Seat_0, deck; Seat_1, deck; Seat_2, deck ] in
  let def =
    { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with
      triggers =
        [ { event = Cr_card_dsl.Trigger_event.enters Self
          ; label = "Mill by hand size"
          ; body = (Core (Mill (Each Opponent, Recipient_hand_size)))
          ; once_per_turn = false
          ; requires_untapped = false
          ; condition = Always
          ; optional_payment = None
          }
        ]
    }
  in
  let extra_defs = [ name, def ] in
  let create () =
    let engine =
      Cr_engine.create
        ~game_id
        ~seed
        ~max_turns
        ~enable_talk
        ~decks
        ~extra_defs:(String.Map.of_alist_exn extra_defs)
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants engine true;
    engine
  in
  let recorder = R.Recorder.create ~game_id ~seed ~max_turns ~enable_talk ~decks () in
  R.Recorder.set_extra_defs recorder extra_defs;
  let t = create () in
  let record seat action ~expected_ok =
    [%test_eq: bool] expected_ok (Result.is_ok (Cr_engine.apply_action t seat action));
    R.Recorder.record_action recorder ~seat ~action ~expected_ok
  in
  let snapshot () =
    let j = R.Recorder.finalize recorder ~events:(Cr_engine.events t) in
    let j = R.sexp_of_t j |> Sexp.to_string_mach |> Sexp.of_string |> R.t_of_sexp in
    ignore
      (R.verify ~check_invariants:true j |> Result.ok_or_failwith : R.Verify_report.t);
    j
  in
  let index =
    match Cr_engine.advance t with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      List.findi_exn choices ~f:(fun _ -> function
        | Cast_spell { from_command_zone = true; _ } -> true
        | _ -> false)
      |> fst
    | _ -> failwith "Missing commander cast"
  in
  record Seat_0 (Choose_legal_index { index; mana_constraint = None }) ~expected_ok:true;
  let order t owner =
    let step = Cr_engine.advance t in
    I.check_hidden_info_invariant t;
    match step with
    | Needs_decision
        { seat
        ; prompt = Choose_options { header; options; min_choices = 7; max_choices = 7 }
        ; _
        } ->
      [%test_eq: Seat.t] owner seat;
      assert (String.is_suffix header ~suffix:"graveyard, top first.");
      assert (not (List.contains_dup options ~compare:String.compare));
      assert (List.is_empty (I.graveyard t Seat_1) && List.is_empty (I.graveyard t Seat_2));
      step
    | _ ->
      raise_s [%message "Expected graveyard order" (step : Engine_intf.Step_result.t)]
  in
  let ids objects = List.map objects ~f:(fun (obj : Cr_object.t) -> obj.id) in
  let top seat = List.take (I.library t seat) 7 |> ids in
  ignore (order t Seat_1 : Engine_intf.Step_result.t);
  let one = top Seat_1
  and two = top Seat_2 in
  let indices = List.range 0 7 in
  record Seat_1 (Choose_option_indices (List.rev indices)) ~expected_ok:true;
  let pending = order t Seat_2 in
  record Seat_2 (Choose_option_indices (List.init 7 ~f:(fun _ -> 0))) ~expected_ok:false;
  let j = snapshot () in
  let copy = create () in
  let in_talk_window = ref false in
  List.iteri j.steps ~f:(fun idx step ->
    R.apply_recorded_step
      ~round_mulligans:j.round_mulligans
      copy
      ~in_talk_window
      ~idx
      step
    |> Result.ok_or_failwith);
  [%test_eq: Engine_intf.Step_result.t] pending (order copy Seat_2);
  let answer = Action.Choose_option_indices indices in
  record Seat_2 answer ~expected_ok:true;
  Cr_engine.apply_action copy Seat_2 answer |> Result.ok_or_failwith;
  ignore (snapshot () : R.t);
  List.iter [ t; copy ] ~f:(fun engine ->
    [%test_eq: Ids.Card_instance_id.t list] one (ids (I.graveyard engine Seat_1));
    [%test_eq: Ids.Card_instance_id.t list]
      (List.rev two)
      (ids (I.graveyard engine Seat_2)));
  [%test_eq: Event.t list] (Cr_engine.events t) (Cr_engine.events copy)
;;
