open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod
open Cr_types
module I = Cr_engine.Inspect
module R = Replay_journal

let%test_unit "Replay restores a suspended commander decision after an illegal action" =
  let game_id = Ids.Game_id.of_int 907 in
  let seed = 42 in
  let max_turns = 2 in
  let enable_talk = false in
  let base = Sample_decks.azorius_control in
  let name = "Replay commander" in
  let commander =
    { base.commander with
      name
    ; mana_cost = Card.Mana_cost.zero
    ; keywords = []
    ; effect_spec = Vanilla_creature
    ; oracle_text = ""
    }
  in
  (* This zero-cost commander's ETB can target only itself. The remaining cards are all
     basic lands, so replay reaches the decision without scripted passes. *)
  let mainboard = List.filter base.mainboard ~f:(fun c -> String.equal c.name "Plains") in
  let deck = { base with commander; mainboard } in
  let decks = [ Seat.Seat_0, deck; Seat.Seat_1, deck ] in
  let run body ~before ~alternative ~index:answer_index ~after =
    let def =
      { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with
        triggers =
          [ { event = Cr_card_dsl.Trigger_event.enters Self
            ; label = "Move commander"
            ; body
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
    let obj = List.hd_exn (I.command_zone t Seat_0) in
    let record action ~expected_ok =
      [%test_eq: bool] expected_ok (Cr_engine.apply_action t Seat_0 action |> Result.is_ok);
      R.Recorder.record_action recorder ~seat:Seat_0 ~action ~expected_ok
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
      | result ->
        raise_s [%message "Expected commander cast" (result : Engine_intf.Step_result.t)]
    in
    record (Choose_legal_index { index; mana_constraint = None }) ~expected_ok:true;
    let prompt = Cr_engine.advance t in
    (match prompt with
     | Needs_decision { seat = Seat_0; prompt = Choose_options { options; _ }; _ } ->
       [%test_eq: string list] [ "Command zone"; alternative ] options
     | _ ->
       raise_s
         [%message "Expected commander decision" (prompt : Engine_intf.Step_result.t)]);
    [%test_eq: Zone.t] before obj.zone;
    ignore (snapshot () : R.t);
    record (Choose_option_indices [ 2 ]) ~expected_ok:false;
    let prefix = snapshot () in
    let restored = create () in
    let in_talk_window = ref false in
    List.iteri prefix.steps ~f:(fun idx step ->
      R.apply_recorded_step
        ~round_mulligans:prefix.round_mulligans
        restored
        ~in_talk_window
        ~idx
        step
      |> Result.ok_or_failwith);
    [%test_eq: Engine_intf.Step_result.t] prompt (Cr_engine.advance restored);
    let saved = I.find_object restored obj.id |> Option.value_exn in
    [%test_eq: Zone.t] before saved.zone;
    (* The exile choice itself need not emit a new gameplay event. Check the actual object
       after restoring instead of relying solely on the digest. *)
    let answer = Action.Choose_option_indices [ answer_index ] in
    record answer ~expected_ok:true;
    Cr_engine.apply_action restored Seat_0 answer |> Result.ok_or_failwith;
    [%test_eq: Zone.t] after obj.zone;
    [%test_eq: Zone.t] after saved.zone;
    [%test_eq: Event.t list] (Cr_engine.events t) (Cr_engine.events restored);
    let full = snapshot () in
    assert (Option.is_some full.step_digest);
    let legacy =
      match R.sexp_of_t full with
      | List fields ->
        Sexp.List
          (List.filter fields ~f:(function
            | List (Atom "step_digest" :: _) -> false
            | _ -> true))
        |> R.t_of_sexp
      | _ -> assert false
    in
    assert (Option.is_none legacy.step_digest);
    ignore (R.verify legacy |> Result.ok_or_failwith : R.Verify_report.t);
    if Zone.equal before Exile
    then (
      (* A different legal answer and a truncated answer both preserve the event trace.
         The recorded inputs need their own integrity check. *)
      let flipped =
        R.Recorded_step.Action_step
          { seat = Seat_0
          ; action = Choose_option_indices [ 1 - answer_index ]
          ; expected_ok = true
          }
      in
      List.iter
        [ prefix.steps; prefix.steps @ [ flipped ] ]
        ~f:(fun steps ->
          match R.verify { full with steps } with
          | Ok _ -> failwith "An edited decision with unchanged events verified"
          | Error message ->
            assert (String.is_substring message ~substring:"Recorded step digest")));
    let invalid =
      R.Recorded_step.Action_step
        { seat = Seat_0; action = Choose_option_indices [ 2 ]; expected_ok = true }
    in
    let forged = { full with steps = prefix.steps @ [ invalid ] } in
    match R.verify forged with
    | Ok _ -> failwith "Replay accepted an invalid commander answer"
    | Error message -> assert (String.is_substring message ~substring:"expected_ok=true")
  in
  List.iter [ 0; 1 ] ~f:(fun index ->
    run
      (Core (Move_object (Permanent ((`Creature Object_filter.Any), Exile))))
      ~before:Exile
      ~alternative:"Leave in exile"
      ~index
      ~after:(if index = 0 then Command else Exile);
    run
      (Core (Move_object (Bounce (`Creature Object_filter.Any))))
      ~before:Battlefield
      ~alternative:"Put into hand"
      ~index
      ~after:(if index = 0 then Command else Hand))
;;
