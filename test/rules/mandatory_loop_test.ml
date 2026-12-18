open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

let%test_unit "CR 733.4. Fifty optional resolutions spending red mana are not a draw" =
  let t = engine () in
  let dragon = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Shivan Dragon") in
  I.add_mana t Seat_0 (Color R) 50;
  for n = 1 to 50 do
    A.activate t dragon "+1/+0";
    settle t;
    [%test_eq: int] (5 + n) (A.power t dragon);
    [%test_eq: int] (50 - n) (I.mana_pool t Seat_0).r
  done;
  assert (Option.is_none (A.find t dragon "+1/+0"))
;;

let%test_unit "CR 733.4. Repeated mana abilities with no stack still make progress" =
  let t = engine () in
  let kin = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Runaway Steam-Kin") in
  Cr_object.add_counters kin Plus_one 150;
  for n = 1 to 50 do
    A.activate t kin "Remove three";
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    [%test_eq: int] (150 - (3 * n)) (Cr_object.counter_count kin Plus_one);
    [%test_eq: int] (3 * n) (I.mana_pool t Seat_0).r;
    assert (List.is_empty (I.stack_entries t))
  done;
  assert (Option.is_none (A.find t kin "Remove three"))
;;

(* Each variant recreates the same life trigger. The bounded and unbounded counter cases
   differ only in an intervening condition. *)
let check_chain kind ~pass_by_index =
  let name = "Life trigger" in
  let open Cr_card_dsl.Effect in
  let cycle : Cr_card_dsl.Core_effect.t list =
    [ Lose_life (Controller, Const 1); Gain_life (Controller, Const 1) ]
  in
  let eff =
    match kind with
    | `Capped | `Growth ->
      Core
        (Sequence
           (Add_counters { target = Matching Self; kind = Plus_one; count = Const 1 } :: cycle))
    | `Shrink ->
      Core
        (Sequence
           (Apply_continuous
              { target = Matching Self
              ; mods = [ Modify_pt (Const 0, Const (-1)) ]
              ; duration = Until_end_of_turn
              }
            :: cycle))
    | `Optional -> Core (May (Sequence cycle))
    | `Gain -> Core (Gain_life (Controller, Const 1))
    | `Static -> Core (Sequence cycle)
  in
  let def =
    Ability_target_test.trigger name (Cr_card_dsl.Trigger_event.Life_change (You, `Gain)) eff
  in
  let tr = List.hd_exn def.triggers in
  let def =
    if Poly.equal kind `Capped
    then
      { def with
        triggers = [ { tr with condition = Self_has_fewer_than_counters (Plus_one, 55) } ]
      }
    else def
  in
  let t = engine ~extra_defs:(String.Map.singleton name def) () in
  let source =
    I.put_on_battlefield
      t
      ~owner:Seat_0
      (Cr_rules_test.mk_card ~power:1 ~toughness:(if Poly.equal kind `Shrink then 55 else 1) name)
  in
  ignore (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Soul Warden") : Cr_object.t);
  I.add_mana t Seat_0 (Color W) 1;
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 (card "Children of Korlis"));
  let accepted = ref 0 in
  let rec run remaining =
    assert (remaining > 0);
    match Cr_engine.advance t with
    | Finished (Draw_loop_detected _) ->
      (match kind with
       | `Static -> ()
       | `Growth -> assert (Cr_object.counter_count source Plus_one > 0)
       | `Gain -> assert (I.life t Seat_0 > 41)
       | _ -> failwith "False mandatory draw")
    | Needs_decision
        { seat = Seat_0; prompt = Choose_options { options = [ "Accept"; "Decline" ]; _ }; _ } ->
      assert (Poly.equal kind `Optional);
      let accept = !accepted < 50 in
      if accept then incr accepted;
      act t Seat_0 (Choose_option_indices [ (if accept then 0 else 1) ]);
      run (remaining - 1)
    | Needs_decision { seat; prompt = Priority choices; _ } ->
      I.check_hidden_info_invariant t;
      if List.is_empty (I.stack_entries t)
      then (
        match kind with
        | `Capped -> [%test_eq: int] 55 (Cr_object.counter_count source Plus_one)
        | `Shrink -> assert (Zone.equal source.zone Graveyard)
        | `Optional -> [%test_eq: int] 50 !accepted
        | _ -> failwith "Mandatory loop ended without a draw")
      else (
        if pass_by_index
        then (
          let index =
            Cr_rules_test.find_choice_idx choices ~f:(function
              | Pass -> true
              | _ -> false)
            |> Option.value_exn
          in
          act t seat (Choose_legal_index { index; mana_constraint = None }))
        else pass t seat;
        run (remaining - 1))
    | result -> raise_s [%message "Unexpected decision" (result : Engine_intf.Step_result.t)]
  in
  run 350;
  if not (Poly.equal kind `Gain) then [%test_eq: int] 41 (I.life t Seat_0)
;;

let%test_unit "CR 733.4. A mandatory trigger chain that stops at 55 counters terminates" =
  check_chain `Capped ~pass_by_index:false
;;

let%test_unit "CR 104.4b. Passing either way keeps an unbounded mandatory loop a draw" =
  List.iter [ false; true ] ~f:(fun pass_by_index -> check_chain `Static ~pass_by_index)
;;

let%test_unit "CR 733.3–4. A free switch may repeat with no change to resources" =
  let t = engine () in
  let fumarole =
    I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Wandering Fumarole")
  in
  I.add_mana t Seat_0 (Color U) 2;
  I.add_mana t Seat_0 (Color R) 2;
  A.activate t fumarole "Become a 1/4";
  settle t;
  for n = 1 to 51 do
    A.activate t fumarole "Switch power";
    settle t;
    [%test_eq: int] (if n % 2 = 0 then 1 else 4) (A.power t fumarole)
  done;
  pass t Seat_0;
  ignore (priority t Seat_1 : Action.Legal_choice.t list)
;;

let%test_unit "CR 733.4. A player can decline an optional life trigger after 50 repeats" =
  check_chain `Optional ~pass_by_index:false
;;

let%test_unit "CR 704.5f. A shrinking source dies before the chain can repeat forever" =
  check_chain `Shrink ~pass_by_index:true
;;

let%test_unit "CR 733.4. Unbounded growth does not prevent a mandatory draw" =
  check_chain `Growth ~pass_by_index:false
;;

let%test_unit "CR 733.4. Unbounded life gain does not prevent a mandatory draw" =
  check_chain `Gain ~pass_by_index:true
;;
