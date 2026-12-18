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

module Dsl = Cr_card_dsl

let checked_trigger oracle (def : Dsl.Card_def.t) =
  let checked, _ =
    Cr_engine.validate_card_def ~oracle def
    |> Result.map_error ~f:(String.concat ~sep:" ")
    |> Result.ok_or_failwith
  in
  String.Map.singleton def.name checked
;;

let start_life_chain t =
  let warden = A.put t (from_catalog "Soul Warden") in
  I.add_mana t Seat_0 (Color W) 1;
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 (card "Children of Korlis"));
  warden
;;

(* R43. No counter is removed. Only the evaluated power changes, and the relevant creature
   need not be the source of the ability. *)
let power_countdown ~team start =
  let name = "Power countdown" in
  let creature = Cr_rules_test.mk_card ~power:2 ~toughness:2 in
  let oracle =
    if team then Cr_rules_test.mk_card ~types:[ Enchantment ] name else creature name
  in
  let filter : Object_filter.t =
    if team then And [ Has_type Creature; Controlled_by You ] else Self
  in
  let def =
    Ability_target_test.trigger
      name
      (Life_change (You, `Gain))
      (Core
         (Sequence
            [ Apply_continuous
                { target = Matching filter
                ; mods = [ Modify_pt (Const (-1), Const 0) ]
                ; duration = Until_end_of_turn
                }
            ; Gain_life (Controller, Const 1)
            ]))
  in
  let tr = List.hd_exn def.triggers in
  let def =
    { def with
      triggers = [ { tr with condition = Controller_controls_power_four_or_more } ]
    }
  in
  let t = engine ~extra_defs:(checked_trigger oracle def) () in
  let source = A.put t oracle in
  let subject = if team then A.put t (creature "Power provider") else source in
  Cr_object.add_counters subject Plus_one (start - 2);
  ignore (start_life_chain t : Cr_object.t);
  let rec run n =
    if n = 0 then failwith "Power countdown exceeded its finite bound";
    match Cr_engine.advance t with
    | Needs_decision { seat; prompt = Priority _; _ } ->
      I.check_hidden_info_invariant t;
      if not (List.is_empty (I.stack_entries t))
      then (
        pass t seat;
        run (n - 1))
    | Finished (Draw_loop_detected _) ->
      failwithf "False draw from %d with power %d" start (A.power t subject) ()
    | result ->
      raise_s [%message "Unexpected decision" (result : Engine_intf.Step_result.t)]
  in
  run (4 * (start + 2));
  [%test_eq: int] 3 (A.power t subject);
  [%test_eq: int] (41 + start - 3) (I.life t Seat_0);
  [%test_eq: int] (start - 2) (Cr_object.counter_count subject Plus_one)
;;

let%test_unit "R43, CR 603.4. Power 51 and 52 both count down to three" =
  List.iter [ 51; 52 ] ~f:(power_countdown ~team:false)
;;

let%test_unit "R43, CR 608.2a. A team debuff reads another creature's evaluated power" =
  List.iter [ 51; 52 ] ~f:(power_countdown ~team:true)
;;

(* The life trigger and the entry trigger alternate. A bound on either side must be
   respected by observations of both halves of the cycle. *)
let bird_chain kind =
  let name = "Life creates a Bird" in
  let oracle = Cr_rules_test.mk_card ~types:[ Enchantment ] name in
  let create : Dsl.Core_effect.t =
    Create_token { who = Controller; tokens = `Batch [ Dsl.Token_spec.bird_2_2 ]; count = Const 1 }
  in
  let body : Dsl.Core_effect.t =
    match kind with
    | (`Bound _ | `Bound_amount _ | `Bound_life _) as bound ->
      let condition : Static_condition.t =
        match bound with
        | `Bound n -> Compare (Count_objects Token, Lt, Const n)
        | `Bound_amount n -> Compare (Count_objects Token, Lt, Scale (n, Trigger_amount))
        | `Bound_life n -> Compare (Controller_life, Lt, Const (41 + n))
      in
      If { cond = Check condition; then_ = create; else_ = Nop }
    | `Optional -> May create
    | `Lethal ->
      Sequence
        [ Deal_damage_each
            { players = Some (Each Opponent); objects = None; amount = Const 1 }
        ; create
        ]
    | `Draw -> Sequence [ create; Draw (Controller, Const 1) ]
    | `Mandatory | `Other | `Once | `Respond -> create
  in
  let other = Poly.equal kind `Other in
  let owner = if other then Seat.Seat_1 else Seat_0 in
  let event = Dsl.Trigger_event.Life_change ((if other then Opponent else You), `Gain) in
  let def = Ability_target_test.trigger name event (Core body) in
  let tr = List.hd_exn def.triggers in
  let def =
    { def with triggers = [ { tr with once_per_turn = Poly.equal kind `Once } ] }
  in
  let t = engine ~extra_defs:(checked_trigger oracle def) () in
  ignore (I.put_on_battlefield t ~owner oracle : Cr_object.t);
  let response =
    if Poly.equal kind `Respond
    then (
      I.add_mana t Seat_0 (Color B) 2;
      Some (I.put_in_hand t ~owner:Seat_0 (card "Infernal Grasp")))
    else None
  in
  if Poly.equal kind `Lethal
  then List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat -> I.set_life t seat 55);
  let warden = start_life_chain t in
  let birds () =
    List.count (I.battlefield t) ~f:(fun obj ->
      obj.is_token && Seat.equal obj.controller owner)
  in
  let rec run n =
    if n = 0 then failwithf "No draw after %d Birds" (birds ()) ();
    match Cr_engine.advance t with
    | Finished (Draw_loop_detected _) ->
      assert (Poly.equal kind `Mandatory || other);
      assert (birds () > 1);
      assert (I.life t Seat_0 > 41)
    | Finished (Winner Seat_0) when Poly.equal kind `Lethal ->
      [%test_eq: int] 55 (birds ())
    | Needs_decision { seat; prompt = Priority _; _ } ->
      I.check_hidden_info_invariant t;
      if List.is_empty (I.stack_entries t)
      then (
        match kind with
        | `Once -> [%test_eq: int] 1 (birds ())
        | `Bound limit | `Bound_amount limit | `Bound_life limit ->
          [%test_eq: int] limit (birds ())
        | `Optional -> [%test_eq: int] 55 (birds ())
        | `Respond ->
          [%test_eq: Zone.t] Graveyard warden.zone;
          (* The Warden trigger already on the stack survives removal. *)
          [%test_eq: int] 4 (birds ())
        | `Draw -> assert (not (I.is_alive t Seat_0))
        | _ -> failwith "Lost a mandatory trigger")
      else (
        (match response with
         | Some spell
           when Seat.equal seat Seat_0 && birds () = 3 && Zone.equal spell.zone Hand ->
           cast t seat spell ~target:(Permanent warden.id)
         | _ ->
           (* A rejected input cannot reset the recurrence history. *)
           if other && Seat.equal seat Seat_0
           then
             assert (
               Result.is_error (Cr_engine.apply_action t seat (Choose_option_indices [])));
           pass t seat);
        run (n - 1))
    | Needs_decision
        { seat; prompt = Choose_options { options = [ "Accept"; "Decline" ]; _ }; _ }
      when Poly.equal kind `Optional ->
      act t seat (Choose_option_indices [ (if birds () < 55 then 0 else 1) ]);
      run (n - 1)
    | result ->
      raise_s [%message "Unexpected decision" (result : Engine_intf.Step_result.t)]
  in
  run 850
;;

let%test_unit "R43, CR 104.4b. An expanding Bird loop draws across either controller" =
  List.iter [ `Mandatory; `Other ] ~f:bird_chain
;;

let%test_unit "R43. Token count thresholds, optional exits and responses remain \
               observable"
  =
  List.iter
    [ `Bound 49; `Bound 55; `Bound_life 55; `Bound_amount 55; `Once; `Optional; `Respond ]
    ~f:bird_chain
;;

let%test_unit "R43. Lethal damage and finite libraries outrank repetition" =
  List.iter [ `Lethal; `Draw ] ~f:bird_chain
;;

let%test_unit "Law 5. R43 distinguishes bounded progress from mandatory recurrence" =
  let open Quickcheck in
  let generator =
    let open Generator.Let_syntax in
    let%map distance = Int.gen_incl 44 62
    and team = Bool.quickcheck_generator
    and bounded = Bool.quickcheck_generator in
    distance, team, bounded
  in
  let shrinker =
    Shrinker.create (fun (distance, team, bounded) ->
      Sequence.of_list
        ((if distance > 1
          then [ distance / 2, team, bounded; distance - 1, team, bounded ]
          else [])
         @ if team then [ distance, false, bounded ] else []))
  in
  test
    ~seed:(`Deterministic "R43 finite progress")
    ~trials:12
    ~shrinker
    ~sexp_of:[%sexp_of: int * bool * bool]
    generator
    ~f:(fun (distance, team, bounded) ->
      power_countdown ~team (distance + 3);
      bird_chain
        (if bounded then `Bound distance else if team then `Other else `Mandatory))
;;
