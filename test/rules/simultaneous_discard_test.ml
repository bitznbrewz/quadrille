open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module Dsl = Cr_card_dsl

let ids xs = List.map xs ~f:(fun (o : Cr_object.t) -> o.id)
let hand t s = ids (I.hand t s)
let grave t s = ids (I.graveyard t s)

let discard_prompt t seat count =
  let prompt = decision t in
  match prompt with
  | actual, Choose_options { min_choices; max_choices; options; _ } ->
    [%test_eq: Seat.t] seat actual;
    [%test_eq: int * int] (count, count) (min_choices, max_choices);
    [%test_eq: int] (List.length (I.hand t seat)) (List.length options);
    assert (not (List.contains_dup options ~compare:String.compare));
    let before = hand t seat, grave t seat in
    List.iter
      [ Seat.next seat, [ 0 ]
      ; seat, []
      ; seat, List.init count ~f:(fun _ -> List.length options)
      ]
      ~f:(fun (s, indices) ->
        assert (
          Result.is_error (Cr_engine.apply_action t s (Choose_option_indices indices)));
        [%test_eq: Seat.t * Action.Prompt_kind.t] prompt (decision t);
        [%test_eq: Ids.Card_instance_id.t list * Ids.Card_instance_id.t list]
          before
          (hand t seat, grave t seat));
    options
  | _ -> failwith "Expected a private discard decision"
;;

let submit t seat picks =
  let options = discard_prompt t seat (List.length picks) in
  let indices = List.map picks ~f:(Cleanup_discard_test.discard_index options) in
  act t seat (Choose_option_indices indices)
;;

let pending_discards t =
  ignore
    (until t (fun () -> List.is_empty (I.stack_entries t))
     : Seat.t * Action.Prompt_kind.t)
;;

let%test_unit "CR 101.4a and 701.9. Earlier Geier Reach selections stay hidden until \
               everyone has chosen"
  =
  let branch first =
    let t = engine () in
    let sanitarium =
      I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Geier Reach Sanitarium")
    in
    let known = I.put_in_hand t ~owner:Seat_0 (from_catalog "Opt") in
    let drawn = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Forest") in
    I.add_mana t Seat_0 Colorless 2;
    Cr_rules_test.Activation_test.activate t sanitarium "Each player";
    pending_discards t;
    assert (Zone.equal drawn.zone Hand);
    let chosen = if first then known else drawn in
    let snapshot = List.map Seat.all ~f:(hand t) in
    let unchanged () =
      [%test_eq: Ids.Card_instance_id.t list list]
        snapshot
        (List.map Seat.all ~f:(hand t));
      List.iter Seat.all ~f:(fun s -> assert (List.is_empty (I.graveyard t s)));
      I.check_hidden_info_invariant t
    in
    let options = discard_prompt t Seat_0 1 in
    let index =
      List.find_mapi_exn (I.hand t Seat_0) ~f:(fun i obj ->
        Option.some_if (Ids.Card_instance_id.equal obj.id chosen.id) i)
    in
    assert (String.is_prefix (List.nth_exn options index) ~prefix:(Cr_object.physical_name chosen));
    act t Seat_0 (Choose_option_indices [ index ]);
    unchanged ();
    let next = decision t, Cr_engine.project_for_seat t Seat_1 in
    let picks =
      List.map [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
        unchanged ();
        let card = List.last_exn (I.hand t s) in
        submit t s [ card ];
        card)
    in
    settle t;
    List.iter2_exn Seat.all (chosen :: picks) ~f:(fun s obj ->
      [%test_eq: Ids.Card_instance_id.t list] [ obj.id ] (grave t s));
    next
  in
  let p1, v1 = branch true
  and p2, v2 = branch false in
  [%test_eq: Seat.t * Action.Prompt_kind.t] p1 p2;
  assert (View.Seat_view.equal v1 v2)
;;

let spell eff =
  let name = "Custom discard probe" in
  let oracle = Cr_rules_test.mk_card ~types:[ Sorcery ] name in
  let def =
    { (Dsl.Card_def.default ~name ~coverage:Full) with
      spell = Resolve (Core (Sequence [ eff; Gain_life (Controller, Const 1) ]))
    }
  in
  oracle, def
;;

let run ?(targeted = false) eff =
  let oracle, def = spell eff in
  let t = engine ~active:Seat_2 ~extra_defs:(String.Map.singleton oracle.name def) () in
  let spell = I.put_in_hand t ~owner:Seat_2 oracle in
  let opt s = I.put_in_hand t ~owner:s (from_catalog "Opt") in
  let choices = List.map Seat.all ~f:(fun s -> s, [ opt s; opt s ]) in
  cast ?target:(Option.some_if targeted (Action.Target.Player Seat_1)) t Seat_2 spell;
  pending_discards t;
  t, spell, fun s -> List.Assoc.find_exn choices s ~equal:Seat.equal
;;

let check ?targeted eff seats =
  let t, spell, choices = run ?targeted eff in
  let before = List.map Seat.all ~f:(hand t) in
  List.iter seats ~f:(fun s ->
    [%test_eq: int] 40 (I.life t Seat_2);
    [%test_eq: Ids.Card_instance_id.t list list] before (List.map Seat.all ~f:(hand t));
    submit t s (choices s));
  settle t;
  [%test_eq: int] 41 (I.life t Seat_2);
  List.iter Seat.all ~f:(fun s ->
    let expected = if List.mem seats s ~equal:Seat.equal then ids (choices s) else [] in
    let expected = if Seat.equal s Seat_2 then spell.id :: expected else expected in
    [%test_eq: Ids.Card_instance_id.t list] expected (grave t s))
;;

let%test_unit "CR 101.4, 404.3. Each opponent chooses two physical cards in graveyard \
               order"
  =
  check (Discard { who = Each Opponent; count = Const 2; filter = Any }) [ Seat_3; Seat_0; Seat_1 ]
;;

let%test_unit "CR 701.9b. Target player makes the choice and the sequence resumes once" =
  check
    ~targeted:true
    (Discard { who = Target (`Player Player_rel.Opponent); count = Const 2; filter = Any })
    [ Seat_1 ]
;;

let%test_unit "CR 701.9b. Controller chooses self-discards and graveyard order" =
  check (Discard { who = Controller; count = Const 2; filter = Any }) [ Seat_2 ]
;;

let%test_unit "CR 404.3. Loot uses the selected graveyard order" =
  check
    (Sequence
       [ Draw (Controller, Const 2); Discard { who = Controller; count = Const 2; filter = Any } ])
    [ Seat_2 ]
;;

let%test_unit "CR 404.3. Wheel waits for all graveyard orders before drawing" =
  let t, spell, _ =
    run
      (Sequence
         [ Discard { who = Each Any; count = Recipient_hand_size; filter = Any }
         ; Draw (Each Any, Const 3)
         ])
  in
  let before = List.map Seat.all ~f:(fun s -> s, List.rev (I.hand t s)) in
  List.iter [ Seat.Seat_2; Seat_3; Seat_0; Seat_1 ] ~f:(fun seat ->
    List.iter before ~f:(fun (s, cs) ->
      [%test_eq: Ids.Card_instance_id.t list] (List.rev (ids cs)) (hand t s));
    submit t seat (List.Assoc.find_exn before seat ~equal:Seat.equal));
  settle t;
  List.iter before ~f:(fun (s, cs) ->
    let expected = if Seat.equal s Seat_2 then spell.id :: ids cs else ids cs in
    [%test_eq: Ids.Card_instance_id.t list] expected (grave t s);
    [%test_eq: int] 3 (List.length (I.hand t s)));
  [%test_eq: int] 41 (I.life t Seat_2)
;;

let%test_unit "Validated discards with real choices retain Full, negative counts fail" =
  List.iter
    Cr_card_dsl.Core_effect.
      [ false, Discard { who = Controller; count = Const 1; filter = Any }
      ; ( true
        , Discard { who = Target (`Player Player_rel.Opponent); count = Const 1; filter = Any } )
      ; false, Discard { who = Each Opponent; count = Const 1; filter = Any }
      ; ( false
        , Sequence
            [ Draw (Controller, Const 1)
            ; Discard { who = Controller; count = Const 1; filter = Any }
            ] )
      ]
    ~f:(fun (targeted, eff) ->
      let oracle, def = spell eff in
      [%test_eq: bool] targeted (not (Target_spec.equal (Dsl.Spell.target def.spell) `No_target));
      let checked, warnings =
        Cr_engine.validate_card_def ~oracle def
        |> Result.map_error ~f:(String.concat ~sep:", ")
        |> Result.ok_or_failwith
      in
      assert (List.is_empty warnings && Dsl.Coverage_tier.is_full checked.coverage));
  let oracle, def = spell (Discard { who = Each Opponent; count = Const (-1); filter = Any }) in
  assert (Result.is_error (Cr_engine.validate_card_def ~oracle def))
;;

let%test_unit "CR 601.2c. A target discard needs a player target, even in a sequence" =
  let _, def =
    spell (Discard { who = Target (`Player Player_rel.Opponent); count = Const 1; filter = Any })
  in
  let encoded = Dsl.Card_def.sexp_of_t def |> Sexp.to_string_mach in
  List.iter
    [ `No_target
    ; `Creature Object_filter.Any
    ; `Damageable (Player_rel.Any, Object_filter.Any)
    ; `Damageable (Player_rel.Dealt_damage_this_turn, Object_filter.Dealt_damage_this_turn)
    ]
    ~f:(fun spec ->
      let pattern = Target_spec.sexp_of_t (`Player Opponent) |> Sexp.to_string_mach in
      let malformed =
        String.substr_replace_all
          encoded
          ~pattern
          ~with_:(Target_spec.sexp_of_t spec |> Sexp.to_string_mach)
      in
      assert (not (String.equal malformed encoded));
      assert (
        Result.is_error
          (Result.try_with (fun () -> Dsl.Card_def.t_of_sexp (Sexp.of_string malformed)))))
;;

let%test_unit "CR 609.3. Zero discards skip the prompt and excess discards stop at hand size" =
  let t, _, _ = run (Discard { who = Controller; count = Const 0; filter = Any }) in
  settle t;
  [%test_eq: int] 41 (I.life t Seat_2);
  let t, _, _ =
    run
      ~targeted:true
      (Discard { who = Target (`Player Player_rel.Opponent); count = Const 17; filter = Any })
  in
  let cards = List.rev (I.hand t Seat_1) in
  assert (List.length cards < 17);
  submit t Seat_1 cards;
  settle t;
  assert (List.is_empty (I.hand t Seat_1));
  [%test_eq: Ids.Card_instance_id.t list] (ids cards) (grave t Seat_1)
;;

let%test_unit "CR 101.4. The active opponent chooses first on a different caster's turn" =
  let oracle, def = spell (Discard { who = Each Opponent; count = Const 1; filter = Any }) in
  let t = engine ~extra_defs:(String.Map.singleton oracle.name def) () in
  let spell = I.put_in_hand t ~owner:Seat_2 { oracle with types = [ Instant ] } in
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun s ->
    ignore (priority t s : Action.Legal_choice.t list);
    pass t s);
  cast t Seat_2 spell;
  pending_discards t;
  List.iter [ Seat.Seat_0; Seat_1; Seat_3 ] ~f:(fun s ->
    submit t s [ List.hd_exn (I.hand t s) ]);
  settle t;
  [%test_eq: int] 41 (I.life t Seat_2)
;;

let%test_unit "CR 601.2h. Bitter Triumph can discard either of two physical copies" =
  List.iter [ false; true ] ~f:(fun first ->
    let t = engine () in
    let target = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Grizzly Bears") in
    let add name = I.put_in_hand t ~owner:Seat_0 (from_catalog name) in
    let a = add "Opt"
    and b = add "Opt" in
    let spell = add "Bitter Triumph" in
    I.add_mana t Seat_0 (Color B) 2;
    cast ~target:(Permanent target.id) t Seat_0 spell;
    let pending = decision t in
    let options =
      match pending with
      | Seat_0, Choose_options { options; _ } -> options
      | _ -> failwith "Expected additional casting costs"
    in
    assert (not (List.contains_dup options ~compare:String.compare));
    let chosen, other = if first then a, b else b, a in
    let index = Cleanup_discard_test.discard_index options chosen in
    let pay = Action.Choose_option_indices [ index ] in
    assert (Result.is_error (Cr_engine.apply_action t Seat_1 pay));
    [%test_eq: Seat.t * Action.Prompt_kind.t] pending (decision t);
    assert (Zone.equal a.zone Hand && Zone.equal b.zone Hand);
    [%test_eq: int] 2 (I.mana_pool t Seat_0).b;
    act t Seat_0 pay;
    assert (Zone.equal chosen.zone Graveyard && Zone.equal other.zone Hand);
    [%test_eq: int] 0 (I.mana_pool t Seat_0).b;
    settle t;
    [%test_eq: int] 40 (I.life t Seat_0);
    [%test_eq: Zone.t] Graveyard target.zone)
;;
