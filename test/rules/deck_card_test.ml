open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Card_choice_test
open Card_mechanic_test

(* setup enables Cr_engine.set_check_invariants for each scenario. *)
let ending ?(triggers = 1) t active =
  I.set_hold_priority t active true;
  I.set_phase t ~active Postcombat_main;
  advance_to t End_step;
  if triggers > 1 then order_triggers t Seat_0 triggers;
  I.set_phase t ~active End_step;
  I.resolve_all_stack t
;;

let play_land t (dual : Cr_object.t) =
  let index =
    match Cr_engine.advance t with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      find_choice_idx choices ~f:(function
        | Play_land { card_id; _ } -> Ids.Card_instance_id.equal dual.id card_id
        | _ -> false)
      |> Option.value_exn
    | _ -> assert false
  in
  action t (Choose_legal_index { index; mana_constraint = None })
;;

let%test_unit "Darkslick Shores is untapped through land drop three" =
  List.iter [ 0; 2; 3; 5 ] ~f:(fun n ->
    let t = setup () in
    for _ = 1 to n do
      ignore (put t (mk_card ~types:[ Land ] "Island") : Cr_object.t)
    done;
    let dual =
      I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Land ] "Darkslick Shores")
    in
    play_land t dual;
    assert (Zone.equal dual.zone Battlefield && Bool.equal dual.tapped (n > 2)))
;;

let%test_unit "Blazing Volley and Ghyrson spare our own creatures and all players" =
  let t = setup () in
  let ghyrson = creature t "Ghyrson Starn, Kelermorph" 3 in
  let enemy =
    I.put_on_battlefield t ~owner:Seat_2 (mk_card ~power:1 ~toughness:3 "Enemy")
  in
  let second =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:1 ~toughness:3 "Second")
  in
  let ally = put t (mk_card ~power:1 ~toughness:1 "Ally") in
  cast t "Blazing Volley";
  order_triggers t Seat_0 2;
  I.resolve_all_stack t;
  assert (Zone.equal enemy.zone Graveyard && Zone.equal second.zone Graveyard);
  assert (Zone.equal ghyrson.zone Battlefield && Zone.equal ally.zone Battlefield);
  assert (I.life t Seat_1 = 40 && I.life t Seat_2 = 40)
;;

let%test_unit "Gelectrode targets and offers an optional untap on a sorcery" =
  List.iter [ "Accept"; "Decline" ] ~f:(fun answer ->
    let t = setup () in
    let pinger = creature t "Gelectrode" 0 in
    play t ~target:(Player Seat_1) pinger "Deal 1 damage";
    assert (pinger.tapped && I.life t Seat_1 = 39);
    cast t "Another sorcery";
    choose t [ answer ];
    I.resolve_all_stack t;
    assert (Bool.equal pinger.tapped (String.equal answer "Decline")))
;;

let%test_unit "Exsanguinate counts actual lost life, Gaffer on every end step, Patrician \
               on ours"
  =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun active ->
    let t = setup () in
    let _ = creature t "The Gaffer" 2 in
    let patrician = creature t "Indulging Patrician" 1 in
    let ev = eval t patrician in
    assert (Evaluated_characteristics.has_keyword ev Flying);
    assert (Evaluated_characteristics.has_keyword ev Lifelink);
    let spell = card t "Exsanguinate" in
    let next = top t "Draw me" in
    I.add_mana t Seat_0 (Color B) 4;
    activate t spell "Exsanguinate";
    choose t [ "X = 2" ];
    I.resolve_all_stack t;
    assert (I.life t Seat_0 = 46 && I.life t Seat_1 = 38 && I.life t Seat_3 = 38);
    ending ~triggers:(if Seat.equal active Seat_0 then 2 else 1) t active;
    assert (Zone.equal next.zone Hand);
    assert (I.life t Seat_2 = if Seat.equal active Seat_0 then 35 else 38))
;;

let%test_unit "no Patrician or Gaffer triggers below the threshold" =
  let t = setup () in
  let _ = creature t "The Gaffer" 2 in
  let _ = creature t "Indulging Patrician" 1 in
  let gain =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~effect_spec:(Gain_life 2) "Gain two")
  in
  play t gain "Gain two";
  assert (I.life t Seat_0 = 42);
  let next = top t "No draw" in
  ending t Seat_0;
  assert (Zone.equal next.zone Library && I.life t Seat_2 = 40)
;;

let%test_unit "Fevered Visions checks hand size after drawing and only damages opponents" =
  List.iter
    [ Seat.Seat_0, 4, 40; Seat_1, 3, 38; Seat_2, 2, 40 ]
    ~f:(fun (owner, n, life) ->
      let t = setup () in
      let _ =
        I.put_on_battlefield t ~owner (mk_card ~types:[ Enchantment ] "Fevered Visions")
      in
      let frog = creature t "Psychic Frog" 1 in
      for _ = 1 to List.length (I.hand t Seat_0) - n do
        let first = List.hd_exn (I.hand t Seat_0) in
        activate t frog "Discard";
        choose t [ first.oracle.name ];
        I.resolve_all_stack t
      done;
      assert (List.length (I.hand t Seat_0) = n);
      let next = top t "Draw me" in
      ending t Seat_0;
      assert (Zone.equal next.zone Hand && I.life t Seat_0 = life))
;;

let%test_unit "Thought Monitor costs one blue with six artifacts and draws twice" =
  let t = setup () in
  for _ = 1 to 6 do
    ignore (artifact t "Existing" : Cr_object.t)
  done;
  let next = top t "Top" in
  let second = top t "Second" in
  let monitor =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card
         ~types:[ Artifact; Creature ]
         ~power:2
         ~toughness:2
         ~colored:[ U ]
         ~generic:6
         "Thought Monitor")
  in
  I.add_mana t Seat_0 (Color U) 1;
  play t monitor "Thought Monitor";
  assert (
    Zone.equal monitor.zone Battlefield
    && Zone.equal next.zone Hand
    && Zone.equal second.zone Hand)
;;

let cast_for t seat (spell : Cr_object.t) =
  let index =
    match Cr_engine.advance t with
    | Needs_decision { seat = current; prompt = Priority choices; _ }
      when Seat.equal current seat ->
      find_choice_idx choices ~f:(function
        | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id spell.id
        | _ -> false)
      |> Option.value_exn
    | _ -> failwith ("Expected priority to cast " ^ spell.oracle.name)
  in
  Cr_engine.apply_action t seat (Choose_legal_index { index; mana_constraint = None })
  |> Result.ok_or_failwith
;;

let%test_unit "Exsanguinate gains only actual life lost and does nothing at X = 0" =
  List.iter [ 0; 2 ] ~f:(fun x ->
    let t = setup () in
    let protection =
      I.put_in_hand t ~owner:Seat_1 (mk_card ~types:[ Instant ] "Teferi's Protection")
    in
    I.set_phase t ~active:Seat_1 Precombat_main;
    cast_for t Seat_1 protection;
    I.resolve_all_stack t;
    I.set_phase t ~active:Seat_0 Precombat_main;
    let spell = card t "Exsanguinate" in
    I.add_mana t Seat_0 (Color B) 4;
    activate t spell "Exsanguinate";
    choose t [ sprintf "X = %d" x ];
    I.resolve_all_stack t;
    assert (I.life t Seat_1 = 40 && I.life t Seat_2 = 40 - x);
    assert (I.life t Seat_0 = 40 + (2 * x)))
;;

let%test_unit "Aetherize returns attackers against multiple defenders to their \
               respective owners"
  =
  let t = setup () in
  let a = creature t "First" 2 in
  let b =
    I.put_on_battlefield
      t
      ~owner:Seat_2
      ~controller:Seat_0
      (mk_card ~power:2 ~toughness:2 "Borrowed")
  in
  let idle = creature t "Stay" 4 in
  let spell = hand t ~types:[ Instant ] "Aetherize" in
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action
    t
    (Declare_attackers
       [ { attacker = a.id; defender = Seat_1 }; { attacker = b.id; defender = Seat_3 } ]);
  assert (List.length (I.combat_attackers t) = 2);
  play t spell "Aetherize";
  assert (List.is_empty (I.combat_attackers t));
  assert (Zone.equal idle.zone Battlefield && Zone.equal a.zone Hand);
  assert (
    List.exists (I.hand t Seat_2) ~f:(fun obj -> Ids.Card_instance_id.equal obj.id b.id))
;;

let%test_unit "an attacker remains blocked after its only blocker leaves the battlefield" =
  let t = setup () in
  let a = creature t "Attacker" 4 in
  let b =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:1 ~toughness:1 "Blocker")
  in
  let spell = hand t ~types:[ Instant ] "Cyclonic Rift" in
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action t (Declare_attackers [ { attacker = a.id; defender = Seat_1 } ]);
  ignore
    (pass_until_phase_or_prompt t ~stop_on:(fun _ p ->
       match p with
       | Declare_blockers _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    t
    Seat_1
    (Declare_blockers [ { blocker = b.id; attacker = a.id } ])
  |> Result.ok_or_failwith;
  play t ~target:(Permanent b.id) spell "Cyclonic Rift";
  assert (Zone.equal b.zone Hand && List.is_empty (I.combat_blockers t));
  advance_to t End_combat;
  assert (I.life t Seat_1 = 40)
;;

let%test_unit "Mana Geyser counts only tapped opposing lands at resolution" =
  let t = setup () in
  let source seat tapped =
    I.put_on_battlefield t ~owner:seat ~tapped (mk_card ~types:[ Land ] "Island")
  in
  let _ = source Seat_0 true in
  let _ = source Seat_1 true in
  let _ = source Seat_1 false in
  let other = source Seat_2 false in
  let _ =
    I.put_on_battlefield t ~owner:Seat_1 ~tapped:true (mk_card ~types:[ Artifact ] "Rock")
  in
  let spell = card t "Mana Geyser" in
  activate t spell "Mana Geyser";
  other.tapped <- true;
  I.resolve_all_stack t;
  assert (Mana_pool.get (I.mana_pool t Seat_0) (Color R) = 2)
;;

let%test_unit "Spell Pierce excludes creatures and lets the spell's controller pay or \
               decline"
  =
  List.iter
    [ 0, false; 2, false; 2, true ]
    ~f:(fun (available, pay) ->
      let t = setup () in
      let pierce = hand t ~types:[ Instant ] "Spell Pierce" in
      let creature =
        I.put_in_hand t ~owner:Seat_1 (mk_card ~power:1 ~toughness:1 "Creature")
      in
      let artifact =
        I.put_in_hand t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "Artifact")
      in
      I.set_phase t ~active:Seat_1 Precombat_main;
      cast_for t Seat_1 creature;
      let target () =
        Action.Target.Stack_item (List.hd_exn (I.stack_entries t)).stack_id
      in
      I.set_phase t ~active:Seat_0 Precombat_main;
      assert (Option.is_none (find t ~target:(target ()) pierce "Spell Pierce"));
      I.set_phase t ~active:Seat_1 Precombat_main;
      I.resolve_all_stack t;
      cast_for t Seat_1 artifact;
      I.add_mana t Seat_1 Colorless available;
      I.set_phase t ~active:Seat_0 Precombat_main;
      play t ~target:(target ()) pierce "Spell Pierce";
      if available = 2
      then (
        (match I.pending_prompt t with
         | Some (Seat_1, Choose_options { options = [ "Pay {2}"; "Decline" ]; _ }) -> ()
         | _ -> failwith "Wrong tax payment prompt");
        Cr_engine.apply_action t Seat_1 (Choose_option_indices [ (if pay then 0 else 1) ])
        |> Result.ok_or_failwith;
        I.resolve_all_stack t);
      assert (Zone.equal artifact.zone (if pay then Battlefield else Graveyard));
      assert (Mana_pool.total (I.mana_pool t Seat_1) = if pay then 0 else available))
;;

let%test_unit "Prodigal Pyromancer taps to ping, respects summoning sickness and \
               triggers Ghyrson"
  =
  let t = setup () in
  let _ = creature t "Ghyrson Starn, Kelermorph" 3 in
  let pyromancer =
    I.put_on_battlefield
      t
      ~owner:Seat_0
      ~summoning_sick:true
      (mk_card ~power:1 ~toughness:1 "Prodigal Pyromancer")
  in
  let target = Action.Target.Player Seat_2 in
  assert (Option.is_none (find t ~target pyromancer "Deal 1"));
  pyromancer.summoning_sick <- false;
  I.set_phase t ~active:Seat_0 Precombat_main;
  play t ~target pyromancer "Deal 1";
  assert (pyromancer.tapped && I.life t Seat_2 = 37);
  assert (Option.is_none (find t ~target pyromancer "Deal 1"))
;;

let%test_unit "Third Path Iconoclast produces a single untapped colorless artifact \
               Soldier per noncreature"
  =
  let t = setup () in
  let _ = creature t "Third Path Iconoclast" 2 in
  let unit = hand t "Sibling" in
  play t unit "Sibling";
  let tokens () = List.filter (I.battlefield t) ~f:(fun o -> o.is_token) in
  assert (List.is_empty (tokens ()));
  cast t "A noncreature";
  let soldier = List.hd_exn (tokens ()) in
  let ev = eval t soldier in
  assert (
    List.length (tokens ()) = 1 && String.equal ev.name "Soldier Token" && not soldier.tapped);
  assert (
    Evaluated_characteristics.is_artifact ev && Evaluated_characteristics.is_creature ev);
  assert (
    List.is_empty ev.colors
    && power t soldier = 1
    && Evaluated_characteristics.effective_toughness ev = 1)
;;

let%test_unit "Ferrous Lake needs one external mana and produces exactly blue and red" =
  let t = setup () in
  let lake = put t (mk_card ~types:[ Land ] "Ferrous Lake") in
  let spell =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Sorcery ] ~colored:[ U; R ] "Pair")
  in
  assert (I.open_mana_sources t Seat_0 = 0 && Option.is_none (find t spell "Pair"));
  I.add_mana t Seat_0 Colorless 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  play t spell "Pair";
  assert (lake.tapped && Mana_pool.total (I.mana_pool t Seat_0) = 0)
;;

let%test_unit "Desolate Lighthouse cannot tap to pay its own loot cost and permits \
               discarding the draw"
  =
  let t = setup () in
  let source = put t (mk_card ~types:[ Land ] "Desolate Lighthouse") in
  assert (I.open_mana_sources t Seat_0 = 1);
  let draw = top t "Just drawn" in
  I.add_mana t Seat_0 (Color U) 1;
  I.add_mana t Seat_0 (Color R) 1;
  assert (Option.is_none (find t source "Draw, then discard"));
  I.add_mana t Seat_0 Colorless 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  play t source "Draw, then discard";
  assert (source.tapped && Zone.equal draw.zone Hand);
  choose t [ "Just drawn" ];
  assert (Zone.equal draw.zone Graveyard)
;;

let land_in_hand t name = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Land ] name)

(* Keep the random opening hand from supplying other reveal candidates. *)
let setup_snarl () =
  let decks =
    List.map Sample_decks.default_pod ~f:(fun (seat, (deck : Deck.t)) ->
      let mainboard =
        List.init 99 ~f:(fun i -> mk_card ~types:[ Artifact ] (sprintf "Card %d" i))
      in
      seat, { deck with mainboard })
  in
  let t = make_test_engine ~decks () in
  Cr_engine.set_check_invariants t true;
  I.set_phase t ~active:Seat_0 Precombat_main;
  I.set_hold_priority t Seat_0 true;
  t
;;

let%test_unit "Snarl reveals only a chosen Island or Mountain, even a nonbasic one" =
  List.iter
    [ Some "Island"; Some "Mountain"; Some "Steam Vents"; None ]
    ~f:(fun selection ->
      let t = setup_snarl () in
      let snarl = land_in_hand t "Frostboil Snarl" in
      let cards =
        List.map
          [ "Steam Vents"; "Island"; "Mountain"; "Izzet Boilerworks"; "Forest" ]
          ~f:(land_in_hand t)
      in
      play_land t snarl;
      (match I.pending_prompt t with
       | Some (Seat_0, Choose_options { options; min_choices = 0; max_choices = 1; _ }) ->
         assert (List.length options = 3)
       | _ -> failwith "Expected an optional reveal");
      choose t (Option.to_list selection);
      assert (
        Zone.equal snarl.zone Battlefield
        && Bool.equal snarl.tapped (Option.is_none selection));
      List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
        let seen = (Cr_engine.project_for_seat t seat).privately_revealed_to_me in
        List.iter cards ~f:(fun c ->
          assert (
            Bool.equal
              (List.exists seen ~f:(fun (_, card) ->
                 Ids.Card_instance_id.equal card.instance_id c.id))
              (Option.exists selection ~f:(String.equal c.oracle.name)))));
      I.check_hidden_info_invariant t)
;;

let%test_unit "Snarl has no reveal prompt for a land that merely produces blue and red" =
  let t = setup_snarl () in
  let snarl = land_in_hand t "Frostboil Snarl" in
  ignore (land_in_hand t "Izzet Boilerworks" : Cr_object.t);
  play_land t snarl;
  assert (snarl.tapped && Option.is_none (I.pending_prompt t))
;;

let%test_unit "Boilerworks enters tapped and can return itself or another land" =
  List.iter [ true; false ] ~f:(fun self ->
    let t = setup () in
    let island = put t (mk_card ~types:[ Land ] "Island") in
    let other = I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Land ] "Forest") in
    let dual = land_in_hand t "Izzet Boilerworks" in
    play_land t dual;
    assert (dual.tapped && Zone.equal dual.zone Battlefield);
    I.resolve_all_stack t;
    (match I.pending_prompt t with
     | Some (Seat_0, Choose_options { options; min_choices = 1; max_choices = 1; _ }) ->
       assert (List.length options = 2)
     | _ -> failwith "Expected a mandatory return");
    choose t [ (if self then "Izzet Boilerworks" else "Island") ];
    let returned, kept = if self then dual, island else island, dual in
    assert (
      Zone.equal returned.zone Hand
      && Zone.equal kept.zone Battlefield
      && Zone.equal other.zone Battlefield))
;;

let%test_unit "Boilerworks gives UR, with the exact unspent color floating" =
  List.iter
    [ [ Card.Color.U ]; [ R ]; [ U; R ] ]
    ~f:(fun cost ->
      let t = setup () in
      let dual = put t (mk_card ~types:[ Land ] "Izzet Boilerworks") in
      let spell colored =
        I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Sorcery ] ~colored "Test spell")
      in
      let uu = spell [ U; U ]
      and rr = spell [ R; R ]
      and legal = spell cost in
      assert (I.open_mana_sources t Seat_0 = 2);
      assert (
        Option.is_none (find t uu "Test spell") && Option.is_none (find t rr "Test spell"));
      activate t legal "Test spell";
      assert (dual.tapped && legal.mana_spent_total = List.length cost);
      assert (List.equal Card.Color.equal legal.mana_spent_colors cost);
      List.iter [ Card.Color.U; R ] ~f:(fun color ->
        let wanted = if List.mem cost color ~equal:Card.Color.equal then 0 else 1 in
        assert (Mana_pool.get (I.mana_pool t Seat_0) (Color color) = wanted)))
;;

let%test_unit "Boilerworks powers Ferrous Lake, leaving three mana for a spell" =
  let t = setup () in
  let dual = put t (mk_card ~types:[ Land ] "Izzet Boilerworks") in
  let lake = put t (mk_card ~types:[ Land ] "Ferrous Lake") in
  let spell =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~colored:[ U; R; R ] "Three mana")
  in
  assert (I.open_mana_sources t Seat_0 = 3);
  activate t spell "Three mana";
  assert (
    dual.tapped
    && lake.tapped
    && spell.mana_spent_total = 3
    && Mana_pool.total (I.mana_pool t Seat_0) = 0)
;;

let vortex t = put t (mk_card ~types:[ Enchantment ] "Roiling Vortex")

let%test_unit "Roiling Vortex hits only the upkeep player, including us, with Ghyrson" =
  List.iter Seat.all ~f:(fun active ->
    let t = setup () in
    ignore (vortex t : Cr_object.t);
    ignore (creature t "Ghyrson Starn, Kelermorph" 3 : Cr_object.t);
    I.set_hold_priority t active true;
    I.set_phase t ~active Untap;
    advance_to t Upkeep;
    I.set_phase t ~active Upkeep;
    I.resolve_all_stack t;
    List.iter Seat.all ~f:(fun seat ->
      assert (I.life t seat = if Seat.equal active seat then 37 else 40)))
;;

let%test_unit "Roiling Vortex checks the caster's actual payment, even for a reduced cost"
  =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun seat ->
    List.iter [ 0; 1 ] ~f:(fun reduction ->
      let t = setup () in
      ignore (vortex t : Cr_object.t);
      if reduction > 0
      then
        ignore
          (I.put_on_battlefield
             t
             ~owner:seat
             (mk_card ~power:2 ~toughness:2 "Goblin Electromancer")
           : Cr_object.t);
      let spell =
        I.put_in_hand
          t
          ~owner:seat
          (mk_card ~types:[ Sorcery ] ~generic:1 "One generic mana")
      in
      I.set_phase t ~active:seat Precombat_main;
      I.add_mana t seat Colorless 1;
      cast_for t seat spell;
      assert (spell.mana_spent_total = 1 - reduction);
      I.resolve_all_stack t;
      assert (I.life t seat = 40 - (5 * reduction));
      assert (I.life t Seat_3 = 40)))
;;

let%test_unit "Roiling Vortex counts a Citadel life payment as spending no mana" =
  let t = setup () in
  ignore (vortex t : Cr_object.t);
  ignore (artifact t "Bolas's Citadel" : Cr_object.t);
  let spell =
    I.put_on_top_of_library
      t
      ~owner:Seat_0
      (mk_card ~types:[ Artifact ] ~generic:1 "Sol Ring")
  in
  activate t spell "[Citadel]";
  assert (I.life t Seat_0 = 39 && spell.mana_spent_total = 0);
  I.resolve_all_stack t;
  assert (I.life t Seat_0 = 34 && Zone.equal spell.zone Battlefield)
;;

let%test_unit "Roiling Vortex stops only opponents' life gain until cleanup, even after \
               a bounce"
  =
  let t = setup () in
  let source = vortex t in
  let gain seat =
    I.set_phase t ~active:seat Precombat_main;
    let spell =
      I.put_in_hand
        t
        ~owner:seat
        (mk_card ~types:[ Sorcery ] ~effect_spec:(Gain_life 2) "Gain two")
    in
    cast_for t seat spell;
    I.resolve_all_stack t
  in
  assert (Option.is_none (find t source "Opponents can't gain life"));
  I.add_mana t Seat_0 (Color R) 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  play t source "Opponents can't gain life";
  assert (Mana_pool.total (I.mana_pool t Seat_0) = 0);
  let bounce = card t "Boomerang" in
  play t ~target:(Permanent source.id) bounce "Boomerang";
  assert (Zone.equal source.zone Hand && I.life t Seat_0 = 35);
  gain Seat_0;
  assert (I.life t Seat_0 = 37);
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
    gain seat;
    assert (I.life t seat = 40));
  I.set_phase t ~active:Seat_0 Cleanup;
  let options = Cleanup_discard_test.cleanup_options t ~count:1 in
  action t (Choose_option_indices [ Cleanup_discard_test.discard_index options source ]);
  [%test_eq: Zone.t] Graveyard source.zone;
  gain Seat_1;
  assert (I.life t Seat_1 = 42)
;;

let steam_kin t =
  I.put_on_battlefield
    t
    ~owner:Seat_0
    ~tapped:true
    ~summoning_sick:true
    (mk_card ~colored:[ R ] ~generic:1 ~power:1 ~toughness:1 "Runaway Steam-Kin")
;;

let steam_counters o = Cr_object.counter_count o Plus_one

let red_instant t seat =
  I.put_in_hand t ~owner:seat (mk_card ~types:[ Instant ] ~colored:[ R ] "Red instant")
;;

let%test_unit "Steam-Kin checks spell color and controller, not mana spent or color \
               identity"
  =
  let t = setup () in
  let kin = steam_kin t in
  let other_spell = red_instant t Seat_1 in
  I.add_mana t Seat_1 (Color R) 1;
  I.set_phase t ~active:Seat_1 Precombat_main;
  cast_for t Seat_1 other_spell;
  I.resolve_all_stack t;
  I.set_phase t ~active:Seat_0 Precombat_main;
  I.add_mana t Seat_0 (Color R) 1;
  let neutral =
    I.put_in_hand
      t
      ~owner:Seat_0
      { (mk_card ~types:[ Instant ] ~generic:1 "Colorless") with color_identity = [ R ] }
  in
  play t neutral "Colorless";
  assert (steam_counters kin = 0);
  ignore (artifact t "Bolas's Citadel" : Cr_object.t);
  let spell =
    I.put_on_top_of_library
      t
      ~owner:Seat_0
      (mk_card ~types:[ Instant ] ~colored:[ U; R ] "Multicolor")
  in
  play t spell "[Citadel]";
  assert (steam_counters kin = 1 && spell.mana_spent_total = 0 && power t kin = 2)
;;

let%test_unit "Steam-Kin rechecks its counter limit on resolution and does not trigger \
               at three"
  =
  let t = setup () in
  let kin = steam_kin t in
  Cr_object.add_counters kin Plus_one 2;
  I.add_mana t Seat_0 (Color R) 3;
  assert (Option.is_none (find t kin "Remove three"));
  I.set_phase t ~active:Seat_0 Precombat_main;
  activate t (red_instant t Seat_0) "Red instant";
  activate t (red_instant t Seat_0) "Red instant";
  assert (List.length (I.stack_entries t) = 4 && steam_counters kin = 2);
  I.resolve_all_stack t;
  assert (steam_counters kin = 3 && power t kin = 4);
  activate t (red_instant t Seat_0) "Red instant";
  assert (List.length (I.stack_entries t) = 1);
  activate t kin "Remove three";
  assert (List.length (I.stack_entries t) = 1 && steam_counters kin = 0);
  assert ((I.mana_pool t Seat_0).r = 3 && kin.tapped && kin.summoning_sick);
  I.resolve_all_stack t;
  assert (steam_counters kin = 0 && Option.is_none (find t kin "Remove three"))
;;

let%test_unit "Steam-Kin auto-pay removes three counters before checking the red spell \
               trigger"
  =
  let t = setup () in
  let kin = steam_kin t in
  Cr_object.add_counters kin Plus_one 3;
  let spell = red_instant t Seat_0 in
  assert (I.open_mana_sources t Seat_0 = 3);
  activate t spell "Red instant";
  assert (steam_counters kin = 0 && List.length (I.stack_entries t) = 2);
  assert ((I.mana_pool t Seat_0).r = 2 && I.open_mana_sources t Seat_0 = 2);
  assert (spell.mana_spent_total = 1);
  I.resolve_all_stack t;
  assert (steam_counters kin = 1 && power t kin = 2)
;;

let%test_unit "Steam-Kin cannot receive a pending counter after flickering" =
  let flicker =
    { (Cr_card_dsl.Card_def.default ~name:"Test blink" ~coverage:Full) with
      spell_effect = Flicker_target
    ; spell_target = Target_own_creature
    }
  in
  let t = setup ~extra_defs:(String.Map.singleton flicker.name flicker) () in
  let kin = steam_kin t in
  let old = kin.timestamp in
  I.add_mana t Seat_0 (Color R) 1;
  activate t (red_instant t Seat_0) "Red instant";
  let blink = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] "Test blink") in
  play t ~target:(Permanent kin.id) blink "Test blink";
  assert (
    Zone.equal kin.zone Battlefield && kin.timestamp <> old && steam_counters kin = 0)
;;

let%test_unit "revised and budget playgroup cards and alternate have full definitions" =
  List.iter
    [ "Blazing Volley"
    ; "Darkslick Shores"
    ; "Exsanguinate"
    ; "Fevered Visions"
    ; "Gelectrode"
    ; "Indulging Patrician"
    ; "The Gaffer"
    ; "Thought Monitor"
    ; "Aetherize"
    ; "Desolate Lighthouse"
    ; "Ferrous Lake"
    ; "Frostboil Snarl"
    ; "Izzet Boilerworks"
    ; "Mana Geyser"
    ; "Prodigal Pyromancer"
    ; "Roiling Vortex"
    ; "Runaway Steam-Kin"
    ; "Spell Pierce"
    ; "Third Path Iconoclast"
    ]
    ~f:(fun name ->
      let def = Cr_card_dsl.lookup_by_name name |> Option.value_exn ~message:name in
      if not (Cr_card_dsl.Coverage_tier.is_full def.coverage) then failwith name)
;;

let%test_unit "Khârn cannot be handed to an eliminated player" =
  let t = setup () in
  let kharn = creature t "Khârn the Betrayer" 5 in
  I.set_life t Seat_1 0;
  I.run_sbas_and_flush_triggers t;
  assert (not (I.is_alive t Seat_1));
  let jab = card t "Flame Jab" in
  play t ~target:(Permanent kharn.id) jab "Flame Jab";
  (match I.pending_prompt t with
   | Some (Seat_0, Choose_options { options; _ }) ->
     [%test_eq: string list] (List.map [ Seat.Seat_2; Seat_3 ] ~f:Seat.to_string) options
   | _ -> failwith "Missing Khârn recipient");
  choose t [ Seat.to_string Seat_2 ];
  I.resolve_all_stack t;
  assert (Seat.equal (eval t kharn).controller Seat_2)
;;

let artist_treasure t =
  ignore (creature t "Storm-Kiln Artist" 2 : Cr_object.t);
  cast t "Create a Treasure";
  List.find_exn (I.battlefield t) ~f:(fun o ->
    o.is_token && String.equal o.oracle.name "Treasure Token")
;;

let%test_unit "Toxic Deluge chooses X before sacrificing a Treasure token" =
  let t = setup () in
  let token = artist_treasure t in
  let spell =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~generic:2 ~colored:[ B ] "Toxic Deluge")
  in
  I.add_mana t Seat_0 Colorless 2;
  activate t spell "Toxic Deluge";
  assert (Zone.equal token.zone Battlefield && I.life t Seat_0 = 40);
  choose t [ "X=3)" ];
  assert (Zone.equal token.zone Outside_game && I.life t Seat_0 = 37);
  assert (spell.mana_spent_total = 3);
  I.resolve_all_stack t;
  assert (Zone.equal spell.zone Graveyard)
;;

let%test_unit "Bitter Triumph chooses the additional cost before spending a Treasure \
               token"
  =
  List.iter [ true; false ] ~f:(fun pay ->
    let t = setup () in
    let token = artist_treasure t in
    let victim = creature t "Grizzly" 2 in
    let spare = card t "Spare" in
    let spell =
      I.put_in_hand
        t
        ~owner:Seat_0
        (mk_card ~types:[ Instant ] ~generic:1 ~colored:[ B ] "Bitter Triumph")
    in
    I.add_mana t Seat_0 Colorless 1;
    activate t ~target:(Permanent victim.id) spell "Bitter Triumph";
    assert (Zone.equal token.zone Battlefield && I.life t Seat_0 = 40);
    choose t [ (if pay then "Pay 3 life" else "Spare") ];
    assert (Zone.equal token.zone Outside_game && I.life t Seat_0 = if pay then 37 else 40);
    assert (Zone.equal spare.zone (if pay then Hand else Graveyard));
    I.resolve_all_stack t;
    assert (Zone.equal victim.zone Graveyard))
;;

let%test_unit "Minds Aglow collects contributions only from players still in the game" =
  let t = setup () in
  I.set_life t Seat_1 0;
  I.set_life t Seat_3 0;
  I.run_sbas_and_flush_triggers t;
  let first = List.length (I.hand t Seat_0)
  and other = List.length (I.hand t Seat_2) in
  I.add_mana t Seat_0 Colorless 1;
  cast t "Minds Aglow";
  choose t [ "Pay {1}" ];
  (match I.pending_prompt t with
   | Some (Seat_2, Choose_options { options = [ "Pay {0}" ]; _ }) -> ()
   | _ -> failwith "Expected only the surviving opponent");
  Cr_engine.apply_action t Seat_2 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  assert (Option.is_none (I.pending_prompt t));
  assert (
    List.length (I.hand t Seat_0) = first + 1 && List.length (I.hand t Seat_2) = other + 1);
  assert (List.is_empty (I.hand t Seat_1) && List.is_empty (I.hand t Seat_3))
;;

let%test_unit "combat damage cannot overwrite Khârn's control choice with a priority \
               prompt"
  =
  let t = setup () in
  let attacker = put t (mk_card ~power:2 ~toughness:6 "Attacker") in
  let kharn =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      (mk_card ~power:5 ~toughness:1 "Khârn the Betrayer")
  in
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action t (Declare_attackers [ { attacker = attacker.id; defender = Seat_1 } ]);
  ignore
    (pass_until_phase_or_prompt t ~stop_on:(fun _ p ->
       match p with
       | Declare_blockers _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    t
    Seat_1
    (Declare_blockers [ { blocker = kharn.id; attacker = attacker.id } ])
  |> Result.ok_or_failwith;
  (match
     pass_until_phase_or_prompt t ~stop_on:(fun _ _ ->
       Phase.equal (I.phase t) Combat_damage)
   with
   | Needs_decision { seat = Seat_1; prompt = Choose_options { options; _ }; _ } ->
     let index =
       List.findi options ~f:(fun _ s -> String.equal s (Seat.to_string Seat_2))
       |> Option.value_exn
       |> fst
     in
     Cr_engine.apply_action t Seat_1 (Choose_option_indices [ index ])
     |> Result.ok_or_failwith
   | _ -> failwith "The combat damage replacement needs a recipient before priority");
  assert (
    attacker.damage_marked = 5
    && kharn.damage_marked = 0
    && Seat.equal (eval t kharn).controller Seat_2);
  match Cr_engine.advance t with
  | Needs_decision { seat = Seat_0; prompt = Priority _; _ } -> ()
  | _ -> failwith "The active player should now receive priority"
;;

let%test_unit "Oath of Lieges uses the upkeep player for its opponent and search choices" =
  List.iter [ true; false ] ~f:(fun eliminate ->
    let t = setup () in
    ignore (put t (mk_card ~types:[ Enchantment ] "Oath of Lieges") : Cr_object.t);
    let ahead = if eliminate then Seat.Seat_2 else Seat_0 in
    ignore
      (I.put_on_battlefield t ~owner:ahead (mk_card ~types:[ Land ] "Island")
       : Cr_object.t);
    I.set_hold_priority t Seat_1 true;
    I.set_phase t ~active:Seat_1 Untap;
    advance_to t Upkeep;
    I.set_phase t ~active:Seat_1 Upkeep;
    let trigger = List.hd_exn (I.stack_entries t) in
    assert (Option.equal Action.Target.equal trigger.target (Some (Player ahead)));
    if eliminate
    then (
      I.set_life t Seat_1 0;
      I.run_sbas_and_flush_triggers t);
    I.resolve_all_stack t;
    if eliminate
    then assert (Option.is_none (I.pending_prompt t))
    else (
      match I.pending_prompt t with
      | Some (Seat_1, Choose_options { options = [ "Accept"; "Decline" ]; _ }) ->
        Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 1 ])
        |> Result.ok_or_failwith
      | _ ->
        failwith "Upkeep player may search even when the Oath controller is the target"))
;;

let setup_oath ahead =
  let t = setup () in
  ignore (put t (mk_card ~types:[ Enchantment ] "Oath of Lieges") : Cr_object.t);
  List.iter ahead ~f:(fun owner ->
    ignore
      (I.put_on_battlefield t ~owner (mk_card ~types:[ Land ] "Island") : Cr_object.t));
  I.set_hold_priority t Seat_1 true;
  I.set_phase t ~active:Seat_1 Untap;
  t
;;

let%test_unit "Oath does not stack a target or a choice for an eliminated upkeep player" =
  List.iter
    [ [ Seat.Seat_0 ]; [ Seat_0; Seat_2 ] ]
    ~f:(fun ahead ->
      let t = setup_oath ahead in
      I.set_life t Seat_1 0;
      advance_to t Upkeep;
      assert (not (I.is_alive t Seat_1));
      assert (List.is_empty (I.stack_entries t));
      assert (
        not (Option.exists (I.pending_prompt t) ~f:(fun (s, _) -> Seat.equal s Seat_1))))
;;

let%test_unit "Oath has no default target when its chooser leaves during target selection"
  =
  let t = setup_oath [ Seat_0; Seat_2 ] in
  advance_to t Upkeep;
  (match I.pending_prompt t with
   | Some (Seat_1, Choose_options { options; _ }) ->
     [%test_eq: string list]
       (List.sort options ~compare:String.compare)
       [ Seat.to_string Seat_0; Seat.to_string Seat_2 ]
   | _ -> failwith "The upkeep player must choose one of their two opponents");
  I.set_life t Seat_1 0;
  I.run_sbas_and_flush_triggers t;
  assert (List.is_empty (I.stack_entries t) && Option.is_none (I.pending_prompt t))
;;

let%test_unit "Oath rechecks the recorded upkeep player's land count at resolution" =
  let t = setup_oath [ Seat_0; Seat_2 ] in
  advance_to t Upkeep;
  Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  ignore
    (I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Land ] "Island")
     : Cr_object.t);
  I.set_phase t ~active:Seat_3 Upkeep;
  I.resolve_all_stack t;
  assert (Option.is_none (I.pending_prompt t));
  assert (List.is_empty (I.stack_entries t))
;;

let%test_unit "The Great Work exiles a borrowed spell on the stack when its caster leaves"
  =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun leaving ->
    let t = setup () in
    let saga = creature t "Urabrask" 4 in
    saga.copy_of
    <- Some
         { saga.oracle with
           name = "The Great Work"
         ; types = [ Enchantment ]
         ; power = None
         ; toughness = None
         ; keywords = []
         };
    saga.last_lore <- 2;
    Cr_object.add_counters saga (Generic "Lore") 3;
    I.run_sbas_and_flush_triggers t;
    I.resolve_all_stack t;
    let victim =
      I.put_on_battlefield t ~owner:Seat_2 (mk_card ~power:1 ~toughness:1 "Victim")
    in
    let borrowed =
      I.put_in_graveyard
        t
        ~owner:Seat_1
        (mk_card ~types:[ Instant ] ~generic:1 ~colored:[ B ] "Infernal Grasp")
    in
    I.add_mana t Seat_0 (Color B) 2;
    activate t ~target:(Permanent victim.id) borrowed "[GY]";
    choose t [ Seat.to_string Seat_3 ];
    assert (Zone.equal borrowed.zone Stack && Seat.equal borrowed.controller Seat_0);
    I.set_life t leaving 0;
    I.run_sbas_and_flush_triggers t;
    Cr_engine.invariant t;
    if Seat.equal leaving Seat_0
    then (
      assert (Zone.equal borrowed.zone Exile);
      assert (
        List.exists (I.exile t Seat_1) ~f:(fun o ->
          Ids.Card_instance_id.equal o.id borrowed.id)))
    else assert (Zone.equal borrowed.zone Outside_game);
    I.resolve_all_stack t;
    assert (Zone.equal victim.zone Battlefield && List.is_empty (I.stack_entries t)))
;;

let%test_unit "a surviving player's ability stays on the stack when its source owner \
               leaves"
  =
  let t = setup () in
  let pinger =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      ~controller:Seat_0
      (mk_card ~power:1 ~toughness:1 "Prodigal Pyromancer")
  in
  activate t ~target:(Player Seat_2) pinger "Deal 1 damage";
  I.set_life t Seat_1 0;
  I.run_sbas_and_flush_triggers t;
  assert (Zone.equal pinger.zone Outside_game && List.length (I.stack_entries t) = 1);
  I.resolve_all_stack t;
  assert (I.life t Seat_2 = 39)
;;

let%test_unit "Khârn's replacement is chosen before simultaneous lethal damage \
               eliminates the recipient"
  =
  let t = setup () in
  I.set_life t Seat_1 1;
  let kharn = put t (mk_card ~power:5 ~toughness:1 "Khârn the Betrayer") in
  let unblocked = creature t "Unblocked" 1 in
  let blocker =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:1 ~toughness:2 "Blocker")
  in
  ignore
    (I.put_on_battlefield
       t
       ~owner:Seat_3
       (mk_card ~power:2 ~toughness:4 "Nelly Borca, Impulsive Accuser")
     : Cr_object.t);
  let nelly_before = List.length (I.hand t Seat_3) in
  let before = List.length (I.hand t Seat_0) in
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action
    t
    (Declare_attackers
       [ { attacker = kharn.id; defender = Seat_1 }
       ; { attacker = unblocked.id; defender = Seat_1 }
       ]);
  ignore
    (pass_until_phase_or_prompt t ~stop_on:(fun _ p ->
       match p with
       | Declare_blockers _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    t
    Seat_1
    (Declare_blockers [ { blocker = blocker.id; attacker = kharn.id } ])
  |> Result.ok_or_failwith;
  advance_to t Combat_damage;
  assert (I.is_alive t Seat_1);
  choose t [ Seat.to_string Seat_1 ];
  assert ((not (I.is_alive t Seat_1)) && Seat.equal (eval t kharn).controller Seat_0);
  assert (
    not
      (List.exists (I.combat_attackers t) ~f:(fun (id, _) ->
         Ids.Card_instance_id.equal id kharn.id)));
  I.resolve_all_stack t;
  assert (List.length (I.hand t Seat_3) = nelly_before + 1);
  assert (List.length (I.hand t Seat_0) = before + 3)
;;

let%test_unit "simultaneous elimination has no surviving seats and does not advance the \
               clock"
  =
  let t = setup () in
  let turn = I.turn t in
  List.iter Seat.all ~f:(fun seat -> I.set_life t seat 0);
  match Cr_engine.advance t with
  | Finished (Draw_turn_limit { surviving_seats = []; _ }) ->
    assert ((Cr_engine.stats t).turns_elapsed = turn);
    assert (List.for_all Seat.all ~f:(fun seat -> not (I.is_alive t seat)))
  | _ -> failwith "Expected a draw with no survivors"
;;
