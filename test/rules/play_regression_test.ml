open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Deck_card_test
module Dsl = Cr_card_dsl

let choose_label t seat substring =
  match I.pending_prompt t with
  | Some (s, Choose_options { options; _ }) when Seat.equal s seat ->
    let idx =
      List.findi options ~f:(fun _ opt -> String.is_substring opt ~substring)
      |> Option.value_exn ~message:substring
      |> fst
    in
    Cr_engine.apply_action t seat (Choose_option_indices [ idx ]) |> Result.ok_or_failwith
  | other ->
    raise_s
      [%message
        "Expected Choose_options prompt"
          (seat : Seat.t)
          (substring : string)
          (other : (Seat.t * Action.Prompt_kind.t) option)]
;;

let%test_unit "K'rrik allows casting Exsanguinate with X > 0 using life for black pips" =
  let t = setup () in
  ignore (creature t "K'rrik, Son of Yawgmoth" 0 : Cr_object.t);
  I.add_mana t Seat_0 Colorless 4;
  let exsang =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~colored:[ B; B ] "Exsanguinate")
  in
  activate t exsang "Exsanguinate";
  choose_label t Seat_0 "X = 4";
  assert (I.life t Seat_0 = 36);
  I.resolve_all_stack t;
  assert (I.life t Seat_1 = 36 && I.life t Seat_2 = 36 && I.life t Seat_3 = 36);
  assert (I.life t Seat_0 = 48)
;;

let%test_unit "Inspiring Statuary lets Improvise pay for X on Exsanguinate" =
  let t = setup () in
  ignore (artifact t "Inspiring Statuary" : Cr_object.t);
  let relic () =
    I.put_on_battlefield t ~owner:Seat_0 (mk_card ~types:[ Artifact ] "Blank Relic")
  in
  let r1 = relic () in
  let r2 = relic () in
  let r3 = relic () in
  I.add_mana t Seat_0 (Color B) 2;
  let exsang =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~colored:[ B; B ] "Exsanguinate")
  in
  activate t exsang "Exsanguinate";
  choose_label t Seat_0 "X = 3";
  let indices = match I.pending_prompt t with
    | Some (Seat_0, Choose_options { options; _ }) ->
      List.filter_mapi options ~f:(fun i opt ->
        Option.some_if (String.is_substring opt ~substring:"Blank Relic") i)
    | _ -> failwith "Expected to choose three of four artifacts"
  in
  Cr_engine.apply_action t Seat_0 (Choose_option_indices indices) |> Result.ok_or_failwith;
  assert (r1.tapped && r2.tapped && r3.tapped);
  I.resolve_all_stack t;
  assert (I.life t Seat_1 = 37 && I.life t Seat_2 = 37 && I.life t Seat_3 = 37);
  assert (I.life t Seat_0 = 49)
;;

let%test_unit "max_affordable_x matches solve_payment with K'rrik, Improvise, Delve and \
               Convoke (Quickcheck)"
  =
  let open Quickcheck.Let_syntax in
  let gen =
    let%bind colorless_lands = Int.gen_incl 0 3 in
    let%bind black_lands = Int.gen_incl 0 2 in
    let%bind x_count = Int.gen_incl 1 2 in
    let%bind generic = Int.gen_incl 0 2 in
    let%bind black_pips = Int.gen_incl 0 2 in
    let%bind krrik_active = Bool.quickcheck_generator in
    let%bind life_available = Int.gen_incl 0 8 in
    let%bind improvise_n = Int.gen_incl 0 3 in
    let%bind delve_n = Int.gen_incl 0 3 in
    let%bind convoke_n = Int.gen_incl 0 2 in
    return
      ( colorless_lands
      , black_lands
      , x_count
      , generic
      , black_pips
      , krrik_active
      , life_available
      , improvise_n
      , delve_n
      , convoke_n )
  in
  Quickcheck.test
    ~seed:(`Deterministic "quadrille-max-affordable-x-v1")
    ~trials:120
    ~sexp_of:[%sexp_of: int * int * int * int * int * bool * int * int * int * int]
    gen
    ~f:
      (fun
        ( colorless_lands
        , black_lands
        , x_count
        , generic
        , black_pips
        , krrik_active
        , life_available
        , improvise_n
        , delve_n
        , convoke_n )
      ->
      let next_id = ref 1 in
      let mk_id () =
        let id = Ids.Card_instance_id.of_int !next_id in
        incr next_id;
        id
      in
      let sources =
        List.init colorless_lands ~f:(fun _ ->
          Cr_mana.Mana_source.colorless_source (mk_id ()) ~name:"Wastes" ~amount:1 ())
        @ List.init black_lands ~f:(fun _ ->
          Cr_mana.Mana_source.simple_land (mk_id ()) ~name:"Swamp" [ B ])
      in
      let improvise_artifacts = List.init improvise_n ~f:(fun _ -> mk_id ()) in
      let delve_cards = List.init delve_n ~f:(fun _ -> mk_id ()) in
      let convoke_creatures =
        List.init convoke_n ~f:(fun _ -> mk_id (), [ Card.Color.B ])
      in
      let cost =
        Cr_mana_cost.make
          ~generic
          ~x_count
          (List.init black_pips ~f:(fun _ -> Card.Color.B))
      in
      let pool = Mana_pool.empty () in
      let max_x =
        Cr_mana.max_affordable_x
          ~pool
          ~sources
          ~cost
          ~life_available
          ~krrik_active
          ~delve_cards
          ~improvise_artifacts
          ~convoke_creatures
          ()
      in
      let payable x =
        Option.is_some
          (Cr_mana.solve_payment
             ~pool
             ~sources
             ~cost
             ~x
             ~life_available
             ~krrik_active
             ~delve_cards
             ~improvise_artifacts
             ~convoke_creatures
             ())
      in
      if max_x > 0 then assert (payable max_x);
      assert (not (payable (max_x + 1))))
;;

let%test_unit "Sphere of Safety taxes planeswalker attacks while Propaganda does not" =
  let setup_attack ench_name =
    let t = setup () in
    let attacker = creature t "Bear" 0 in
    attacker.summoning_sick <- false;
    let walker =
      I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[] "Nahiri, the Lithomancer")
    in
    Cr_object.add_counters walker Loyalty 3;
    ignore
      (I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Enchantment ] ench_name)
       : Cr_object.t);
    I.set_phase t ~active:Seat_0 Declare_attackers;
    ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
    t, attacker, walker
  in
  (* Propaganda only taxes attacking the player, not their planeswalker *)
  let t_prop, atk_prop, walker_prop = setup_attack "Propaganda" in
  Cr_engine.apply_action
    t_prop
    Seat_0
    (Declare_attackers [ { attacker = atk_prop.id; defender = Seat_1 } ])
  |> Result.ok_or_failwith;
  choose_label t_prop Seat_0 "Nahiri";
  assert (Option.is_none (I.pending_prompt t_prop));
  ignore (Cr_engine.advance t_prop : Engine_intf.Step_result.t);
  assert (Zone.equal walker_prop.zone Battlefield);
  (* Sphere of Safety taxes attacking the player OR planeswalkers they control *)
  let t_sphere, atk_sphere, _walker_sphere = setup_attack "Sphere of Safety" in
  (* Reject before asking for a target when neither attack can be paid for.
     Bots need the rejection on the declaration itself to retry safely. *)
  assert (
    Result.is_error
      (Cr_engine.apply_action
         t_sphere
         Seat_0
         (Declare_attackers [ { attacker = atk_sphere.id; defender = Seat_1 } ])));
  (match I.pending_prompt t_sphere with
   | Some (Seat_0, Declare_attackers _) -> ()
   | other ->
     raise_s
       [%message
         "Expected Declare_attackers retry after unpaid Sphere of Safety tax"
           (other : (Seat.t * Action.Prompt_kind.t) option)]);
  (* Paying {1} (1 enchantment controlled by Seat_1) succeeds *)
  I.add_mana t_sphere Seat_0 Colorless 1;
  Cr_engine.apply_action
    t_sphere
    Seat_0
    (Declare_attackers [ { attacker = atk_sphere.id; defender = Seat_1 } ])
  |> Result.ok_or_failwith;
  choose_label t_sphere Seat_0 "Nahiri";
  assert (Mana_pool.total (I.mana_pool t_sphere Seat_0) = 0)
;;

let%test_unit "Spell Pierce unless-pay respects Teferi's Protection life payment \
               prohibition"
  =
  let t = setup () in
  let spell =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Artifact ] ~generic:0 "Sol Ring")
  in
  let pierce =
    I.put_in_hand
      t
      ~owner:Seat_1
      (mk_card ~types:[ Instant ] ~colored:[ U ] "Spell Pierce")
  in
  ignore
    (I.put_on_battlefield t ~owner:Seat_0 (mk_card ~types:[ Land ] "Silent Clearing")
     : Cr_object.t);
  ignore
    (I.put_on_battlefield t ~owner:Seat_0 (mk_card ~types:[ Land ] "Fiery Islet")
     : Cr_object.t);
  (* Seat_0's life total cannot change (Teferi's Protection): horizon lands cannot pay
     life *)
  let tp =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Instant ] ~generic:2 ~colored:[ W ] "Teferi's Protection")
  in
  I.add_mana t Seat_0 (Color W) 3;
  activate t tp "Teferi's Protection";
  I.resolve_all_stack t;
  (* Put two fresh horizon lands on battlefield after Teferi's Protection phased out prior
     permanents *)
  ignore
    (I.put_on_battlefield t ~owner:Seat_0 (mk_card ~types:[ Land ] "Silent Clearing")
     : Cr_object.t);
  ignore
    (I.put_on_battlefield t ~owner:Seat_0 (mk_card ~types:[ Land ] "Fiery Islet")
     : Cr_object.t);
  activate t spell "Sol Ring";
  let target = Action.Target.Stack_item (List.hd_exn (I.stack_entries t)).stack_id in
  I.add_mana t Seat_1 (Color U) 1;
  (* Pass priority to Seat_1 so Seat_1 can cast Spell Pierce *)
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  Cr_engine.apply_action t Seat_0 (Pass { standing_yield = None })
  |> Result.ok_or_failwith;
  (match Cr_engine.advance t with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       List.findi choices ~f:(fun _ -> function
         | Cast_spell { card_id; target = tgt; _ } ->
           Ids.Card_instance_id.equal card_id pierce.id
           && Option.equal Action.Target.equal tgt (Some target)
         | _ -> false)
       |> Option.value_exn ~message:"Expected Spell Pierce targeting Sol Ring"
       |> fst
     in
     Cr_engine.apply_action
       t
       Seat_1
       (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | other ->
     raise_s
       [%message
         "Expected Seat_1 priority for Spell Pierce" (other : Engine_intf.Step_result.t)]);
  I.resolve_all_stack t;
  (* Spell Pierce should counter Sol Ring immediately without offering an illegal life
     payment *)
  assert (Zone.equal spell.zone Graveyard && I.life t Seat_0 = 40)
;;

let%test_unit "River of Tears produces blue on an opponent's turn after that opponent \
               plays a land"
  =
  let t = setup () in
  ignore
    (I.put_on_battlefield t ~owner:Seat_0 (mk_card ~types:[ Land ] "River of Tears")
     : Cr_object.t);
  let opt =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] ~colored:[ U ] "Opt")
  in
  let opp_land = I.put_in_hand t ~owner:Seat_1 (mk_card ~types:[ Land ] "Plains") in
  I.set_phase t ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance t with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       List.findi choices ~f:(fun _ -> function
         | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id opp_land.id
         | _ -> false)
       |> Option.value_exn
       |> fst
     in
     Cr_engine.apply_action
       t
       Seat_1
       (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> failwith "Expected Seat_1 priority to play land");
  assert (Zone.equal opp_land.zone Battlefield);
  (* Seat_1 auto-passes with no further plays, passing priority to Seat_0 *)
  match Cr_engine.advance t with
  | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
    assert (
      List.exists choices ~f:(function
        | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id opt.id
        | _ -> false))
  | other ->
    raise_s
      [%message
        "Expected Seat_0 to have Opt legal using River of Tears for {U}"
          (other : Engine_intf.Step_result.t)]
;;

let%test_unit "Urza auto-tapper can tap summoning-sick artifact creatures for blue" =
  let t = setup () in
  ignore (creature t "Urza, Lord High Artificer" 0 : Cr_object.t);
  let construct =
    I.put_on_battlefield
      t
      ~owner:Seat_0
      (mk_card ~types:[ Artifact; Creature ] ~power:1 ~toughness:1 "Construct")
  in
  construct.summoning_sick <- true;
  let opt =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] ~colored:[ U ] "Opt")
  in
  activate t opt "Opt";
  assert construct.tapped
;;

let%test_unit "Needle Drop requires actual damage, respects player hexproof, and can \
               target damaged planeswalkers"
  =
  let t = setup () in
  let needle =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Instant ] ~colored:[ R ] "Needle Drop")
  in
  (* Seat_1 loses life via life payment (shock land) — NOT damage per CR 120.3a *)
  let shrine = I.put_in_hand t ~owner:Seat_1 (mk_card ~types:[ Land ] "Godless Shrine") in
  I.set_phase t ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance t with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       List.findi choices ~f:(fun _ -> function
         | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id shrine.id
         | _ -> false)
       |> Option.value_exn
       |> fst
     in
     Cr_engine.apply_action
       t
       Seat_1
       (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> failwith "Expected Seat_1 priority");
  choose_label t Seat_1 "Pay 2 life";
  assert (I.life t Seat_1 = 38);
  (* Seat_0 casts Dawn's Truce for Seat_2 so Seat_2 has hexproof *)
  let truce =
    I.put_in_hand
      t
      ~owner:Seat_2
      (mk_card ~types:[ Instant ] ~generic:1 ~colored:[ W ] "Dawn's Truce")
  in
  I.add_mana t Seat_2 (Color W) 2;
  I.set_phase t ~active:Seat_2 Precombat_main;
  cast_for t Seat_2 truce;
  choose_label t Seat_2 "No gift";
  I.resolve_all_stack t;
  (* Deal 1 noncombat damage to Seat_2 (hexproof) and to Seat_3's planeswalker *)
  let walker =
    I.put_on_battlefield t ~owner:Seat_3 (mk_card ~types:[] "Nahiri, the Lithomancer")
  in
  Cr_object.add_counters walker Loyalty 3;
  I.set_phase t ~active:Seat_0 Precombat_main;
  let volley =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~colored:[ R ] "End the Festivities")
  in
  I.add_mana t Seat_0 (Color R) 2;
  activate t volley "End the Festivities";
  I.resolve_all_stack t;
  assert (I.life t Seat_2 = 39 && Cr_object.counter_count walker Loyalty = 2);
  let targets =
    match Cr_engine.advance t with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      List.filter_map choices ~f:(function
        | Cast_spell { card_id; target; _ }
          when Ids.Card_instance_id.equal card_id needle.id -> target
        | _ -> None)
    | _ -> []
  in
  (* Seat_1 took damage from End the Festivities -> legal; let's check Seat_2 is NOT legal
     (hexproof) and walker IS legal! Also test pure life-loss seat separately below. *)
  assert (not (List.mem targets (Action.Target.Player Seat_2) ~equal:Action.Target.equal));
  assert (List.mem targets (Action.Target.Permanent walker.id) ~equal:Action.Target.equal);
  (* Separate pure life-loss check: paying life alone must NOT unlock Needle Drop *)
  let t2 = setup () in
  let needle2 =
    I.put_in_hand
      t2
      ~owner:Seat_0
      (mk_card ~types:[ Instant ] ~colored:[ R ] "Needle Drop")
  in
  let shrine2 =
    I.put_in_hand t2 ~owner:Seat_0 (mk_card ~types:[ Land ] "Godless Shrine")
  in
  I.set_phase t2 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance t2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       List.findi choices ~f:(fun _ -> function
         | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id shrine2.id
         | _ -> false)
       |> Option.value_exn
       |> fst
     in
     Cr_engine.apply_action
       t2
       Seat_0
       (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> failwith "Expected Seat_0 priority");
  choose_label t2 Seat_0 "Pay 2 life";
  I.add_mana t2 Seat_0 (Color R) 1;
  assert (Option.is_none (find t2 needle2 "Needle Drop"))
;;

let%test_unit "Gelectrode Untap_self respects Stun counters" =
  let t = setup () in
  let gel = creature t "Gelectrode" 0 in
  gel.tapped <- true;
  Cr_object.add_counters gel Stun 1;
  let opt1 =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] ~colored:[ U ] "Opt")
  in
  let opt2 =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] ~colored:[ U ] "Opt")
  in
  I.add_mana t Seat_0 (Color U) 2;
  activate t opt1 "Opt";
  I.resolve_all_stack t;
  choose_label t Seat_0 "Accept";
  (* Stun counter replaces the untap: Gelectrode stays tapped with 0 stun counters *)
  assert (gel.tapped && Cr_object.counter_count gel Stun = 0);
  (* Resolve Opt underneath and finish its Scry 1 prompt *)
  I.resolve_all_stack t;
  (match I.pending_prompt t with
   | Some (Seat_0, Choose_options _) ->
     Cr_engine.apply_action t Seat_0 (Choose_option_indices []) |> Result.ok_or_failwith
   | _ -> ());
  I.resolve_all_stack t;
  activate t opt2 "Opt";
  I.resolve_all_stack t;
  choose_label t Seat_0 "Accept";
  assert (not gel.tapped)
;;

let%test_unit "Starfall Invocation detaches Equipment and Auras across destruction and \
               return"
  =
  let t = setup () in
  let bear = creature t "Bear" 0 in
  let boots = artifact t "Swiftfoot Boots" in
  let sigil =
    I.put_on_battlefield t ~owner:Seat_0 (mk_card ~types:[ Enchantment ] "Sigil of Sleep")
  in
  I.attach_to t ~attachment_id:boots.id ~target_id:bear.id;
  I.attach_to t ~attachment_id:sigil.id ~target_id:bear.id;
  let starfall =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~generic:3 ~colored:[ W; W ] "Starfall Invocation")
  in
  I.add_mana t Seat_0 (Color W) 5;
  activate t starfall "Starfall Invocation";
  choose_label t Seat_0 "Seat_1";
  I.resolve_all_stack t;
  (* Mid-resolution prompt: invariant already ran and attachments must be detached *)
  assert (Option.is_none boots.attached_to && Option.is_none sigil.attached_to);
  assert (Zone.equal sigil.zone Battlefield);
  choose_label t Seat_0 "Bear";
  (* After resolution + SBAs: Bear returned unequipped, Sigil moved to graveyard *)
  assert (Zone.equal bear.zone Battlefield);
  assert (Zone.equal boots.zone Battlefield && Option.is_none boots.attached_to);
  assert (Zone.equal sigil.zone Graveyard)
;;
