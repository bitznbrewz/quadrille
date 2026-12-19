open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module D = Cr_card_dsl

let game defs =
  let t = Ramp_test.game ~defs () in
  Cr_engine.set_check_invariants t true;
  List.iter (I.seats t) ~f:(fun seat -> I.set_hold_priority t seat true);
  t
;;

let make = Cr_rules_test.mk_card
let spell name body = Ability_target_test.spell name (Core body)
let instant ?generic name = make ?generic ~types:[ Instant ] name
let held t name = I.put_in_hand t ~owner:Seat_0 (instant name)

let resolve ?target t card =
  cast ?target t Seat_0 card;
  settle t;
  Cr_engine.invariant t
;;

let%test_unit "CR 608.2h. The exiled creature's power and controller come from the same \
               visit"
  =
  let name = "Last known power" in
  let t =
    game
      [ spell
          name
          (Sequence
             [ Move_object (Permanent (`Creature Any, Exile))
             ; Gain_life (Previous_controller, Previous_power)
             ])
      ]
  in
  let obj =
    I.put_on_battlefield
      t
      ~owner:Seat_0
      ~controller:Seat_1
      (make ~power:2 ~toughness:2 "Borrowed creature")
  in
  Cr_object.add_counters obj Plus_one 3;
  resolve t (held t name) ~target:(Permanent obj.id);
  [%test_eq: Zone.t] Exile obj.zone;
  [%test_eq: Seat.t] Seat_0 obj.controller;
  [%test_eq: int] 40 (I.life t Seat_0);
  [%test_eq: int] 45 (I.life t Seat_1)
;;

let%test_unit "CR 701.7. A mass destroy counts only creatures actually destroyed" =
  let name = "Count destruction" in
  let t =
    game
      [ spell
          name
          (Sequence
             [ Move_matching
                 { from_zone = `Battlefield
                 ; filter = Has_type Creature
                 ; destination = Destroy { cant_regenerate = false }
                 }
             ; Gain_life (Controller, Previous_count)
             ])
      ]
  in
  let put owner name keywords =
    I.put_on_battlefield t ~owner (make ~power:1 ~toughness:1 ~keywords name)
  in
  let saved = put Seat_1 "Survivor" [ Indestructible ] in
  let first = put Seat_1 "Fragile" [] in
  let second = put Seat_0 "Brittle" [] in
  resolve t (held t name);
  [%test_eq: Zone.t] Battlefield saved.zone;
  [%test_eq: Zone.t * Zone.t] (Graveyard, Graveyard) (first.zone, second.zone);
  [%test_eq: int] 42 (I.life t Seat_0)
;;

let%test_unit "CR 400.7. A card-specific permission cannot follow a spell back to the \
               graveyard"
  =
  let offer = "One more time"
  and reward = "Costly instant" in
  let t =
    game
      [ spell
          offer
          (Grant_play_permission
             { cards = Graveyard_card (`Own_gy_card (Has_type Instant))
             ; lands = false
             ; duration = While_in_zone
             ; free_cast = true
             ; stack_exit = Normal
             })
      ; spell reward (Gain_life (Controller, Const 2))
      ]
  in
  let put () = I.put_in_graveyard t ~owner:Seat_0 (instant ~generic:8 reward) in
  let first = put ()
  and second = put () in
  resolve t (held t offer) ~target:(Permanent first.id);
  assert (I.has_play_permission t Seat_0 first);
  assert (not (I.has_play_permission t Seat_0 second));
  assert (not (I.has_play_permission t Seat_1 first));
  [%test_eq: int] 1 (I.play_permission_count t);
  cast t Seat_0 first;
  [%test_eq: Zone.t] Stack first.zone;
  [%test_eq: int] 0 (I.play_permission_count t);
  settle t;
  [%test_eq: Zone.t] Graveyard first.zone;
  [%test_eq: int] 42 (I.life t Seat_0);
  assert (not (I.has_play_permission t Seat_0 first));
  assert (Option.is_none (cast_index (priority t Seat_0) first));
  Cr_engine.invariant t
;;

let%test_unit "CR 603.7c. A delayed trigger remembers a particular visit to the graveyard"
  =
  let source = "Remember this death"
  and kill = "Break apart"
  and revive = "Reassemble" in
  let t =
    game
      [ Ability_target_test.trigger
          source
          (Dies Self)
          (Core
             (Schedule_delayed_trigger
                { event = Step End_step
                ; whose = Any
                ; controller = Controller
                ; source_zone = Some Graveyard
                ; label = "Still there?"
                ; body = Gain_life (Controller, Const 4)
                }))
      ; spell
          kill
          (Move_object (Permanent (`Creature Any, Destroy { cant_regenerate = false })))
      ; spell
          revive
          (Move_object (Reanimate { target = `Own_gy_permanent Any; tapped = false }))
      ]
  in
  let obj = I.put_on_battlefield t ~owner:Seat_0 (make ~power:1 ~toughness:1 source) in
  let target = Action.Target.Permanent obj.id in
  let first = held t kill
  and second = held t kill
  and revival = held t revive in
  resolve t first ~target;
  [%test_eq: Zone.t] Graveyard obj.zone;
  [%test_eq: int] 1 (I.delayed_trigger_count t);
  resolve t revival ~target;
  [%test_eq: Zone.t] Battlefield obj.zone;
  resolve t second ~target;
  [%test_eq: Zone.t] Graveyard obj.zone;
  [%test_eq: int] 2 (I.delayed_trigger_count t);
  I.set_phase t ~active:Seat_0 Postcombat_main;
  ignore
    (until t (fun () -> Phase.equal (I.phase t) End_step) : Seat.t * Action.Prompt_kind.t);
  [%test_eq: Phase.t] End_step (I.phase t);
  [%test_eq: int] 0 (I.delayed_trigger_count t);
  [%test_eq: int] 1 (List.length (I.stack_entries t));
  [%test_eq: int] 40 (I.life t Seat_0);
  settle t;
  [%test_eq: int] 44 (I.life t Seat_0);
  Cr_engine.invariant t
;;

let%test_unit "Only the immediately preceding compatible result can be consumed" =
  let name = "Bindings" in
  let validate body =
    Cr_engine.validate_card_def ~oracle:(instant name) (spell name body)
  in
  let exile = D.Core_effect.Move_object (Permanent (`Creature Any, Exile)) in
  let compensation = D.Core_effect.Gain_life (Previous_controller, Previous_power) in
  assert (Result.is_ok (validate (Sequence [ exile; compensation ])));
  List.iter
    [ compensation
    ; Sequence [ exile; Nop; compensation ]
    ; Sequence [ Draw (Controller, Const 1); compensation ]
    ; Sequence [ May exile; compensation ]
    ; Sequence
        [ exile
        ; Schedule_delayed_trigger
            { event = Step Upkeep
            ; whose = Any
            ; controller = Controller
            ; source_zone = None
            ; label = "Independent"
            ; body = compensation
            }
        ]
    ]
    ~f:(fun body ->
      match validate body with
      | Error messages ->
        assert (
          List.exists
            messages
            ~f:(String.is_substring ~substring:"compatible previous result"))
      | Ok _ -> raise_s [%message "Unbound result was accepted" (body : D.Core_effect.t)])
;;

let%test_unit "CR 107.1b, 601.2f. Negative total power cannot turn a discount into a tax" =
  let t = game [] in
  ignore
    (I.put_on_battlefield t ~owner:Seat_0 (make ~power:(-3) ~toughness:4 "Negative power")
     : Cr_object.t);
  let ghalta = I.put_in_hand t ~owner:Seat_0 (from_catalog "Ghalta, Primal Hunger") in
  I.add_mana t Seat_0 Colorless 9;
  I.add_mana t Seat_0 (Color G) 2;
  assert (Option.is_none (cast_index (priority t Seat_0) ghalta));
  I.add_mana t Seat_0 Colorless 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  resolve t ghalta;
  [%test_eq: Zone.t] Battlefield ghalta.zone;
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0))
;;

let%test_unit "CR 603.3b. One player orders both delayed draws from a self-counter" =
  List.iter [ false; true ] ~f:(fun optional_first ->
    let name = "Cancel my own spell" in
    let t = game [ spell name (Gain_life (Controller, Const 8)) ] in
    let first = held t name
    and denial = held t "Arcane Denial" in
    cast t Seat_0 first;
    let original = List.hd_exn (I.stack_entries t) in
    resolve t denial ~target:(Stack_item original.stack_id);
    [%test_eq: Zone.t] Graveyard first.zone;
    [%test_eq: int] 40 (I.life t Seat_0);
    [%test_eq: int] 2 (I.delayed_trigger_count t);
    let hand_size () = List.length (I.hand t Seat_0) in
    let before = hand_size () in
    I.set_phase t ~active:Seat_0 Cleanup;
    let _, options = Trigger_order_test.order_prompt Seat_0 (decision t) in
    let optional = Trigger_order_test.index options "Draw two" in
    [%test_eq: int] 1 optional;
    act t Seat_0 (Choose_option_indices (if optional_first then [ 0; 1 ] else [ 1; 0 ]));
    [%test_eq: int] 0 (I.delayed_trigger_count t);
    (match until t (fun () -> false) with
     | Seat_0, Choose_options { options; _ } ->
       [%test_eq: string list] [ "Draw two"; "Draw one"; "Decline" ] options
     | _, prompt ->
       raise_s [%message "Missing optional draw" (prompt : Action.Prompt_kind.t)]);
    [%test_eq: int] (if optional_first then before else before + 1) (hand_size ());
    act t Seat_0 (Choose_option_indices [ 2 ]);
    settle t;
    [%test_eq: int] (before + 1) (hand_size ());
    Cr_engine.invariant t)
;;

let%test_unit "CR 305.2, 601.2. A permission remembers X and distinguishes play from cast"
  =
  List.iter [ false; true ] ~f:(fun lands ->
    let name = "Revisit" in
    let def =
      spell
        name
        (Grant_play_permission
           { cards =
               From_graveyards (And [ Owned_by Owner; Permanent; Mana_value (Le, X) ])
           ; lands
           ; duration = Until_end_of_turn
           ; free_cast = true
           ; stack_exit = Normal
           })
    in
    let t =
      game [ { def with mana_cost_override = Some (Cr_mana_cost.make ~x_count:1 []) } ]
    in
    let put owner generic =
      I.put_in_graveyard t ~owner (make ~generic ~power:1 ~toughness:2 "Small creature")
    in
    let cheap = put Seat_0 1
    and dear = put Seat_0 2
    and other = put Seat_1 1 in
    let forest = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Forest") in
    let plains = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Plains") in
    let source = held t name in
    I.add_mana t Seat_0 Colorless 2;
    cast t Seat_0 source;
    Cr_rules_test.Activation_test.choose t [ "X = 1" ];
    settle t;
    [%test_eq: Zone.t] Graveyard source.zone;
    assert (I.has_play_permission t Seat_0 cheap);
    assert (not (I.has_play_permission t Seat_0 dear));
    assert (not (I.has_play_permission t Seat_0 other));
    let play (card : Cr_object.t) =
      Cr_rules_test.find_choice_idx (priority t Seat_0) ~f:(function
        | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card.id card_id
        | _ -> false)
    in
    [%test_eq: bool] lands (I.has_play_permission t Seat_0 forest);
    [%test_eq: bool] lands (Option.is_some (play forest));
    if lands
    then (
      let index = Option.value_exn (play forest) in
      act t Seat_0 (Choose_legal_index { index; mana_constraint = None });
      [%test_eq: Zone.t] Battlefield forest.zone;
      assert (Option.is_none (play plains)));
    resolve t cheap;
    [%test_eq: Zone.t] Battlefield cheap.zone;
    [%test_eq: int] 1 (Mana_pool.total (I.mana_pool t Seat_0));
    Cr_engine.invariant t)
;;

let%test_unit "CR 400.7, 603.7. An ability can move its source then schedule that visit" =
  let name = "Wandering source" in
  let t =
    game
      [ Ability_target_test.trigger
          name
          (Step_begins (Begin_combat, You))
          (Core
             (Sequence
                [ Move_object (Source (`Battlefield, `Sacrifice))
                ; Schedule_delayed_trigger
                    { event = Step End_step
                    ; whose = Any
                    ; controller = Controller
                    ; source_zone = Some Graveyard
                    ; label = "Return at end of turn"
                    ; body = Move_object (Source (`Graveyard, `Hand))
                    }
                ]))
      ]
  in
  let source = I.put_on_battlefield t ~owner:Seat_0 (make ~power:1 ~toughness:1 name) in
  let at phase =
    ignore
      (until t (fun () -> Phase.equal (I.phase t) phase) : Seat.t * Action.Prompt_kind.t);
    [%test_eq: Phase.t] phase (I.phase t);
    [%test_eq: int] 1 (List.length (I.stack_entries t));
    settle t;
    Cr_engine.invariant t
  in
  at Begin_combat;
  [%test_eq: Zone.t] Graveyard source.zone;
  [%test_eq: int] 1 (I.delayed_trigger_count t);
  I.set_phase t ~active:Seat_0 Postcombat_main;
  at End_step;
  [%test_eq: Zone.t] Hand source.zone;
  [%test_eq: int] 0 (I.delayed_trigger_count t)
;;

let%test_unit "CR 614. A stack-exit replacement expires when a permanent spell resolves" =
  List.iter
    [ Cr_object.Exile_on_exit, Zone.Exile
    ; Exile_instead_of_graveyard, Battlefield
    ; Normal, Battlefield
    ]
    ~f:(fun (stack_exit, destination) ->
      let permission = "Second chance" in
      let remove = "Remove creature" in
      let t =
        game
          [ spell
              permission
              (Grant_play_permission
                 { cards = From_graveyards (Has_type Creature)
                 ; lands = false
                 ; duration = Until_end_of_turn
                 ; free_cast = true
                 ; stack_exit
                 })
          ; spell
              remove
              (Move_object
                 (Permanent (`Creature Any, Destroy { cant_regenerate = false })))
          ]
      in
      let creature =
        I.put_in_graveyard
          t
          ~owner:Seat_0
          (make ~generic:4 ~power:2 ~toughness:2 "Visitor")
      in
      let removal = held t remove in
      resolve t (held t permission);
      resolve t creature;
      [%test_eq: Zone.t] destination creature.zone;
      [%test_eq: Cr_object.stack_exit] Normal creature.stack_exit;
      if Zone.equal destination Battlefield
      then (
        resolve t removal ~target:(Permanent creature.id);
        [%test_eq: Zone.t] Graveyard creature.zone);
      Cr_engine.invariant t)
;;

let%test_unit "A turn's total life loss includes a player who subsequently left the game" =
  let loss = "Finish"
  and gain = "Remember" in
  let defs =
    [ spell loss (Lose_life (Target (`Player Opponent), Const 4))
    ; spell gain (Gain_life (Controller, Life_lost_this_turn Any))
    ]
  in
  let extra_defs =
    String.Map.of_alist_exn (List.map defs ~f:(fun def -> def.name, def))
  in
  let t = engine ~extra_defs () in
  Cr_engine.set_check_invariants t true;
  I.set_life t Seat_2 4;
  let recover = held t gain in
  resolve t (held t loss) ~target:(Player Seat_2);
  assert (not (I.is_alive t Seat_2));
  resolve t recover;
  [%test_eq: int] 44 (I.life t Seat_0)
;;

let%test_unit "Thirst for Knowledge checks the drawn cards before offering discard modes" =
  List.iter [ `Artifact; `Two; `No_artifact ] ~f:(fun mode ->
    let t = game [] in
    let thirst = I.put_in_hand t ~owner:Seat_0 (from_catalog "Thirst for Knowledge") in
    let next =
      I.put_on_top_of_library
        t
        ~owner:Seat_0
        (make
           ~types:[ (if Poly.equal mode `No_artifact then Instant else Artifact) ]
           "Drawn card")
    in
    I.add_mana t Seat_0 (Color U) 3;
    cast t Seat_0 thirst;
    let before = List.length (I.hand t Seat_0) in
    let options () =
      match until t (fun () -> false) with
      | Seat_0, Choose_options { options; min_choices; max_choices; _ } ->
        [%test_eq: int] min_choices max_choices;
        min_choices, options
      | _, prompt ->
        raise_s [%message "Expected discard decision" (prompt : Action.Prompt_kind.t)]
    in
    if not (Poly.equal mode `No_artifact)
    then (
      [%test_eq: int * string list]
        (1, [ "Discard an artifact"; "Discard two cards" ])
        (options ());
      [%test_eq: Zone.t] Hand next.zone;
      act
        t
        Seat_0
        (Choose_option_indices [ (if Poly.equal mode `Artifact then 0 else 1) ]));
    let discarded =
      if Poly.equal mode `Artifact
      then 1
      else (
        let min, choices = options () in
        [%test_eq: int] 2 min;
        [%test_eq: int] (before + 3) (List.length choices);
        act t Seat_0 (Choose_option_indices [ 0; 1 ]);
        2)
    in
    settle t;
    [%test_eq: Zone.t] Graveyard thirst.zone;
    if Poly.equal mode `Artifact then [%test_eq: Zone.t] Graveyard next.zone;
    [%test_eq: int] (before + 3 - discarded) (List.length (I.hand t Seat_0));
    Cr_engine.invariant t)
;;

let%test_unit "CR 701.19. Declining Path to Exile differs from searching and failing to \
               find"
  =
  List.iter [ "Decline"; "Fail to find"; "Forest" ] ~f:(fun answer ->
    let t = game [] in
    let source = I.put_in_hand t ~owner:Seat_0 (from_catalog "Path to Exile") in
    let creature =
      I.put_on_battlefield
        t
        ~owner:Seat_1
        ~controller:Seat_0
        (make ~power:2 ~toughness:2 "Borrowed creature")
    in
    let forest = Ramp_test.land_on_top t "Forest" in
    let before = Ramp_test.library_ids t in
    I.add_mana t Seat_0 (Color W) 1;
    cast t Seat_0 source ~target:(Permanent creature.id);
    (match until t (fun () -> false) with
     | Seat_0, Choose_options { options; min_choices = 1; max_choices = 1; _ } ->
       [%test_eq: Zone.t] Exile creature.zone;
       [%test_eq: Zone.t] Stack source.zone;
       [%test_eq: string list] [ "Search"; "Decline" ] options;
       [%test_eq: int list] before (Ramp_test.library_ids t);
       let decline = String.equal answer "Decline" in
       act t Seat_0 (Choose_option_indices [ Bool.to_int decline ]);
       if not decline then (
         match decision t with
         | Seat_0, Choose_options { options; _ } ->
           [%test_eq: string list] [ "Forest"; "Fail to find" ] options;
           act t Seat_0 (Choose_option_indices [ Trigger_order_test.index options answer ])
         | _ -> failwith "Missing land choice")
     | _, prompt ->
       raise_s [%message "Missing search decision" (prompt : Action.Prompt_kind.t)]);
    settle t;
    [%test_eq: Zone.t] Graveyard source.zone;
    (match answer with
     | "Decline" -> [%test_eq: int list] before (Ramp_test.library_ids t)
     | "Fail to find" -> Ramp_test.assert_shuffled t before
     | _ ->
       [%test_eq: Zone.t] Battlefield forest.zone;
       assert forest.tapped;
       Ramp_test.assert_shuffled t (List.tl_exn before));
    Cr_engine.invariant t)
;;

let%test_unit "CR 113.6. Cant_be_countered can narrow a self filter on the stack" =
  List.iter [ true; false ] ~f:(fun matches ->
    let name = "Conditional protection"
    and negate = "Stop" in
    let def = spell name (Gain_life (Controller, Const 2)) in
    let kind = if matches then Card.Card_type.Instant else Sorcery in
    let t =
      game
        [ { def with statics = [ Cant_be_countered (And [ Self; Has_type kind ]) ] }
        ; spell negate (Counter_spell { target = `Spell Any; unless_pay = None })
        ]
    in
    let attempt = I.put_in_hand t ~owner:Seat_1 (instant negate) in
    let protected = held t name in
    cast t Seat_0 protected;
    let stack_id = (List.hd_exn (I.stack_entries t)).stack_id in
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    pass t Seat_0;
    cast t Seat_1 attempt ~target:(Stack_item stack_id);
    settle t;
    [%test_eq: Zone.t] Graveyard protected.zone;
    [%test_eq: Zone.t] Graveyard attempt.zone;
    [%test_eq: int] (if matches then 42 else 40) (I.life t Seat_0);
    Cr_engine.invariant t)
;;

let%test_unit "CR 101.4b. Sacrifice choices are public and all sacrifices wait for the \
               last choice"
  =
  let name = "Simultaneous sacrifices" in
  let t =
    game
      [ spell
          name
          (Sequence
             [ Sacrifice_choice
                 { who = Each Any; filter = Has_type Creature; count = Const 1 }
             ; Gain_life (Controller, Previous_count)
             ])
      ]
  in
  let put owner name = I.put_on_battlefield t ~owner (make ~power:1 ~toughness:1 name) in
  let a = put Seat_0 "First offering" in
  let b = put Seat_0 "Second offering" in
  let c = put Seat_1 "Third offering" in
  let d = put Seat_1 "Fourth offering" in
  cast t Seat_0 (held t name);
  let choose seat victim ~prior =
    match until t (fun () -> false) with
    | actual, Choose_options { header; min_choices = 1; max_choices = 1; options } ->
      [%test_eq: Seat.t] seat actual;
      [%test_eq: int] 2 (List.length options);
      List.iter [ a; b; c; d ] ~f:(fun obj -> [%test_eq: Zone.t] Battlefield obj.zone);
      [%test_eq: int] 40 (I.life t Seat_0);
      [%test_eq: bool]
        prior
        (String.is_substring header ~substring:(Graveyard_order_test.label b));
      assert (not (String.is_substring header ~substring:(Cr_object.name a)));
      act
        t
        seat
        (Choose_option_indices
           [ Trigger_order_test.index options (Graveyard_order_test.label victim) ])
    | _, prompt ->
      raise_s
        [%message "Expected a public sacrifice choice" (prompt : Action.Prompt_kind.t)]
  in
  choose Seat_0 b ~prior:false;
  choose Seat_1 c ~prior:true;
  settle t;
  [%test_eq: Zone.t list]
    [ Battlefield; Graveyard; Graveyard; Battlefield ]
    [ a.zone; b.zone; c.zone; d.zone ];
  [%test_eq: int] 42 (I.life t Seat_0);
  Cr_engine.invariant t
;;

let%test_unit "CR 404.3. A revealed search lets the owner order graveyard arrivals \
               before continuing"
  =
  let name = "Search and bury" in
  let t =
    game
      [ spell
          name
          (Sequence
             [ Search_library
                 { who = Controller
                 ; filter = Has_type Land
                 ; to_zone = Graveyard
                 ; to_top = false
                 ; tapped = false
                 ; count = 2
                 ; reveal = true
                 ; optional = false; shuffle = true; by_controller = false
                 }
             ; Gain_life (Controller, Previous_count)
             ])
      ]
  in
  let first = Ramp_test.land_on_top t "Forest" in
  let second = Ramp_test.land_on_top t "Island" in
  let spell = held t name in
  cast t Seat_0 spell;
  (match until t (fun () -> false) with
   | Seat_0, Choose_options { min_choices = 0; max_choices = 2; options; _ } ->
     [%test_eq: int] 2 (List.length options);
     let index card = Trigger_order_test.index options (Cr_object.name card) in
     act t Seat_0 (Choose_option_indices [ index first; index second ])
   | _, prompt ->
     raise_s [%message "Missing search decision" (prompt : Action.Prompt_kind.t)]);
  [%test_eq: Zone.t * Zone.t] (Library, Library) (first.zone, second.zone);
  [%test_eq: int] 40 (I.life t Seat_0);
  Graveyard_order_test.order t Seat_0 [ first; second ];
  settle t;
  [%test_eq: Ids.Card_instance_id.t list]
    [ spell.id; first.id; second.id ]
    (Graveyard_order_test.grave t Seat_0);
  [%test_eq: int] 42 (I.life t Seat_0);
  Cr_engine.invariant t
;;
