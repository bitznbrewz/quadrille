open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod

let make_creature ?(generic = 2) ?(colored = []) ?(keywords = []) ?(text = "") ~p ~t name
  : Card.Oracle_card.t
  =
  { name
  ; mana_cost = Card.Mana_cost.make ~generic colored
  ; types = [ Creature ]
  ; is_legendary = false
  ; color_identity = colored
  ; oracle_text = text
  ; power = Some p
  ; toughness = Some t
  ; keywords
  ; effect_spec = Vanilla_creature
  }
;;

let make_perm
  ~id
  ~controller
  ?(owner = controller)
  ?(is_commander = false)
  ?(tapped = false)
  ?(damage_marked = 0)
  (oracle : Card.Oracle_card.t)
  : Card.Permanent_view.t
  =
  { instance_id = Ids.Card_instance_id.of_int id
  ; oracle
  ; owner
  ; controller
  ; is_commander
  ; is_token = false
  ; tapped
  ; prepared_spell = None
  ; rules_status = None
  ; evaluated_mana = None
  ; summoning_sick = false
  ; plus_one_counters = 0
  ; damage_marked
  }
;;

let make_player
  ~seat
  ?(alive = true)
  ?(life = 40)
  ?(hand_count = 4)
  ?(open_mana_sources = 4)
  ?(commander_damage_taken = [])
  ()
  : View.Public_player_summary.t
  =
  { seat
  ; deck_name = "Test"
  ; alive
  ; life
  ; hand_count
  ; library_count = 80
  ; graveyard_top = []
  ; graveyard_top_cards = []
  ; command_zone = []
  ; commander_color_identity = []
  ; has_commander_identity = false
  ; commander_casts = []
  ; emblems = []
  ; rules_status = None
  ; commander_damage_taken
  ; open_mana_sources
  ; floating_mana = []
  }
;;

let make_view
  ?(for_seat = Seat.Seat_0)
  ?(active_seat = Seat.Seat_0)
  ?(phase = Phase.Precombat_main)
  ?(turn = 4)
  ?(battlefield = [])
  ?(my_hand = [])
  ?(stack = [])
  ~players
  ()
  : View.Seat_view.t
  =
  { game_id = Ids.Game_id.of_int 1
  ; for_seat
  ; turn
  ; active_seat
  ; priority_seat = for_seat
  ; phase
  ; players
  ; battlefield
  ; stack
  ; my_hand
  ; privately_revealed_to_me = []
  ; revealed_card_zones = []
  ; recent_talk = []
  ; recent_public_log = []
  }
;;

let%expect_test "Bot_combat: trample survival gang-block, first-strike vs lifelink, \
                 negative power, marked indestructible"
  =
  let players_at l0 =
    [ make_player ~seat:Seat_0 ~life:l0 ()
    ; make_player ~seat:Seat_1 ~life:30 ()
    ; make_player ~seat:Seat_2 ~life:30 ()
    ; make_player ~seat:Seat_3 ~life:30 ()
    ]
  in
  (* 1. Counterexample #1: at 3 life vs 6/6 indestructible trampler + two 2/2 blockers ->
        must block with BOTH to survive at 1 life! *)
  let trample_ind =
    make_perm
      ~id:1
      ~controller:Seat_1
      (make_creature ~keywords:[ Trample; Indestructible ] ~p:6 ~t:6 "Iron Trampler")
  in
  let b1 = make_perm ~id:2 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "Bear 1") in
  let b2 = make_perm ~id:3 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "Bear 2") in
  let view_t =
    make_view
      ~phase:Declare_blockers
      ~active_seat:Seat_1
      ~players:(players_at 3)
      ~battlefield:[ trample_ind; b1; b2 ]
      ()
  in
  let sol_t =
    Bot_combat.solve_blockers_detailed
      view_t
      ~defender:Seat_0
      ~incoming_attackers:[ trample_ind.instance_id ]
      ~eligible_blockers:[ b1.instance_id; b2.instance_id ]
  in
  printf
    "trample_ind_gang: blks=%d life_after=%d elim=%b exact=%b\n"
    (List.length sol_t.assignments)
    sol_t.outcome.defender_life_after
    sol_t.outcome.defender_eliminated
    sol_t.exact;
  (* 2. Counterexample #2: at 3 life, unblocked 3/3 flying first-striker kills defender in
     Step 1 BEFORE ground 5/5 normal lifelinker can gain life in Step 2! *)
  let fs_flyer =
    make_perm
      ~id:10
      ~controller:Seat_1
      (make_creature ~keywords:[ Flying; First_strike ] ~p:3 ~t:3 "Swift Falcon")
  in
  let ground_atk =
    make_perm ~id:11 ~controller:Seat_1 (make_creature ~p:2 ~t:2 "Footman")
  in
  let ground_ll =
    make_perm
      ~id:12
      ~controller:Seat_0
      (make_creature ~keywords:[ Lifelink ] ~p:5 ~t:5 "Ground Cleric")
  in
  let view_fs =
    make_view
      ~phase:Declare_blockers
      ~active_seat:Seat_1
      ~players:(players_at 3)
      ~battlefield:[ fs_flyer; ground_atk; ground_ll ]
      ()
  in
  let sol_fs =
    Bot_combat.solve_blockers_detailed
      view_fs
      ~defender:Seat_0
      ~incoming_attackers:[ fs_flyer.instance_id; ground_atk.instance_id ]
      ~eligible_blockers:[ ground_ll.instance_id ]
  in
  printf
    "fs_before_lifelink: elim=%b elim_fs=%b\n"
    sol_fs.outcome.defender_eliminated
    sol_fs.outcome.eliminated_in_first_strike;
  (* 3. Lethally marked indestructible blocker absorbs 0 trample damage (CR 702.19b) and
     negative-power blocker deals 0 damage/lifelink *)
  let trampler =
    make_perm
      ~id:20
      ~controller:Seat_1
      (make_creature ~keywords:[ Trample ] ~p:5 ~t:5 "Wurm")
  in
  let marked_ind =
    make_perm
      ~id:21
      ~controller:Seat_0
      ~damage_marked:3
      (make_creature ~keywords:[ Indestructible; Lifelink ] ~p:(-2) ~t:3 "Marked Statue")
  in
  let view_m =
    make_view
      ~phase:Declare_blockers
      ~active_seat:Seat_1
      ~players:(players_at 20)
      ~battlefield:[ trampler; marked_ind ]
      ()
  in
  let sol_m =
    Bot_combat.solve_blockers_detailed
      view_m
      ~defender:Seat_0
      ~incoming_attackers:[ trampler.instance_id ]
      ~eligible_blockers:[ marked_ind.instance_id ]
  in
  printf
    "marked_ind_trample: dmg=%d ll_def=%d\n"
    sol_m.outcome.damage_to_defender
    sol_m.outcome.lifelink_to_defender;
  (* 4. Double strike deals damage in both steps (6 total for a 3/3 double striker) *)
  let ds_atk =
    make_perm
      ~id:30
      ~controller:Seat_1
      (make_creature
         ~keywords:[ Double_strike ]
         ~text:"Double strike"
         ~p:3
         ~t:3
         "Paladin")
  in
  let view_ds =
    make_view
      ~phase:Declare_blockers
      ~active_seat:Seat_1
      ~players:(players_at 20)
      ~battlefield:[ ds_atk ]
      ()
  in
  let sol_ds =
    Bot_combat.solve_blockers_detailed
      view_ds
      ~defender:Seat_0
      ~incoming_attackers:[ ds_atk.instance_id ]
      ~eligible_blockers:[]
  in
  printf "double_strike_dmg=%d\n" sol_ds.outcome.damage_to_defender;
  [%expect
    {|
    trample_ind_gang: blks=2 life_after=1 elim=false exact=true
    fs_before_lifelink: elim=true elim_fs=true
    marked_ind_trample: dmg=5 ll_def=0
    double_strike_dmg=6
    |}]
;;

let%expect_test "Bot_combat: Layer-6 evaluated Menace (Elenda at 45 vs 40 life, \
                 Cr_engine invariant verified)"
  =
  let run_elenda_at ~life =
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int (500 + life))
        ~seed:(100 + life)
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    Cr_engine.Inspect.set_life eng Seat_1 life;
    let elenda =
      Cr_engine.Inspect.put_on_battlefield
        eng
        ~owner:Seat_1
        (make_creature
           ~generic:2
           ~colored:[ W; B ]
           ~keywords:[ Lifelink ]
           ~text:
             "Lifelink, hexproof from instants. As long as your life total is greater \
              than your starting life total, Elenda gets +1/+1 and has menace."
           ~p:4
           ~t:4
           "Elenda, Saint of Dusk")
    in
    let sole_blk =
      Cr_engine.Inspect.put_on_battlefield
        eng
        ~owner:Seat_0
        (make_creature ~p:6 ~t:6 "Sole Guard")
    in
    Cr_engine.Inspect.set_phase eng ~active:Seat_1 Declare_attackers;
    let rec step_until_blockers () =
      match Cr_engine.advance eng with
      | Needs_decision { seat; prompt = Declare_attackers _; _ } ->
        Cr_engine.apply_action
          eng
          seat
          (Declare_attackers [ { attacker = elenda.id; defender = Seat_0 } ])
        |> Result.ok_or_failwith;
        step_until_blockers ()
      | Needs_decision
          { seat; prompt = Declare_blockers { incoming_attackers; eligible_blockers }; _ }
        when Seat.equal seat Seat_0 ->
        let view = Cr_engine.project_for_seat eng Seat_0 in
        let ev_has_menace =
          List.find_exn view.battlefield ~f:(fun p ->
            Ids.Card_instance_id.equal p.instance_id elenda.id)
          |> fun p -> (Bot_state_eval.Combat_abilities.of_permanent p).menace
        in
        let blocks =
          Bot_combat.solve_blockers view ~incoming_attackers ~eligible_blockers
        in
        Cr_engine.apply_action eng Seat_0 (Declare_blockers blocks)
        |> Result.ok_or_failwith;
        Cr_engine.invariant eng;
        printf
          "elenda_life=%d eval_menace=%b blocks=%d sole_blk=%b\n"
          life
          ev_has_menace
          (List.length blocks)
          (List.mem eligible_blockers sole_blk.id ~equal:Ids.Card_instance_id.equal)
      | Needs_decision { seat; prompt = Priority _; _ } ->
        Cr_engine.apply_action eng seat (Pass { standing_yield = None })
        |> Result.ok_or_failwith;
        step_until_blockers ()
      | Needs_talk { trigger; seats_to_ask } ->
        List.iter seats_to_ask ~f:(fun s -> Cr_engine.record_speech eng s trigger Silent);
        step_until_blockers ()
      | _ -> failwith "Unexpected step before Declare_blockers"
    in
    step_until_blockers ()
  in
  run_elenda_at ~life:45;
  run_elenda_at ~life:40;
  [%expect
    {|
    elenda_life=45 eval_menace=true blocks=0 sole_blk=true
    elenda_life=40 eval_menace=false blocks=1 sole_blk=true
    |}]
;;

let%expect_test "Bot_combat: inclusion-minimal split lethal (2-seat & 3-seat), \
                 attack-tax with mana dork, and 8x8 perf"
  =
  let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
  (* 1. Counterexample #4: two 5-life opponents, attackers [3, 3, 2, 2] -> must find 3+2
        against Seat_1 and 3+2 against Seat_2 to win the game immediately! *)
  let a1 = make_perm ~id:1 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "Wolf A") in
  let a2 = make_perm ~id:2 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "Wolf B") in
  let a3 = make_perm ~id:3 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "Bear A") in
  let a4 = make_perm ~id:4 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "Bear B") in
  let view_2seat =
    make_view
      ~phase:Declare_attackers
      ~players:
        [ make_player ~seat:Seat_0 ~life:20 ()
        ; make_player ~seat:Seat_1 ~life:5 ()
        ; make_player ~seat:Seat_2 ~life:5 ()
        ; make_player ~seat:Seat_3 ~alive:false ~life:0 ()
        ]
      ~battlefield:[ a1; a2; a3; a4 ]
      ()
  in
  let plans_2 =
    Bot_combat.candidate_attack_plans
      view_2seat
      ~ledger
      ~eligible_attackers:
        [ a1.instance_id; a2.instance_id; a3.instance_id; a4.instance_id ]
      ~legal_defenders:[ Seat_1; Seat_2 ]
  in
  let top_2 = List.hd_exn plans_2 in
  let dmg_to s =
    List.sum (module Int) top_2.assignments ~f:(fun a ->
      if Seat.equal a.defender s
      then
        List.find_exn [ a1; a2; a3; a4 ] ~f:(fun p ->
          Ids.Card_instance_id.equal p.instance_id a.attacker)
        |> Card.Permanent_view.effective_power
      else 0)
  in
  printf
    "two_seat_win=%b s1_dmg=%d s2_dmg=%d\n"
    top_2.wins_game
    (dmg_to Seat_1)
    (dmg_to Seat_2);
  (* 2. 3-seat complete game-winning lethal split *)
  let c1 = make_perm ~id:11 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "Imp 1") in
  let c2 = make_perm ~id:12 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "Imp 2") in
  let c3 = make_perm ~id:13 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "Imp 3") in
  let view_3seat =
    make_view
      ~phase:Declare_attackers
      ~players:
        [ make_player ~seat:Seat_0 ~life:20 ()
        ; make_player ~seat:Seat_1 ~life:2 ()
        ; make_player ~seat:Seat_2 ~life:2 ()
        ; make_player ~seat:Seat_3 ~life:2 ()
        ]
      ~battlefield:[ c1; c2; c3 ]
      ()
  in
  let top_3 =
    Bot_combat.candidate_attack_plans
      view_3seat
      ~ledger
      ~eligible_attackers:[ c1.instance_id; c2.instance_id; c3.instance_id ]
      ~legal_defenders:[ Seat_1; Seat_2; Seat_3 ]
    |> List.hd_exn
  in
  printf
    "three_seat_win=%b assignments=%d\n"
    top_3.wins_game
    (List.length top_3.assignments);
  (* 3. Counterexample #5: Propaganda tax
     {2}
     , open_mana=2 (1 Island + 1 Llanowar Elves). Attacking with Llanowar Elves leaves
     only 1 mana -> cannot pay
     {2}
     -> must NOT attack! *)
  let elf =
    make_perm
      ~id:20
      ~controller:Seat_0
      (make_creature ~colored:[ G ] ~p:1 ~t:1 ~text:"{T}: Add {G}." "Llanowar Elves")
  in
  let prop : Card.Oracle_card.t =
    { name = "Propaganda"
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ U ]
    ; types = [ Enchantment ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text =
        "Creatures can't attack you unless their controller pays {2} for each creature."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = External
    }
  in
  let view_tax =
    make_view
      ~phase:Declare_attackers
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:2 ()
        ; make_player ~seat:Seat_1 ()
        ; make_player ~seat:Seat_2 ~alive:false ~life:0 ()
        ; make_player ~seat:Seat_3 ~alive:false ~life:0 ()
        ]
      ~battlefield:[ elf; make_perm ~id:21 ~controller:Seat_1 prop ]
      ()
  in
  let tax_atks =
    Bot_combat.solve_attackers
      view_tax
      ~ledger
      ~eligible_attackers:[ elf.instance_id ]
      ~legal_defenders:[ Seat_1 ]
  in
  printf "mana_dork_blocked_by_tax=%b\n" (List.is_empty tax_atks);
  (* 4. Real bundled Sphere of Safety wording (with planeswalkers) matched against
     Cr_engine *)
  let sphere : Card.Oracle_card.t =
    { name = "Sphere of Safety"
    ; mana_cost = Card.Mana_cost.make ~generic:4 [ W ]
    ; types = [ Enchantment ]
    ; is_legendary = false
    ; color_identity = [ W ]
    ; oracle_text =
        "Creatures can't attack you or planeswalkers you control unless their controller \
         pays {X} for each of those creatures, where X is the number of enchantments you \
         control."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = External
    }
  in
  let dummy_ench : Card.Oracle_card.t =
    { sphere with name = "Enchantment B"; oracle_text = "" }
  in
  let eng_sphere =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 504)
      ~seed:204
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_sphere true;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_sphere ~owner:Seat_1 sphere);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_sphere ~owner:Seat_1 dummy_ench);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_sphere ~owner:Seat_1 dummy_ench);
  let eng_tax =
    Cr_engine.Inspect.attack_tax_against eng_sphere ~defender:Seat_1 ~num_attackers:1
  in
  let view_sphere = Cr_engine.project_for_seat eng_sphere Seat_0 in
  let eval_tax = Bot_state_eval.attack_tax_per_attacker view_sphere ~defender:Seat_1 in
  assert (eng_tax = eval_tax);
  printf "sphere_tax=%d\n" eval_tax;
  (* 5. Counterexample #3: 8 indestructible 8/10 attackers vs 8 distinct blockers x 3
     defenders *)
  let big_atks =
    List.init 8 ~f:(fun i ->
      make_perm
        ~id:(100 + i)
        ~controller:Seat_0
        (make_creature ~keywords:[ Indestructible ] ~p:8 ~t:10 (sprintf "Titan %d" i)))
  in
  let opp_blks =
    List.concat_map [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
      let base = 200 + (Seat.to_int s * 20) in
      List.init 8 ~f:(fun i ->
        make_perm
          ~id:(base + i)
          ~controller:s
          (make_creature ~p:i ~t:1 (sprintf "Blk %d" i))))
  in
  let view_heavy =
    make_view
      ~phase:Declare_attackers
      ~players:
        [ make_player ~seat:Seat_0 ~life:40 ()
        ; make_player ~seat:Seat_1 ~life:40 ()
        ; make_player ~seat:Seat_2 ~life:40 ()
        ; make_player ~seat:Seat_3 ~life:40 ()
        ]
      ~battlefield:(big_atks @ opp_blks)
      ()
  in
  let t0 = Time_ns.now () in
  let heavy_plans =
    Bot_combat.candidate_attack_plans
      view_heavy
      ~ledger
      ~eligible_attackers:(List.map big_atks ~f:(fun p -> p.instance_id))
      ~legal_defenders:[ Seat_1; Seat_2; Seat_3 ]
  in
  let elapsed_ms = Time_ns.Span.to_ms (Time_ns.diff (Time_ns.now ()) t0) in
  printf
    "heavy_8x8_plans_nonempty=%b fast_under_500ms=%b\n"
    (not (List.is_empty heavy_plans))
    Float.(elapsed_ms < 500.0);
  [%expect
    {|
    two_seat_win=true s1_dmg=5 s2_dmg=5
    three_seat_win=true assignments=3
    mana_dork_blocked_by_tax=true
    sphere_tax=3
    heavy_8x8_plans_nonempty=true fast_under_500ms=true
    |}]
;;

let%expect_test "Bot_planner: knapsack casts 2-drop pair over 4-drop, ignores tapped \
                 rock, rejects unpowered signet reservation"
  =
  let island_oracle : Card.Oracle_card.t =
    { name = "Island"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Land ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "{T}: Add {U}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Basic_or_dual_land [ U ]
    }
  in
  let forest_oracle : Card.Oracle_card.t =
    { island_oracle with
      name = "Forest"
    ; color_identity = [ G ]
    ; oracle_text = "{T}: Add {G}."
    ; effect_spec = Basic_or_dual_land [ G ]
    }
  in
  let signet_oracle : Card.Oracle_card.t =
    { name = "Dimir Signet"
    ; mana_cost = Card.Mana_cost.make ~generic:2 []
    ; types = [ Artifact ]
    ; is_legendary = false
    ; color_identity = [ U; B ]
    ; oracle_text = "{1}, {T}: Add {U}{B}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Mana_rock { produces = [ U; B ]; amount = 2 }
    }
  in
  let bear1 = make_creature ~generic:2 ~p:2 ~t:2 "Bear One" in
  let bear2 = make_creature ~generic:2 ~p:2 ~t:2 "Bear Two" in
  let rhino = make_creature ~generic:4 ~p:5 ~t:5 "Four Drop" in
  let cs : Card.Oracle_card.t =
    { name = "Counterspell"
    ; mana_cost = Card.Mana_cost.make [ U; U ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "Counter target spell."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Counter_target_spell { noncreature_only = false }
    }
  in
  (* 1. With 4 generic mana (4 Forests), two 2-drops beat one 4-drop -> casts a 2-drop
        first! *)
  let view_ks =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_1 ()
        ; make_player ~seat:Seat_2 ()
        ; make_player ~seat:Seat_3 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_0 forest_oracle
        ; make_perm ~id:2 ~controller:Seat_0 forest_oracle
        ; make_perm ~id:3 ~controller:Seat_0 forest_oracle
        ; make_perm ~id:4 ~controller:Seat_0 forest_oracle
        ]
      ~my_hand:
        [ { instance_id = Ids.Card_instance_id.of_int 10; oracle = bear1 }
        ; { instance_id = Ids.Card_instance_id.of_int 11; oracle = bear2 }
        ; { instance_id = Ids.Card_instance_id.of_int 12; oracle = rhino }
        ]
      ()
  in
  let choices_ks =
    [ Action.Legal_choice.Pass
    ; Cast_spell
        { card_id = Ids.Card_instance_id.of_int 10
        ; card_name = "Bear One"
        ; from_command_zone = false
        ; effective_mana_value = 2
        ; target = None
        }
    ; Cast_spell
        { card_id = Ids.Card_instance_id.of_int 11
        ; card_name = "Bear Two"
        ; from_command_zone = false
        ; effective_mana_value = 2
        ; target = None
        }
    ; Cast_spell
        { card_id = Ids.Card_instance_id.of_int 12
        ; card_name = "Four Drop"
        ; from_command_zone = false
        ; effective_mana_value = 4
        ; target = None
        }
    ]
  in
  let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
  let act_ks = Bot_planner.choose_priority_action view_ks ~ledger ~choices:choices_ks in
  let picked_two_drop =
    match act_ks with
    | Action.Choose_legal_index { index; _ } -> index = 1 || index = 2
    | _ -> false
  in
  (* 2. Unpowered Signet + 1 Island cannot standalone-reserve {U}{U} for Counterspell *)
  let view_sig =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_1 ()
        ; make_player ~seat:Seat_2 ()
        ; make_player ~seat:Seat_3 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_0 island_oracle
        ; make_perm ~id:2 ~controller:Seat_0 signet_oracle
        ; make_perm ~id:3 ~controller:Seat_0 forest_oracle
        ; make_perm ~id:4 ~controller:Seat_0 forest_oracle
        ]
      ~my_hand:
        [ { instance_id = Ids.Card_instance_id.of_int 10; oracle = bear1 }
        ; { instance_id = Ids.Card_instance_id.of_int 13; oracle = cs }
        ]
      ()
  in
  let act_sig =
    Bot_planner.choose_priority_action
      view_sig
      ~ledger
      ~choices:
        [ Pass
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 10
            ; card_name = "Bear One"
            ; from_command_zone = false
            ; effective_mana_value = 2
            ; target = None
            }
        ]
  in
  let no_illegal_signet_constraint =
    match act_sig with
    | Action.Choose_legal_index { mana_constraint = None; _ } -> true
    | _ -> false
  in
  printf
    "knapsack_picked_two_drop=%b signet_not_reserved=%b\n"
    picked_two_drop
    no_illegal_signet_constraint;
  [%expect {| knapsack_picked_two_drop=true signet_not_reserved=true |}]
;;

let%expect_test "Bot_planner: real Cr_engine Scry prompt and real Ward_life 5 trigger at \
                 5 life"
  =
  (* 1. Real Cr_engine Preordain (Scry 2) when flooded (6 lands in play, 2 lands in hand):
        should bottom the Island and keep the non-land Sky Dragon on top! *)
  let preordain_card : Card.Oracle_card.t =
    { name = "Preordain"
    ; mana_cost = Card.Mana_cost.make [ U ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "Scry 2, then draw a card."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = External
    }
  in
  let island : Card.Oracle_card.t =
    { name = "Island"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Land ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "{T}: Add {U}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Basic_or_dual_land [ U ]
    }
  in
  let plains : Card.Oracle_card.t =
    { island with
      name = "Plains"
    ; color_identity = [ W ]
    ; oracle_text = "{T}: Add {W}."
    ; effect_spec = Basic_or_dual_land [ W ]
    }
  in
  let dragon =
    make_creature ~generic:4 ~colored:[ U ] ~p:5 ~t:5 ~keywords:[ Flying ] "Sky Dragon"
  in
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 502)
      ~seed:202
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng true;
  for _ = 1 to 6 do
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 island)
  done;
  ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 island);
  ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 island);
  let spell = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 preordain_card in
  ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 dragon);
  ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 island);
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  let rec run_scry () =
    match Cr_engine.advance eng with
    | Needs_decision { seat; prompt = Priority choices; _ } when Seat.equal seat Seat_0 ->
      (match
         List.findi choices ~f:(fun _ -> function
           | Action.Legal_choice.Cast_spell { card_id; _ } ->
             Ids.Card_instance_id.equal card_id spell.id
           | _ -> false)
       with
       | Some (idx, _) ->
         Cr_engine.apply_action
           eng
           Seat_0
           (Choose_legal_index { index = idx; mana_constraint = None })
         |> Result.ok_or_failwith;
         run_scry ()
       | None ->
         Cr_engine.apply_action eng Seat_0 (Pass { standing_yield = None })
         |> Result.ok_or_failwith;
         run_scry ())
    | Needs_decision { seat; prompt = Priority _; _ } ->
      Cr_engine.apply_action eng seat (Pass { standing_yield = None })
      |> Result.ok_or_failwith;
      run_scry ()
    | Needs_decision
        { seat; prompt = Choose_options { header; min_choices; max_choices; options }; _ }
      when Seat.equal seat Seat_0 ->
      let view = Cr_engine.project_for_seat eng Seat_0 in
      let picked =
        Bot_planner.choose_options view ~header ~min_choices ~max_choices ~options
      in
      let picked_labels = List.filter_map picked ~f:(List.nth options) in
      Cr_engine.apply_action eng Seat_0 (Choose_option_indices picked)
      |> Result.ok_or_failwith;
      Cr_engine.invariant eng;
      printf
        "scry_picked_count=%d bottomed_island=%b kept_dragon=%b\n"
        (List.length picked)
        (List.exists picked_labels ~f:(String.is_prefix ~prefix:"Island"))
        (not (List.exists picked_labels ~f:(String.is_prefix ~prefix:"Sky Dragon")))
    | Needs_talk { trigger; seats_to_ask } ->
      List.iter seats_to_ask ~f:(fun s -> Cr_engine.record_speech eng s trigger Silent);
      run_scry ()
    | _ -> failwith "Unexpected step before Scry prompt"
  in
  run_scry ();
  (* 2. Counterexample #8: Real Cr_engine Ward_life 5 trigger ("Pay 5 life") at 5 life ->
     must choose Decline instead of killing itself! *)
  let eng_ward =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 503)
      ~seed:203
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_ward true;
  Cr_engine.Inspect.set_life eng_ward Seat_0 5;
  for _ = 1 to 6 do
    ignore (Cr_engine.Inspect.put_on_battlefield eng_ward ~owner:Seat_0 plains)
  done;
  let ward_dragon =
    Cr_engine.Inspect.put_on_battlefield
      eng_ward
      ~owner:Seat_1
      (make_creature
         ~generic:4
         ~colored:[ U; R ]
         ~keywords:[ Flying ]
         ~text:"Flying, ward—Pay 5 life."
         ~p:5
         ~t:5
         "Prismari, the Inspiration")
  in
  let swords : Card.Oracle_card.t =
    { name = "Swords to Plowshares"
    ; mana_cost = Card.Mana_cost.make [ W ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ W ]
    ; oracle_text = "Exile target creature. Its controller gains life equal to its power."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = true; creatures_only = true }
    }
  in
  let swords_obj = Cr_engine.Inspect.put_in_hand eng_ward ~owner:Seat_0 swords in
  Cr_engine.Inspect.set_phase eng_ward ~active:Seat_0 Precombat_main;
  let cast_done = ref false in
  let rec run_ward () =
    match Cr_engine.advance eng_ward with
    | Needs_decision { seat; prompt = Priority choices; _ }
      when Seat.equal seat Seat_0 && not !cast_done ->
      let idx =
        List.findi choices ~f:(fun _ -> function
          | Action.Legal_choice.Cast_spell { card_id; target = Some (Permanent tid); _ }
            ->
            Ids.Card_instance_id.equal card_id swords_obj.id
            && Ids.Card_instance_id.equal tid ward_dragon.id
          | _ -> false)
        |> Option.value_exn
        |> fst
      in
      cast_done := true;
      Cr_engine.apply_action
        eng_ward
        Seat_0
        (Choose_legal_index { index = idx; mana_constraint = None })
      |> Result.ok_or_failwith;
      run_ward ()
    | Needs_decision { seat; prompt = Priority _; _ } ->
      Cr_engine.apply_action eng_ward seat (Pass { standing_yield = None })
      |> Result.ok_or_failwith;
      run_ward ()
    | Needs_decision
        { seat; prompt = Choose_options { header; min_choices; max_choices; options }; _ }
      when Seat.equal seat Seat_0 ->
      let view = Cr_engine.project_for_seat eng_ward Seat_0 in
      let picked =
        Bot_planner.choose_options view ~header ~min_choices ~max_choices ~options
      in
      let picked_label = List.hd_exn picked |> List.nth_exn options in
      Cr_engine.apply_action eng_ward Seat_0 (Choose_option_indices picked)
      |> Result.ok_or_failwith;
      Cr_engine.invariant eng_ward;
      printf
        "ward_real_engine_choice=%s alive_after=%b life_after=%d\n"
        picked_label
        (Cr_engine.Inspect.is_alive eng_ward Seat_0)
        (Cr_engine.Inspect.life eng_ward Seat_0)
    | Needs_talk { trigger; seats_to_ask } ->
      List.iter seats_to_ask ~f:(fun s ->
        Cr_engine.record_speech eng_ward s trigger Silent);
      run_ward ()
    | _ -> failwith "Unexpected step before Ward prompt"
  in
  run_ward ();
  [%expect
    {|
    scry_picked_count=1 bottomed_island=true kept_dragon=true
    ward_real_engine_choice=Decline alive_after=true life_after=5
    |}]
;;

let%expect_test "Bot_politics: board wipe pact penalty, Attack_seat after target dies, \
                 culprit-only grudge"
  =
  let make_deal ~proposer ~counterparty ~kind ~status ~seq : Table_talk.Deal_entry.t =
    { proposer
    ; counterparty
    ; kind
    ; summary = "Test deal"
    ; turn_made = 1
    ; expires_turn = 5
    ; status
    ; created_seq = seq
    }
  in
  (* 1. Attack_seat protects proposer Seat_1 even after target Seat_2 is dead *)
  let ledger_as =
    Table_talk.Social_ledger.empty ~self:Seat_0
    |> fun l ->
    Table_talk.Social_ledger.record_deal
      l
      (make_deal
         ~proposer:Seat_1
         ~counterparty:Seat_0
         ~kind:(Attack_seat { target = Seat_2 })
         ~status:Active
         ~seq:1)
  in
  let view_dead_s2 =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ()
        ; make_player ~seat:Seat_1 ()
        ; make_player ~seat:Seat_2 ~alive:false ~life:0 ()
        ; make_player ~seat:Seat_3 ()
        ]
      ~battlefield:[ make_perm ~id:1 ~controller:Seat_1 (make_creature ~p:4 ~t:4 "Ally") ]
      ()
  in
  let restricted_after_death =
    Bot_politics.is_attack_restricted
      ledger_as
      ~view:view_dead_s2
      ~self:Seat_0
      ~target:Seat_1
  in
  (* 2. Board wipe penalizes destroying pact-protected Seat_1's creatures *)
  let wipe_adj =
    Bot_politics.board_wipe_adjustment ledger_as ~view:view_dead_s2 ~self:Seat_0
  in
  (* 3. Broken past deal only flags recorded culprit, NOT innocent participant *)
  let ledger_grudge =
    let base = Table_talk.Social_ledger.empty ~self:Seat_0 in
    let broken =
      make_deal ~proposer:Seat_1 ~counterparty:Seat_2 ~kind:Truce ~status:Broken ~seq:2
    in
    let with_past = { base with past_deals = [ broken ] } in
    Table_talk.Social_ledger.add_grudge with_past Seat_2 ~reason:"Seat_2 broke truce"
  in
  printf
    "attack_seat_protects_after_death=%b wipe_penalized=%b grudge_s2=%b grudge_s1_false=%b\n"
    restricted_after_death
    Float.(wipe_adj < -100.0)
    (Bot_politics.has_grudge_against ledger_grudge Seat_2)
    (not (Bot_politics.has_grudge_against ledger_grudge Seat_1));
  [%expect
    {| attack_seat_protects_after_death=true wipe_penalized=true grudge_s2=true grudge_s1_false=true |}]
;;

let%expect_test "Bot_state_eval: 4-player Max^n win probabilities sum to 1 and identify \
                 leader"
  =
  let big =
    make_perm
      ~id:1
      ~controller:Seat_2
      (make_creature ~p:8 ~t:8 ~keywords:[ Flying ] "Dragon")
  in
  let small = make_perm ~id:2 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "Bear") in
  let view =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~life:25 ()
        ; make_player ~seat:Seat_1 ~alive:false ~life:0 ()
        ; make_player ~seat:Seat_2 ~life:38 ~hand_count:6 ()
        ; make_player ~seat:Seat_3 ~life:20 ()
        ]
      ~battlefield:[ big; small ]
      ()
  in
  let wp = Bot_state_eval.win_probabilities view in
  let sum = Map.fold wp ~init:0.0 ~f:(fun ~key:_ ~data acc -> acc +. data) in
  let dead_p = Map.find_exn wp Seat_1 in
  let leader = Bot_state_eval.leader_opponent view in
  printf
    "sum_close_1=%b dead_zero=%b leader=%s\n"
    Float.(abs (sum -. 1.0) < 1e-6)
    Float.(dead_p = 0.0)
    (Option.value_map leader ~default:"none" ~f:Seat.to_string);
  [%expect {| sum_close_1=true dead_zero=true leader=Seat_2 |}]
;;

let%expect_test "Cycle 2 counterexamples: triple+reach survival, honest exact flag, \
                 uncapped 3-seat lethal, stepwise knapsack, game-winning burn"
  =
  let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
  (* 1. Counterexample #2a & #2b: At 1 life, 3/4 indestructible trampler + 1/1 flyer vs
        three 1/1 ground blockers + one 1/2 reach blocker -> must put 3 ground on trampler
        and reach on flyer to survive at 1 life; node_budget:1 must report exact=false! *)
  let ind_tramp =
    make_perm
      ~id:1
      ~controller:Seat_1
      (make_creature ~keywords:[ Indestructible; Trample ] ~p:3 ~t:4 "Ind Trampler")
  in
  let flyer_11 =
    make_perm
      ~id:2
      ~controller:Seat_1
      (make_creature ~keywords:[ Flying ] ~p:1 ~t:1 "Bird")
  in
  let g1 = make_perm ~id:3 ~controller:Seat_0 (make_creature ~p:1 ~t:1 "Ground 1") in
  let g2 = make_perm ~id:4 ~controller:Seat_0 (make_creature ~p:1 ~t:1 "Ground 2") in
  let g3 = make_perm ~id:5 ~controller:Seat_0 (make_creature ~p:1 ~t:1 "Ground 3") in
  let r12 =
    make_perm
      ~id:6
      ~controller:Seat_0
      (make_creature ~keywords:[ Reach ] ~p:1 ~t:2 "Archer")
  in
  let view_tr =
    make_view
      ~phase:Declare_blockers
      ~active_seat:Seat_1
      ~players:
        [ make_player ~seat:Seat_0 ~life:1 ()
        ; make_player ~seat:Seat_1 ~life:30 ()
        ; make_player ~seat:Seat_2 ~life:30 ()
        ; make_player ~seat:Seat_3 ~life:30 ()
        ]
      ~battlefield:[ ind_tramp; flyer_11; g1; g2; g3; r12 ]
      ()
  in
  let sol_ok =
    Bot_combat.solve_blockers_detailed
      view_tr
      ~defender:Seat_0
      ~incoming_attackers:[ ind_tramp.instance_id; flyer_11.instance_id ]
      ~eligible_blockers:
        [ g1.instance_id; g2.instance_id; g3.instance_id; r12.instance_id ]
  in
  let sol_1node =
    Bot_combat.solve_blockers_detailed
      ~node_budget:1
      view_tr
      ~defender:Seat_0
      ~incoming_attackers:[ ind_tramp.instance_id; flyer_11.instance_id ]
      ~eligible_blockers:
        [ g1.instance_id; g2.instance_id; g3.instance_id; r12.instance_id ]
  in
  printf
    "triple_reach: elim=%b life=%d exact=%b | one_node_exact=%b\n"
    sol_ok.outcome.defender_eliminated
    sol_ok.outcome.defender_life_after
    sol_ok.exact
    sol_1node.exact;
  (* 2. Counterexample #3: Six 1/1s vs three 2-life seats AND [3,3,3,2,2,2] vs three
     5-life seats *)
  let six_11s =
    List.init 6 ~f:(fun i ->
      make_perm
        ~id:(20 + i)
        ~controller:Seat_0
        (make_creature ~p:1 ~t:1 (sprintf "Tok %d" i)))
  in
  let view_six =
    make_view
      ~phase:Declare_attackers
      ~players:
        [ make_player ~seat:Seat_0 ~life:20 ()
        ; make_player ~seat:Seat_1 ~life:2 ()
        ; make_player ~seat:Seat_2 ~life:2 ()
        ; make_player ~seat:Seat_3 ~life:2 ()
        ]
      ~battlefield:six_11s
      ()
  in
  let win_six =
    Bot_combat.candidate_attack_plans
      view_six
      ~ledger
      ~eligible_attackers:(List.map six_11s ~f:(fun p -> p.instance_id))
      ~legal_defenders:[ Seat_1; Seat_2; Seat_3 ]
    |> List.hd_exn
  in
  let mix_32 =
    [ make_perm ~id:40 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "W1")
    ; make_perm ~id:41 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "W2")
    ; make_perm ~id:42 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "W3")
    ; make_perm ~id:43 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "B1")
    ; make_perm ~id:44 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "B2")
    ; make_perm ~id:45 ~controller:Seat_0 (make_creature ~p:2 ~t:2 "B3")
    ]
  in
  let view_32 =
    make_view
      ~phase:Declare_attackers
      ~players:
        [ make_player ~seat:Seat_0 ~life:20 ()
        ; make_player ~seat:Seat_1 ~life:5 ()
        ; make_player ~seat:Seat_2 ~life:5 ()
        ; make_player ~seat:Seat_3 ~life:5 ()
        ]
      ~battlefield:mix_32
      ()
  in
  let win_32 =
    Bot_combat.candidate_attack_plans
      view_32
      ~ledger
      ~eligible_attackers:(List.map mix_32 ~f:(fun p -> p.instance_id))
      ~legal_defenders:[ Seat_1; Seat_2; Seat_3 ]
    |> List.hd_exn
  in
  printf "six_11_wins=%b mix_32_wins=%b\n" win_six.wins_game win_32.wins_game;
  (* 3. Counterexample #7: UG dual + 2 Mountains cannot chain [{U}] draw ->
     {2}
     UB rock -> [{G}] creature! With a single
     {2}
     [{R}] 5/5 creature also in hand, the infeasible 3-card chain must NOT beat it. *)
  let ug_dual : Card.Oracle_card.t =
    { name = "Tropical Island"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Land ]
    ; is_legendary = false
    ; color_identity = [ U; G ]
    ; oracle_text = "{T}: Add {U} or {G}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Basic_or_dual_land [ U; G ]
    }
  in
  let mountain : Card.Oracle_card.t =
    { ug_dual with
      name = "Mountain"
    ; color_identity = [ R ]
    ; oracle_text = "{T}: Add {R}."
    ; effect_spec = Basic_or_dual_land [ R ]
    }
  in
  let u_draw : Card.Oracle_card.t =
    { name = "Ponder"
    ; mana_cost = Card.Mana_cost.make [ U ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "Draw a card."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Draw_cards 1
    }
  in
  let ub_rock : Card.Oracle_card.t =
    { name = "Talisman of Dominance"
    ; mana_cost = Card.Mana_cost.make ~generic:2 []
    ; types = [ Artifact ]
    ; is_legendary = false
    ; color_identity = [ U; B ]
    ; oracle_text = "{T}: Add {U} or {B}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Mana_rock { produces = [ U; B ]; amount = 1 }
    }
  in
  let g_dude = make_creature ~generic:0 ~colored:[ G ] ~p:3 ~t:3 "Green One Drop" in
  let r_big = make_creature ~generic:2 ~colored:[ R ] ~p:6 ~t:6 "Red Finisher" in
  let view_prefix =
    make_view
      ~turn:6
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:3 ()
        ; make_player ~seat:Seat_1 ()
        ; make_player ~seat:Seat_2 ()
        ; make_player ~seat:Seat_3 ()
        ]
      ~battlefield:
        [ make_perm ~id:60 ~controller:Seat_0 ug_dual
        ; make_perm ~id:61 ~controller:Seat_0 mountain
        ; make_perm ~id:62 ~controller:Seat_0 mountain
        ]
      ~my_hand:
        [ { instance_id = Ids.Card_instance_id.of_int 70; oracle = u_draw }
        ; { instance_id = Ids.Card_instance_id.of_int 71; oracle = ub_rock }
        ; { instance_id = Ids.Card_instance_id.of_int 72; oracle = g_dude }
        ; { instance_id = Ids.Card_instance_id.of_int 73; oracle = r_big }
        ]
      ()
  in
  let act_prefix =
    Bot_planner.choose_priority_action
      view_prefix
      ~ledger
      ~choices:
        [ Pass
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 70
            ; card_name = "Ponder"
            ; from_command_zone = false
            ; effective_mana_value = 1
            ; target = None
            }
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 71
            ; card_name = "Talisman of Dominance"
            ; from_command_zone = false
            ; effective_mana_value = 2
            ; target = None
            }
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 72
            ; card_name = "Green One Drop"
            ; from_command_zone = false
            ; effective_mana_value = 1
            ; target = None
            }
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 73
            ; card_name = "Red Finisher"
            ; from_command_zone = false
            ; effective_mana_value = 3
            ; target = None
            }
        ]
  in
  (* Valid 2-spell plan
     {2}
     Talisman + [{G}] Green One Drop (via Mountains + UG dual) or [{U}] Ponder +
     {2}
     Talisman works, while [{U}] Ponder + [{G}] Green One Drop +
     {2}
     Talisman is impossible because UG dual is consumed by Ponder! Specifically verify
     [{U}] Ponder is NOT selected as part of an impossible 3-card chain over
     {2}
     Talisman / [{G}] Green One Drop. *)
  let prefix_picked_idx =
    match act_prefix with
    | Action.Choose_legal_index { index; _ } -> index
    | _ -> -1
  in
  (* Also verify specifically with ONLY [Ponder; Talisman; Green One Drop] where single
     Red Finisher beats any valid 2-card subset *)
  let mega_r = make_creature ~generic:2 ~colored:[ R ] ~p:30 ~t:30 "Red Colossus" in
  let view_prefix2 =
    { view_prefix with
      my_hand =
        [ { instance_id = Ids.Card_instance_id.of_int 70; oracle = u_draw }
        ; { instance_id = Ids.Card_instance_id.of_int 71; oracle = ub_rock }
        ; { instance_id = Ids.Card_instance_id.of_int 72; oracle = g_dude }
        ; { instance_id = Ids.Card_instance_id.of_int 74; oracle = mega_r }
        ]
    }
  in
  let act_prefix2 =
    Bot_planner.choose_priority_action
      view_prefix2
      ~ledger
      ~choices:
        [ Pass
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 70
            ; card_name = "Ponder"
            ; from_command_zone = false
            ; effective_mana_value = 1
            ; target = None
            }
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 71
            ; card_name = "Talisman of Dominance"
            ; from_command_zone = false
            ; effective_mana_value = 2
            ; target = None
            }
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 72
            ; card_name = "Green One Drop"
            ; from_command_zone = false
            ; effective_mana_value = 1
            ; target = None
            }
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 74
            ; card_name = "Red Colossus"
            ; from_command_zone = false
            ; effective_mana_value = 3
            ; target = None
            }
        ]
  in
  let picked_colossus_over_infeasible_chain =
    match act_prefix2 with
    | Action.Choose_legal_index { index = 4; _ } -> true
    | _ -> false
  in
  (* 4. Counterexample #8: Lightning Bolt with sole opponent at 3 life + 20/20 creature ->
     must burn the PLAYER to win the game, NOT throw 3 damage at a 20/20! *)
  let bolt : Card.Oracle_card.t =
    { name = "Lightning Bolt"
    ; mana_cost = Card.Mana_cost.make [ R ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ R ]
    ; oracle_text = "Lightning Bolt deals 3 damage to any target."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Direct_damage { amount = 3; can_target_player = true }
    }
  in
  let giant_20 =
    make_perm ~id:80 ~controller:Seat_1 (make_creature ~p:20 ~t:20 "Marit Lage")
  in
  let view_bolt =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~life:20 ~open_mana_sources:1 ()
        ; make_player ~seat:Seat_1 ~life:3 ()
        ; make_player ~seat:Seat_2 ~alive:false ~life:0 ()
        ; make_player ~seat:Seat_3 ~alive:false ~life:0 ()
        ]
      ~battlefield:[ giant_20; make_perm ~id:81 ~controller:Seat_0 mountain ]
      ~my_hand:[ { instance_id = Ids.Card_instance_id.of_int 82; oracle = bolt } ]
      ()
  in
  let act_bolt =
    Bot_planner.choose_priority_action
      view_bolt
      ~ledger
      ~choices:
        [ Pass
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 82
            ; card_name = "Lightning Bolt"
            ; from_command_zone = false
            ; effective_mana_value = 1
            ; target = Some (Permanent giant_20.instance_id)
            }
        ; Cast_spell
            { card_id = Ids.Card_instance_id.of_int 82
            ; card_name = "Lightning Bolt"
            ; from_command_zone = false
            ; effective_mana_value = 1
            ; target = Some (Player Seat_1)
            }
        ]
  in
  let bolted_player_for_win =
    match act_bolt with
    | Action.Choose_legal_index { index = 2; _ } -> true
    | _ -> false
  in
  printf
    "prefix_valid_idx=%b infeasible_chain_rejected=%b bolted_player_for_win=%b\n"
    (prefix_picked_idx >= 1)
    picked_colossus_over_infeasible_chain
    bolted_player_for_win;
  [%expect
    {|
    triple_reach: elim=false life=1 exact=true | one_node_exact=false
    six_11_wins=true mix_32_wins=true
    prefix_valid_idx=true infeasible_chain_rejected=true bolted_player_for_win=true
    |}]
;;

let%expect_test "Cycle 3 counterexamples: 5-lifelink survival, 5-blocker trample \
                 non-win, 8-attacker 3-seat win, distinct partner commanders"
  =
  let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
  (* 1. At 1 life vs 5/5 flyer + 1/4 indestructible ground with five 1/2 lifelink ground
        blockers -> blocks 1/4 with all 5 lifelinkers, gains 5 life, survives at 1 life! *)
  let flyer_55 =
    make_perm
      ~id:1
      ~controller:Seat_1
      (make_creature ~keywords:[ Flying ] ~p:5 ~t:5 "Dragon")
  in
  let ind_14 =
    make_perm
      ~id:2
      ~controller:Seat_1
      (make_creature ~keywords:[ Indestructible ] ~p:1 ~t:4 "Wall")
  in
  let five_ll =
    List.init 5 ~f:(fun i ->
      make_perm
        ~id:(10 + i)
        ~controller:Seat_0
        (make_creature ~keywords:[ Lifelink ] ~p:1 ~t:2 (sprintf "Cleric %d" i)))
  in
  let view_ll =
    make_view
      ~phase:Declare_blockers
      ~active_seat:Seat_1
      ~players:
        [ make_player ~seat:Seat_0 ~life:1 ()
        ; make_player ~seat:Seat_1 ~life:30 ()
        ; make_player ~seat:Seat_2 ~life:30 ()
        ; make_player ~seat:Seat_3 ~life:30 ()
        ]
      ~battlefield:([ flyer_55; ind_14 ] @ five_ll)
      ()
  in
  let sol_ll =
    Bot_combat.solve_blockers_detailed
      view_ll
      ~defender:Seat_0
      ~incoming_attackers:[ flyer_55.instance_id; ind_14.instance_id ]
      ~eligible_blockers:(List.map five_ll ~f:(fun p -> p.instance_id))
  in
  printf
    "five_lifelink: blks=%d life=%d elim=%b exact=%b\n"
    (List.length sol_ll.assignments)
    sol_ll.outcome.defender_life_after
    sol_ll.outcome.defender_eliminated
    sol_ll.exact;
  (* 2. Lone 5/5 trampler vs five 1/1 blockers and sole defender at 1 life -> defender
     survives by blocking with all 5 -> MUST NOT report wins_game=true! *)
  let tramp_55 =
    make_perm
      ~id:30
      ~controller:Seat_0
      (make_creature ~keywords:[ Trample ] ~p:5 ~t:5 "Trampler")
  in
  let five_11 =
    List.init 5 ~f:(fun i ->
      make_perm
        ~id:(40 + i)
        ~controller:Seat_1
        (make_creature ~p:1 ~t:1 (sprintf "Sap %d" i)))
  in
  let view_5tramp =
    make_view
      ~phase:Declare_attackers
      ~players:
        [ make_player ~seat:Seat_0 ~life:20 ()
        ; make_player ~seat:Seat_1 ~life:1 ()
        ; make_player ~seat:Seat_2 ~alive:false ~life:0 ()
        ; make_player ~seat:Seat_3 ~alive:false ~life:0 ()
        ]
      ~battlefield:(tramp_55 :: five_11)
      ()
  in
  let top_5tramp =
    Bot_combat.candidate_attack_plans
      view_5tramp
      ~ledger
      ~eligible_attackers:[ tramp_55.instance_id ]
      ~legal_defenders:[ Seat_1 ]
    |> List.hd_exn
  in
  printf "five_blk_trample_false_win=%b\n" top_5tramp.wins_game;
  (* 3. Eight 1/1 attackers vs undefended opponents at 3, 3, and 2 life -> finds win! *)
  let eight_11 =
    List.init 8 ~f:(fun i ->
      make_perm
        ~id:(60 + i)
        ~controller:Seat_0
        (make_creature ~p:1 ~t:1 (sprintf "Gob %d" i)))
  in
  let view_8 =
    make_view
      ~phase:Declare_attackers
      ~players:
        [ make_player ~seat:Seat_0 ~life:20 ()
        ; make_player ~seat:Seat_1 ~life:3 ()
        ; make_player ~seat:Seat_2 ~life:3 ()
        ; make_player ~seat:Seat_3 ~life:2 ()
        ]
      ~battlefield:eight_11
      ()
  in
  let top_8 =
    Bot_combat.candidate_attack_plans
      view_8
      ~ledger
      ~eligible_attackers:(List.map eight_11 ~f:(fun p -> p.instance_id))
      ~legal_defenders:[ Seat_1; Seat_2; Seat_3 ]
    |> List.hd_exn
  in
  printf "eight_11_wins=%b\n" top_8.wins_game;
  (* 4. Two 2/2 partner commanders A & B + 1/1 token vs opponents at 2, 3, 1 life (Seat_2
     has 19 cmd dmg from A; Seat_1 has 10 cards in hand) -> finds B/A/token win! *)
  let cmd_a =
    make_perm
      ~id:80
      ~controller:Seat_0
      ~is_commander:true
      (make_creature ~p:2 ~t:2 "Partner A")
  in
  let cmd_b =
    make_perm
      ~id:81
      ~controller:Seat_0
      ~is_commander:true
      (make_creature ~p:2 ~t:2 "Partner B")
  in
  let tok_11 = make_perm ~id:82 ~controller:Seat_0 (make_creature ~p:1 ~t:1 "Token") in
  let view_partners =
    make_view
      ~phase:Declare_attackers
      ~players:
        [ make_player ~seat:Seat_0 ~life:20 ()
        ; make_player ~seat:Seat_1 ~life:2 ~hand_count:10 ()
        ; make_player
            ~seat:Seat_2
            ~life:3
            ~commander_damage_taken:[ Seat_0, "Partner A", 19 ]
            ()
        ; make_player ~seat:Seat_3 ~life:1 ()
        ]
      ~battlefield:[ cmd_a; cmd_b; tok_11 ]
      ()
  in
  let top_partners =
    Bot_combat.candidate_attack_plans
      view_partners
      ~ledger
      ~eligible_attackers:[ cmd_a.instance_id; cmd_b.instance_id; tok_11.instance_id ]
      ~legal_defenders:[ Seat_1; Seat_2; Seat_3 ]
    |> List.hd_exn
  in
  printf "partner_commander_win=%b\n" top_partners.wins_game;
  [%expect
    {|
    five_lifelink: blks=5 life=1 elim=false exact=true
    five_blk_trample_false_win=false
    eight_11_wins=true
    partner_commander_win=true
    |}]
;;
