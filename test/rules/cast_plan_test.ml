open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module Dsl = Cr_card_dsl
module Payment = Payment_range_test
module A = Cr_rules_test.Activation_test

let base (oracle : Card.Oracle_card.t) =
  Dsl.Card_def.default ~name:oracle.name ~coverage:Full
;;

let checked oracle def =
  Cr_engine.validate_card_def ~oracle def
  |> Result.map_error ~f:(String.concat ~sep:"; ")
  |> Result.ok_or_failwith
  |> fst
;;

let setup oracle def =
  let def = checked oracle def in
  let restored = Dsl.Card_def.t_of_yojson (Dsl.Card_def.yojson_of_t def) in
  let t = engine ~extra_defs:(String.Map.singleton def.name restored) () in
  Cr_engine.set_check_invariants t true;
  t
;;

let rejects oracle def =
  assert (Result.is_error (Cr_engine.validate_card_def ~oracle def))
;;

let assert_x t x =
  let entry = List.hd_exn (I.stack_entries t) in
  let bindings = List.filter entry.announcements ~f:(String.is_prefix ~prefix:"X = ") in
  [%test_eq: string list] [ sprintf "X = %d" x ] bindings;
  Stack_announcement_test.check t entry.card_name bindings
;;

let mana t = Mana_pool.total (I.mana_pool t Seat_0)
let choose t index = Payment.choose t Seat_0 index
let x_cost = Cr_mana_cost.make ~x_count:1 []

(* A malformed operand cannot be constructed in OCaml. Exercise the same counterexample on
   a restored overlay, for both persisted encodings. *)
let reject_operand def ~good ~bad =
  let encode spec = Sexp.to_string_mach (Target_spec.sexp_of_t spec) in
  let good, bad = encode good, encode bad in
  let replace encoded =
    let result = String.substr_replace_all encoded ~pattern:good ~with_:bad in
    assert (not (String.equal result encoded));
    result
  in
  let module D = Dsl.Card_def in
  let sexp = D.sexp_of_t def |> Sexp.to_string_mach |> replace |> Sexp.of_string in
  assert (Result.is_error (Result.try_with (fun () -> D.t_of_sexp sexp)));
  let json =
    D.yojson_of_t def |> Yojson.Safe.to_string |> replace |> Yojson.Safe.from_string
  in
  assert (Result.is_error (Result.try_with (fun () -> D.t_of_yojson json)))
;;

let%test_unit "R49. Restored effects require the correct operand domain even in a wrapper" =
  let oracle = Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ R ] "Missing target" in
  let spell body = { (base oracle) with spell = Resolve body } in
  List.iter
    [ `No_target; `Spell Object_filter.Any ]
    ~f:(fun bad ->
      reject_operand
        (spell
           (Core (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 3))))
        ~good:(`Damageable (Player_rel.Any, Object_filter.Any))
        ~bad;
      reject_operand
        (spell
           (Core
              (May
                 (Sequence
                    [ Draw (Controller, Const 1)
                    ; Deal_damage
                        (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 3)
                    ]))))
        ~good:(`Damageable (Player_rel.Any, Object_filter.Any))
        ~bad);
  reject_operand
    (spell (Core (Draw (Target (`Player Player_rel.Any), Const 2))))
    ~good:(`Player Player_rel.Any)
    ~bad:(`Creature (Object_filter.Controlled_by Opponent));
  reject_operand
    (spell
       (Core
          (Move_object
             (From_graveyard (`Own_gy_permanent (Object_filter.Has_type Creature), `Hand)))))
    ~good:(`Own_gy_permanent (Object_filter.Has_type Creature))
    ~bad:(`Gy_card Object_filter.Any);
  reject_operand
    (spell
       (Core
          (Sequence
             [ Move_object
                 (Reanimate
                    { target = `Gy_permanent (Object_filter.Has_type Creature); tapped = false })
             ; Lose_life (Controller, Previous_mana_value)
             ])))
    ~good:(`Gy_permanent (Object_filter.Has_type Creature))
    ~bad:(`Gy_card Object_filter.Any);
  let incompatible =
    Dsl.Core_effect.Sequence
      [ Deal_damage (Target (`Creature (Object_filter.Controlled_by Opponent)), Const 3)
      ; May (Draw (Target (`Player Player_rel.Opponent), Const 2))
      ]
  in
  rejects oracle (spell (Core incompatible));
  rejects
    oracle
    (spell
       (Core
          (Modal
             { presentation = `Printed
             ; header = "Choose"
             ; min_choices = 1
             ; max_choices = 1
             ; modes = [ "First", Draw (Controller, Const 1); "Second", incompatible ]
             })));
  rejects oracle { (base oracle) with channel = Some (x_cost, Core incompatible) };
  assert (
    Result.is_error
      (Dsl.Untargeted_effect.create
         (Core
            (May (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 3))))));
  assert (
    Result.is_error
      (Dsl.Untargeted_effect.create
         (Core
            (Modal
               { presentation = `Printed
               ; header = "Choose"
               ; min_choices = 1
               ; max_choices = 1
               ; modes = [ "One", incompatible ]
               }))))
;;

let%test_unit "R49. A red instant requires a real player or permanent and deals exactly \
               three"
  =
  let oracle = Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ R ] "Missing target" in
  List.iter [ true; false ] ~f:(fun to_player ->
    let filter = if to_player then `Player Player_rel.Any else `Creature (Object_filter.Controlled_by Opponent) in
    let def =
      { (base oracle) with spell = Resolve (Core (Deal_damage (Target filter, Const 3))) }
    in
    let t = setup oracle def in
    let victim =
      I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Colossal Dreadmaw")
    in
    let spell = I.put_in_hand t ~owner:Seat_0 oracle in
    I.add_mana t Seat_0 (Color R) 1;
    let choices = priority t Seat_0 in
    assert (Option.is_none (cast_index choices spell));
    let target = if to_player then Action.Target.Player Seat_1 else Permanent victim.id in
    cast t Seat_0 spell ~target;
    [%test_eq: int] 0 (mana t);
    [%test_eq: Action.Target.t option]
      (Some target)
      (List.hd_exn (I.stack_entries t)).target;
    settle t;
    [%test_eq: int] (if to_player then 37 else 40) (I.life t Seat_1);
    [%test_eq: int] (if to_player then 0 else 3) victim.damage_marked;
    [%test_eq: Zone.t] Graveyard spell.zone;
    I.check_hidden_info_invariant t)
;;

let%test_unit "R49. Aura enchant is mandatory and only an Aura can declare it" =
  let oracle = Cr_rules_test.mk_card ~types:[ Enchantment ] "Bound aura" in
  let aura =
    { oracle with oracle_text = "Enchant creature\nEnchanted creature gets +1/+1." }
  in
  let spell = Dsl.Spell.Permanent_aura { enchant = `Creature Object_filter.Any } in
  rejects aura (base aura);
  rejects oracle { (base oracle) with subtypes = [ Aura ] };
  rejects oracle { (base oracle) with spell };
  let t = setup aura { (base aura) with spell } in
  let creature = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Grizzly Bears") in
  let artifact = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Sol Ring") in
  let obj = I.put_in_hand t ~owner:Seat_0 aura in
  let choices = priority t Seat_0 in
  assert (Option.is_none (cast_index choices obj));
  assert (Option.is_none (cast_index choices obj ~target:(Permanent artifact.id)));
  cast t Seat_0 obj ~target:(Permanent creature.id);
  settle t;
  [%test_eq: Zone.t] Battlefield obj.zone;
  [%test_eq: Ids.Card_instance_id.t option] (Some creature.id) obj.attached_to
;;

let%test_unit "R49. Graveyard effects never substitute an opponent's Swamp or a different owner" =
  let oracle = Cr_rules_test.mk_card ~types:[ Sorcery ] "Reanimation alias" in
  List.iter [ true; false ] ~f:(fun reanimate ->
    let body =
      if reanimate
      then
        Dsl.Effect.Core
          (Sequence
             [ Move_object
                 (Reanimate
                    { target = `Gy_permanent (Object_filter.Has_type Creature); tapped = false })
             ; Lose_life (Controller, Previous_mana_value)
             ])
      else
        Core
          (Move_object
             (From_graveyard (`Own_gy_permanent (Object_filter.Has_type Creature), `Hand)))
    in
    let t = setup oracle { (base oracle) with spell = Resolve body } in
    let put owner name = I.put_in_graveyard t ~owner (from_catalog name) in
    let swamp = put Seat_1 "Swamp"
    and opponent = put Seat_1 "Grizzly Bears"
    and own = put Seat_0 "Llanowar Elves" in
    let obj = I.put_in_hand t ~owner:Seat_0 oracle in
    let choices = priority t Seat_0 in
    let eligible (o : Cr_object.t) =
      Option.is_some (cast_index choices obj ~target:(Permanent o.id))
    in
    assert ((not (eligible swamp)) && eligible own);
    [%test_eq: bool] reanimate (eligible opponent);
    let victim = if reanimate then opponent else own in
    cast t Seat_0 obj ~target:(Permanent victim.id);
    settle t;
    [%test_eq: Zone.t] Graveyard swamp.zone;
    [%test_eq: Zone.t] (if reanimate then Battlefield else Hand) victim.zone;
    [%test_eq: Seat.t] Seat_0 victim.controller;
    [%test_eq: int] (if reanimate then 38 else 40) (I.life t Seat_0))
;;

let%test_unit "R49. Channel, cycling and a printed activation bind X once with two mana" =
  List.iter [ `Channel; `Cycling; `Activated ] ~f:(fun kind ->
    let oracle = Cr_rules_test.mk_card ~types:[ Artifact ] ~generic:5 "Variable ability" in
    let def = base oracle in
    let def, label, target =
      match kind with
      | `Channel ->
        ( { def with
            channel = Some (x_cost, Core (Deal_damage (Target (`Player Player_rel.Opponent), X)))
          }
        , "[Channel]"
        , Some (Action.Target.Player Seat_1) )
      | `Cycling -> { def with cycling = Some x_cost }, "[Cycling]", None
      | `Activated ->
        let ability : Dsl.Activated_ability_def.t =
          { label = "Variable activation"
          ; cost = { Dsl.Activation_cost.empty with mana = x_cost }
          ; timing = Instant_speed
          ; resolution_text = None
          ; from_zone = Battlefield
          ; once_per_turn = true
          ; body = Core (Deal_damage (Target (`Player Player_rel.Opponent), X))
          }
        in
        { def with activated = [ ability ] }, ability.label, Some (Player Seat_1)
    in
    List.iter [ 0; 1; 2 ] ~f:(fun x ->
      let t = setup oracle def in
      let before = List.length (I.hand t Seat_0) in
      let obj, from_hand =
        match kind with
        | `Channel | `Cycling -> I.put_in_hand t ~owner:Seat_0 oracle, true
        | `Activated -> I.put_on_battlefield t ~owner:Seat_0 oracle, false
      in
      I.add_mana t Seat_0 Colorless 2;
      A.activate t ?target obj label;
      [%test_eq: string list] (Payment.x_range 2) (Payment.choices t Seat_0);
      [%test_eq: Zone.t] (if from_hand then Hand else Battlefield) obj.zone;
      [%test_eq: int] 2 (mana t);
      assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 3 ])));
      [%test_eq: string list] (Payment.x_range 2) (Payment.choices t Seat_0);
      choose t (2 - x);
      assert_x t x;
      [%test_eq: int] (2 - x) (mana t);
      [%test_eq: Zone.t] (if from_hand then Graveyard else Battlefield) obj.zone;
      settle t;
      let cycling =
        match kind with
        | `Cycling -> true
        | `Channel | `Activated -> false
      in
      [%test_eq: int] (if cycling then 40 else 40 - x) (I.life t Seat_1);
      [%test_eq: int] (before + Bool.to_int cycling) (List.length (I.hand t Seat_0))))
;;

let%test_unit "R49. Overload mana and additional life share one X including zero" =
  let oracle = Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ R ] "One X overload" in
  let body =
    Dsl.Untargeted_effect.create (Core (Draw (Controller, X))) |> Result.ok_or_failwith
  in
  let def =
    { (base oracle) with
      spell =
        Resolve
          (Core (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
    ; alt_costs = [ Overload { cost = x_cost; body } ]
    ; additional_costs = [ Pay_x_life ]
    }
  in
  List.iter [ 0; 1; 2 ] ~f:(fun x ->
    let t = setup oracle def in
    let before = List.length (I.hand t Seat_0) in
    let obj = I.put_in_hand t ~owner:Seat_0 oracle in
    I.add_mana t Seat_0 Colorless 2;
    A.activate t obj "Overload";
    [%test_eq: string list] (Payment.x_range 2) (Payment.choices t Seat_0);
    [%test_eq: Zone.t] Hand obj.zone;
    [%test_eq: int] 40 (I.life t Seat_0);
    [%test_eq: int] 2 (mana t);
    choose t (2 - x);
    assert_x t x;
    Stack_announcement_test.check t oracle.name [ "Overload" ];
    [%test_eq: int] (40 - x) (I.life t Seat_0);
    [%test_eq: int] (2 - x) (mana t);
    [%test_eq: int] x obj.mana_spent_total;
    settle t;
    [%test_eq: int] (before + x) (List.length (I.hand t Seat_0));
    [%test_eq: Zone.t] Graveyard obj.zone);
  let t = setup oracle def in
  let obj = I.put_in_hand t ~owner:Seat_0 oracle in
  I.set_life t Seat_0 1;
  I.add_mana t Seat_0 Colorless 2;
  A.activate t obj "Overload";
  [%test_eq: string list] (Payment.x_range 1) (Payment.choices t Seat_0);
  choose t 1;
  settle t
;;

let%test_unit "R49. X plus life or discard offers the affordable discard branch" =
  let oracle = Cr_rules_test.mk_card ~types:[ Instant ] "Discard for X" in
  let def =
    { (base oracle) with
      mana_cost_override = Some x_cost
    ; spell = Resolve (Core (Deal_damage (Target (`Player Player_rel.Opponent), X)))
    ; additional_costs = [ Pay_life_or_discard { life = 3 } ]
    }
  in
  List.iter
    [ 1, false; 4, false; 4, true ]
    ~f:(fun (life, pay) ->
      let t = setup oracle def in
      let obj = I.put_in_hand t ~owner:Seat_0 oracle in
      let spare = I.put_in_hand t ~owner:Seat_0 (Cr_rules_test.mk_card "Spare card") in
      I.set_life t Seat_0 life;
      I.add_mana t Seat_0 Colorless 2;
      cast t Seat_0 obj ~target:(Player Seat_1);
      [%test_eq: string list] (Payment.x_range 2) (Payment.choices t Seat_0);
      choose t 0;
      let options = Payment.choices t Seat_0 in
      [%test_eq: bool] (life >= 3) (List.mem options "Pay 3 life" ~equal:String.equal);
      [%test_eq: int] 2 (mana t);
      [%test_eq: int] life (I.life t Seat_0);
      A.choose t [ (if pay then "Pay 3 life" else "Discard Spare card") ];
      assert_x t 2;
      [%test_eq: int] 0 (mana t);
      [%test_eq: int] (if pay then life - 3 else life) (I.life t Seat_0);
      [%test_eq: Zone.t] (if pay then Hand else Graveyard) spare.zone;
      settle t;
      [%test_eq: int] 38 (I.life t Seat_1))
;;

let%test_unit "R49. No dangling X in a nested body, trigger, activation, mode, channel or \
               overload"
  =
  let oracle = Cr_rules_test.mk_card ~types:[ Instant ] "Unbound X" in
  let def = base oracle in
  let x_effect =
    Dsl.Core_effect.Sequence [ Draw (Controller, Const 1); May (Gain_life (Controller, X)) ]
  in
  let body = Dsl.Effect.Core x_effect in
  let modal =
    Dsl.Effect.Core
      (Modal
         { presentation = `Printed
         ; header = "Modes"
         ; min_choices = 1
         ; max_choices = 1
         ; modes = [ "Safe", Draw (Controller, Const 1); "X", x_effect ]
         })
  in
  rejects oracle { def with spell = Resolve body };
  rejects oracle { def with spell = Resolve modal };
  rejects
    oracle
    { def with channel = Some (Cr_mana_cost.zero, body); mana_cost_override = Some x_cost };
  rejects
    oracle
    { def with
      alt_costs =
        [ Overload
            { cost = Cr_mana_cost.zero
            ; body = Dsl.Untargeted_effect.create body |> Result.ok_or_failwith
            }
        ]
    };
  let permanent = Cr_rules_test.mk_card ~types:[ Artifact ] oracle.name in
  let trigger = Ability_target_test.trigger oracle.name (Dsl.Trigger_event.enters Self) body in
  rejects permanent { trigger with mana_cost_override = Some x_cost };
  rejects
    permanent
    { def with
      activated =
        [ { label = "Unbound"
          ; cost = { Dsl.Activation_cost.empty with tap_self = true }
          ; body
          ; resolution_text = None
          ; from_zone = Battlefield
          ; once_per_turn = true
          ; timing = Instant_speed
          }
        ]
    }
;;

let%test_unit "Every registered card round-trips and its body binds its own recipients" =
  let module D = Dsl.Card_def in
  let errors = ref [] in
  List.iter (Dsl.registered_card_names ()) ~f:(fun name ->
    let def = Dsl.lookup_by_name name |> Option.value_exn in
    [%test_eq: D.t] def (D.t_of_sexp (D.sexp_of_t def));
    [%test_eq: D.t] def (D.t_of_yojson (D.yojson_of_t def));
    let oracle =
      match Quadrille_core.Catalog.find (force catalog) name with
      | Some entry -> Deck.oracle_card_of_catalog_entry entry
      (* Nahiri's generated Equipment token has no deck entry. *)
      | None when String.equal name "Stoneforged Blade" ->
        Cr_rules_test.mk_card ~types:[ Artifact ] name
      | None -> card name
    in
    match Cr_engine.Inspect.Validator.validate_bindings ~oracle def with
    | Ok () -> ()
    | Error issues -> errors := (name, issues) :: !errors);
  [%test_eq: (string * string list) list] [] !errors
;;

let%test_unit "Restore validates bindings against the real deck before dealing" =
  let restore (oracle : Card.Oracle_card.t) def =
    let deck = List.Assoc.find_exn (force pod) Seat_1 ~equal:Seat.equal in
    let deck = { deck with mainboard = oracle :: List.tl_exn deck.mainboard } in
    let decks = Deck.replace_seat (force pod) ~seat:Seat_1 ~deck in
    let module D = Dsl.Card_def in
    let extra_defs = String.Map.singleton oracle.name (D.t_of_yojson (D.yojson_of_t def)) in
    Cr_engine.create ~game_id:(Ids.Game_id.of_int 1) ~seed:21 ~decks ~extra_defs ()
  in
  let invalid oracle def reason =
    let message = restore oracle def |> Result.error |> Option.value_exn in
    assert (String.is_substring message ~substring:oracle.name);
    if not (String.is_substring message ~substring:reason) then failwith message
  in
  let oracle = Cr_rules_test.mk_card ~types:[ Instant ] "Restored overlay" in
  let t =
    restore oracle { (base oracle) with spell = Resolve (Core (Draw (Controller, Const 2))) }
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t true;
  Cr_engine.invariant t;
  invalid
    oracle
    { (base oracle) with spell = Resolve (Core (Draw (Controller, X))) }
    "uses X without an X cost";
  invalid
    oracle
    { (base oracle) with spell = Resolve (Core (Deal_damage (Affected_player, Const 3))) }
    "requires an affected player";
  let aura = { oracle with types = [ Enchantment ]; oracle_text = "Enchant creature" } in
  invalid aura (base aura) "Aura requires an enchant target";
  invalid
    oracle
    { (base oracle) with spell = Permanent_aura { enchant = `Creature Object_filter.Any } }
    "requires an Aura enchantment"
;;

let%test_unit "CR 303.4. Aura restrictions continue to apply without targeting the \
               wearer again"
  =
  let oracle = Cr_rules_test.mk_card ~types:[ Enchantment ] "Enemy binding" in
  let oracle = { oracle with oracle_text = "Enchant creature an opponent controls" } in
  let t =
    setup
      oracle
      { (base oracle) with
        spell = Permanent_aura { enchant = `Creature (Object_filter.Controlled_by Opponent) }
      }
  in
  let creature seat = I.put_on_battlefield t ~owner:seat (from_catalog "Grizzly Bears") in
  let own = creature Seat_0 in
  let enemy = creature Seat_1 in
  let obj = I.put_in_hand t ~owner:Seat_0 oracle in
  assert (Option.is_none (cast_index (priority t Seat_0) obj ~target:(Permanent own.id)));
  cast t Seat_0 obj ~target:(Permanent enemy.id);
  settle t;
  [%test_eq: Zone.t] Battlefield obj.zone;
  I.set_phase t ~active:Seat_0 Precombat_main;
  Ability_target_test.give t enemy (Add_keyword Shroud);
  I.run_sbas_and_flush_triggers t;
  [%test_eq: Ids.Card_instance_id.t option] (Some enemy.id) obj.attached_to;
  Ability_target_test.give ~slot:1 t enemy (Set_controller Seat_0);
  [%test_eq: Seat.t] Seat_0 enemy.controller;
  I.run_sbas_and_flush_triggers t;
  [%test_eq: Zone.t] Graveyard obj.zone
;;

let%test_unit "CR 603.3d. Only the body determines whether a trigger target is optional" =
  let name = "Loran destroy artifact/enchantment" in
  let oracle = Cr_rules_test.mk_card ~types:[ Artifact ] name in
  List.iter [ false; true ] ~f:(fun optional ->
    let damage = Dsl.Core_effect.Deal_damage (Target (`Player Player_rel.Opponent), Const 3) in
    let body =
      if optional
      then Dsl.Effect.Core (Up_to_one_target { labels = None; chosen = damage; declined = Nop })
      else Dsl.Effect.Core damage
    in
    let t =
      setup oracle (Ability_target_test.trigger name (Dsl.Trigger_event.enters Self) body)
    in
    let source = I.put_in_hand t ~owner:Seat_0 oracle in
    cast t Seat_0 source;
    (match until t (fun () -> false) with
     | Seat_0, Choose_options { min_choices; max_choices = 1; _ } ->
       [%test_eq: int] (if optional then 0 else 1) min_choices
     | _, prompt -> raise_s [%message "Expected target choice" (prompt : Action.Prompt_kind.t)]);
    if optional
    then act t Seat_0 (Choose_option_indices [])
    else A.choose t [ Seat.to_string Seat_1 ];
    settle t;
    [%test_eq: int] (if optional then 40 else 37) (I.life t Seat_1))
;;

let%test_unit "CR 118.8, 118.9. Warp, colored Offspring and additional life share the \
               same X"
  =
  let oracle = Cr_rules_test.mk_card ~generic:9 ~power:3 ~toughness:3 "Two costs" in
  let cost color = Cr_mana_cost.make ~x_count:1 [ color ] in
  let def =
    { (base oracle) with
      alt_costs = [ Warp (cost W) ]
    ; additional_costs = [ Offspring (cost U); Pay_x_life ]
    }
  in
  let t = setup oracle def in
  let obj = I.put_in_hand t ~owner:Seat_0 oracle in
  I.add_mana t Seat_0 Colorless 2;
  I.add_mana t Seat_0 (Color W) 1;
  let label = "[Warp] [Offspring]" in
  assert (not (Face_timing_test.has t obj label));
  I.add_mana t Seat_0 (Color U) 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  A.activate t obj label;
  [%test_eq: string list] (Payment.x_range 1) (Payment.choices t Seat_0);
  choose t 0;
  assert_x t 1;
  Stack_announcement_test.check t oracle.name [ "Warp"; "Offspring" ];
  [%test_eq: int] 0 (mana t);
  [%test_eq: int] 4 obj.mana_spent_total;
  [%test_eq: int] 39 (I.life t Seat_0);
  settle t;
  [%test_eq: Zone.t] Battlefield obj.zone;
  let token = Generated_token_test.single t in
  I.set_phase t ~active:Seat_0 Postcombat_main;
  Cr_rules_test.Card_mechanic_test.advance_to t End_step;
  settle t;
  [%test_eq: Zone.t] Exile obj.zone;
  [%test_eq: Zone.t] Battlefield token.zone
;;

let%test_unit "R49. A nested mode can use the damage event without choosing a new target" =
  let name = "Damage observer" in
  let oracle = Cr_rules_test.mk_card ~types:[ Artifact ] name in
  let trigger =
    Ability_target_test.trigger
      name
      (Dsl.Trigger_event.damage
         ~exact_amount:1
         (And [ Not Self; Controlled_by You ])
         Any_recipient)
  in
  let body =
    Dsl.Effect.Core
      (Modal
         { presentation = `Printed
         ; header = "Observe damage"
         ; min_choices = 1
         ; max_choices = 1
         ; modes =
             [ "Draw instead", Draw (Controller, Const 1)
             ; "Repeat damage", Deal_damage (Event_subject, Const 2)
             ]
         })
  in
  let t = setup oracle (trigger body) in
  ignore (I.put_on_battlefield t ~owner:Seat_0 oracle : Cr_object.t);
  let jab = I.put_in_hand t ~owner:Seat_0 (from_catalog "Flame Jab") in
  let before = List.length (I.hand t Seat_0) in
  I.add_mana t Seat_0 (Color R) 1;
  cast t Seat_0 jab ~target:(Player Seat_1);
  (match until t (fun () -> false) with
   | Seat_0, Choose_options { header = "Observe damage"; options; _ } ->
     [%test_eq: string list] [ "Draw instead"; "Repeat damage" ] options
   | _, prompt -> raise_s [%message "Expected nested mode choice" (prompt : Action.Prompt_kind.t)]);
  [%test_eq: int] 39 (I.life t Seat_1);
  (* Choose the mode as the trigger goes on the stack (CR 603.3c).
     The resulting ability reuses the damage recipient without targeting. *)
  assert (List.is_empty (I.stack_entries t));
  choose t 1;
  let entry = List.hd_exn (I.stack_entries t) in
  [%test_eq: Action.Target.t option] None entry.target;
  [%test_eq: string list] [ "Repeat damage" ] entry.announcements;
  [%test_eq: int] 39 (I.life t Seat_1);
  settle t;
  [%test_eq: int] 37 (I.life t Seat_1);
  [%test_eq: int] (before - 1) (List.length (I.hand t Seat_0));
  let invalid body =
    assert (Result.is_error (Cr_engine.Inspect.Validator.validate_bindings ~oracle (trigger body)))
  in
  invalid (Core (Counter_spell { target = `Event_stack_item; unless_pay = Some (Const 2) }));
  invalid
    (Core
       (Apply_continuous
          { target = Event_permanent
          ; mods = [ Modify_pt (Const 1, Const 1) ]
          ; duration = Until_end_of_turn
          }));
  invalid
    (Core
       (Up_to_one_target
          { labels = None; chosen = Deal_damage (Event_subject, Const 2); declined = Nop }))
;;

let%test_unit "An announced plan binds the selected mode's domain and cannot rebind X" =
  let oracle = Cr_rules_test.mk_card ~types:[ Instant ] "Select X" in
  let modes =
    [ "Damage", Dsl.Core_effect.Deal_damage (Target (`Player Player_rel.Opponent), X)
    ; "Draw", Draw (Controller, X)
    ]
  in
  let def =
    { (base oracle) with
      mana_cost_override = Some x_cost
    ; spell =
        Resolve
          (Core
             (Modal
                { presentation = `Printed
                ; header = "Select"
                ; min_choices = 1
                ; max_choices = 1
                ; modes
                }))
    }
  in
  let t = setup oracle def in
  let obj = I.put_in_hand t ~owner:Seat_0 oracle in
  let face, alt_cost = List.hd_exn (Dsl.Card_def.cast_faces def oracle) in
  let module Plan = Dsl.Cast_plan in
  let plan =
    Plan.create ~obj_id:obj.id ~from_zone:Hand ~face ~alt_cost ~additional_costs:[] ~target:None
  in
  let fixed_face =
    { face with printed = Cr_mana_cost.zero; spell = Resolve (Core (Draw (Controller, Const 1))) }
  in
  let fixed =
    Plan.create
      ~obj_id:obj.id
      ~from_zone:Hand
      ~face:fixed_face
      ~alt_cost:None
      ~additional_costs:[]
      ~target:None
  in
  assert (Result.is_error (Result.try_with (fun () -> Plan.choose_x fixed 0)));
  let plan = Plan.choose_x plan 2 in
  assert (Result.is_error (Result.try_with (fun () -> Plan.choose_x plan 0)));
  let announce target =
    Plan.announce ~modes:[ List.hd_exn modes ] plan ~target ~additional:None
  in
  assert (Result.is_error (Result.try_with (fun () -> announce None)));
  assert (Result.is_error (Result.try_with (fun () -> announce (Some (Permanent obj.id)))));
  let target = Some (Action.Target.Player Seat_1) in
  let announced = announce target in
  [%test_eq: Action.Target.t option] target (Dsl.Bound_targets.primary announced.targets);
  [%test_eq: int] 2 (Plan.mana_value announced);
  I.add_mana t Seat_0 Colorless 2;
  cast t Seat_0 obj;
  choose t 0;
  A.choose t [ "Damage" ];
  A.choose t [ Seat.to_string Seat_1 ];
  assert_x t 2;
  [%test_eq: Action.Target.t option] target (List.hd_exn (I.stack_entries t)).target;
  settle t;
  [%test_eq: int] 38 (I.life t Seat_1)
;;

let%test_unit "CR 118.8. A land discarded for retrace cannot also pay life-or-discard" =
  let oracle = Cr_rules_test.mk_card ~types:[ Sorcery ] "Two discards" in
  let def =
    { (base oracle) with
      mana_cost_override = Some x_cost
    ; extra_keywords = [ Retrace ]
    ; additional_costs = [ Pay_life_or_discard { life = 3 } ]
    ; spell = Resolve (Core (Deal_damage (Target (`Player Player_rel.Opponent), X)))
    }
  in
  List.iter [ 1; 4 ] ~f:(fun life ->
    let t = setup oracle def in
    let frog = A.put t (from_catalog "Psychic Frog") in
    List.iter (I.hand t Seat_0) ~f:(fun _ ->
      A.activate t frog "Discard";
      choose t 0;
      settle t);
    assert (List.is_empty (I.hand t Seat_0));
    let obj = I.put_in_graveyard t ~owner:Seat_0 oracle in
    let mountain = I.put_in_hand t ~owner:Seat_0 (from_catalog "Mountain") in
    I.add_mana t Seat_0 Colorless 2;
    I.set_life t Seat_0 life;
    I.set_phase t ~active:Seat_0 Precombat_main;
    let target = Action.Target.Player Seat_1 in
    [%test_eq: bool] (life >= 3) (Option.is_some (A.find t ~target obj "Retrace"));
    let spare =
      if life >= 3
      then None
      else Some (I.put_in_hand t ~owner:Seat_0 (from_catalog "Opt"))
    in
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target obj "Retrace";
    [%test_eq: string list] (Payment.x_range 2) (Payment.choices t Seat_0);
    choose t 0;
    A.choose t [ "Discard Mountain" ];
    Option.iter spare ~f:(fun other ->
      [%test_eq: int] 2 (mana t);
      [%test_eq: Zone.t] Hand mountain.zone;
      [%test_eq: string list]
        [ sprintf "Discard Opt (#%d)" (Ids.Card_instance_id.to_int other.id) ]
        (Payment.choices t Seat_0);
      choose t 0;
      [%test_eq: Zone.t] Graveyard other.zone);
    assert_x t 2;
    [%test_eq: int] 1 (I.life t Seat_0);
    [%test_eq: int] 0 (mana t);
    [%test_eq: Zone.t] Graveyard mountain.zone;
    settle t;
    [%test_eq: Zone.t] Graveyard obj.zone;
    [%test_eq: int] 38 (I.life t Seat_1))
;;

let%test_unit "A new disguise uses its own turn-up cost and triggered body" =
  let oracle =
    Cr_rules_test.mk_card ~generic:9 ~power:5 ~toughness:4 "Private disguise"
  in
  let def =
    { (base oracle) with
      faces =
        Disguisable
          { turn_up_cost = Cr_mana_cost.make [ G ]
          ; when_turned_up = Some ("Emergence", (Core (Gain_life (Controller, Const 3))))
          }
    }
  in
  let t = setup oracle def in
  let obj = I.put_in_hand t ~owner:Seat_0 oracle in
  I.add_mana t Seat_0 Colorless 3;
  A.activate t obj "Disguise";
  Stack_announcement_test.check t "Face-down creature" [ "Disguise" ];
  settle t;
  let ev = A.eval t obj in
  [%test_eq: int] 2 (Evaluated_characteristics.effective_power ev);
  assert (obj.face_down && Evaluated_characteristics.has_keyword ev (Ward 2));
  I.add_mana t Seat_0 (Color G) 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  A.activate t obj "Turn face up";
  [%test_eq: string list] [ "Emergence" ] (I.stack_labels t);
  [%test_eq: int] 0 (mana t);
  assert (not obj.face_down);
  settle t;
  [%test_eq: int] 43 (I.life t Seat_0);
  [%test_eq: int] 5 (A.power t obj)
;;

let%test_unit "Back-face timing, mana, targets and abilities survive a new name and restore" =
  let oracle = Cr_rules_test.mk_card ~types:[ Sorcery ] ~generic:9 "Unregistered front" in
  let other builtin =
    let def = Dsl.lookup_by_name builtin |> Option.value_exn in
    Dsl.Face_def.back_spell def.faces |> Option.value_exn
  in
  let name = "Unregistered back" in
  let half =
    { (other "Revival") with
      name
    ; mana_cost = Cr_mana_cost.make [ R ]
    ; types = [ Instant ]
    ; spell = Resolve (Core (Deal_damage (Target (`Player Player_rel.Opponent), Const 3)))
    }
  in
  let t =
    setup
      oracle
      { (base oracle) with
        spell = Resolve (Core (Draw (Controller, Const 1)))
      ; faces = Split { front_text = "Draw a card."; other = half }
      }
  in
  I.set_phase t ~active:Seat_0 End_step;
  let obj = I.put_in_hand t ~owner:Seat_0 oracle in
  I.add_mana t Seat_0 (Color R) 1;
  A.activate t ~target:(Player Seat_2) obj name;
  [%test_eq: string] name (List.hd_exn (I.stack_entries t)).card_name;
  settle t;
  [%test_eq: int] 37 (I.life t Seat_2);
  [%test_eq: string] oracle.name (Cr_object.name obj);
  let ability : Dsl.Activated_ability_def.t =
    { label = "Back activation"
    ; cost = { Dsl.Activation_cost.empty with tap_self = true }
    ; timing = Instant_speed
    ; resolution_text = None
    ; from_zone = Battlefield
    ; once_per_turn = false
    ; body = Core (Lose_life (Target (`Player Player_rel.Opponent), Const 2))
    }
  in
  let back =
    { (other "Birgi, God of Storytelling") with
      name
    ; mana_cost = Cr_mana_cost.make [ U ]
    ; activated = [ ability ]
    }
  in
  let t =
    setup
      oracle
      { (base oracle) with
        spell = Resolve (Core (Draw (Controller, Const 1)))
      ; faces = Modal_spell back
      }
  in
  let obj = I.put_in_hand t ~owner:Seat_0 oracle in
  I.add_mana t Seat_0 (Color U) 1;
  A.activate t obj name;
  settle t;
  [%test_eq: string] name (Cr_object.name obj);
  A.activate t ~target:(Player Seat_1) obj ability.label;
  settle t;
  [%test_eq: int] 38 (I.life t Seat_1);
  assert (obj.tapped && not (Dsl.has_builtin name));
  let back =
    { back with
      types = [ Creature ]
    ; subtypes = [ Creature_type "Bird" ]
    ; extra_keywords = [ Flash; Flying; Haste ]
    ; power = Some 4
    ; toughness = Some 3
    }
  in
  let t =
    setup
      oracle
      { (base oracle) with
        spell = Resolve (Core (Draw (Controller, Const 1)))
      ; faces = Modal_spell back
      }
  in
  let obj = I.put_in_hand t ~owner:Seat_0 oracle in
  I.set_phase t ~active:Seat_0 End_step;
  I.add_mana t Seat_0 (Color U) 1;
  A.activate t obj name;
  settle t;
  let ev = A.eval t obj in
  [%test_eq: int] 4 (Evaluated_characteristics.effective_power ev);
  [%test_eq: int] 3 (Evaluated_characteristics.effective_toughness ev);
  assert (Evaluated_characteristics.has_keyword ev Flying);
  assert (Evaluated_characteristics.has_creature_type ev "Bird");
  A.activate t ~target:(Player Seat_1) obj ability.label;
  settle t;
  [%test_eq: int] 38 (I.life t Seat_1)
;;

let%test_unit "CR 601.2a–c. A flashback spell cannot bind itself as a graveyard target" =
  let oracle = Cr_rules_test.mk_card ~types:[ Instant ] "Another instant" in
  let recover =
    Dsl.Core_effect.Move_object
      (From_graveyard
         (`Own_gy_card (Object_filter.Or [ Has_type Instant; Has_type Sorcery ]), `Hand))
  in
  List.iter [ false; true ] ~f:(fun modal ->
    let body =
      if modal
      then
        Dsl.Effect.Core
          (Modal
             { presentation = `Printed
             ; header = "Choose"
             ; min_choices = 1
             ; max_choices = 1
             ; modes = [ "Recover", recover ]
             })
      else Dsl.Effect.Core recover
    in
    let t =
      setup
        oracle
        { (base oracle) with alt_costs = [ Flashback Cr_mana_cost.zero ]; spell = Resolve body }
    in
    let obj = I.put_in_graveyard t ~owner:Seat_0 oracle in
    let label = "Flashback" in
    assert (Option.is_none (A.find t obj label));
    assert (Option.is_none (A.find t ~target:(Permanent obj.id) obj label));
    let other = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Opt") in
    I.set_phase t ~active:Seat_0 Precombat_main;
    let target = Action.Target.Permanent other.id in
    if modal
    then (
      A.activate t obj label;
      A.choose t [ "Recover" ])
    else A.activate t ~target obj label;
    [%test_eq: Action.Target.t option] (Some target) (List.hd_exn (I.stack_entries t)).target;
    settle t;
    [%test_eq: Zone.t] Hand other.zone;
    [%test_eq: Zone.t] Exile obj.zone)
;;
