open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Card_mechanic_test
open Spell_target_test
module Dsl = Cr_card_dsl

let spell name body =
  { (Dsl.Card_def.default ~name ~coverage:Full) with spell = Resolve body }
;;

let game ?(defs = []) () =
  let defs =
    [ spell "Blink" (Core (Move_object (Flicker (`Permanent Object_filter.Any))))
    ; spell
        "Revive"
        (Core
           (Move_object
              (Reanimate
                 { target =
                     `Own_gy_permanent (And [ Has_type Creature; Mana_value (Le, Const 3) ])
                 ; tapped = false
                 })))
    ; spell
        "Recover"
        (Core
           (Move_object
              (From_graveyard
                 (`Own_gy_card (Object_filter.Or [ Has_type Instant; Has_type Sorcery ]), `Hand))))
    ]
    @ defs
  in
  let extra_defs = String.Map.of_alist_exn (List.map defs ~f:(fun d -> d.name, d)) in
  let t = setup ~extra_defs () in
  Cr_engine.set_check_invariants t true;
  t
;;

let pass t =
  match Cr_engine.advance t with
  | Needs_decision { seat; prompt = Priority _; _ } ->
    Cr_engine.apply_action t seat (Pass { standing_yield = None })
    |> Result.ok_or_failwith
  | _ -> failwith "Expected priority"
;;

(* Resolve just the response. Leave the original stack item open to further responses. *)
let resolve_one t =
  let seats = List.filter (I.seats t) ~f:(I.is_alive t) in
  List.iter seats ~f:(fun seat -> I.set_hold_priority t seat true);
  List.iter seats ~f:(fun _ -> pass t);
  Cr_engine.invariant t
;;

let top t = List.hd_exn (I.stack_entries t)
let target_of (o : Cr_object.t) = Action.Target.Permanent o.id
let cast_on t o name = activate t ~target:(target_of o) (instant t name) name

let blink t o =
  cast_on t o "Blink";
  resolve_one t
;;

let ping t o =
  activate t ~target:(target_of o) (creature t "Prodigal Pyromancer" 1) "Deal 1"
;;

let redirect t name =
  activate t (instant t "Untimely Malfunction") "Untimely";
  choose t [ "Redirect" ];
  resolve_one t;
  choose t [ name ]
;;

let give ?(slot = 0) t (o : Cr_object.t) modification =
  let id = 8800 + (4 * Ids.Card_instance_id.to_int o.id) + slot in
  I.add_continuous_effect
    t
    { id
    ; source_id = None
    ; source_controller = Seat_0
    ; timestamp = id
    ; duration = Permanent_indefinite
    ; filter = Specific o.id
    ; modification
    ; from_static_ability = false
    }
;;

let eliminated t seat =
  I.set_life t seat 0;
  I.run_sbas_and_flush_triggers t;
  assert (not (I.is_alive t seat))
;;

let answer t seat names =
  match Cr_engine.advance t with
  | Needs_decision { seat = chooser; prompt = Choose_options { options; _ }; _ }
    when Seat.equal seat chooser ->
    let indices =
      List.map names ~f:(fun name ->
        List.find_mapi_exn options ~f:(fun i label ->
          Option.some_if (String.is_substring label ~substring:name) i))
    in
    Cr_engine.apply_action t seat (Choose_option_indices indices) |> Result.ok_or_failwith
  | _ -> failwith "Expected an option prompt"
;;

let protect t name =
  let card = I.put_in_hand t ~owner:Seat_1 (mk_card ~types:[ Instant ] name) in
  I.set_hold_priority t Seat_1 true;
  pass t;
  (match Cr_engine.advance t with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let index =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card.id card_id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       t
       Seat_1
       (Choose_legal_index { index; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> failwith "Expected Seat_1 to respond");
  if String.equal name "Dawn's Truce" then answer t Seat_1 [ "No gift" ];
  resolve_one t
;;

let%test_unit "CR 400.7 — blink, recast and reanimation break the original ping target" =
  List.iter [ `Blink; `Bounce; `Die ] ~f:(fun move ->
    let t = game () in
    let o = put t (mk_card ~power:1 ~toughness:3 ~keywords:[ Flash ] "Subject") in
    let old = o.timestamp in
    ping t o;
    let ability = (top t).card_name in
    (match move with
     | `Blink -> blink t o
     | `Bounce ->
       cast_on t o "Boomerang";
       resolve_one t;
       assert (Zone.equal o.zone Hand);
       activate t o "Subject";
       resolve_one t
     | `Die ->
       o.damage_marked <- 3;
       I.run_sbas_and_flush_triggers t;
       assert (Zone.equal o.zone Graveyard);
       cast_on t o "Revive";
       resolve_one t);
    assert (Zone.equal o.zone Battlefield && not (Timestamp.equal old o.timestamp));
    I.resolve_all_stack t;
    assert (o.damage_marked = 0 && fizzled t ability))
;;

let%test_unit "Channel keeps its target identity after discarding Otawara" =
  let t = game () in
  let o = creature t "Subject" 1 in
  let otawara =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Land ] "Otawara, Soaring City")
  in
  I.add_mana t Seat_0 (Color U) 4;
  activate t otawara "Channel" ~target:(target_of o);
  let ability = (top t).card_name in
  assert (Zone.equal otawara.zone Graveyard);
  blink t o;
  I.resolve_all_stack t;
  assert (Zone.equal o.zone Battlefield && fizzled t ability)
;;

let%test_unit "Equip needs both the original equipment and the original legal creature" =
  List.iter [ `Creature; `Equipment; `Phase; `Donate ] ~f:(fun change ->
    let t = game () in
    let eq = artifact t "Lightning Greaves"
    and o = creature t "Subject" 1 in
    activate t eq "Equip" ~target:(target_of o);
    let ability = (top t).card_name in
    (match change with
     | `Creature -> blink t o
     | `Equipment -> blink t eq
     | `Phase -> eq.phased_out <- true
     | `Donate -> give t o (Set_controller Seat_1));
    I.resolve_all_stack t;
    assert (Option.is_none eq.attached_to);
    [%test_eq: bool]
      (fizzled t ability)
      (match change with
       | `Creature | `Donate -> true
       | _ -> false))
;;

let discard t (o : Cr_object.t) =
  assert (Zone.equal o.zone Hand);
  activate t (artifact t "Key to the City") "Make creature unblockable";
  choose t [ Cr_object.physical_name o ];
  resolve_one t;
  assert (Zone.equal o.zone Graveyard)
;;

let%test_unit "Emry cannot grant permission to a returned artifact card" =
  let t = game () in
  let emry = creature t "Emry, Lurker of the Loch" 1 in
  let bauble =
    I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Artifact ] "Mishra's Bauble")
  in
  let ruin = put t (mk_card ~types:[ Land ] "Buried Ruin") in
  let old = bauble.timestamp in
  I.add_mana t Seat_0 Colorless 2;
  activate t emry "Enable casting" ~target:(target_of bauble);
  let ability = (top t).card_name in
  activate t ruin "Return artifact" ~target:(target_of bauble);
  resolve_one t;
  discard t bauble;
  assert (not (Timestamp.equal old bauble.timestamp));
  I.resolve_all_stack t;
  assert (fizzled t ability && Option.is_none (find t bauble "[GY]"))
;;

let gearhulk t =
  let gear = hand t ~types:[ Artifact; Creature ] "Torrential Gearhulk" in
  activate t gear "Torrential";
  resolve_one t
;;

let grave t typ name = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ typ ] name)

let%test_unit "Gearhulk locks the chosen instant in the graveyard, even when forced" =
  List.iter [ false; true ] ~f:(fun multiple ->
    let t = game () in
    let card = grave t Instant "Original" in
    if multiple then ignore (grave t Instant "Other" : Cr_object.t);
    let old = card.timestamp in
    gearhulk t;
    if multiple then choose t [ "Original" ];
    let ability = (top t).card_name in
    cast_on t card "Recover";
    resolve_one t;
    discard t card;
    assert (not (Timestamp.equal old card.timestamp));
    I.resolve_all_stack t;
    assert (Option.is_none (I.pending_prompt t) && fizzled t ability))
;;

let%test_unit "Gearhulk without an instant is removed without a cast decision" =
  let t = game () in
  ignore (grave t Sorcery "Sorcery" : Cr_object.t);
  gearhulk t;
  assert (List.is_empty (I.stack_entries t) && Option.is_none (I.pending_prompt t))
;;

let%test_unit "An unannounced ETB target never defaults to the first candidate" =
  let t = game () in
  let first = grave t Instant "First"
  and second = grave t Instant "Second" in
  gearhulk t;
  assert (Option.is_none (top t).target);
  I.resolve_all_stack t;
  choose t [ "First" ];
  assert (Option.equal Action.Target.equal (top t).target (Some (target_of first)));
  I.resolve_all_stack t;
  choose t [ "Cast First" ];
  assert (Zone.equal first.zone Stack && Zone.equal second.zone Graveyard)
;;

let%test_unit "Redirect uses the Gearhulk instant restriction and snapshots the \
               replacement"
  =
  let t = game () in
  let original = grave t Instant "Original"
  and replacement = grave t Instant "Replacement" in
  ignore (grave t Sorcery "Wrong type" : Cr_object.t);
  gearhulk t;
  choose t [ "Original" ];
  activate t (instant t "Untimely Malfunction") "Untimely";
  choose t [ "Redirect" ];
  resolve_one t;
  (match I.pending_prompt t with
   | Some (_, Choose_options { options; _ }) ->
     [%test_eq: string list] options [ "Replacement" ]
   | _ -> failwith "Expected a replacement instant");
  choose t [ "Replacement" ];
  let ability = (top t).card_name in
  cast_on t replacement "Recover";
  resolve_one t;
  discard t replacement;
  I.resolve_all_stack t;
  assert (fizzled t ability && Zone.equal original.zone Graveyard)
;;

let deathmark t names =
  activate t (hand t ~types:[ Artifact; Creature ] "Necron Deathmark") "Necron";
  resolve_one t;
  choose t names;
  choose t [ Seat.to_string Seat_1 ];
  (top t).card_name
;;

let%test_unit "Deathmark checks both roles without milling a substitute player" =
  List.iter [ `Both; `Player; `Creature; `Neither ] ~f:(fun legal ->
    let t = game () in
    let victim = creature t "Victim" 2 in
    let ability = deathmark t [ "Victim" ] in
    let mill =
      match legal with
      | `Both | `Player -> true
      | _ -> false
    in
    let kill =
      match legal with
      | `Both | `Creature -> true
      | _ -> false
    in
    let library seat = List.length (I.library t seat) in
    let mine = library Seat_0
    and theirs = library Seat_1 in
    if not mill then protect t "Dawn's Truce";
    if not kill then blink t victim;
    I.resolve_all_stack t;
    if mill then order_graveyard t Seat_1 3;
    [%test_eq: bool] (fizzled t ability) (not (mill || kill));
    [%test_eq: bool] (Zone.equal victim.zone Graveyard) kill;
    [%test_eq: int] (mine - library Seat_0) 0;
    [%test_eq: int] (theirs - library Seat_1) (if mill then 3 else 0))
;;

let%test_unit "Deathmark with no chosen creature still has exactly one target" =
  let t = game () in
  let ability = deathmark t [] in
  let before = List.length (I.library t Seat_2) in
  redirect t (Seat.to_string Seat_2);
  eliminated t Seat_1;
  I.resolve_all_stack t;
  order_graveyard t Seat_2 3;
  assert ((not (fizzled t ability)) && List.length (I.library t Seat_2) = before - 3)
;;

let assert_no_redirect t =
  activate t (instant t "Untimely Malfunction") "Untimely";
  match I.pending_prompt t with
  | Some (_, Choose_options { options; _ }) ->
    assert (not (List.exists options ~f:(String.is_substring ~substring:"Redirect")))
  | _ -> failwith "Expected mode choices"
;;

let%test_unit "Deathmark cannot be redirected after one of its two targets leaves" =
  let t = game () in
  let o = creature t "Victim" 1 in
  ignore (deathmark t [ "Victim" ] : string);
  o.damage_marked <- 3;
  I.run_sbas_and_flush_triggers t;
  assert_no_redirect t
;;

let falcon t =
  let f = hand t "Coveted Falcon" in
  I.add_mana t Seat_0 Colorless 4;
  I.add_mana t Seat_0 (Color U) 1;
  activate t f "Disguise";
  resolve_one t;
  activate t f "Turn face up"
;;

let%test_unit "Falcon gives and draws for only surviving legal targets" =
  let t = game () in
  let live = artifact t "First"
  and reset = artifact t "Second"
  and hidden = artifact t "Third" in
  falcon t;
  choose t [ "First"; "Second"; "Third" ];
  choose t [ Seat.to_string Seat_2 ];
  blink t reset;
  give t hidden (Add_keyword Shroud);
  let before = List.length (I.hand t Seat_0) in
  I.resolve_all_stack t;
  assert (Seat.equal live.controller Seat_2);
  assert (Seat.equal reset.controller Seat_0 && Seat.equal hidden.controller Seat_0);
  [%test_eq: int] (List.length (I.hand t Seat_0) - before) 1
;;

let%test_unit "Falcon keeps a legal permanent target when its recipient leaves" =
  let t = game () in
  let gift = artifact t "Gift" in
  falcon t;
  choose t [ "Gift" ];
  choose t [ Seat.to_string Seat_2 ];
  let ability = (top t).card_name in
  eliminated t Seat_2;
  let before = List.length (I.hand t Seat_0) in
  I.resolve_all_stack t;
  assert ((not (fizzled t ability)) && Seat.equal gift.controller Seat_0);
  assert (List.length (I.hand t Seat_0) = before)
;;

let grasp t =
  activate t (hand t ~types:[ Enchantment ] "Grasp of Fate") "Grasp";
  resolve_one t
;;

let opponent t owner name =
  I.put_on_battlefield t ~owner (mk_card ~power:2 ~toughness:4 name)
;;

let%test_unit "Grasp of Fate with one chosen target can be redirected" =
  let t = game () in
  let a = opponent t Seat_1 "Left"
  and b = opponent t Seat_1 "Right" in
  grasp t;
  choose t [ "Left" ];
  redirect t "Right";
  I.resolve_all_stack t;
  assert (Zone.equal a.zone Battlefield && Zone.equal b.zone Exile)
;;

let%test_unit "Grasp of Fate checks each announced opponent and object, including zero \
               picks"
  =
  List.iter [ `Empty; `Single; `Multiple ] ~f:(fun variant ->
    let t = game () in
    let a = opponent t Seat_1 "First"
    and b = opponent t Seat_2 "Second" in
    let c = opponent t Seat_3 "Third" in
    grasp t;
    choose
      t
      (match variant with
       | `Empty -> []
       | _ -> [ "First" ]);
    choose
      t
      (match variant with
       | `Multiple -> [ "Second" ]
       | _ -> []);
    choose
      t
      (match variant with
       | `Multiple -> [ "Third" ]
       | _ -> []);
    let ability = (top t).card_name in
    blink t a;
    give t b (Set_controller Seat_1);
    I.resolve_all_stack t;
    assert (Zone.equal a.zone Battlefield && Zone.equal b.zone Battlefield);
    [%test_eq: bool]
      (Zone.equal c.zone Exile)
      (match variant with
       | `Multiple -> true
       | _ -> false);
    [%test_eq: bool]
      (fizzled t ability)
      (match variant with
       | `Single -> true
       | _ -> false))
;;

let%test_unit "Grasp leaving and returning before its trigger resolves ends the old \
               duration"
  =
  let t = game () in
  let victim = opponent t Seat_1 "Victim" in
  let enchantment = hand t ~types:[ Enchantment ] "Grasp of Fate" in
  activate t enchantment "Grasp";
  resolve_one t;
  choose t [ "Victim" ];
  blink t enchantment;
  choose t [];
  I.resolve_all_stack t;
  assert (Zone.equal victim.zone Battlefield)
;;

let zedruu t gift =
  let z = creature t "Zedruu the Greathearted" 2 in
  List.iter [ Card.Color.U; R; W ] ~f:(fun c -> I.add_mana t Seat_0 (Color c) 1);
  activate t ~target:(target_of gift) z "Donate"
;;

let%test_unit "Zedruu announces both targets, even if one becomes illegal" =
  List.iter [ `Blink; `Both; `Recipient ] ~f:(fun response ->
    let t = game () in
    let gift = artifact t "Gift" in
    zedruu t gift;
    choose t [ Seat.to_string Seat_1 ];
    let ability = (top t).card_name in
    (match response with
     | `Blink | `Both -> blink t gift
     | _ -> ());
    (match response with
     | `Recipient | `Both -> protect t "Dawn's Truce"
     | _ -> ());
    I.resolve_all_stack t;
    assert (Seat.equal gift.controller Seat_0);
    [%test_eq: bool]
      (fizzled t ability)
      (match response with
       | `Both -> true
       | _ -> false))
;;

let%test_unit "Zedruu, Bazaar Trader and Stiltzkin cannot target a hexproof recipient" =
  List.iter
    [ "Zedruu the Greathearted"; "Bazaar Trader"; "Stiltzkin, Moogle Merchant" ]
    ~f:(fun name ->
      let t = game () in
      protect t "Dawn's Truce";
      let gift = artifact t "Gift" in
      let donor = creature t name 2 in
      List.iter [ Card.Color.U; R; W ] ~f:(fun c -> I.add_mana t Seat_0 (Color c) 1);
      activate t donor "Donate" ~target:(target_of gift);
      (match I.pending_prompt t with
       | Some (_, Choose_options { options; _ }) ->
         assert (not (List.mem options (Seat.to_string Seat_1) ~equal:String.equal));
         [%test_eq: bool]
           (List.mem options (Seat.to_string Seat_0) ~equal:String.equal)
           (String.equal name "Bazaar Trader")
       | _ -> failwith "Expected player targets");
      choose t [ Seat.to_string Seat_2 ];
      assert_no_redirect t)
;;

let%test_unit "Humble Defector's only target is the opponent, independent of its source" =
  List.iter [ `Redirect; `Blink; `Hexproof; `Leave ] ~f:(fun response ->
    let t = game () in
    let donor = creature t "Humble Defector" 2 in
    activate t donor "Draw 2 and donate";
    choose t [ Seat.to_string Seat_1 ];
    let ability = (top t).card_name in
    (match response with
     | `Redirect -> redirect t (Seat.to_string Seat_2)
     | `Blink -> blink t donor
     | `Hexproof -> protect t "Dawn's Truce"
     | `Leave -> eliminated t Seat_1);
    let before = List.length (I.hand t Seat_0) in
    let fails =
      match response with
      | `Hexproof | `Leave -> true
      | _ -> false
    in
    I.resolve_all_stack t;
    [%test_eq: bool] (fizzled t ability) fails;
    [%test_eq: int] (List.length (I.hand t Seat_0) - before) (if fails then 0 else 2);
    assert (
      Seat.equal
        donor.controller
        (match response with
         | `Redirect -> Seat_2
         | _ -> Seat_0)))
;;

let%test_unit "Ghyrson follows exactly the damaged permanent without targeting it" =
  List.iter [ `Shroud; `Blink; `Phase ] ~f:(fun response ->
    let t = game () in
    ignore (creature t "Ghyrson Starn, Kelermorph" 3 : Cr_object.t);
    let o = opponent t Seat_1 "Subject" in
    ping t o;
    resolve_one t;
    let trigger = top t in
    assert (o.damage_marked = 1);
    let expected =
      match response with
      | `Shroud ->
        give t o (Add_keyword Shroud);
        3
      | `Blink ->
        blink t o;
        0
      | `Phase ->
        o.phased_out <- true;
        1
    in
    I.resolve_all_stack t;
    [%test_eq: int] o.damage_marked expected;
    assert (Option.is_none trigger.target && not (fizzled t trigger.card_name)))
;;

let%test_unit "Grafted Wargear cannot sacrifice a blinked former wearer" =
  let t = game () in
  let a = creature t "First" 1
  and b = creature t "Second" 1 in
  let eq = artifact t "Grafted Wargear" in
  equip t eq a;
  activate t eq "Equip" ~target:(target_of b);
  resolve_one t;
  assert (String.is_substring (top t).card_name ~substring:"sacrifice former wearer");
  blink t a;
  I.resolve_all_stack t;
  assert (Zone.equal a.zone Battlefield)
;;

let%test_unit "Soulbond remembers both objects, and shroud never stops pairing" =
  List.iter [ `Source; `Partner; `Shroud ] ~f:(fun response ->
    let t = game () in
    let lookout = creature t "Tandem Lookout" 1
    and partner = hand t "Partner" in
    activate t partner "Partner";
    resolve_one t;
    assert (Option.is_none (top t).target);
    (match response with
     | `Source | `Partner ->
       blink
         t
         (match response with
          | `Source -> lookout
          | _ -> partner);
       (* Decline the fresh trigger. The earlier one cannot pair these objects. *)
       resolve_one t;
       choose t []
     | `Shroud -> give t partner (Add_keyword Shroud));
    I.resolve_all_stack t;
    match response with
    | `Shroud ->
      choose t [ "Partner" ];
      assert (Option.is_some lookout.paired_with)
    | _ ->
      assert (Option.is_none (I.pending_prompt t) && Option.is_none lookout.paired_with))
;;

let%test_unit "Soulbond has an intervening if and cannot trigger for a lone Lookout" =
  let t = game () in
  activate t (hand t "Tandem Lookout") "Tandem";
  resolve_one t;
  assert (List.is_empty (I.stack_entries t))
;;

let%test_unit "A Gelectrode trigger cannot untap a new object" =
  let t = game () in
  let o = creature t "Gelectrode" 1 in
  o.tapped <- true;
  activate t (instant t "Original") "Original";
  cast_on t o "Blink";
  (* Resolve the untap from casting Blink and then Blink itself. *)
  resolve_one t;
  choose t [ "Decline" ];
  resolve_one t;
  o.tapped <- true;
  I.resolve_all_stack t;
  if Option.is_some (I.pending_prompt t) then choose t [ "Accept" ];
  assert o.tapped
;;

let%test_unit "Imotekh rechecks artifact status at resolution" =
  let t = game () in
  ignore (creature t "Imotekh the Stormlord" 3 : Cr_object.t);
  let o =
    put
      t
      (mk_card ~types:[ Artifact; Creature ] ~power:2 ~toughness:3 "Artifact creature")
  in
  advance_to t Begin_combat;
  let ability = (top t).card_name in
  I.set_phase t ~active:Seat_0 Begin_combat;
  o.copy_of <- Some (Printed_characteristics.of_oracle (mk_card ~power:2 ~toughness:3 "Creature"));
  I.resolve_all_stack t;
  assert (fizzled t ability && power t o = 2)
;;

let%test_unit "Sigil and Incinerator still require the damaged player's creature" =
  List.iter [ true; false ] ~f:(fun sigil ->
    let t = game () in
    let pinger = creature t "Prodigal Pyromancer" 1 in
    let o = opponent t Seat_1 "Defender" in
    if sigil
    then (
      let aura = put t (mk_card ~types:[ Enchantment ] "Sigil of Sleep") in
      I.attach_to t ~attachment_id:aura.id ~target_id:pinger.id)
    else ignore (creature t "Chandra's Incinerator" 6 : Cr_object.t);
    activate t ~target:(Player Seat_1) pinger "Deal 1";
    resolve_one t;
    let ability = (top t).card_name in
    give t o (Set_controller Seat_2);
    I.resolve_all_stack t;
    assert (fizzled t ability && Zone.equal o.zone Battlefield && o.damage_marked = 0))
;;

let%test_unit "Oath redirection keeps the original upkeep player's land and opponent \
               tests"
  =
  let t = Deck_card_test.setup_oath [ Seat_0; Seat_2 ] in
  advance_to t Upkeep;
  answer t Seat_1 [ Seat.to_string Seat_2 ];
  I.set_phase t ~active:Seat_0 Upkeep;
  activate t (instant t "Untimely Malfunction") "Untimely";
  choose t [ "Redirect" ];
  resolve_one t;
  (match I.pending_prompt t with
   | Some (_, Choose_options { options; _ }) ->
     [%test_eq: string list] options [ Seat.to_string Seat_0 ]
   | _ -> failwith "Expected the other eligible opponent");
  choose t [ Seat.to_string Seat_0 ];
  I.resolve_all_stack t;
  answer t Seat_1 [ "Decline" ]
;;

let%test_unit "CR 603.4 — Liberator rechecks power when its trigger resolves" =
  let t = game () in
  let o = creature t "Liberator, Urza's Battlethopter" 1 in
  let spell =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~generic:2 ~types:[ Instant ] "Two")
  in
  I.add_mana t Seat_0 Colorless 2;
  activate t spell "Two";
  assert (String.equal (top t).card_name "Liberator grow");
  Cr_object.add_counters o Plus_one 1;
  I.resolve_all_stack t;
  [%test_eq: int] (Cr_object.counter_count o Plus_one) 1
;;

let%test_unit "A player who left cannot be replaced by the next opponent on a draw \
               trigger"
  =
  let t = game () in
  ignore (artifact t "Scrawling Crawler" : Cr_object.t);
  let loran = creature t "Loran of the Third Path" 2 in
  activate t ~target:(Player Seat_1) loran "You and opponent";
  resolve_one t;
  eliminated t Seat_1;
  I.resolve_all_stack t;
  assert (I.life t Seat_2 = 40 && I.life t Seat_3 = 40)
;;

let%test_unit "An activated ability aimed at a player fails on protection or elimination" =
  List.iter [ `Protection; `Leave ] ~f:(fun change ->
    let t = game () in
    let loran = creature t "Loran of the Third Path" 2 in
    activate t ~target:(Player Seat_1) loran "You and opponent";
    let name = (top t).card_name in
    (match change with
     | `Protection -> protect t "Teferi's Protection"
     | `Leave -> eliminated t Seat_1);
    let hand = List.length (I.hand t Seat_0) in
    I.resolve_all_stack t;
    assert (fizzled t name && List.length (I.hand t Seat_0) = hand))
;;

let%test_unit "A countered stack target invalidates a pending redirect" =
  let t = game () in
  activate t (instant t "Unrelated") "Unrelated";
  activate
    t
    (instant t "Counterspell")
    "Counterspell"
    ~target:(Stack_item (top t).stack_id);
  let counter = (top t).stack_id in
  activate t (instant t "Untimely Malfunction") "Untimely";
  choose t [ "Redirect" ];
  activate t (instant t "Counterspell") "Counterspell" ~target:(Stack_item counter);
  I.resolve_all_stack t;
  assert (fizzled t "Untimely Malfunction" && Option.is_none (I.pending_prompt t))
;;

let%test_unit "A redirected instant cannot target Elenda through hexproof from instants" =
  let t = game () in
  let left = creature t "Left" 2 in
  let right = creature t "Right" 2 in
  ignore (opponent t Seat_1 "Elenda, Saint of Dusk" : Cr_object.t);
  cast_on t left "Swords to Plowshares";
  activate t (instant t "Untimely Malfunction") "Untimely";
  choose t [ "Redirect" ];
  resolve_one t;
  (match I.pending_prompt t with
   | Some (_, Choose_options { options; _ }) ->
     [%test_eq: string list] options [ "Right" ]
   | _ -> failwith "Expected replacement target");
  choose t [ "Right" ];
  I.resolve_all_stack t;
  assert (Zone.equal right.zone Exile)
;;

let trigger name event body =
  { (Dsl.Card_def.default ~name ~coverage:Full) with
    triggers =
      [ { label = name
        ; event
        ; body
        ; once_per_turn = false
        ; requires_untapped = false
        ; condition = Always
        ; optional_payment = None
        }
      ]
  }
;;

let%test_unit "An event's affected player does not override a real trigger target" =
  let name = "Draw trigger" in
  let t =
    game
      ~defs:
        [ trigger
            name
            (Dsl.Trigger_event.Draw_card (Opponent, None))
            (Core (Lose_life (Target (`Player Player_rel.Opponent), Const 1)))
        ]
      ()
  in
  ignore (artifact t name : Cr_object.t);
  let loran = creature t "Loran of the Third Path" 2 in
  activate t loran "You and opponent" ~target:(Player Seat_1);
  resolve_one t;
  choose t [ Seat.to_string Seat_3 ];
  I.resolve_all_stack t;
  assert (I.life t Seat_1 = 40 && I.life t Seat_3 = 39)
;;

let%test_unit "A targeted trigger on the stack fails if the only targeted spell is gone" =
  let name = "Counter trigger" in
  let t =
    game
      ~defs:
        [ trigger
            name
            (Dsl.Trigger_event.cast Any)
            (Core (Sequence [ Require_target (`Spell Object_filter.Any); Draw (Controller, Const 1) ]))
        ]
      ()
  in
  ignore (artifact t name : Cr_object.t);
  let spell = instant t "Original" in
  activate t spell "Original";
  let first = top t in
  let counter = instant t "Counterspell" in
  activate t counter "Counterspell" ~target:(Option.value_exn first.target);
  choose
    t
    [ "Stack #"
      ^ Int.to_string
          (Ids.Stack_item_id.to_int (List.nth_exn (I.stack_entries t) 1).stack_id)
    ];
  let before = List.length (I.hand t Seat_0) in
  I.resolve_all_stack t;
  assert (fizzled t name && List.length (I.hand t Seat_0) = before + 1)
;;

let%test_unit "A redirect can point a counterspell at the resolving Malfunction" =
  let t = game () in
  let original = hand t "Original" in
  activate t original "Original";
  activate
    t
    (instant t "Counterspell")
    "Counterspell"
    ~target:(Stack_item (top t).stack_id);
  activate t (instant t "Untimely Malfunction") "Untimely";
  choose t [ "Redirect" ];
  let redirect_id = (top t).stack_id in
  resolve_one t;
  choose t [ "Stack #" ^ Ids.Stack_item_id.to_string redirect_id ];
  I.resolve_all_stack t;
  assert (fizzled t "Counterspell" && Zone.equal original.zone Battlefield)
;;

let%test_unit "A redirect may choose a fresh object with the same card ID as the old \
               target"
  =
  let t = game () in
  let o = creature t "Same card" 2 in
  ping t o;
  blink t o;
  redirect t "Same card";
  I.resolve_all_stack t;
  assert (o.damage_marked = 1)
;;

let%test_unit "Ward counters a redirected ability, without targeting that ability" =
  let t = game () in
  let a = creature t "First" 2
  and b = opponent t Seat_1 "Face-down creature" in
  ping t a;
  redirect t "Face-down creature";
  let ward = top t in
  assert (String.is_substring ward.card_name ~substring:"Ward");
  I.resolve_all_stack t;
  assert (a.damage_marked = 0 && b.damage_marked = 0 && Option.is_none ward.target)
;;

let%test_unit "An optional ETB with a single candidate can decline to target it" =
  let t = game () in
  let gift = artifact t "Gift" in
  activate t (hand t "Loran of the Third Path") "Loran";
  resolve_one t;
  choose t [];
  let ability = (top t).card_name in
  I.resolve_all_stack t;
  assert ((not (fizzled t ability)) && Zone.equal gift.zone Battlefield)
;;

module Scenario = struct
  type kind =
    | Activated
    | Triggered
  [@@deriving enumerate, sexp_of]

  type response =
    | Remains
    | Leaves
    | Blinks
    | Phases
    | Shroud
    | Hexproof
    | Becomes_artifact
  [@@deriving enumerate, sexp_of]

  type t =
    { kind : kind
    ; before_redirects : response list
    ; final : response
    }
  [@@deriving sexp_of]

  let gen =
    let open Quickcheck.Generator.Let_syntax in
    let response = Quickcheck.Generator.of_list all_of_response in
    let%bind n = Int.gen_incl 0 3 in
    let%map kind = Quickcheck.Generator.of_list all_of_kind
    and before_redirects = Quickcheck.Generator.list_with_length n response
    and final = response in
    { kind; before_redirects; final }
  ;;

  (* Removing a response also removes the following redirect. Rebuild the objects and
     choose each target by name so every shrink still represents a legal play. *)
  let shrinker =
    let simpler = function
      | Remains -> Sequence.empty
      | Blinks -> Sequence.of_list [ Remains; Leaves ]
      | _ -> Sequence.singleton Remains
    in
    let history = List.quickcheck_shrinker (Quickcheck.Shrinker.create simpler) in
    Quickcheck.Shrinker.create (fun s ->
      Sequence.append
        (Sequence.map
           (Quickcheck.Shrinker.shrink history s.before_redirects)
           ~f:(fun before_redirects -> { s with before_redirects }))
        (Sequence.map (simpler s.final) ~f:(fun final -> { s with final })))
  ;;

  let run { kind; before_redirects; final } =
    let name = "Pinger" in
    let t =
      game
        ~defs:
          [ trigger
              name
              (Dsl.Trigger_event.enters Self)
              (Core (Deal_damage (Target (`Creature Object_filter.Any), Const 1)))
          ]
        ()
    in
    let victim i = opponent t Seat_1 (sprintf "Victim-%d" i) in
    let first = victim 0 in
    (match kind with
     | Activated -> ping t first
     | Triggered ->
       activate t (hand t name) name;
       resolve_one t;
       choose t [ Cr_object.physical_name first ]);
    let ability = (top t).card_name in
    let respond (o : Cr_object.t) = function
      | Remains -> ()
      | Leaves ->
        o.damage_marked <- 4;
        I.run_sbas_and_flush_triggers t
      | Blinks -> blink t o
      | Phases -> o.phased_out <- true
      | Hexproof -> give t o (Add_keyword Hexproof)
      | Shroud -> give t o (Add_keyword Shroud)
      | Becomes_artifact ->
        o.copy_of <- Some (Printed_characteristics.of_oracle (mk_card ~types:[ Artifact ] "Artifact"))
    in
    let objects =
      List.foldi before_redirects ~init:[ first ] ~f:(fun i objects response ->
        respond (List.hd_exn objects) response;
        let o = victim (i + 1) in
        redirect t (Cr_object.physical_name o);
        o :: objects)
    in
    respond (List.hd_exn objects) final;
    I.resolve_all_stack t;
    Cr_engine.invariant t;
    let legal =
      match final with
      | Remains -> true
      | _ -> false
    in
    [%test_eq: bool] (fizzled t ability) (not legal);
    List.iteri objects ~f:(fun i o ->
      [%test_eq: int] o.damage_marked (Bool.to_int (i = 0 && legal)))
  ;;
end

let%test_unit "Each redirect replaces the target and locks that object's current identity"
  =
  Quickcheck.test
    Scenario.gen
    ~seed:(`Deterministic "ability target histories")
    ~trials:120
    ~shrinker:Scenario.shrinker
    ~sexp_of:Scenario.sexp_of_t
    ~f:Scenario.run
;;

let%test_unit "CR 603.3d — no optional Falcon choice when no opponent can be targeted" =
  let t = game () in
  eliminated t Seat_2;
  eliminated t Seat_3;
  protect t "Dawn's Truce";
  falcon t;
  assert (List.is_empty (I.stack_entries t) && Option.is_none (I.pending_prompt t))
;;

let%test_unit "A pending mandatory trigger loses all choices if the candidates' owners \
               leave"
  =
  let t = game () in
  ignore
    (I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "First")
     : Cr_object.t);
  ignore
    (I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "Second")
     : Cr_object.t);
  activate t (hand t "Witch Enchanter") "Witch";
  resolve_one t;
  assert (List.length (I.stack_entries t) = 1);
  eliminated t Seat_1;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  assert (List.is_empty (I.stack_entries t))
;;

let%test_unit "A departed source does not cancel an independent targeted trigger" =
  let t = game () in
  let victim =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "Victim")
  in
  let witch = hand t "Witch Enchanter" in
  activate t witch "Witch";
  resolve_one t;
  cast_on t witch "Boomerang";
  I.resolve_all_stack t;
  assert (Zone.equal witch.zone Hand && Zone.equal victim.zone Graveyard)
;;

let%test_unit "CR 603.4 — Howling Mine must still be untapped on resolution" =
  let t = game () in
  let mine = artifact t "Howling Mine" in
  I.set_phase t ~active:Seat_0 Draw;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  assert (String.equal (top t).card_name "Howling Mine draw");
  let before = List.length (I.hand t Seat_0) in
  mine.tapped <- true;
  I.set_phase t ~active:Seat_0 Draw;
  I.resolve_all_stack t;
  assert (List.length (I.hand t Seat_0) = before)
;;

let%test_unit "CR 701.3d — a wearer blinking while attached leaves the Equipment behind" =
  let t = game () in
  let wearer = creature t "Wearer" 2
  and eq = artifact t "Grafted Wargear" in
  equip t eq wearer;
  let aura = put t (mk_card ~types:[ Enchantment ] "Sigil of Sleep") in
  I.attach_to t ~attachment_id:aura.id ~target_id:wearer.id;
  blink t wearer;
  assert (Option.is_none eq.attached_to && Zone.equal aura.zone Graveyard);
  assert (String.is_substring (top t).card_name ~substring:"sacrifice former wearer");
  I.resolve_all_stack t;
  assert (Zone.equal wearer.zone Battlefield)
;;

let%test_unit "CR 610.3b — phasing out Grasp does not end its exile duration" =
  let t = game () in
  let victim = opponent t Seat_1 "Victim" in
  let enchantment = hand t ~types:[ Enchantment ] "Grasp of Fate" in
  activate t enchantment "Grasp";
  resolve_one t;
  choose t [ "Victim" ];
  enchantment.phased_out <- true;
  I.resolve_all_stack t;
  assert (Zone.equal victim.zone Exile);
  enchantment.phased_out <- false;
  cast_on t enchantment "Boomerang";
  I.resolve_all_stack t;
  assert (Zone.equal victim.zone Battlefield)
;;

let%test_unit "A displayed trigger prompt cannot retain targets owned by a departed \
               player"
  =
  let t = game () in
  let place owner name =
    ignore
      (I.put_on_battlefield t ~owner (mk_card ~types:[ Artifact ] name) : Cr_object.t)
  in
  place Seat_1 "Departing";
  place Seat_2 "Remaining";
  activate t (hand t "Witch Enchanter") "Witch";
  resolve_one t;
  let current_choices () =
    match Cr_engine.advance t with
    | Needs_decision { prompt = Choose_options { options; _ }; _ } -> options
    | _ -> failwith "Expected target choice"
  in
  assert (List.length (current_choices ()) = 2);
  eliminated t Seat_1;
  let options = current_choices () in
  assert (
    List.length options = 1
    && String.is_substring (List.hd_exn options) ~substring:"Remaining");
  eliminated t Seat_2;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  assert (List.is_empty (I.stack_entries t))
;;

let%test_unit "CR 608.2h — Howling Mine uses its last tap state when it leaves" =
  List.iter [ true; false ] ~f:(fun tapped ->
    let t = game () in
    let mine = artifact t "Howling Mine" in
    I.set_phase t ~active:Seat_0 Draw;
    ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
    assert (String.equal (top t).card_name "Howling Mine draw");
    I.set_phase t ~active:Seat_0 Precombat_main;
    mine.tapped <- tapped;
    blink t mine;
    mine.tapped <- not tapped;
    let before = List.length (I.hand t Seat_0) in
    I.resolve_all_stack t;
    [%test_eq: int] (List.length (I.hand t Seat_0) - before) (Bool.to_int (not tapped)))
;;

let%test_unit "Bloodchief Ascension remembers the number of counters when it left" =
  List.iter [ true; false ] ~f:(fun remove ->
    let t = game () in
    let a = put t (mk_card ~types:[ Enchantment ] "Bloodchief Ascension") in
    Cr_object.add_counters a Quest 3;
    let victim = opponent t Seat_1 "Victim" in
    victim.damage_marked <- 4;
    I.run_sbas_and_flush_triggers t;
    assert (String.equal (top t).card_name "Bloodchief drain 2");
    if remove then ignore (Cr_object.remove_counters a Quest 1 : int);
    blink t a;
    I.resolve_all_stack t;
    [%test_eq: bool] (Option.is_some (I.pending_prompt t)) (not remove))
;;

let%test_unit "CR 702.2e, 702.15c — damage uses the original source's last abilities" =
  List.iter [ true; false ] ~f:(fun before ->
    let t = game () in
    let o = opponent t Seat_1 "Victim" in
    let source = creature t "Prodigal Pyromancer" 1 in
    activate t source "Deal 1" ~target:(target_of o);
    let grant () =
      give t source (Add_keyword Lifelink);
      give ~slot:1 t source (Add_keyword Deathtouch);
      assert (Evaluated_characteristics.has_keyword (eval t source) Lifelink);
      assert (Evaluated_characteristics.has_keyword (eval t source) Deathtouch)
    in
    if before then grant ();
    blink t source;
    if not before then grant ();
    I.resolve_all_stack t;
    [%test_eq: bool] (Zone.equal o.zone Graveyard) before;
    [%test_eq: int] (I.life t Seat_0) (40 + Bool.to_int before))
;;

let%test_unit "A blinked damage source cannot use its new Aura for the old activation" =
  let t = game () in
  let o = opponent t Seat_1 "Victim" in
  let source = creature t "Prodigal Pyromancer" 1 in
  activate t source "Deal 1" ~target:(Player Seat_1);
  blink t source;
  let aura = put t (mk_card ~types:[ Enchantment ] "Sigil of Sleep") in
  I.attach_to t ~attachment_id:aura.id ~target_id:source.id;
  I.resolve_all_stack t;
  assert (I.life t Seat_1 = 39 && Zone.equal o.zone Battlefield)
;;

let%test_unit "Lifelink uses the damage source's controller while targeting uses the \
               ability's"
  =
  let t = game () in
  let source = creature t "Prodigal Pyromancer" 1 in
  activate t source "Deal 1" ~target:(Player Seat_2);
  give t source (Add_keyword Lifelink);
  give ~slot:1 t source (Set_controller Seat_1);
  I.resolve_all_stack t;
  assert (I.life t Seat_0 = 40 && I.life t Seat_1 = 41 && I.life t Seat_2 = 39)
;;

let%test_unit "Metalwork Colossus cannot return a new graveyard object" =
  let t = game () in
  let col =
    I.put_in_graveyard
      t
      ~owner:Seat_0
      (mk_card ~types:[ Creature; Artifact ] "Metalwork Colossus")
  in
  let ruin = put t (mk_card ~types:[ Land ] "Buried Ruin") in
  List.iter [ "First"; "Second" ] ~f:(fun s -> ignore (artifact t s : Cr_object.t));
  activate t col "Return from GY";
  choose t [ "First"; "Second" ];
  let activation = top t in
  I.add_mana t Seat_0 Colorless 2;
  activate t ruin "Return artifact" ~target:(target_of col);
  resolve_one t;
  discard t col;
  I.resolve_all_stack t;
  assert (
    Zone.equal col.zone Graveyard
    && Option.is_none activation.target
    && not (fizzled t activation.card_name))
;;

let%test_unit "CR 400.7e and 603.7c — The Locust God follows only its first graveyard object" =
  List.iter [ `Pending; `Delayed; `Stay ] ~f:(fun when_ ->
    let t =
      game
        ~defs:
          [ spell
              "Recover creature"
              (Core
                 (Move_object
                    (From_graveyard (`Own_gy_permanent (Object_filter.Has_type Creature), `Hand))))
          ]
        ()
    in
    let god = creature t "The Locust God" 4 in
    god.damage_marked <- 5;
    I.run_sbas_and_flush_triggers t;
    assert (Zone.equal god.zone Graveyard);
    let return () =
      cast_on t god "Recover creature";
      resolve_one t;
      discard t god
    in
    (match when_ with
     | `Pending -> return ()
     | _ -> ());
    I.resolve_all_stack t;
    advance_to t End_step;
    I.set_phase t ~active:Seat_0 End_step;
    (match when_ with
     | `Delayed ->
       assert (String.is_substring (top t).card_name ~substring:"Locust God");
       return ()
     | _ -> ());
    I.resolve_all_stack t;
    [%test_eq: bool]
      (Zone.equal god.zone Hand)
      (match when_ with
       | `Stay -> true
       | _ -> false))
;;

let%test_unit "A blinked Top remains on the battlefield while its controller still draws" =
  let t = game () in
  let o = artifact t "Sensei's Divining Top" in
  activate t o "Draw and put Top";
  blink t o;
  let before = List.length (I.hand t Seat_0) in
  I.resolve_all_stack t;
  assert (Zone.equal o.zone Battlefield && List.length (I.hand t Seat_0) = before + 1)
;;

let%test_unit "A blinked creature or Vehicle cannot inherit an old self-modifying \
               activation"
  =
  List.iter [ `Heliod; `Frog; `Crew ] ~f:(fun kind ->
    let t = game () in
    let activate_old () =
      match kind with
      | `Heliod ->
        let o = creature t "Heliod, the Radiant Dawn" 4 in
        I.add_mana t Seat_0 Colorless 3;
        activate t o "Transform";
        o
      | `Frog ->
        let o = creature t "Psychic Frog" 1 in
        let names = [ "First"; "Second"; "Third" ] in
        List.iter names ~f:(fun name -> ignore (grave t Artifact name : Cr_object.t));
        activate t o "Exile 3";
        choose t names;
        o
      | `Crew ->
        let o = artifact t "Reckoner Bankbuster" in
        ignore (creature t "Driver" 4 : Cr_object.t);
        activate t o "Crew";
        choose t [ "Driver" ];
        o
    in
    let o = activate_old () in
    blink t o;
    I.resolve_all_stack t;
    let ev = eval t o in
    assert (
      match kind with
      | `Heliod -> String.equal ev.name "Heliod, the Radiant Dawn"
      | `Frog -> not (Evaluated_characteristics.has_keyword ev Flying)
      | `Crew -> not (Evaluated_characteristics.is_creature ev)))
;;

let%test_unit "Nature's Chosen loses a target that becomes only an enchantment" =
  let t = game () in
  let white = put t (mk_card ~colored:[ W ] ~power:2 ~toughness:3 "White creature") in
  let chosen = put t (mk_card ~types:[ Enchantment ] "Nature's Chosen") in
  I.attach_to t ~attachment_id:chosen.id ~target_id:white.id;
  let o = artifact t "Artifact" in
  o.tapped <- true;
  activate t chosen "Tap enchanted" ~target:(target_of o);
  let name = (top t).card_name in
  o.copy_of <- Some (Printed_characteristics.of_oracle (mk_card ~types:[ Enchantment ] "Enchantment"));
  I.resolve_all_stack t;
  assert (o.tapped && fizzled t name)
;;

let%test_unit "Reconnaissance rechecks whether its target is attacking" =
  let t = game () in
  let o = creature t "Attacker" 2 in
  let recon = put t (mk_card ~types:[ Enchantment ] "Reconnaissance") in
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action t (Declare_attackers [ { attacker = o.id; defender = Seat_1 } ]);
  let withdraw () = activate t recon "Remove from combat" ~target:(target_of o) in
  withdraw ();
  withdraw ();
  let name = (top t).card_name in
  resolve_one t;
  assert (List.is_empty (I.combat_attackers t));
  o.tapped <- true;
  I.resolve_all_stack t;
  assert (o.tapped && fizzled t name)
;;

let%test_unit "Bankbuster checks the counters left on the original Vehicle" =
  let t = game () in
  let bank = artifact t "Reckoner Bankbuster" in
  bank.counters <- Counter_kind.Map.singleton Charge 1;
  I.add_mana t Seat_0 Colorless 2;
  activate t bank "Remove charge";
  blink t bank;
  assert (Cr_object.counter_count bank Charge = 3);
  I.resolve_all_stack t;
  assert (List.count (I.battlefield t) ~f:(fun o -> o.is_token) = 2)
;;

let%test_unit "Descent uses its last counter count and cannot add counters to its \
               replacement"
  =
  let t = game () in
  let o = put t (mk_card ~types:[ Enchantment ] "Descent into Avernus") in
  Cr_object.add_counters o Descent 1;
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  I.set_phase t ~active:Seat_0 Upkeep;
  assert (String.equal (top t).card_name "Descent into Avernus");
  blink t o;
  I.resolve_all_stack t;
  assert (Cr_object.counter_count o Descent = 0 && I.life t Seat_0 = 39)
;;

let%test_unit "Lunar Convocation's two intervening conditions must be met as the step starts" =
  List.iter [ `Neither; `Gained; `Both ] ~f:(fun stage ->
    let t =
      game
        ~defs:
          [ spell "Gain" (Core (Gain_life (Controller, Const 1)))
          ; spell "Lose" (Core (Lose_life (Controller, Const 1)))
          ]
        ()
    in
    let cast name =
      activate t (instant t name) name;
      I.resolve_all_stack t
    in
    ignore (put t (mk_card ~types:[ Enchantment ] "Lunar Convocation") : Cr_object.t);
    let expected =
      match stage with
      | `Neither -> 0
      | `Gained ->
        cast "Gain";
        1
      | `Both ->
        cast "Gain";
        cast "Lose";
        2
    in
    advance_to t End_step;
    if expected > 1 then Cr_rules_test.order_triggers t Seat_0 expected;
    [%test_eq: int] (List.length (I.stack_entries t)) expected;
    I.set_phase t ~active:Seat_0 End_step;
    cast "Lose";
    [%test_eq: int] (I.life t Seat_1) (if expected > 0 then 39 else 40);
    [%test_eq: bool] (List.exists (I.battlefield t) ~f:(fun o -> o.is_token)) (expected = 2))
;;

let%test_unit "Sokratic Dialogue does not prevent damage from a returned attacker" =
  List.iter [ true; false ] ~f:(fun leaves ->
    let t = game () in
    let teacher = creature t "Sokrates, Athenian Teacher" 1 in
    let attacker = creature t "Attacker" 4 in
    activate t teacher "Sokratic Dialogue" ~target:(target_of attacker);
    I.resolve_all_stack t;
    if leaves then blink t attacker;
    attacker.summoning_sick <- false;
    advance_to t Declare_attackers;
    action t (Declare_attackers [ { attacker = attacker.id; defender = Seat_1 } ]);
    advance_to t End_combat;
    [%test_eq: int] (I.life t Seat_1) (if leaves then 36 else 40))
;;

let%test_unit "Yes Man can be redirected, but its reflexive trigger needs an actual \
               change"
  =
  List.iter [ true; false ] ~f:(fun already ->
    let t = game () in
    let o = creature t "Yes Man, Personal Securitron" 2 in
    activate t o "Donate Yes Man";
    choose t [ Seat.to_string Seat_1 ];
    redirect t (Seat.to_string Seat_2);
    if already then give t o (Set_controller Seat_2);
    let before = List.length (I.hand t Seat_0) in
    I.resolve_all_stack t;
    assert (Seat.equal o.controller Seat_2);
    [%test_eq: int] (List.length (I.hand t Seat_0) - before) (if already then 0 else 2))
;;

let%test_unit "CR 702.95e — a partner is unpaired before a blinked creature reenters" =
  List.iter [ true; false ] ~f:(fun blink_lookout ->
    let t = game () in
    let lookout = creature t "Tandem Lookout" 2
    and other = hand t "Partner" in
    play t other "Partner";
    choose t [ "Partner" ];
    assert (Option.is_some lookout.paired_with);
    blink t (if blink_lookout then lookout else other);
    assert (Option.is_none other.paired_with && Option.is_none lookout.paired_with);
    assert (List.length (I.stack_entries t) = 1);
    I.resolve_all_stack t;
    choose t [ "Partner" ];
    assert (Option.is_some lookout.paired_with))
;;

let%test_unit "Ghyrson cannot deal damage to a permanent that stopped being a creature" =
  let t = game () in
  ignore (creature t "Ghyrson Starn, Kelermorph" 3 : Cr_object.t);
  let victim = opponent t Seat_1 "Victim" in
  ping t victim;
  resolve_one t;
  assert (victim.damage_marked = 1);
  victim.copy_of <- Some (Printed_characteristics.of_oracle (mk_card ~types:[ Artifact ] "Artifact"));
  I.resolve_all_stack t;
  [%test_eq: int] victim.damage_marked 1
;;

let%test_unit "The untargeted enchanted creature comes from the Aura's last known \
               attachment"
  =
  List.iter [ true; false ] ~f:(fun blink_creature ->
    let t = game () in
    let o = creature t "Original" 1 in
    let aura = put t (mk_card ~types:[ Enchantment ] "Instill Energy") in
    I.attach_to t ~attachment_id:aura.id ~target_id:o.id;
    o.tapped <- true;
    activate t aura "Untap enchanted";
    cast_on t aura "Boomerang";
    resolve_one t;
    if blink_creature
    then (
      blink t o;
      o.tapped <- true);
    I.resolve_all_stack t;
    [%test_eq: bool] o.tapped blink_creature)
;;

let%test_unit "A player dealt damage still has hexproof from an opponent's trigger" =
  let name = "Follow-up" in
  let t =
    game
      ~defs:
        [ trigger
            name
            (Dsl.Trigger_event.damage ~kind:Noncombat (Controlled_by You) (Affected Opponent))
            (Core
               (Sequence
                  [ Require_target
                      (`Damageable
                        (Player_rel.Dealt_damage_this_turn, Object_filter.Dealt_damage_this_turn))
                  ; Draw (Controller, Const 1)
                  ]))
        ]
      ()
  in
  ignore (artifact t name : Cr_object.t);
  let source = creature t "Gelectrode" 1 in
  activate t source "Deal 1" ~target:(Player Seat_1);
  resolve_one t;
  assert (Option.equal Action.Target.equal (top t).target (Some (Player Seat_1)));
  protect t "Dawn's Truce";
  I.resolve_all_stack t;
  assert (fizzled t name)
;;

let%test_unit "An activated Gelectrode ping fails after a blink, but phasing out and \
               back preserves a target"
  =
  List.iter [ true; false ] ~f:(fun phase ->
    let t = game () in
    let source = creature t "Gelectrode" 1 in
    let victim = opponent t Seat_1 "Victim" in
    activate t source "Deal 1" ~target:(target_of victim);
    let name = (top t).card_name in
    if phase
    then (
      victim.phased_out <- true;
      I.run_sbas_and_flush_triggers t;
      victim.phased_out <- false)
    else (
      cast_on t victim "Blink";
      resolve_one t;
      choose t [ "Decline" ];
      resolve_one t);
    I.resolve_all_stack t;
    [%test_eq: bool] (fizzled t name) (not phase);
    [%test_eq: int] victim.damage_marked (Bool.to_int phase))
;;

let%test_unit "Witch of the Moors distinguishes zero targets from one lost target" =
  List.iter [ true; false ] ~f:(fun choose_card ->
    let t = game ~defs:[ spell "Gain" (Core (Gain_life (Controller, Const 1))) ] () in
    ignore (creature t "Witch of the Moors" 4 : Cr_object.t);
    let o = opponent t Seat_1 "Sacrifice"
    and card = grave t Creature "Chosen" in
    play t (instant t "Gain") "Gain";
    advance_to t End_step;
    choose t (if choose_card then [ "Chosen" ] else []);
    let name = (top t).card_name in
    if choose_card
    then (
      cast_on t card "Revive";
      resolve_one t);
    I.resolve_all_stack t;
    if not choose_card then answer t Seat_1 [ "Sacrifice" ];
    [%test_eq: bool] (fizzled t name) choose_card;
    [%test_eq: bool] (Zone.equal o.zone Battlefield) choose_card)
;;

let%test_unit "CR 608.2a — Golbez checks its intervening condition before its target" =
  let t = game () in
  ignore (creature t "Golbez, Crystal Collector" 3 : Cr_object.t);
  let a = artifact t "Movable" in
  List.iter [ "First"; "Second"; "Third" ] ~f:(fun name ->
    ignore (artifact t name : Cr_object.t));
  let card = grave t Creature "Chosen" in
  advance_to t End_step;
  assert (Option.equal Action.Target.equal (top t).target (Some (target_of card)));
  I.set_phase t ~active:Seat_0 End_step;
  cast_on t a "Boomerang";
  resolve_one t;
  cast_on t card "Revive";
  resolve_one t;
  I.resolve_all_stack t;
  [%test_eq: string] (summary t "Golbez end step") "Intervening condition no longer met"
;;

let chip t =
  let chip =
    put t (mk_card ~types:[ Creature; Artifact ] ~power:0 ~toughness:4 "The Reality Chip")
  in
  I.add_mana t Seat_0 (Color U) 6;
  chip
;;

let%test_unit "CR 702.151a — a returned Chip is another creature for the old ability" =
  let t = game () in
  let chip = chip t
  and wearer = creature t "Wearer" 1 in
  assert (Option.is_none (find t chip "Reconfigure" ~target:(target_of chip)));
  activate t chip "Reconfigure" ~target:(target_of wearer);
  let name = (top t).card_name in
  blink t chip;
  redirect t "The Reality Chip";
  I.resolve_all_stack t;
  assert (Option.is_none chip.attached_to && not (fizzled t name))
;;

let%test_unit "CR 702.151b — an attached Chip is not a creature target until unattached" =
  let t = game () in
  let chip = chip t
  and wearer = creature t "Wearer" 1 in
  let pinger = creature t "Prodigal Pyromancer" 1 in
  play t chip "Reconfigure" ~target:(target_of wearer);
  assert (Option.is_some chip.attached_to);
  assert (Option.is_none (find t pinger "Deal 1" ~target:(target_of chip)));
  play t chip "Unattach";
  assert (Option.is_none chip.attached_to);
  assert (Option.is_some (find t pinger "Deal 1" ~target:(target_of chip)))
;;

let%test_unit "CR 301.5c — a creature Equipment's legal equip target does not permit \
               attachment"
  =
  List.iter [ true; false ] ~f:(fun self ->
    let t = game () in
    let eq =
      put
        t
        (mk_card ~types:[ Creature; Artifact ] ~power:1 ~toughness:3 "Grafted Wargear")
    in
    let o = if self then eq else creature t "Other" 1 in
    activate t eq "Equip" ~target:(target_of o);
    let name = (top t).card_name in
    I.resolve_all_stack t;
    assert ((not (fizzled t name)) && Option.is_none eq.attached_to))
;;

let%test_unit "A donation prompt cannot offer a recipient who has left the game" =
  let t = game () in
  let gift = artifact t "Gift" in
  zedruu t gift;
  eliminated t Seat_1;
  (match I.pending_prompt t with
   | Some (_, Choose_options { options; _ }) ->
     [%test_eq: string list] options (List.map [ Seat.Seat_2; Seat_3 ] ~f:Seat.to_string)
   | _ -> failwith "Expected updated player targets");
  choose t [ Seat.to_string Seat_2 ];
  I.resolve_all_stack t;
  assert (Seat.equal gift.controller Seat_2)
;;
