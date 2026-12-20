open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

let put t ?(owner = Seat.Seat_0) name = I.put_on_battlefield t ~owner (from_catalog name)
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let mana t n = I.add_mana t Seat_0 Colorless n
let colored t c n = I.add_mana t Seat_0 (Color c) n

let tokens t kind =
  List.filter (I.battlefield t) ~f:(fun obj ->
    obj.is_token && Evaluated_characteristics.has_creature_type (A.eval t obj) kind)
;;

let expect_tokens t kind n = [%test_eq: int] n (List.length (tokens t kind))
let refresh t = I.set_phase t ~active:Seat_0 Precombat_main
let life t = List.map (I.seats t) ~f:(I.life t)

let%test_unit "Slimefoot sees each controlled Saproling die with it, including nontokens" =
  let t = engine () in
  let slimefoot = put t "Slimefoot, the Stowaway" in
  mana t 4;
  A.activate t slimefoot "Create a Saproling";
  settle t;
  expect_tokens t "Saproling" 1;
  let sap = List.hd_exn (tokens t "Saproling") in
  [%test_eq: int] 1 (A.power t sap);
  [%test_eq: Card.Color.t list] [ G ] (A.eval t sap).colors;
  ignore (put t "Shroofus Sproutsire" : Cr_object.t);
  ignore (put t ~owner:Seat_1 "Shroofus Sproutsire" : Cr_object.t);
  ignore (put t "Sporecrown Thallid" : Cr_object.t);
  [%test_eq: int] 2 (A.power t sap);
  let wipe = hand t "Fumigate" in
  mana t 3;
  colored t W 2;
  refresh t;
  cast t Seat_0 wipe;
  ignore (until t (Fn.const false) : Seat.t * Action.Prompt_kind.t);
  Cr_rules_test.order_graveyard t Seat_0 3;
  Cr_rules_test.order_triggers t Seat_0 2;
  settle t;
  [%test_eq: Zone.t] Graveyard slimefoot.zone;
  expect_tokens t "Saproling" 0;
  [%test_eq: int list] [ 47; 38; 38; 38 ] (life t)
;;

let%test_unit "Saproling Migration uses kicker, Nemata sacrifices only Saprolings and \
               Slimefoot deals damage"
  =
  let t = engine () in
  let nemata = put t "Nemata, Grove Guardian" in
  ignore (put t "Slimefoot, the Stowaway" : Cr_object.t);
  assert (Option.is_none (A.find t nemata "Sacrifice a Saproling"));
  I.set_phase t ~active:Seat_0 Precombat_main;
  let migration = hand t "Saproling Migration" in
  mana t 5;
  colored t G 1;
  A.activate t migration "Kicked";
  settle t;
  expect_tokens t "Saproling" 4;
  A.activate t nemata "Sacrifice a Saproling";
  (match decision t with
   | Seat_0, Choose_options { options; _ } ->
     [%test_eq: int] 4 (List.length options);
     act t Seat_0 (Choose_option_indices [ 1 ])
   | _, prompt -> raise_s [%message "Select a Saproling" (prompt : Action.Prompt_kind.t)]);
  settle t;
  expect_tokens t "Saproling" 3;
  List.iter (tokens t "Saproling") ~f:(fun sap -> [%test_eq: int] 2 (A.power t sap));
  [%test_eq: int list] [ 41; 39; 39; 39 ] (life t)
;;

let%test_unit "Seedborn Muse refuels Slimefoot each opposing turn while Unwinding Clock \
               only untaps artifacts"
  =
  let t = engine () in
  ignore (put t "Seedborn Muse" : Cr_object.t);
  let slimefoot = put t "Slimefoot, the Stowaway" in
  let lands = List.init 4 ~f:(fun _ -> put t "Forest") in
  ignore (put t ~owner:Seat_1 "Unwinding Clock" : Cr_object.t);
  let rock = put t ~owner:Seat_1 "Thran Dynamo" in
  let wastes = put t ~owner:Seat_1 "Wastes" in
  let other = put t ~owner:Seat_3 "Swamp" in
  let tap (card : Cr_object.t) = card.tapped <- true in
  List.iter (rock :: wastes :: other :: lands) ~f:tap;
  List.iteri [ Seat.Seat_2; Seat_3 ] ~f:(fun index active ->
    I.set_phase t ~active Untap;
    ignore (priority t active : Action.Legal_choice.t list);
    assert ((not rock.tapped) && wastes.tapped);
    [%test_eq: bool] (index = 0) other.tapped;
    assert (List.for_all lands ~f:(fun o -> not o.tapped));
    pass t active;
    if Seat.equal active Seat_2
    then (
      ignore (priority t Seat_3 : Action.Legal_choice.t list);
      pass t Seat_3);
    A.activate t slimefoot "Create a Saproling";
    settle t;
    assert (List.for_all lands ~f:(fun o -> o.tapped));
    expect_tokens t "Saproling" (index + 1);
    tap rock)
;;

let%test_unit "Field of the Dead counts distinct names, Wastes has no basic land subtype" =
  let t = engine () in
  let wastes = put t "Wastes" in
  assert (A.eval t wastes).is_basic;
  [%test_eq: Subtype.t list] [] (A.eval t wastes).subtypes;
  List.iter
    [ "Wastes"; "Snow-Covered Wastes"; "Forest"; "Swamp"; "Mountain"; "Island" ]
    ~f:(fun s -> ignore (put t s : Cr_object.t));
  let field = hand t "Field of the Dead" in
  let index =
    Cr_rules_test.find_choice_idx (priority t Seat_0) ~f:(function
      | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id field.id
      | _ -> false)
    |> Option.value_exn
  in
  act t Seat_0 (Choose_legal_index { index; mana_constraint = None });
  settle t;
  assert field.tapped;
  expect_tokens t "Zombie" 1;
  [%test_eq: Card.Color.t list] [ B ] (A.eval t (List.hd_exn (tokens t "Zombie"))).colors
;;

let%test_unit "Monk tokens have real prowess, and multiple entrants trigger Tocasia's \
               Welcome once"
  =
  let t = engine () in
  let mentor = put t "Monastery Mentor" in
  ignore (put t "Tocasia's Welcome" : Cr_object.t);
  let before = List.length (I.hand t Seat_0) in
  let spell = hand t "Raise the Alarm" in
  mana t 1;
  colored t W 1;
  cast t Seat_0 spell;
  Cr_rules_test.order_triggers t Seat_0 2;
  settle t;
  expect_tokens t "Monk" 1;
  expect_tokens t "Soldier" 2;
  [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0));
  let monk = List.hd_exn (tokens t "Monk") in
  [%test_eq: int] 1 (A.power t monk);
  [%test_eq: int] 3 (A.power t mentor);
  let second = hand t "Sol Ring" in
  mana t 1;
  refresh t;
  cast t Seat_0 second;
  Cr_rules_test.order_triggers t Seat_0 3;
  settle t;
  [%test_eq: int] 2 (A.power t monk);
  [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0))
;;

let%test_unit "After a Disk sweep each artifact token has its own keyword" =
  List.iter
    [ "Wurmcoil Engine", "Wurm", [ Cr_keyword.Lifelink; Deathtouch ]
    ; "Triplicate Titan", "Golem", [ Flying; Vigilance; Trample ]
    ]
    ~f:(fun (name, kind, keywords) ->
      let t = engine () in
      ignore (put t name : Cr_object.t);
      let disk = hand t "Nevinyrral's Disk" in
      mana t 5;
      cast t Seat_0 disk;
      settle t;
      assert disk.tapped;
      disk.tapped <- false;
      refresh t;
      A.activate t disk "Destroy all";
      ignore (until t (Fn.const false) : Seat.t * Action.Prompt_kind.t);
      Cr_rules_test.order_graveyard t Seat_0 2;
      settle t;
      let created = tokens t kind in
      [%test_eq: int] (List.length keywords) (List.length created);
      let assigned =
        List.map created ~f:(fun obj ->
          let ev = A.eval t obj in
          assert (Evaluated_characteristics.is_artifact ev);
          [%test_eq: int] 3 (A.power t obj);
          List.filter keywords ~f:(Evaluated_characteristics.has_keyword ev)
          |> Generated_token_test.only)
      in
      [%test_eq: Cr_keyword.t list]
        (List.sort keywords ~compare:Cr_keyword.compare)
        (List.sort assigned ~compare:Cr_keyword.compare))
;;

let choose = Investigation_test.choose
let top t name = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog name)
let take_action t = act t Seat_0
let stack_size t = List.length (I.stack_entries t)

let%test_unit "Three Saprolings with Slimefoot, Bastion and Seer produce three separate \
               scries and six life"
  =
  let t = engine () in
  ignore (put t "Slimefoot, the Stowaway" : Cr_object.t);
  ignore (put t "Bastion of Remembrance" : Cr_object.t);
  let seer = put t "Viscera Seer" in
  let swarm = hand t "Spore Swarm" in
  colored t G 1;
  mana t 3;
  cast t Seat_0 swarm;
  settle t;
  let look = top t "Forest" in
  for i = 1 to 3 do
    A.activate t seer "Scry 1";
    choose t [ "Saproling" ];
    Cr_rules_test.order_triggers t Seat_0 2;
    let options, lo, hi = Investigation_test.options t in
    [%test_eq: int * int] (0, 1) (lo, hi);
    assert (String.is_substring (List.hd_exn options) ~substring:"Forest");
    take_action t (Choose_option_indices (if i = 3 then [ 0 ] else []));
    settle t;
    expect_tokens t "Saproling" (3 - i);
    [%test_eq: int list]
      [ 40 + (i * 2); 40 - (i * 2); 40 - (i * 2); 40 - (i * 2) ]
      (life t)
  done;
  [%test_eq: Ids.Card_instance_id.t] look.id (List.last_exn (I.library t Seat_0)).id
;;

let%test_unit "Fresh and tapped Spawn can each be sacrificed for exactly one colorless \
               mana"
  =
  let t = engine () in
  let invader = hand t "Nest Invader" in
  colored t G 1;
  mana t 1;
  cast t Seat_0 invader;
  settle t;
  let spawn = List.hd_exn (tokens t "Spawn") in
  assert (Evaluated_characteristics.has_creature_type (A.eval t spawn) "Eldrazi");
  spawn.tapped <- true;
  let herald = hand t "It That Heralds the End" in
  colored t G 1;
  refresh t;
  cast t Seat_0 herald;
  settle t;
  expect_tokens t "Spawn" 0;
  [%test_eq: Zone.t] Battlefield herald.zone;
  [%test_eq: int] 2 (A.power t invader);
  let drone = hand t "Blisterpod" in
  refresh t;
  assert (Option.is_none (cast_index (priority t Seat_0) drone));
  colored t G 1;
  refresh t;
  cast t Seat_0 drone;
  settle t;
  [%test_eq: Card.Color.t list] [] (A.eval t drone).colors;
  [%test_eq: int] 2 (A.power t drone)
;;

let sifter_scion t =
  let sifter = hand t "Catacomb Sifter" in
  colored t B 1;
  colored t G 1;
  mana t 1;
  cast t Seat_0 sifter;
  settle t;
  List.hd_exn (tokens t "Scion")
;;

let%test_unit "A Scion can dodge exile at priority, add mana immediately and trigger \
               Catacomb Sifter"
  =
  let t = engine () in
  let scion = sifter_scion t in
  assert scion.summoning_sick;
  scion.tapped <- true;
  let victim = put t ~owner:Seat_1 "Llanowar Elves" in
  let swords = Investigation_test.hand ~owner:Seat_1 t "Swords to Plowshares" in
  I.add_mana t Seat_1 (Color W) 1;
  I.set_hold_priority t Seat_0 false;
  I.set_phase t ~active:Seat_1 Precombat_main;
  cast t Seat_1 swords ~target:(Permanent scion.id);
  ignore
    (until t (fun () -> Seat.equal Seat_0 (I.priority_seat t))
     : Seat.t * Action.Prompt_kind.t);
  A.activate t scion "Sacrifice: Add {C}";
  [%test_eq: int] 1 (Mana_pool.get (I.mana_pool t Seat_0) Colorless);
  [%test_eq: int] 2 (stack_size t);
  assert (String.is_substring (List.hd_exn (I.stack_labels t)) ~substring:"Scry 1");
  expect_tokens t "Scion" 0;
  I.set_hold_priority t Seat_0 true;
  choose t [];
  settle t;
  [%test_eq: int] 40 (I.life t Seat_0);
  [%test_eq: Zone.t] Graveyard swords.zone;
  (* The colorless mana survives the other resolutions in this step. *)
  let contortion = hand t "Spatial Contortion" in
  colored t G 1;
  ignore
    (until t (fun () -> Seat.equal Seat_0 (I.priority_seat t))
     : Seat.t * Action.Prompt_kind.t);
  cast t Seat_0 contortion ~target:(Permanent victim.id);
  settle t;
  [%test_eq: Zone.t] Graveyard victim.zone;
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0))
;;

let%test_unit "Sacrificing a Scion under Rest in Peace makes mana but no death trigger" =
  let t = engine () in
  let scion = sifter_scion t in
  ignore (put t ~owner:Seat_1 "Rest in Peace" : Cr_object.t);
  refresh t;
  A.activate t scion "Sacrifice: Add {C}";
  [%test_eq: int] 1 (Mana_pool.get (I.mana_pool t Seat_0) Colorless);
  [%test_eq: int] 0 (stack_size t);
  expect_tokens t "Scion" 0
;;

let%test_unit "Dress Down removes the voluntary Scion ability and its automatic payment \
               together"
  =
  let t = engine () in
  let scion = sifter_scion t in
  let copy = put t "Eldrazi Devastator" in
  copy.copy_of <- Some (Cr_object.current_face scion);
  refresh t;
  let check n =
    [%test_eq: int] n (I.open_mana_sources t Seat_0);
    List.iter [ scion; copy ] ~f:(fun o ->
      [%test_eq: bool] (n > 0) (Option.is_some (A.find t o "Sacrifice: Add")))
  in
  check 2;
  ignore (put t "Dress Down" : Cr_object.t);
  refresh t;
  check 0
;;

let%test_unit "Only a mana sacrifice available preserves quiet auto-passes and respects \
               Hold Priority"
  =
  let t = engine () in
  let scion = sifter_scion t in
  I.set_hold_priority t Seat_0 false;
  refresh t;
  assert (Option.is_some (A.find t scion "Sacrifice: Add"));
  List.iter [ false; true ] ~f:(fun hold ->
    I.set_hold_priority t Seat_0 hold;
    I.set_phase t ~active:Seat_1 Upkeep;
    List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
      ignore (priority t seat : Action.Legal_choice.t list);
      pass t seat);
    if hold
    then assert (Option.is_some (A.find t scion "Sacrifice: Add"))
    else (
      ignore (priority t Seat_1 : Action.Legal_choice.t list);
      [%test_eq: Phase.t] Draw (I.phase t)))
;;

let%test_unit "Devoid changes spells, colorless costs and All Is Dust, preserving green \
               Spawn makers' color"
  =
  let t = engine () in
  ignore (put t "Herald of Kozilek" : Cr_object.t);
  ignore (put t "Glaring Fleshraker" : Cr_object.t);
  let colored_creature = put t "Nest Invader" in
  let drone = hand t "Scion Summoner" in
  colored t G 1;
  mana t 1;
  cast t Seat_0 drone;
  ignore (until t (Fn.const false) : Seat.t * Action.Prompt_kind.t);
  Cr_rules_test.order_triggers t Seat_0 2;
  settle t;
  expect_tokens t "Spawn" 1;
  expect_tokens t "Scion" 1;
  [%test_eq: int list] [ 40; 37; 37; 37 ] (life t);
  let dust = hand t "All Is Dust" in
  mana t 6;
  refresh t;
  cast t Seat_0 dust;
  settle t;
  [%test_eq: Zone.t] Graveyard colored_creature.zone;
  [%test_eq: Zone.t] Battlefield drone.zone;
  expect_tokens t "Spawn" 2;
  [%test_eq: int list] [ 40; 36; 36; 36 ] (life t)
;;

let zhulodok = "Zhulodok, Void Gorger"
let silverquill = "Silverquill, the Disputant"

let double_cascade t name amount =
  ignore (put t zhulodok : Cr_object.t);
  let spell = hand t name in
  mana t amount;
  cast t Seat_0 spell;
  Cr_rules_test.order_triggers t Seat_0 2;
  [%test_eq: int] 3 (stack_size t);
  spell
;;

let%test_unit "Zhulodok's first hit resolves before cascade two and a seven from exile \
               does not cascade"
  =
  let t = engine () in
  let under = top t "Swamp" in
  let hit2 = top t "Sol Ring" in
  let hit1 = top t "Sire of Seven Deaths" in
  let equal = top t "Ulamog's Crusher" in
  let skipped_land = top t "Wastes" in
  let original = double_cascade t "Eldrazi Devastator" 8 in
  choose t [ "Cast Sire of Seven Deaths" ];
  [%test_eq: Zone.t] Stack hit1.zone;
  [%test_eq: int] 3 (stack_size t);
  [%test_eq: Zone.t] Library skipped_land.zone;
  [%test_eq: Zone.t] Library equal.zone;
  choose t [ "Cast Sol Ring" ];
  [%test_eq: Zone.t] Battlefield hit1.zone;
  [%test_eq: Zone.t] Stack original.zone;
  settle t;
  [%test_eq: Zone.t] Battlefield original.zone;
  [%test_eq: Zone.t] Battlefield hit2.zone;
  let revealed =
    List.filter_map (Cr_engine.events t) ~f:(fun event ->
      match event.payload with
      | Stack_resolved { effect_summary; _ } ->
        String.chop_prefix effect_summary ~prefix:"Exiled "
      | _ -> None)
  in
  [%test_eq: string list]
    [ "Wastes, Ulamog's Crusher, Sire of Seven Deaths"; "Sol Ring" ]
    revealed;
  let library = I.library t Seat_0 in
  [%test_eq: Ids.Card_instance_id.t] under.id (List.hd_exn library).id;
  let ids cards =
    List.map cards ~f:(fun (o : Cr_object.t) -> o.id)
    |> List.sort ~compare:Ids.Card_instance_id.compare
  in
  [%test_eq: Ids.Card_instance_id.t list]
    (ids [ skipped_land; equal ])
    (ids (List.take (List.rev library) 2))
;;

let%test_unit "Between cascades, Top can draw the next card and become the second hit" =
  let t = engine () in
  let sensei = put t "Sensei's Divining Top" in
  let under = top t "Wastes" in
  let draw = top t "Triplicate Titan" in
  let rock = top t "Mind Stone" in
  let original = double_cascade t "Sire of Seven Deaths" 7 in
  choose t [ "Cast Mind Stone" ];
  ignore
    (until t (fun () ->
       Zone.equal rock.zone Battlefield && Seat.equal Seat_0 (I.priority_seat t))
     : Seat.t * Action.Prompt_kind.t);
  [%test_eq: int] 2 (stack_size t);
  A.activate t sensei "Draw and put Top";
  choose t [ "Cast Sensei's Divining Top" ];
  [%test_eq: Zone.t] Hand draw.zone;
  [%test_eq: Zone.t] Stack sensei.zone;
  [%test_eq: Zone.t] Stack original.zone;
  settle t;
  [%test_eq: Zone.t] Battlefield sensei.zone;
  [%test_eq: Zone.t] Battlefield original.zone;
  [%test_eq: Ids.Card_instance_id.t] under.id (List.hd_exn (I.library t Seat_0)).id
;;

let%test_unit "Forge and an artifact discount let Top draw and be recast one card at a \
               time"
  =
  List.iter [ "Foundry Inspector"; "Jhoira's Familiar" ] ~f:(fun reducer ->
    let t = engine () in
    ignore (put t "Mystic Forge" : Cr_object.t);
    ignore (put t reducer : Cr_object.t);
    let sensei = put t "Sensei's Divining Top" in
    let second = top t "Sire of Seven Deaths" in
    let first = top t "Wastes" in
    List.iter [ first; second ] ~f:(fun (draw : Cr_object.t) ->
      A.activate t sensei "Draw and put Top";
      settle t;
      [%test_eq: Zone.t] Hand draw.zone;
      [%test_eq: Zone.t] Library sensei.zone;
      [%test_eq: Ids.Card_instance_id.t]
        sensei.id
        (Option.value_exn (I.visible_library_top t Seat_0)).id;
      assert (Option.is_none (I.revealed_library_top t Seat_0));
      cast t Seat_0 sensei;
      [%test_eq: int] 1 (stack_size t);
      settle t;
      [%test_eq: Zone.t] Battlefield sensei.zone;
      assert (not sensei.tapped)))
;;

let%test_unit "Both cascade triggers survive a counterspell on the original Eldrazi" =
  let t = engine () in
  let rock = top t "Sol Ring" in
  let draw = top t "Wastes" in
  let drone = top t "Skyscanner" in
  let counter = Investigation_test.hand ~owner:Seat_1 t "Counterspell" in
  I.add_mana t Seat_1 (Color U) 2;
  let original = double_cascade t "Eldrazi Devastator" 8 in
  let original_id = (List.last_exn (I.stack_entries t)).stack_id in
  Ability_target_test.pass t;
  cast t Seat_1 ~target:(Stack_item original_id) counter;
  choose t [ "Cast Skyscanner" ];
  [%test_eq: Zone.t] Graveyard original.zone;
  choose t [ "Cast Sol Ring" ];
  settle t;
  [%test_eq: Zone.t] Battlefield drone.zone;
  [%test_eq: Zone.t] Hand draw.zone;
  [%test_eq: Zone.t] Battlefield rock.zone
;;

let%test_unit "Zhulodok uses mana value before reductions, returns a declined hit and \
               offers no land"
  =
  let t = engine () in
  ignore (put t "It That Heralds the End" : Cr_object.t);
  let next = top t "Sol Ring" in
  let declined = top t "Arcane Signet" in
  let skipped_land = top t "Island" in
  let original = double_cascade t "Sire of Seven Deaths" 6 in
  choose t [ "Decline" ];
  choose t [ "Cast Sol Ring" ];
  settle t;
  [%test_eq: Zone.t] Battlefield original.zone;
  [%test_eq: Zone.t] Battlefield next.zone;
  [%test_eq: Zone.t] Library declined.zone;
  [%test_eq: Zone.t] Library skipped_land.zone;
  [%test_eq: int] 0 (List.length (I.exile t Seat_0))
;;

let%test_unit "Zhulodok excludes sixes, colored spells and large spells cast from the \
               library"
  =
  List.iter [ `Small; `Colored; `Library ] ~f:(fun source ->
    let t = engine () in
    ignore (put t zhulodok : Cr_object.t);
    let spell =
      match source with
      | `Small -> hand t "Wurmcoil Engine"
      | `Colored ->
        colored t G 3;
        hand t "Craterhoof Behemoth"
      | `Library ->
        ignore (put t "Mystic Forge" : Cr_object.t);
        top t "Eldrazi Devastator"
    in
    mana t 9;
    cast t Seat_0 spell;
    [%test_eq: int] 1 (stack_size t);
    settle t;
    [%test_eq: Zone.t] Battlefield spell.zone)
;;

let%test_unit "Zhulodok counts announced X, while a free cascade hit with X uses zero" =
  let open Cr_card_dsl in
  let name = "Variable colorless artifact" in
  let def =
    { (Card_def.default ~name ~coverage:Full) with
      mana_cost_override = Some (Cr_mana_cost.make ~x_count:1 [])
    }
  in
  List.iter [ 6; 7 ] ~f:(fun x ->
    let t = engine ~extra_defs:(String.Map.singleton name def) () in
    ignore (put t zhulodok : Cr_object.t);
    let second = top t "Sol Ring" in
    let hit = top t "Exsanguinate" in
    let card =
      I.put_in_hand t ~owner:Seat_0 (Cr_rules_test.mk_card ~types:[ Artifact ] name)
    in
    mana t 9;
    cast t Seat_0 card;
    choose t [ sprintf "X = %d" x ];
    if x = 7
    then (
      Cr_rules_test.order_triggers t Seat_0 2;
      choose t [ "Cast Exsanguinate" ];
      Stack_announcement_test.check t "Exsanguinate" [ "X = 0" ];
      choose t [ "Cast Sol Ring" ]);
    settle t;
    [%test_eq: Zone.t] Battlefield card.zone;
    [%test_eq: Zone.t] (if x = 7 then Graveyard else Library) hit.zone;
    [%test_eq: Zone.t] (if x = 7 then Battlefield else Library) second.zone;
    [%test_eq: int list] [ 40; 40; 40; 40 ] (life t))
;;

let%test_unit "Silverquill allows declining casualty with one creature, or sacrificing \
               itself and copying X"
  =
  List.iter [ false; true ] ~f:(fun pay ->
    let t = engine () in
    let dragon = put t silverquill in
    let spell = hand t "Exsanguinate" in
    colored t B 2;
    mana t 3;
    cast t Seat_0 spell;
    choose t [ "X = 3" ];
    let options, min, max = Investigation_test.options t in
    [%test_eq: int * int * int] (0, 1, 1) (min, max, List.length options);
    take_action t (Choose_option_indices (if pay then [ 0 ] else []));
    [%test_eq: int] (if pay then 2 else 1) (stack_size t);
    settle t;
    [%test_eq: Zone.t] (if pay then Graveyard else Battlefield) dragon.zone;
    [%test_eq: int list] (if pay then [ 58; 34; 34; 34 ] else [ 49; 37; 37; 37 ]) (life t))
;;

let%test_unit "Silverquill can convoke Hour of Reckoning before it pays the casualty cost"
  =
  let t = engine () in
  let dragon = put t silverquill in
  let other = put t ~owner:Seat_1 "Eldrazi Devastator" in
  let hour = hand t "Hour of Reckoning" in
  mana t 4;
  colored t W 2;
  (* Only the dragon can cover the third white pip. CR 601.2h allows this tap before the
     same creature is sacrificed. *)
  cast t Seat_0 hour;
  choose t [ silverquill ];
  [%test_eq: Zone.t] Graveyard dragon.zone;
  [%test_eq: int] 2 (stack_size t);
  [%test_eq: int] 0 (I.open_mana_sources t Seat_0);
  settle t;
  [%test_eq: Zone.t] Graveyard other.zone;
  [%test_eq: Zone.t] Graveyard hour.zone
;;

let%test_unit "A copied Debt to the Deathless for three costs seven and drains twelve \
               per opponent"
  =
  let t = engine () in
  ignore (put t silverquill : Cr_object.t);
  let token_spell = hand t "Raise the Alarm" in
  colored t W 2;
  cast t Seat_0 token_spell;
  choose t [];
  settle t;
  let debt = hand t "Debt to the Deathless" in
  colored t W 2;
  colored t B 2;
  mana t 3;
  refresh t;
  cast t Seat_0 debt;
  choose t [ "X = 3" ];
  choose t [ "Soldier" ];
  settle t;
  expect_tokens t "Soldier" 1;
  [%test_eq: int list] [ 76; 28; 28; 28 ] (life t)
;;

let%test_unit "Casualty uses current power, keeps opponents' creatures out, and lets a \
               copy retarget"
  =
  let t = engine () in
  ignore (put t silverquill : Cr_object.t);
  let victim = put t "Llanowar Elves" in
  let first = put t ~owner:Seat_1 "Sire of Stagnation" in
  let second = put t ~owner:Seat_2 "Eldrazi Devastator" in
  let swords = hand t "Swords to Plowshares" in
  colored t W 1;
  cast ~target:(Permanent first.id) t Seat_0 swords;
  let options, _, _ = Investigation_test.options t in
  [%test_eq: int] 2 (List.length options);
  choose t [ "Llanowar Elves" ];
  choose t [ "Eldrazi Devastator" ];
  settle t;
  [%test_eq: Zone.t] Graveyard victim.zone;
  [%test_eq: Zone.t] Exile first.zone;
  [%test_eq: Zone.t] Exile second.zone;
  [%test_eq: int list] [ 40; 45; 48; 40 ] (life t)
;;

let%test_unit "An opposing Sire of Seven Deaths wards the retargeted copy without \
               protecting the original target"
  =
  List.iter [ true; false ] ~f:(fun pay ->
    let t = engine () in
    ignore (put t silverquill : Cr_object.t);
    ignore (put t "Resolute Reinforcements" : Cr_object.t);
    let first = put t ~owner:Seat_1 "Eldrazi Devastator" in
    let sire = put t ~owner:Seat_2 "Sire of Seven Deaths" in
    let swords = hand t "Swords to Plowshares" in
    colored t W 1;
    cast ~target:(Permanent first.id) t Seat_0 swords;
    choose t [ "Resolute Reinforcements" ];
    choose t [ "Sire of Seven Deaths" ];
    choose t [ (if pay then "Pay 7 life" else "Decline") ];
    settle t;
    [%test_eq: Zone.t] Exile first.zone;
    [%test_eq: Zone.t] (if pay then Exile else Battlefield) sire.zone;
    [%test_eq: int list] (if pay then [ 33; 48; 47; 40 ] else [ 40; 48; 40; 40 ]) (life t))
;;

let%test_unit "Casualty checks current power and a paid copy survives a countered \
               original"
  =
  let t = engine () in
  ignore (put t silverquill : Cr_object.t);
  let crawler = put t "Hedron Crawler" in
  let alarm = hand t "Raise the Alarm" in
  let second = hand t "Raise the Alarm" in
  let counter = Investigation_test.hand ~owner:Seat_1 t "Counterspell" in
  I.add_mana t Seat_1 (Color U) 2;
  colored t W 2;
  mana t 1;
  cast t Seat_0 alarm;
  let options, _, _ = Investigation_test.options t in
  [%test_eq: int] 1 (List.length options);
  choose t [];
  settle t;
  ignore (put t "Glorious Anthem" : Cr_object.t);
  [%test_eq: int] 1 (A.power t crawler);
  refresh t;
  cast t Seat_0 second;
  choose t [ "Hedron Crawler" ];
  [%test_eq: Zone.t] Graveyard crawler.zone;
  let original_id = (List.last_exn (I.stack_entries t)).stack_id in
  Ability_target_test.pass t;
  cast t Seat_1 ~target:(Stack_item original_id) counter;
  settle t;
  [%test_eq: Zone.t] Graveyard second.zone;
  expect_tokens t "Soldier" 4
;;

let ulalek = "Ulalek, Fused Atrocity"

let%test_unit "A modal trigger is publicly announced in printed order and a copy keeps \
               the same modes"
  =
  let t = engine ~phase:Draw () in
  ignore (put t ulalek : Cr_object.t);
  ignore (put t "Black Market Connections" : Cr_object.t);
  let spell = hand t "Hope-Ender Coatl" in
  choose t [ "Hire a Mercenary"; "Sell Contraband" ];
  let visible () =
    List.iter (I.seats t) ~f:(fun seat ->
      let entry = List.hd_exn (Cr_engine.project_for_seat t seat).stack in
      [%test_eq: string list]
        [ "Sell Contraband — Treasure"; "Hire a Mercenary — 3/2 Shapeshifter" ]
        entry.announcements);
    [%test_eq: int] 40 (I.life t Seat_0);
    assert (not (List.exists (I.battlefield t) ~f:(fun obj -> obj.is_token)))
  in
  visible ();
  mana t 4;
  colored t U 1;
  cast t Seat_0 spell;
  choose t [ "Pay {C}{C}" ];
  visible ();
  settle t;
  [%test_eq: int] 32 (I.life t Seat_0);
  expect_tokens t "Shapeshifter" 2;
  [%test_eq: int] 2 (List.length (Investigation_test.token_type t Treasure))
;;

let%test_unit "Ulalek accepts each of the 32 hybrid choices, stays colorless, and cannot \
               spend five Forests"
  =
  for mask = 0 to 32 do
    let t = engine () in
    let spell = hand t ulalek in
    if mask = 32
    then colored t G 5
    else
      List.iteri Card.Color.all ~f:(fun i c ->
        if mask land (1 lsl i) = 0 then colored t c 1 else mana t 1);
    refresh t;
    if mask = 32
    then assert (Option.is_none (cast_index (priority t Seat_0) spell))
    else (
      cast t Seat_0 spell;
      [%test_eq: int] 1 (stack_size t);
      settle t;
      let ev = A.eval t spell in
      [%test_eq: Card.Color.t list] [] ev.colors;
      [%test_eq: int] 5 ev.mana_value;
      [%test_eq: int] 5 (List.length (Cr_object.For_view.oracle spell).color_identity))
  done
;;

let%test_unit "Ulalek copies a permanent spell then a cast trigger, and Twinning Staff \
               only adds spell copies"
  =
  List.iter [ false; true ] ~f:(fun staff ->
    let t = engine () in
    ignore (put t ulalek : Cr_object.t);
    if staff then ignore (put t "Twinning Staff" : Cr_object.t);
    let twin = hand t "Desolation Twin" in
    mana t 12;
    cast t Seat_0 twin;
    choose t [ "Create a 10/10 Eldrazi"; "Ulalek" ];
    choose t [ "Pay {C}{C}" ];
    [%test_eq: int] (if staff then 5 else 4) (stack_size t);
    settle t;
    [%test_eq: Zone.t] Battlefield twin.zone;
    expect_tokens t "Eldrazi" (if staff then 4 else 3);
    List.iter (tokens t "Eldrazi") ~f:(fun token -> [%test_eq: int] 10 (A.power t token)))
;;

let%test_unit "Ulalek's optional cost requires two actual colorless mana and works on \
               Kindred sorceries"
  =
  List.iter [ `Decline; `Pay; `Colored ] ~f:(fun mode ->
    let t = engine () in
    ignore (put t ulalek : Cr_object.t);
    let invasion = hand t "Skittering Invasion" in
    (match mode with
     | `Decline | `Pay -> mana t 9
     | `Colored -> colored t G 9);
    cast t Seat_0 invasion;
    [%test_eq: int] 2 (stack_size t);
    (match mode with
     | `Pay -> choose t [ "Pay {C}{C}" ]
     | `Decline -> choose t [ "Decline" ]
     | `Colored -> ());
    settle t;
    expect_tokens
      t
      "Spawn"
      (match mode with
       | `Pay -> 10
       | `Decline | `Colored -> 5);
    [%test_eq: Zone.t] Graveyard invasion.zone)
;;

let%test_unit "An Ulalek trigger can copy an earlier Ulalek trigger but cannot copy \
               itself"
  =
  let t = engine () in
  ignore (put t ulalek : Cr_object.t);
  let invader = hand t "Nest Invader" in
  let coatl = hand t "Hope-Ender Coatl" in
  colored t G 1;
  colored t U 1;
  mana t 7;
  cast t Seat_0 invader;
  cast t Seat_0 coatl;
  choose t [ "Pay {C}{C}" ];
  choose t [ "Nest Invader"; "Hope-Ender Coatl" ];
  [%test_eq: int] 6 (stack_size t);
  choose t [ "Decline" ];
  choose t [ "Decline" ];
  settle t;
  expect_tokens t "Spawn" 2;
  expect_tokens t "Snake" 1;
  expect_tokens t "Drone" 1
;;

let%test_unit "A permanent copy enters independently and keeps its ETB even after the \
               original is countered"
  =
  let t = engine () in
  ignore (put t ulalek : Cr_object.t);
  let original = hand t "Scion Summoner" in
  let counter = Investigation_test.hand ~owner:Seat_1 t "Counterspell" in
  mana t 4;
  colored t G 1;
  I.add_mana t Seat_1 (Color U) 2;
  cast t Seat_0 original;
  let original_id = (List.last_exn (I.stack_entries t)).stack_id in
  choose t [ "Pay {C}{C}" ];
  ignore
    (until t (fun () -> Seat.equal Seat_1 (I.priority_seat t))
     : Seat.t * Action.Prompt_kind.t);
  cast t Seat_1 ~target:(Stack_item original_id) counter;
  settle t;
  [%test_eq: Zone.t] Graveyard original.zone;
  expect_tokens t "Drone" 1;
  expect_tokens t "Scion" 1;
  let copy = List.hd_exn (tokens t "Drone") in
  [%test_eq: Card.Color.t list] [] (A.eval t copy).colors;
  [%test_eq: int] 2 (A.power t copy)
;;

let%test_unit "Silverquill cannot sacrifice the same Scion both for casualty and to pay \
               the spell"
  =
  let t = engine () in
  let maker = hand t "Scion Summoner" in
  mana t 2;
  colored t G 1;
  cast t Seat_0 maker;
  settle t;
  ignore (put t silverquill : Cr_object.t);
  let spell = hand t "Raise the Alarm" in
  colored t W 1;
  refresh t;
  cast t Seat_0 spell;
  let options, _, _ = Investigation_test.options t in
  [%test_eq: int] 2 (List.length options);
  assert (
    List.for_all options ~f:(fun s ->
      not (String.is_substring s ~substring:"Scion Token")));
  choose t [ "Scion Summoner" ];
  settle t;
  expect_tokens t "Scion" 0;
  expect_tokens t "Soldier" 4
;;

let%test_unit "Ulalek orders spells before abilities, retargets across a suspension, and \
               excludes opposing spells"
  =
  let t = engine ~active:Seat_1 () in
  ignore (put t ulalek : Cr_object.t);
  let drone = put t "Nettle Drone" in
  let first = put t ~owner:Seat_1 "Sire of Stagnation" in
  let second = put t ~owner:Seat_2 "Eldrazi Devastator" in
  let enemy = Investigation_test.hand ~owner:Seat_1 t "Raise the Alarm" in
  I.add_mana t Seat_1 (Color W) 2;
  let removal = hand t "Swords to Plowshares" in
  let coatl = hand t "Hope-Ender Coatl" in
  mana t 4;
  colored t W 1;
  colored t U 1;
  cast t Seat_1 enemy;
  ignore
    (until t (fun () -> Seat.equal Seat_0 (I.priority_seat t))
     : Seat.t * Action.Prompt_kind.t);
  A.activate t drone "Deal 1 damage";
  cast ~target:(Permanent first.id) t Seat_0 removal;
  cast t Seat_0 coatl;
  choose t [ "Untap Nettle"; "Counter an opposing"; "Ulalek" ];
  choose t [ "Pay {C}{C}" ];
  choose t [ "Hope-Ender Coatl"; "Swords to Plowshares" ];
  choose t [ "Eldrazi Devastator" ];
  choose t [ "Untap Nettle"; "Deal 1 damage"; "Counter an opposing" ];
  [%test_eq: int] 11 (stack_size t);
  let ordered = List.take (I.stack_labels t) 5 in
  List.iter2_exn
    ordered
    [ "Counter an opposing"
    ; "Deal 1 damage"
    ; "Untap Nettle"
    ; "Swords to Plowshares"
    ; "Hope-Ender Coatl"
    ]
    ~f:(fun label substring ->
      if not (String.is_substring label ~substring)
      then raise_s [%message "Copy order" (ordered : string list)]);
  settle t;
  [%test_eq: Zone.t] Exile first.zone;
  [%test_eq: Zone.t] Exile second.zone;
  [%test_eq: Zone.t] Graveyard enemy.zone;
  [%test_eq: int list] [ 40; 43; 46; 38 ] (life t);
  assert (not drone.tapped);
  expect_tokens t "Soldier" 0;
  expect_tokens t "Snake" 1
;;

let%test_unit "Spine of Ish Sah returns only the object sent from the battlefield to the \
               graveyard"
  =
  List.iter
    [ `Stay, Zone.Hand; `Exile, Exile; `New_visit, Graveyard ]
    ~f:(fun (response, expected) ->
      let t = engine () in
      let spine = put t "Spine of Ish Sah" in
      let core = put t "Phyrexia's Core" in
      let ruin = put t "Buried Ruin" in
      let vault = put t "Collector's Vault" in
      let lantern = put t ~owner:Seat_1 "Soul-Guide Lantern" in
      mana t 5;
      A.activate t core "Sacrifice to gain";
      choose t [ "Spine of Ish Sah" ];
      [%test_eq: Zone.t] Graveyard spine.zone;
      (match response with
       | `Stay -> ()
       | `Exile ->
         Ability_target_test.pass t;
         cast t Seat_1 lantern
       | `New_visit ->
         A.activate t ruin ~target:(Permanent spine.id) "Return artifact";
         Ability_target_test.resolve_one t;
         [%test_eq: Zone.t] Hand spine.zone;
         A.activate t vault "Loot";
         choose t [ "Spine of Ish Sah" ]);
      settle t;
      [%test_eq: Zone.t] expected spine.zone;
      [%test_eq: int] 41 (I.life t Seat_0))
;;

let%test_unit "Sire of Stagnation exiles the land controller's top two cards only" =
  let t = engine ~active:Seat_1 () in
  ignore (put t "Sire of Stagnation" : Cr_object.t);
  let island = Investigation_test.hand ~owner:Seat_1 t "Island" in
  let count s = List.length (I.library t s) in
  let mine = count Seat_0
  and theirs = count Seat_1 in
  let hand_before = List.length (I.hand t Seat_0) in
  let index =
    Cr_rules_test.find_choice_idx (priority t Seat_1) ~f:(function
      | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id island.id
      | _ -> false)
    |> Option.value_exn
  in
  act t Seat_1 (Choose_legal_index { index; mana_constraint = None });
  settle t;
  [%test_eq: int] (mine - 2) (count Seat_0);
  [%test_eq: int] (theirs - 2) (count Seat_1);
  [%test_eq: int] (hand_before + 2) (List.length (I.hand t Seat_0));
  [%test_eq: int list]
    [ 0; 2; 0; 0 ]
    (List.map (I.seats t) ~f:(fun s -> List.length (I.exile t s)))
;;

let%test_unit "Annihilator is the defending player's choice and leaves bystanders alone" =
  let t = engine () in
  let attacker = put t "Ulamog's Crusher" in
  let plains = put t ~owner:Seat_1 "Plains" in
  let tower = put t ~owner:Seat_1 "Command Tower" in
  let keep = put t ~owner:Seat_1 "Wastes" in
  let spectator = put t ~owner:Seat_2 "Sol Ring" in
  Attack_tax_test.start t;
  act t Seat_0 (Attack_tax_test.declare [ attacker, Seat_1 ]);
  choose ~seat:Seat_1 t [ "Plains"; "Command Tower" ];
  choose ~seat:Seat_1 t [ "Command Tower"; "Plains" ];
  settle t;
  [%test_eq: Ids.Card_instance_id.t] tower.id (List.hd_exn (I.graveyard t Seat_1)).id;
  [%test_eq: Zone.t list]
    [ Graveyard; Graveyard; Battlefield; Battlefield ]
    [ plains.zone; tower.zone; keep.zone; spectator.zone ]
;;

let%test_unit "Spawnbed Protector can create Scions without targeting and cannot recover \
               a Kindred sorcery"
  =
  List.iter [ `No_creature; `Choose; `Decline ] ~f:(fun mode ->
    let t = engine ~phase:Postcombat_main () in
    ignore (put t "Spawnbed Protector" : Cr_object.t);
    let grave name = I.put_in_graveyard t ~owner:Seat_0 (from_catalog name) in
    let other = grave "All Is Dust" in
    let card =
      grave
        (match mode with
         | `No_creature -> "Silverquill, the Disputant"
         | `Choose | `Decline -> "Eldrazi Devastator")
    in
    (match mode with
     | `No_creature ->
       ignore
         (until t (fun () -> Phase.equal (I.phase t) End_step)
          : Seat.t * Action.Prompt_kind.t)
     | `Choose | `Decline ->
       let options, lo, hi = Investigation_test.options t in
       [%test_eq: int * int * int] (1, 0, 1) (List.length options, lo, hi);
       choose t (if Poly.equal mode `Choose then [ "Eldrazi Devastator" ] else []));
    settle t;
    expect_tokens t "Scion" 2;
    [%test_eq: Zone.t] Graveyard other.zone;
    [%test_eq: Zone.t] (if Poly.equal mode `Choose then Hand else Graveyard) card.zone)
;;

let%test_unit "Silverquill copies a flashback spell, with magecraft for the spell and \
               its copy"
  =
  let t = engine () in
  ignore (put t silverquill : Cr_object.t);
  ignore (put t "Sedgemoor Witch" : Cr_object.t);
  let victim = put t "Doomed Traveler" in
  let spell = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Lingering Souls") in
  mana t 1;
  colored t B 1;
  cast t Seat_0 spell;
  choose t [ "Doomed Traveler" ];
  Cr_rules_test.order_triggers t Seat_0 3;
  settle t;
  [%test_eq: Zone.t] Graveyard victim.zone;
  [%test_eq: Zone.t] Exile spell.zone;
  expect_tokens t "Spirit" 5;
  expect_tokens t "Pest" 2
;;

let%test_unit "The compiler sandbox honors mandatory attacks and a live game still \
               rejects skipping one"
  =
  List.iter [ "Ulamog's Crusher"; "Barricade Breaker" ] ~f:(fun name ->
    let oracle = from_catalog name in
    let def = Cr_card_dsl.lookup_by_name name |> Option.value_exn in
    (match Cr_engine.validate_card_def ~oracle def with
     | Ok (actual, _) -> assert (Cr_card_dsl.Coverage_tier.is_full actual.coverage)
     | Error errs -> raise_s [%message "Validation" name (errs : string list)]);
    let t = engine () in
    let attacker = put t name in
    Attack_tax_test.start t;
    Attack_tax_test.reject t [];
    act t Seat_0 (Attack_tax_test.declare [ attacker, Seat_1 ]);
    assert attacker.tapped)
;;

let%test_unit "The text presets import at the Clash floor with no unsupported cards or \
               forbidden strategies"
  =
  let module Bracket = Quadrille_core.Bracket in
  List.iter
    [ "ulalek_fused_atrocity", [ "Cyclonic Rift"; "Rhystic Study" ]
    ; "zhulodok_void_gorger", [ "Field of the Dead" ]
    ; "silverquill_the_disputant", [ "Smothering Tithe" ]
    ; "slimefoot_the_stowaway", [ "Demonic Tutor"; "Seedborn Muse" ]
    ]
    ~f:(fun (key, changers) ->
      let list =
        Quadrille_core.Decklist.of_file ("../../decks/" ^ key ^ ".txt") |> Or_error.ok_exn
      in
      let deck =
        Deck.of_decklist ~catalog:(force catalog) list |> Result.ok_or_failwith
      in
      let card_report = Cr_card_dsl.Coverage_report.compute [ Seat_0, deck ] in
      [%test_eq: int * int * int * int]
        (100, 100, 0, 0)
        ( card_report.total_cards
        , card_report.full_cards
        , card_report.partial_cards
        , card_report.fallback_cards );
      let report = Bracket.evaluate_decklist ~catalog:(force catalog) list in
      [%test_eq: Bracket.Tier.t] Bracket_3 report.minimum_bracket;
      [%test_eq: Bracket.Tier.t] Bracket_3 report.estimated_bracket;
      [%test_eq: string list]
        changers
        (List.sort ~compare:String.compare report.game_changers);
      assert (List.is_empty report.permanent_fast_mana_game_changers);
      assert (List.is_empty report.mass_land_denial);
      assert (List.is_empty report.two_card_combos);
      assert (List.is_empty report.extra_turns))
;;
