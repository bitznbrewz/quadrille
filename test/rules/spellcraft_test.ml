open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module D = Cr_card_dsl
module E = Evaluated_characteristics

let put = Investigation_test.put
let hand = Investigation_test.hand
let colors = Investigation_test.colors
let main = Investigation_test.main
let mana = Investigation_test.mana
let eval = Investigation_test.eval
let tokens = Investigation_test.tokens
let options = Investigation_test.options
let choose = Investigation_test.choose
let play = Investigation_test.play
let play_resolve = Investigation_test.play_resolve
let activate = A.activate
let life t seat n = [%test_eq: int] n (I.life t seat)
let count_stack t n = [%test_eq: int] n (List.length (I.stack_entries t))

let choose_order t n =
  let labels, low, high = options t in
  [%test_eq: int * int * int] (n, n, n) (List.length labels, low, high);
  act t Seat_0 (Choose_option_indices (List.range 0 n))
;;

(* All scenarios use Audit_scenario.engine, with runtime and hidden-information invariants
   enabled. Every option selection is resumed from a decoded frame. *)
let%test_unit "Prepared instant uses the creature's current controller and survives loss \
               of abilities"
  =
  let t = engine () in
  let source = play_resolve t "Blazing Firesinger" [ R; R; R ] in
  assert source.prepared;
  ignore (put t "Dress Down" : Cr_object.t);
  I.set_phase t ~active:Seat_1 Upkeep;
  colors t [ R; R; R ];
  pass t (fst (decision t));
  ignore
    (until t (fun () -> Seat.equal Seat_0 (I.priority_seat t))
     : Seat.t * Action.Prompt_kind.t);
  cast t Seat_0 source;
  assert (not source.prepared);
  [%test_eq: Zone.t] Battlefield source.zone;
  let item = List.hd_exn (I.stack_entries t) in
  let plan = I.stack_cast_plan t item.stack_id |> Option.value_exn in
  assert (
    match plan.face.kind with
    | Prepared_spell -> true
    | _ -> false);
  [%test_eq: Zone.t] Exile plan.from_zone;
  settle t;
  [%test_eq: int] 5 (I.mana_pool t Seat_0).r;
  [%test_eq: Zone.t] Battlefield source.zone
;;

let%test_unit "Codie prepares creatures with insets only. Twinning Staff adds one \
               independent copy"
  =
  let t = engine () in
  let source = put t "Emeritus of Conflict" in
  let codie = put t "Codie, Ravenous Codex" in
  ignore (put t "Twinning Staff" : Cr_object.t);
  colors t [ W; U; B; R; G; R ];
  activate t codie "Prepare each";
  settle t;
  assert (source.prepared && (not codie.prepared) && codie.tapped);
  cast t Seat_0 source ~target:(Player Seat_1);
  assert (not source.prepared);
  count_stack t 2;
  choose t [ "Seat_2" ];
  choose t [ "Seat_3" ];
  count_stack t 3;
  settle t;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat -> life t seat 37);
  [%test_eq: Zone.t] Battlefield source.zone
;;

let%test_unit "CR 707.10. Prepared X is paid once and carried into the copy" =
  let t = engine () in
  let source = play_resolve t "Infirmary Healer" [ G; G ] in
  ignore (put t "Codie, Ravenous Codex" : Cr_object.t);
  colors t [ G; G; G; G ];
  I.set_phase t ~active:Seat_0 Upkeep;
  assert (Option.is_none (A.find ~target:(Player Seat_0) t source "Stream of Life"));
  main t;
  cast t Seat_0 source ~target:(Player Seat_1);
  choose t [ "X = 3" ];
  assert (not source.prepared);
  choose t [ "Seat_0" ];
  settle t;
  life t Seat_0 43;
  life t Seat_1 43;
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0))
;;

let%test_unit "CR 702.40. Veyran doubles Magecraft on the cast and each Storm copy, only \
               casts count"
  =
  let t = engine () in
  ignore (play_resolve t "Blazing Firesinger" [ R; R; R ] : Cr_object.t);
  let veyran = put t "Veyran, Voice of Duality" in
  ignore (put t "Prismari, the Inspiration" : Cr_object.t);
  ignore (play t "Lightning Bolt" [ R ] ~target:(Player Seat_1) : Cr_object.t);
  choose_order t 3;
  choose t [ "Seat_2" ];
  choose_order t 2;
  settle t;
  [%test_eq: int] 6 (A.power t veyran);
  life t Seat_1 37;
  life t Seat_2 37;
  ignore (play t "Lightning Bolt" [ R ] ~target:(Player Seat_1) : Cr_object.t);
  choose_order t 3;
  choose t [ "Seat_2" ];
  choose t [ "Seat_3" ];
  choose_order t 4;
  settle t;
  [%test_eq: int] 12 (A.power t veyran);
  life t Seat_1 34;
  life t Seat_2 34;
  life t Seat_3 37
;;

let%test_unit "Two instances of Storm on Tendrils trigger separately" =
  let t = engine () in
  ignore (play_resolve t "Blazing Firesinger" [ R; R; R ] : Cr_object.t);
  ignore (put t "Prismari, the Inspiration" : Cr_object.t);
  ignore (play t "Tendrils of Agony" [ B; B; B; B ] ~target:(Player Seat_1) : Cr_object.t);
  choose_order t 2;
  choose t [ "Seat_2" ];
  choose t [ "Seat_3" ];
  settle t;
  life t Seat_0 46;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat -> life t seat 38)
;;

let%test_unit "CR 707.10f. Aeve tokens resolve one at a time before the legendary \
               original"
  =
  let t = engine () in
  List.iter [ Seat.Seat_1; Seat_2 ] ~f:(fun seat ->
    ignore (play_resolve t "Lightning Bolt" [ R ] ~target:(Player seat) : Cr_object.t));
  let original = play_resolve t "Aeve, Progenitor Ooze" [ G; G; G; G; G ] in
  assert (eval t original).is_legendary;
  [%test_eq: int] 4 (A.power t original);
  let powers =
    List.map (tokens t) ~f:(fun obj ->
      assert (not (eval t obj).is_legendary);
      A.power t obj)
  in
  [%test_eq: int list] [ 2; 3 ] (List.sort powers ~compare:Int.compare)
;;

let play_land = Deck_card_test.play_land
let cost = Mana_multiuse_test.cost
let can_cast = Mana_multiuse_test.can_cast

let pay t spell =
  main t;
  cast t Seat_0 spell;
  settle t
;;

let pool t = I.mana_pool t Seat_0

let%test_unit "CR 605, 106.4. Paid conversions need prior mana and cannot pay for \
               themselves"
  =
  List.iter
    [ "Crystal Quarry", [ Card.Color.W; U; B; R; G ]; "Capital City", [ G ] ]
    ~f:(fun (name, colored) ->
      let t = engine () in
      let source = put t name in
      let spell = cost t ~colored 0 in
      mana t (List.length colored - 1);
      assert (not (can_cast t spell));
      mana t 1;
      pay t spell;
      assert source.tapped;
      [%test_eq: int] 0 (Mana_pool.total (pool t)))
;;

let%test_unit "CR 609.4. Lantern grants a second mana ability, Orrery spends actual \
               colorless mana"
  =
  let t = engine () in
  let source = put t "Wastes" in
  let lantern = put t "Chromatic Lantern" in
  pay t (cost t ~colored:[ U; G ] 0);
  assert (source.tapped && lantern.tapped);
  let orrery = put t "Chromatic Orrery" in
  let spell = cost t ~colored:[ R; W; B ] 0 in
  pay t spell;
  assert orrery.tapped;
  [%test_eq: int] 2 (pool t).c;
  ignore (put t "Kellan, the Kid" : Cr_object.t);
  ignore (put t "Stormcatch Mentor" : Cr_object.t);
  mana t 3;
  orrery.tapped <- false;
  main t;
  let size = List.length (I.hand t Seat_0) in
  activate t orrery "Draw for each";
  settle t;
  [%test_eq: int] (size + 4) (List.length (I.hand t Seat_0))
;;

let%test_unit "Fixed multicolor production floats the actual unused symbols. Bloom \
               Tender uses layer 5"
  =
  let t = engine () in
  let lotus = put t "Timeless Lotus" in
  pay t (cost t ~colored:[ B; G ] 0);
  assert lotus.tapped;
  let p = pool t in
  [%test_eq: int list] [ 1; 1; 0; 1; 0 ] [ p.w; p.u; p.b; p.r; p.g ];
  let t = engine () in
  let elf = put t "Bloom Tender" in
  ignore (put t "Stormcatch Mentor" : Cr_object.t);
  pay t (cost t ~colored:[ U; G; R ] 0);
  assert elf.tapped;
  [%test_eq: int] 0 (Mana_pool.total (pool t))
;;

let%test_unit "CR 614, 616. Town entry choices, mana and Spelunking replacement order" =
  List.iter
    [ "Enter untapped", false; "Enter tapped", true ]
    ~f:(fun (label, tapped) ->
      let t = engine () in
      ignore (put t "The Wandering Minstrel" : Cr_object.t);
      let town = hand t "Crossroads Village" in
      play_land t town;
      choose t [ "Green" ];
      choose t [ label ];
      settle t;
      [%test_eq: bool] tapped town.tapped;
      town.tapped <- false;
      let red = cost t ~colored:[ R ] 0 in
      main t;
      assert (not (can_cast t red));
      pay t (cost t ~colored:[ G ] 0);
      assert town.tapped);
  let t = engine () in
  let town = hand t "Starting Town" in
  play_land t town;
  assert (not town.tapped);
  pay t (cost t ~colored:[ R ] 0);
  life t Seat_0 39
;;

let%test_unit "CR 103.6, 613. A kept Leyline supplies both halves of Coalition Victory" =
  let t = Game_start_test.start [ Seat_0; Seat_1 ] in
  let leyline = hand t "Leyline of the Guildpact" in
  Game_start_test.keep_all t;
  choose t [ "Leyline" ];
  [%test_eq: Zone.t] Battlefield leyline.zone;
  let waste = put t "Wastes" in
  let creature = put t "Codie, Ravenous Codex" in
  main t;
  List.iter Basic_land_type.all ~f:(fun ty ->
    assert (E.has_basic_land_type (eval t waste) ty));
  List.iter Card.Color.all ~f:(fun color ->
    assert (List.mem (eval t creature).colors color ~equal:Card.Color.equal));
  mana t 3;
  colors t [ W; U; B; R; G ];
  let spell = hand t "Coalition Victory" in
  cast t Seat_0 spell;
  I.resolve_all_stack t;
  [%test_eq: Event.Game_outcome.t option] (Some (Winner Seat_0)) (I.outcome t)
;;

let%test_unit "Spell Satchel pays from one book counter at most once per tap" =
  let t = engine () in
  let satchel = put t "Spell Satchel" in
  ignore (play_resolve t "Lightning Bolt" [ R ] ~target:(Player Seat_1) : Cr_object.t);
  [%test_eq: int] 1 (Cr_object.counter_count satchel (Generic "book"));
  pay t (cost t 1);
  assert satchel.tapped;
  [%test_eq: int] 1 (Cr_object.counter_count satchel (Generic "book"));
  let spell = cost t 1 in
  main t;
  assert (not (can_cast t spell))
;;

let%test_unit "Kellan triggers on the prepared cast and offers permanent choices at most \
               its mana value"
  =
  let t = engine () in
  let source = play_resolve t "Blazing Firesinger" [ R; R; R ] in
  ignore (put t "Kellan, the Kid" : Cr_object.t);
  let legal = hand t "Stormcatch Mentor" in
  let expensive = hand t "Timeless Lotus" in
  colors t [ R; R; R ];
  main t;
  cast t Seat_0 source;
  let labels, _, _ = options t in
  assert (not (List.exists labels ~f:(String.is_substring ~substring:"Timeless Lotus")));
  choose t [ "Cast Stormcatch Mentor" ];
  settle t;
  [%test_eq: Zone.t] Battlefield legal.zone;
  [%test_eq: Zone.t] Hand expensive.zone;
  [%test_eq: int] 5 (pool t).r
;;

let%test_unit "Land Adventures recover independent targets, exile, then use a normal \
               land play"
  =
  let t = engine () in
  let a = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Spell Satchel") in
  let b = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Spelunking") in
  let town = hand t "Ishgard, the Holy See" in
  colors t [ W; W; W; W; W ];
  main t;
  activate t town "Faith & Grief";
  choose t [ "Spell Satchel"; "Spelunking" ];
  settle t;
  [%test_eq: Zone.t] Hand a.zone;
  [%test_eq: Zone.t] Hand b.zone;
  [%test_eq: Zone.t] Exile town.zone;
  play_land t town;
  assert town.tapped;
  [%test_eq: Zone.t] Battlefield town.zone
;;

let%test_unit "Glamdring recovers only the instants and sorceries just milled. Equip \
               reduces a spell"
  =
  let t = engine () in
  let old = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Lightning Bolt") in
  let top name = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog name) in
  let spells = List.map [ "Lightning Bolt"; "Demonic Tutor" ] ~f:top in
  let lands = List.init 4 ~f:(fun _ -> top "Plains") in
  let hammer = hand t "Glamdring, Foe-hammer" in
  ignore (put t "Kellan, the Kid" : Cr_object.t);
  let free = hand t "Spell Satchel" in
  colors t [ U; U; U; U ];
  main t;
  activate t hammer "Gleam of Death";
  let labels, _, _ = options t in
  act t Seat_0 (Choose_option_indices (List.range 0 (List.length labels)));
  settle t;
  List.iter spells ~f:(fun o -> [%test_eq: Zone.t] Hand o.zone);
  List.iter (old :: lands) ~f:(fun o -> [%test_eq: Zone.t] Graveyard o.zone);
  [%test_eq: Zone.t] Exile hammer.zone;
  mana t 4;
  main t;
  cast t Seat_0 hammer;
  choose t [ "Cast Spell Satchel" ];
  settle t;
  [%test_eq: Zone.t] Battlefield free.zone;
  let body = put t "Blazing Firesinger" in
  main t;
  activate t hammer "Equip" ~target:(Permanent body.id);
  settle t;
  pay t (cost t 2);
  [%test_eq: int] 0 (Mana_pool.total (pool t))
;;

let codie_deck () =
  Quadrille_core.Decklist.of_file "../../decks/examples/codie_ravenous_codex.txt"
  |> Or_error.ok_exn
  |> Deck.of_decklist ~catalog:(force catalog)
  |> Result.ok_or_failwith
;;

let%test_unit "Codie imports all 100 cards with full definitions and all alternate faces" =
  let deck = codie_deck () in
  [%test_eq: int] 99 (List.length deck.mainboard);
  [%test_eq: string] "Codie, Ravenous Codex" (Deck.commander_name deck);
  [%test_eq: Card.Color.t list] [ W; U; B; R; G ] (Deck.color_identity deck);
  let report = D.Coverage_report.compute [ Seat_0, deck ] in
  [%test_eq: int * int * int * int]
    (100, 95, 0, 0)
    (report.full_cards, report.unique_full, report.unique_partial, report.unique_fallback);
  [%test_eq: string list] [] (Deck_support.unsupported_names deck);
  [%test_eq: string list] [] report.fallback_names;
  [%test_eq: (string * string) list] [] report.partial_entries;
  List.iter (Deck.cards deck) ~f:(fun oracle ->
    let def = D.lookup oracle in
    match I.Validator.validate_bindings ~oracle def with
    | Ok () -> ()
    | Error errors ->
      raise_s
        [%message
          "Invalid Codie deck definition" (oracle.name : string) (errors : string list)]);
  let t = Partner_test.with_deck deck in
  [%test_eq: string list]
    [ Deck.commander_name deck ]
    (List.map (I.command_zone t Seat_0) ~f:Cr_object.physical_name);
  [%test_eq: int] 99 (List.length (I.library t Seat_0) + List.length (I.hand t Seat_0))
;;

module Combat = Attack_tax_test

let attack t attackers =
  Combat.start t;
  act t Seat_0 (Combat.declare attackers)
;;

let top t name = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog name)

let board t name =
  List.filter (I.battlefield t) ~f:(fun o -> String.equal (Cr_object.name o) name)
;;

let token_count = Investigation_test.token_count
let grave t name = I.put_in_graveyard t ~owner:Seat_0 (from_catalog name)

let%test_unit "CR 702.116. Myriad makes a simultaneous, attacking batch with live \
               discounts and a single delayed exile"
  =
  let t = engine () in
  let wizard = put t "Wizards of Thay" in
  let spirit = put t "Spiritcall Enthusiast" in
  let spell = hand t "Tendrils of Agony" in
  attack t [ wizard, Seat_1 ];
  choose t [ "Attack Seat_2" ];
  assert (List.is_empty (tokens t));
  colors t [ B; B ];
  choose t [ "Attack Seat_3" ];
  (* One simultaneous token batch triggers Spiritcall exactly once. *)
  settle t;
  assert spirit.prepared;
  [%test_eq: int] 3 (List.length (I.combat_attackers t));
  [%test_eq: int] 2 (List.length (tokens t));
  List.iter (tokens t) ~f:(fun copy -> assert copy.tapped);
  cast t Seat_0 spell ~target:(Player Seat_1);
  settle t;
  Combat.finish t;
  count_stack t 1;
  settle t;
  assert (List.is_empty (tokens t));
  [%test_eq: int] 1 (List.length (board t "Wizards of Thay"));
  life t Seat_1 35;
  life t Seat_2 37;
  life t Seat_3 37
;;

let%test_unit "Myriad permits decline or attacking another opponent's planeswalker" =
  let t = engine () in
  let wizard = put t "Wizards of Thay" in
  let walker = Combat.walker t Seat_2 in
  attack t [ wizard, Seat_1 ];
  choose t [ "Tezzeret" ];
  choose t [ "Decline" ];
  settle t;
  [%test_eq: int] 1 (List.length (tokens t));
  Combat.finish t;
  settle t;
  [%test_eq: int] 5 (Cr_object.counter_count walker Loyalty);
  life t Seat_1 37;
  life t Seat_2 40;
  life t Seat_3 40
;;

let%test_unit "Horizon counts each attacked player once and a Lander finds a basic \
               untapped"
  =
  let t = engine () in
  let a = put t "Horizon Explorer" in
  let b = put t "Goblin Glasswright" in
  let c = put t "Stormcatch Mentor" in
  let basic = top t "Mountain" in
  attack t [ a, Seat_1; b, Seat_1; c, Seat_2 ];
  choose_order t 2;
  settle t;
  [%test_eq: int] 2 (token_count t Lander);
  let lander = List.hd_exn (tokens t) in
  mana t 2;
  main t;
  activate t lander "Search";
  choose t [ "Mountain" ];
  settle t;
  [%test_eq: int] 1 (token_count t Lander);
  [%test_eq: Zone.t] Battlefield basic.zone;
  assert (not basic.tapped)
;;

let%test_unit "Stensian Sanguinist tracks the chosen creature through damage and \
               prepares Exsanguinate"
  =
  let t = engine () in
  let source = put t "Stensian Sanguinist" in
  let attacker = put t "Skycoach Conductor" in
  attack t [ attacker, Seat_1 ];
  choose t [ "Skycoach Conductor" ];
  settle t;
  assert (E.has_keyword (eval t attacker) Deathtouch);
  assert (not source.prepared);
  Combat.finish t;
  settle t;
  assert source.prepared;
  main t;
  colors t [ B; B; B; B ];
  cast t Seat_0 source;
  choose t [ "X = 2" ];
  settle t;
  life t Seat_0 46;
  life t Seat_1 36;
  life t Seat_2 38;
  life t Seat_3 38
;;

let%test_unit "Awaken the Blood Avatar collects optional cost sacrifices before \
               opponents choose"
  =
  let t = engine () in
  let body = hand t "Extus, Oriq Overlord" in
  let sacs =
    List.map
      [ "Skycoach Conductor"; "Goblin Glasswright"; "Blazing Firesinger" ]
      ~f:(put t)
  in
  let keep = put t "Stormcatch Mentor" in
  let victim = put ~owner:Seat_1 t "Stensian Sanguinist" in
  let survivor = put ~owner:Seat_1 t "Bloom Tender" in
  colors t [ B; R ];
  main t;
  activate t body "Awaken the Blood Avatar";
  let _, low, high = options t in
  [%test_eq: int * int] (3, 4) (low, high);
  assert (
    Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 0; 1 ])));
  assert (List.for_all sacs ~f:(fun o -> Zone.equal o.zone Battlefield));
  choose t (List.map sacs ~f:Cr_object.name);
  [%test_eq: Zone.t] Stack body.zone;
  List.iter sacs ~f:(fun o -> [%test_eq: Zone.t] Graveyard o.zone);
  [%test_eq: Zone.t] Battlefield keep.zone;
  choose t ~seat:Seat_1 [ "Stensian Sanguinist" ];
  settle t;
  [%test_eq: Zone.t] Graveyard victim.zone;
  [%test_eq: Zone.t] Battlefield survivor.zone;
  let avatar = List.hd_exn (tokens t) in
  assert (E.has_keyword (eval t avatar) Haste);
  attack t [ avatar, Seat_2 ];
  settle t;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s -> life t s 37)
;;

let bolt t seat =
  ignore (play t "Lightning Bolt" [ R ] ~target:(Player seat) : Cr_object.t)
;;

let%test_unit "Ashling counts resolutions, keeps red across phases, and discards before \
               drawing"
  =
  let t = engine () in
  ignore (put t "Ashling, Flame Dancer" : Cr_object.t);
  let creature = put ~owner:Seat_2 t "Clever Lumimancer" in
  List.iteri
    [ "Skycoach Conductor"
    ; "Blazing Firesinger"
    ; "Goblin Glasswright"
    ; "Emeritus of Woe"
    ]
    ~f:(fun i name ->
      let card = hand t name in
      let drawn = top t "Island" in
      bolt t Seat_1;
      choose t [ name ];
      settle t;
      [%test_eq: Zone.t] Graveyard card.zone;
      [%test_eq: Zone.t] Hand drawn.zone;
      [%test_eq: Zone.t] (if i = 0 then Battlefield else Graveyard) creature.zone;
      life t Seat_2 (if i = 0 then 40 else 38);
      [%test_eq: int] (if i < 2 then 0 else 4) (pool t).r);
  colors t [ G; U ];
  ignore
    (until t (fun () -> Phase.equal (I.phase t) Begin_combat)
     : Seat.t * Action.Prompt_kind.t);
  [%test_eq: int] 4 (pool t).r;
  [%test_eq: int] 4 (Mana_pool.total (pool t))
;;

let%test_unit "Jadzi's reveal casts a top card for one or puts a land onto the \
               battlefield"
  =
  let t = engine () in
  ignore (put t "Jadzi, Oracle of Arcavios" : Cr_object.t);
  let rock = top t "Chromatic Orrery" in
  mana t 1;
  bolt t Seat_1;
  choose t [ "Cast Chromatic Orrery" ];
  [%test_eq: Zone.t] Stack rock.zone;
  [%test_eq: int] 0 (Mana_pool.total (pool t));
  settle t;
  [%test_eq: Zone.t] Battlefield rock.zone;
  let basic = top t "Forest" in
  bolt t Seat_1;
  settle t;
  [%test_eq: Zone.t] Battlefield basic.zone;
  let declined = top t "Blazing Firesinger" in
  let prior = declined.visibility in
  bolt t Seat_1;
  ignore (options t : string list * int * int);
  [%test_eq: Card.Visibility.t] Public declined.visibility;
  assert (
    Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 999 ])));
  [%test_eq: Card.Visibility.t] Public declined.visibility;
  choose t [ "Decline" ];
  settle t;
  [%test_eq: Zone.t] Library declined.zone;
  [%test_eq: Card.Visibility.t] prior declined.visibility
;;

let%test_unit "Journey to the Oracle checks eight lands after the chosen batch, then \
               optionally returns to hand"
  =
  let t = engine () in
  List.iter (List.range 0 6) ~f:(fun _ -> ignore (put t "Wastes" : Cr_object.t));
  let a = hand t "Starting Town"
  and b = hand t "Adventurer's Inn" in
  let body = hand t "Jadzi, Oracle of Arcavios"
  and discard = hand t "Stormcatch Mentor" in
  colors t [ G; G ];
  main t;
  activate t body "Journey to the Oracle";
  choose t [ "Starting Town"; "Adventurer's Inn" ];
  choose_order t 2;
  (* relative timestamps, oldest first *)
  choose t [ "Stormcatch Mentor" ];
  settle t;
  List.iter [ a; b ] ~f:(fun o -> [%test_eq: Zone.t] Battlefield o.zone);
  [%test_eq: Zone.t] Hand body.zone;
  [%test_eq: Zone.t] Graveyard discard.zone;
  life t Seat_0 42
;;

let%test_unit "Ward offers life and mana independently, and declining counters the spell" =
  List.iter
    [ "Sedgemoor Witch", 3; "Prismari, the Inspiration", 5 ]
    ~f:(fun (name, n) ->
      List.iter [ true; false ] ~f:(fun pay ->
        let t = engine () in
        let ward = put t ~owner:Seat_1 name in
        ignore (play t "Lightning Bolt" [ R ] ~target:(Permanent ward.id) : Cr_object.t);
        choose t [ (if pay then sprintf "Pay %d life" n else "Decline") ];
        settle t;
        life t Seat_0 (if pay then 40 - n else 40);
        if not pay
        then assert (ward.damage_marked = 0 && Zone.equal ward.zone Battlefield)
        else if n = 3
        then [%test_eq: Zone.t] Graveyard ward.zone
        else [%test_eq: int] 3 ward.damage_marked));
  let t = engine () in
  let ward = put t ~owner:Seat_1 "Campus Composer" in
  mana t 2;
  ignore (play t "Lightning Bolt" [ R ] ~target:(Permanent ward.id) : Cr_object.t);
  choose t [ "Pay" ];
  settle t;
  [%test_eq: int] 3 ward.damage_marked;
  [%test_eq: int] 0 (Mana_pool.total (pool t))
;;

let%test_unit "Professor Onyx drains all opponents once and moves the top three as chosen"
  =
  let t = engine () in
  let onyx = play_resolve t "Professor Onyx" [ B; B; B; B; B; B ] in
  [%test_eq: int] 5 (Cr_object.counter_count onyx Loyalty);
  let a = top t "Plains"
  and b = top t "Island"
  and c = top t "Forest" in
  main t;
  activate t onyx "+1";
  choose t [ "Island" ];
  choose_order t 2;
  settle t;
  [%test_eq: Zone.t] Hand b.zone;
  List.iter [ a; c ] ~f:(fun card -> [%test_eq: Zone.t] Graveyard card.zone);
  [%test_eq: int] 6 (Cr_object.counter_count onyx Loyalty);
  life t Seat_0 39;
  bolt t Seat_1;
  settle t;
  life t Seat_0 41;
  life t Seat_1 35;
  life t Seat_2 38;
  life t Seat_3 38
;;

let%test_unit "Onyx filters greatest power independently for each sacrificing player" =
  let t = engine () in
  let onyx = play_resolve t "Professor Onyx" [ B; B; B; B; B; B ] in
  let small = put ~owner:Seat_1 t "Stormcatch Mentor" in
  let first = put ~owner:Seat_1 t "Skycoach Conductor" in
  let other = put ~owner:Seat_1 t "Goblin Glasswright" in
  let sole = put ~owner:Seat_2 t "Blazing Firesinger" in
  main t;
  activate t onyx "-3";
  let labels, _, _ = options t ~seat:Seat_1 in
  [%test_eq: int] 2 (List.length labels);
  choose t ~seat:Seat_1 [ "Skycoach Conductor" ];
  choose t ~seat:Seat_2 [ "Blazing Firesinger" ];
  settle t;
  List.iter [ small; other ] ~f:(fun card -> [%test_eq: Zone.t] Battlefield card.zone);
  List.iter [ first; sole ] ~f:(fun card -> [%test_eq: Zone.t] Graveyard card.zone)
;;

let%test_unit "Onyx's ultimate repeats the optional discard seven times in turn order" =
  let t = engine () in
  let onyx = put t "Professor Onyx" in
  Cr_object.add_counters onyx Loyalty 8;
  let discard = hand ~owner:Seat_2 t "Spelunking" in
  main t;
  activate t onyx "-8";
  for i = 1 to 7 do
    List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
      choose
        ~seat
        t
        [ (if Seat.equal seat Seat_2 && i = 1 then "Spelunking" else "Lose 3 life") ])
  done;
  settle t;
  [%test_eq: Zone.t] Graveyard discard.zone;
  life t Seat_1 19;
  life t Seat_2 22;
  life t Seat_3 19;
  life t Seat_0 40
;;

let%test_unit "Twinning Staff targets a stack spell and each copy triggers Magecraft" =
  let t = engine () in
  let staff = put t "Twinning Staff" in
  let witch = put t "Sedgemoor Witch" in
  mana t 7;
  bolt t Seat_1;
  let original = List.last_exn (I.stack_entries t) in
  activate ~target:(Stack_item original.stack_id) t staff "Copy an instant";
  choose t [ "Seat_2" ];
  choose t [ "Seat_3" ];
  choose_order t 2;
  settle t;
  [%test_eq: int] 3 (List.length (tokens t));
  assert (staff.tapped && Zone.equal witch.zone Battlefield);
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat -> life t seat 37)
;;

let%test_unit "Striking Palette waits for the next instant or sorcery this turn, exactly \
               once"
  =
  let t = engine () in
  let palette = play_resolve t "Pigment Wrangler" [ R; R; R; R; R ] in
  main t;
  colors t [ R ];
  cast t Seat_0 palette;
  settle t;
  ignore (play_resolve t "Stormcatch Mentor" [ U; R ] : Cr_object.t);
  bolt t Seat_1;
  choose_order t 2;
  choose t [ "Seat_2" ];
  settle t;
  bolt t Seat_1;
  settle t;
  life t Seat_1 34;
  life t Seat_2 37
;;

let%test_unit "Ral's delayed copy and each Magecraft trigger choose their own targets" =
  let t = engine () in
  let ral = play_resolve t "Ral, Storm Conduit" [ R; U; U; U ] in
  main t;
  activate t ral "-2";
  settle t;
  [%test_eq: int] 2 (Cr_object.counter_count ral Loyalty);
  bolt t Seat_1;
  choose_order t 2;
  choose t [ "Seat_3" ];
  choose t [ "Seat_2" ];
  choose t [ "Seat_3" ];
  settle t;
  life t Seat_1 37;
  life t Seat_2 37;
  life t Seat_3 38
;;

let typed_land tname (kind : Subtype.t) =
  let def =
    { (D.Card_def.default ~name:tname ~coverage:Full) with subtypes = [ kind ] }
  in
  engine ~extra_defs:(String.Map.singleton tname def) ()
;;

let%test_unit "Spelunking checks the chosen Cave after drawing and lets its controller \
               order entry replacements"
  =
  let t = typed_land "Urza's Cave" Cave in
  let cave = top t "Urza's Cave" in
  ignore (play t "Spelunking" [ G; G; G ] : Cr_object.t);
  choose t [ "Urza's Cave" ];
  settle t;
  [%test_eq: Zone.t] Battlefield cave.zone;
  life t Seat_0 44;
  let town = hand t "Gohn, Town of Ruin" in
  main t;
  play_land t town;
  choose t [ "Enter untapped" ];
  settle t;
  assert (not town.tapped)
;;

let%test_unit "Warp Speed finds a Planet, counting distinct land names for its own \
               activation only"
  =
  let t = typed_land "Evendo, Waking Haven" Planet in
  let planet = top t "Evendo, Waking Haven" in
  let warp = play t "Warp Speed" [ G; G; G ] in
  choose t [ "Evendo" ];
  settle t;
  [%test_eq: Zone.t] Hand planet.zone;
  let basics = List.map [ "Forest"; "Forest"; "Island"; "Plains" ] ~f:(put t) in
  List.iter basics ~f:(fun o -> o.tapped <- true);
  let size = List.length (I.hand t Seat_0) in
  colors t [ U; U ];
  mana t 3;
  main t;
  assert (Option.is_none (A.find t warp "Strange new worlds"));
  mana t 1;
  main t;
  activate t warp "Strange new worlds";
  settle t;
  [%test_eq: Zone.t] Graveyard warp.zone;
  [%test_eq: int] (size + 2) (List.length (I.hand t Seat_0));
  [%test_eq: int] 0 (Mana_pool.total (pool t))
;;

let%test_unit "The Wandering Minstrel checks five Towns and buffs other creatures for \
               each"
  =
  let t = engine () in
  let minstrel = put t "The Wandering Minstrel" in
  List.iter
    [ "Treno, Dark City"
    ; "Starting Town"
    ; "Insomnia, Crown City"
    ; "Gohn, Town of Ruin"
    ; "Sharlayan, Nation of Scholars"
    ]
    ~f:(fun name -> ignore (put t name : Cr_object.t));
  ignore
    (until t (fun () -> Phase.equal (I.phase t) Begin_combat)
     : Seat.t * Action.Prompt_kind.t);
  settle t;
  let elemental = List.hd_exn (tokens t) in
  [%test_eq: int] 5 (List.length (eval t elemental).colors);
  [%test_eq: int] 2 (A.power t elemental);
  main t;
  mana t 3;
  colors t [ W; U; B; R; G ];
  activate t minstrel "Boost other";
  settle t;
  [%test_eq: int] 7 (A.power t elemental);
  [%test_eq: int] 1 (A.power t minstrel)
;;

let%test_unit "Molten Tide adds red for each tapped Mountain, including ones played later"
  =
  let t = engine () in
  let pyre = play_resolve t "Pyre Rhymer" [ R; R; R ] in
  let first = put t "Mountain" in
  colors t [ R ];
  main t;
  cast t Seat_0 pyre;
  settle t;
  [%test_eq: int] 4 (A.power t pyre);
  let next = hand t "Mountain" in
  main t;
  play_land t next;
  let spell = cost ~colored:[ R; R; R; R ] t 0 in
  pay t spell;
  assert (first.tapped && next.tapped);
  [%test_eq: int] 0 (Mana_pool.total (pool t));
  let forest = put t "Forest" in
  let double = cost t 2 in
  main t;
  assert (not (can_cast t double));
  assert (not forest.tapped)
;;

let%test_unit "The Gold Saucer asks the player to call a single deterministic flip" =
  let run call =
    let t = engine () in
    let town = put t "The Gold Saucer" in
    mana t 2;
    main t;
    activate t town "Flip a coin";
    choose t [ call ];
    settle t;
    token_count t Treasure
  in
  let heads = run "Heads" in
  [%test_eq: int] heads (run "Heads");
  [%test_eq: int] 1 (heads + run "Tails")
;;

let%test_unit "Kellan permits a land when declining a free cast. Thunderclap Drake \
               counts actual commander casts"
  =
  let t = Partner_test.with_deck (codie_deck ()) in
  let codie = List.hd_exn (I.command_zone t Seat_0) in
  ignore (put t "Kellan, the Kid" : Cr_object.t);
  let mountain = hand t "Mountain" in
  ignore (hand t "Goblin Glasswright" : Cr_object.t);
  mana t 3;
  main t;
  cast t Seat_0 codie;
  choose t [ "Decline" ];
  choose t [ sprintf "Mountain (#%d)" (Ids.Card_instance_id.to_int mountain.id) ];
  settle t;
  [%test_eq: Zone.t] Battlefield mountain.zone;
  [%test_eq: int] 1 (I.commander_casts t Seat_0);
  let drake = put t "Thunderclap Drake" in
  main t;
  mana t 2;
  colors t [ U ];
  activate t drake "Copy your next";
  settle t;
  [%test_eq: Zone.t] Graveyard drake.zone;
  bolt t Seat_1;
  choose t [ "Seat_2" ];
  settle t;
  life t Seat_1 37;
  life t Seat_2 37
;;

let%test_unit "Scrollboost copies preserve the number of targets and select two distinct \
               new ones"
  =
  let t = engine () in
  let spirit = put t "Spiritcall Enthusiast" in
  let goblin = play_resolve t "Goblin Glasswright" [ R; R ] in
  main t;
  colors t [ R ];
  cast t Seat_0 goblin;
  settle t;
  assert spirit.prepared;
  let codie = put t "Codie, Ravenous Codex" in
  let a = put t "Blazing Firesinger" in
  main t;
  colors t [ W; W ];
  cast t Seat_0 spirit ~target:(Permanent spirit.id);
  choose t [ "Goblin Glasswright" ];
  choose t [ "Codie" ];
  let labels, _, _ = options t in
  assert (not (List.exists labels ~f:(String.is_substring ~substring:"Codie")));
  choose t [ "Blazing Firesinger" ];
  settle t;
  [%test_eq: int list]
    [ 5; 4; 3; 4 ]
    (List.map [ spirit; goblin; codie; a ] ~f:(A.power t))
;;

let%test_unit "A one-target Scrollboost stays single-target and triggers Magecraft for \
               cast and copy"
  =
  let t = engine () in
  let spirit = put t "Spiritcall Enthusiast" in
  let target = put t "Clever Lumimancer" in
  let codie = put t "Codie, Ravenous Codex" in
  colors t [ W; U; B; R; G ];
  main t;
  activate t codie "Prepare each";
  settle t;
  colors t [ W; W ];
  main t;
  cast t Seat_0 spirit ~target:(Permanent target.id);
  choose t [];
  choose_order t 2;
  choose t [ "Spiritcall Enthusiast" ];
  settle t;
  [%test_eq: int] 6 (A.power t target);
  [%test_eq: int] 5 (A.power t spirit)
;;

let%test_unit "Molten Tide supplies fixed red alongside a separate choice for each \
               five-color land"
  =
  let t = engine () in
  let pyre = play_resolve t "Pyre Rhymer" [ R; R; R ] in
  colors t [ R ];
  main t;
  cast t Seat_0 pyre;
  settle t;
  ignore (put t "Leyline of the Guildpact" : Cr_object.t);
  let lantern = put t "Chromatic Lantern" in
  lantern.tapped <- true;
  let mountains = List.init 10 ~f:(fun _ -> put t "Mountain") in
  let blues count = List.init count ~f:(Fn.const Card.Color.U) in
  let spell = cost ~colored:(blues 10 @ List.init 10 ~f:(Fn.const Card.Color.R)) t 0 in
  let too_blue = cost ~colored:(blues 11) t 0 in
  main t;
  assert (not (can_cast t too_blue));
  pay t spell;
  assert (List.for_all mountains ~f:(fun o -> o.tapped));
  [%test_eq: int] 0 (Mana_pool.total (pool t));
  let extra = put t "Forest" in
  pay t (cost ~colored:[ U ] t 0);
  assert extra.tapped;
  [%test_eq: int] 1 (Mana_pool.total (pool t));
  pay t (cost ~colored:[ R ] t 0);
  [%test_eq: int] 0 (Mana_pool.total (pool t))
;;

let%test_unit "Copies can keep an illegal first target without displacing the only legal \
               second one"
  =
  let t = engine () in
  let spirit = put t "Spiritcall Enthusiast" in
  let target = put t "Goblin Glasswright" in
  let arena = put t "Hexhaven Dueling Arena" in
  let staff = put t "Twinning Staff" in
  mana t 11;
  colors t [ W; W; R ];
  let removal = hand t "Lightning Bolt" in
  main t;
  activate t arena ~target:(Permanent spirit.id) "Prepare a creature";
  settle t;
  cast t Seat_0 spirit ~target:(Permanent spirit.id);
  choose t [ "Goblin Glasswright" ];
  let scroll = List.hd_exn (I.stack_entries t) in
  activate t staff ~target:(Stack_item scroll.stack_id) "Copy an instant";
  cast t Seat_0 removal ~target:(Permanent spirit.id);
  settle t;
  [%test_eq: Zone.t] Graveyard spirit.zone;
  [%test_eq: int] 8 (A.power t target)
;;

let%test_unit "Zaffai uses announced X before reductions, scries and damages exactly one \
               random opponent"
  =
  let run x =
    let t = engine () in
    let healer = play_resolve t "Infirmary Healer" [ G; G ] in
    let diviner = put t "Diviner of Victory" in
    ignore (put t "Stormcatch Mentor" : Cr_object.t);
    ignore (put t "Zaffai, Thunder Conductor" : Cr_object.t);
    mana t (x - 1);
    colors t [ G ];
    main t;
    cast t Seat_0 healer ~target:(Player Seat_0);
    choose t [ sprintf "X = %d" x ];
    choose_order t 2;
    choose t [];
    settle t;
    life t Seat_0 (40 + x);
    [%test_eq: int] 2 (A.power t diviner);
    [%test_eq: int] (if x >= 4 then 1 else 0) (token_count t (Creature_type "Elemental"));
    let life_totals = List.map [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(I.life t) in
    [%test_eq: int list]
      (if x >= 9 then [ 30; 40; 40 ] else [ 40; 40; 40 ])
      (List.sort life_totals ~compare:Int.compare);
    life_totals
  in
  ignore (run 3 : int list);
  ignore (run 4 : int list);
  [%test_eq: int list] (run 9) (run 9)
;;

let%test_unit "Dragonsguard accumulates counters on cast and copy, then doubles the total"
  =
  let t = engine () in
  let healer = play_resolve t "Infirmary Healer" [ G; G ] in
  let druid = put t "Dragonsguard Elite" in
  ignore (put t "Codie, Ravenous Codex" : Cr_object.t);
  colors t [ G; G ];
  main t;
  cast t Seat_0 healer ~target:(Player Seat_0);
  choose t [ "X = 1" ];
  choose_order t 2;
  choose t [ "Seat_1" ];
  settle t;
  [%test_eq: int] 2 (Cr_object.counter_count druid Plus_one);
  mana t 4;
  colors t [ G; G ];
  main t;
  activate t druid "Double";
  settle t;
  [%test_eq: int] 4 (Cr_object.counter_count druid Plus_one)
;;

let%test_unit "Surveilling the third creature prepares Reanimate, which can take an \
               opponent's card"
  =
  let t = engine () in
  let researcher = put t "Grave Researcher" in
  let diviner = put t "Diviner of Victory" in
  List.iter [ "Dragonsguard Elite"; "Goblin Glasswright" ] ~f:(fun name ->
    ignore (grave t name : Cr_object.t));
  let third = top t "Lluwen, Exchange Student" in
  let creature = I.put_in_graveyard t ~owner:Seat_1 (from_catalog "Blazing Firesinger") in
  I.set_phase t ~active:Seat_0 Untap;
  choose t [ "Lluwen" ];
  settle t;
  assert researcher.prepared;
  [%test_eq: Zone.t] Graveyard third.zone;
  [%test_eq: int] 2 (A.power t diviner);
  colors t [ B ];
  main t;
  cast t Seat_0 researcher ~target:(Permanent creature.id);
  settle t;
  [%test_eq: Zone.t] Battlefield creature.zone;
  [%test_eq: Seat.t] Seat_0 (eval t creature).controller;
  assert creature.prepared;
  life t Seat_0 37
;;

let%test_unit "Diviner checks the opponent's mana value, then surveils after returning \
               the target"
  =
  let t = engine () in
  let source = play_resolve t "Diviner of Victory" [ U ] in
  let high = put ~owner:Seat_1 t "Blossom-Blessed Angel" in
  let low = put ~owner:Seat_1 t "Blazing Firesinger" in
  let card = top t "Forest" in
  colors t [ U; U ];
  main t;
  List.iter [ source; high ] ~f:(fun obj ->
    assert (Option.is_none (A.find ~target:(Permanent obj.id) t source "Unwind History")));
  cast t Seat_0 source ~target:(Permanent low.id);
  choose t [ "Forest" ];
  settle t;
  [%test_eq: Zone.t] Hand low.zone;
  [%test_eq: Zone.t] Graveyard card.zone;
  [%test_eq: int] 2 (A.power t source)
;;

let%test_unit "Lluwen pays either hybrid half and can exile only creature cards to \
               prepare at sorcery speed"
  =
  let t = engine () in
  let elf = play_resolve t "Lluwen, Exchange Student" [ B; B; G; G ] in
  colors t [ G ];
  main t;
  cast t Seat_0 elf;
  settle t;
  let pest = List.hd_exn (tokens t) in
  let basic = grave t "Forest" in
  let creature = grave t "Dragonsguard Elite" in
  let other = grave t "Blazing Firesinger" in
  I.set_phase t ~active:Seat_0 Upkeep;
  assert (Option.is_none (A.find t elf "Exile a creature"));
  main t;
  activate t elf "Exile a creature";
  let labels, low, high = options t in
  [%test_eq: int * int * int] (2, 1, 1) (List.length labels, low, high);
  choose t [ "Dragonsguard" ];
  settle t;
  [%test_eq: Zone.t] Exile creature.zone;
  List.iter [ other; basic ] ~f:(fun obj -> [%test_eq: Zone.t] Graveyard obj.zone);
  assert elf.prepared;
  colors t [ B ];
  main t;
  cast t Seat_0 elf;
  settle t;
  [%test_eq: int] 2 (token_count t (Creature_type "Pest"));
  I.set_phase t ~active:Seat_0 Untap;
  ignore
    (until t (fun () -> Phase.equal (I.phase t) Upkeep) : Seat.t * Action.Prompt_kind.t);
  attack t [ pest, Seat_1 ];
  settle t;
  life t Seat_0 41
;;

let%test_unit "Extus excludes legendary, opposing, and noncreature cards from the \
               Magecraft choice"
  =
  let t = engine () in
  let extus = put t "Extus, Oriq Overlord" in
  assert (E.has_keyword (eval t extus) Double_strike);
  let kept = grave t "Dragonsguard Elite" in
  let returned = grave t "Stormcatch Mentor" in
  let legendary = grave t "Codie, Ravenous Codex" in
  let basic = grave t "Island" in
  let other = I.put_in_graveyard t ~owner:Seat_1 (from_catalog "Blazing Firesinger") in
  bolt t Seat_1;
  let labels, _, _ = options t in
  [%test_eq: int] 2 (List.length labels);
  choose t [ "Stormcatch Mentor" ];
  settle t;
  [%test_eq: Zone.t] Hand returned.zone;
  List.iter [ basic; other; kept; legendary ] ~f:(fun obj ->
    [%test_eq: Zone.t] Graveyard obj.zone)
;;

let%test_unit "Mage Siege makes a noncreature-cast trigger. Reactor Raid can sacrifice \
               that Wizard"
  =
  let t = engine () in
  let lindblum = hand t "Lindblum, Industrial Regency" in
  colors t [ R; R; R ];
  main t;
  activate t lindblum "Mage Siege";
  settle t;
  let wizard = List.hd_exn (tokens t) in
  [%test_eq: Zone.t] Exile lindblum.zone;
  ignore (play_resolve t "Dragonsguard Elite" [ G; G ] : Cr_object.t);
  life t Seat_1 40;
  let midgar = hand t "Midgar, City of Mako" in
  let a = top t "Forest" in
  let b = top t "Mountain" in
  colors t [ B; B; B ];
  main t;
  activate t midgar "Reactor Raid";
  choose_order t 2;
  choose t [ "Wizard Token" ];
  settle t;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat -> life t seat 39);
  assert (not (Zone.equal wizard.zone Battlefield));
  [%test_eq: Zone.t] Exile midgar.zone;
  List.iter [ a; b ] ~f:(fun obj -> [%test_eq: Zone.t] Hand obj.zone);
  main t;
  play_land t midgar;
  settle t;
  assert midgar.tapped
;;

let%test_unit "Awaken cannot spend a creature for mana and sacrifice it again for a \
               discount"
  =
  let name = "Sacrificial mana creature" in
  let def =
    { (D.Card_def.default ~name ~coverage:Full) with mana_abilities = [ Treasure_sac ] }
  in
  let t = engine ~extra_defs:(String.Map.singleton name def) () in
  let source =
    I.put_on_battlefield
      t
      ~owner:Seat_0
      (Cr_rules_test.mk_card ~power:1 ~toughness:1 name)
  in
  let spell = hand t "Extus, Oriq Overlord" in
  mana t 4;
  colors t [ B ];
  main t;
  assert (Option.is_none (A.find t spell "Awaken the Blood Avatar"));
  let victim = put t "Goblin Glasswright" in
  main t;
  activate t spell "Awaken the Blood Avatar";
  let labels, low, high = options t in
  [%test_eq: int * int] (1, 1) (low, high);
  assert (String.is_substring (List.hd_exn labels) ~substring:"Goblin Glasswright");
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 1 ])));
  [%test_eq: Zone.t] Battlefield source.zone;
  [%test_eq: Zone.t] Hand spell.zone;
  choose t [ "Goblin Glasswright" ];
  settle t;
  List.iter [ victim; source; spell ] ~f:(fun obj ->
    [%test_eq: Zone.t] Graveyard obj.zone);
  [%test_eq: int] 0 (Mana_pool.total (pool t));
  [%test_eq: int] 1 (token_count t (Creature_type "Avatar"))
;;

let%test_unit "Biblioplex Tomekeeper can decline, prepare or unprepare. Rejoinder's tap \
               choice is optional"
  =
  List.iter
    [ "Choose no mode", false; "Prepare", true; "Unprepare", false ]
    ~f:(fun (label, ready) ->
      let t = engine () in
      let wizard =
        if String.equal label "Unprepare"
        then play_resolve t "Emeritus of Woe" [ B; B; B; B ]
        else put t "Emeritus of Woe"
      in
      ignore (play t "Biblioplex Tomekeeper" [ W; W; W; W ] : Cr_object.t);
      choose t [ label ];
      if not (String.equal label "Choose no mode") then choose t [ "Emeritus of Woe" ];
      settle t;
      [%test_eq: bool] ready wizard.prepared);
  List.iter
    [ "Leave as is", false, false; "Tap", false, true; "Untap", true, false ]
    ~f:(fun (label, initial, expected) ->
      let t = engine () in
      let interceptor = play_resolve t "Elite Interceptor" [ W ] in
      let other = put t "Stormcatch Mentor" in
      let card = top t "Island" in
      other.tapped <- initial;
      colors t [ W ];
      main t;
      cast t Seat_0 interceptor ~target:(Permanent other.id);
      choose t [ label ];
      settle t;
      [%test_eq: bool] expected other.tapped;
      [%test_eq: Zone.t] Hand card.zone)
;;

let%test_unit "Skycoach returns a non-Pilot to its owner, clearing its prior preparation" =
  let t = engine () in
  let pilot = play_resolve t "Skycoach Conductor" [ U; U; U ] in
  let other = put ~owner:Seat_1 t "Goblin Glasswright" in
  let borrowed =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      ~controller:Seat_0
      (from_catalog "Emeritus of Conflict")
  in
  let waypoint = put t "Skycoach Waypoint" in
  mana t 3;
  colors t [ U ];
  main t;
  activate t waypoint ~target:(Permanent borrowed.id) "Prepare";
  settle t;
  assert borrowed.prepared;
  List.iter [ pilot; other ] ~f:(fun obj ->
    assert (Option.is_none (A.find t pilot ~target:(Permanent obj.id) "All Aboard")));
  cast t Seat_0 pilot ~target:(Permanent borrowed.id);
  settle t;
  assert (not borrowed.prepared);
  [%test_eq: Seat.t] Seat_1 (eval t borrowed).controller
;;

let%test_unit "The first life gain prepares Bloodletting once. Seed Suture accepts each \
               hybrid half"
  =
  List.iter [ Card.Color.W; G ] ~f:(fun color ->
    let t = engine () in
    let leech = put t "Leech Collector" in
    let angel = play_resolve t "Blossom-Blessed Angel" [ W; W; W; W ] in
    colors t [ color; B ];
    main t;
    cast t Seat_0 angel ~target:(Permanent leech.id);
    settle t;
    assert leech.prepared;
    [%test_eq: int] 3 (A.power t leech);
    cast t Seat_0 leech;
    settle t;
    List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat -> life t seat 38);
    let inn = hand t "Adventurer's Inn" in
    main t;
    play_land t inn;
    settle t;
    life t Seat_0 43;
    assert (not leech.prepared))
;;

let%test_unit "Wheel of Fortune chooses all discards in APNAP order. Each opponent's \
               second draw triggers Vandal's Edit"
  =
  let t = engine () in
  let wheel = put t "Naktamun Lorespinner" in
  let mage = put t "Defacing Duskmage" in
  let waypoint = put t "Skycoach Waypoint" in
  mana t 3;
  colors t [ R; R; R ];
  main t;
  activate t waypoint ~target:(Permanent wheel.id) "Prepare";
  settle t;
  let hands = List.map (I.seats t) ~f:(fun seat -> seat, I.hand t seat) in
  cast t Seat_0 wheel;
  List.iter hands ~f:(fun (seat, hand) ->
    let labels, low, high = options t ~seat in
    let size = List.length hand in
    [%test_eq: int * int * int] (size, size, size) (List.length labels, low, high);
    act t seat (Choose_option_indices (List.range 0 size)));
  choose_order t 3;
  settle t;
  List.iter hands ~f:(fun (seat, hand) ->
    [%test_eq: int] 7 (List.length (I.hand t seat));
    List.iter hand ~f:(fun obj -> [%test_eq: Zone.t] Graveyard obj.zone));
  assert mage.prepared;
  colors t [ W; W; B ];
  I.set_phase t ~active:Seat_0 Upkeep;
  cast t Seat_0 mage;
  settle t;
  [%test_eq: int] 9 (List.length (I.hand t Seat_0));
  List.iter (I.seats t) ~f:(fun seat -> life t seat 38)
;;

let%test_unit "Dirgur counts mana value before discounts and only casts from hand \
               prepare Braingeyser"
  =
  let t = engine () in
  let dirgur = put t "Dirgur Focusmage" in
  let beater = put t "Storm Skreelix" in
  mana t 3;
  let from_hand = cost t 5 in
  main t;
  cast t Seat_0 from_hand;
  choose_order t 2;
  settle t;
  assert dirgur.prepared;
  [%test_eq: int] 4 (A.power t beater);
  [%test_eq: int] 0 (Mana_pool.total (pool t));
  let size = List.length (I.hand t Seat_1) in
  colors t [ U; U ];
  mana t 1;
  main t;
  cast t Seat_0 dirgur ~target:(Player Seat_1);
  choose t [ "X = 3" ];
  settle t;
  [%test_eq: int] (size + 3) (List.length (I.hand t Seat_1));
  [%test_eq: int] 6 (A.power t beater);
  assert (not dirgur.prepared)
;;

let%test_unit "A third spell prepares the Emeritus. The prepared Bolt itself counts as a \
               cast"
  =
  let t = engine () in
  let emeritus = put t "Emeritus of Conflict" in
  let singer = play_resolve t "Blazing Firesinger" [ R; R; R ] in
  colors t [ R; R; R ];
  main t;
  cast t Seat_0 singer;
  settle t;
  assert (not emeritus.prepared);
  let creature = hand t "Goblin Glasswright" in
  main t;
  cast t Seat_0 creature;
  settle t;
  assert emeritus.prepared;
  cast t Seat_0 emeritus ~target:(Player Seat_1);
  settle t;
  life t Seat_1 37;
  assert (not emeritus.prepared)
;;

let%test_unit "Two creature deaths prepare Emeritus of Woe at end step. Its tutor \
               selects a specific card"
  =
  let t = engine () in
  let vampire = put t "Emeritus of Woe" in
  List.iter [ "Goblin Glasswright"; "Clever Lumimancer" ] ~f:(fun name ->
    let victim = put t ~owner:Seat_1 name in
    ignore
      (play_resolve t "Lightning Bolt" [ R ] ~target:(Permanent victim.id) : Cr_object.t);
    [%test_eq: Zone.t] Graveyard victim.zone);
  assert (not vampire.prepared);
  I.set_phase t ~active:Seat_0 Postcombat_main;
  ignore
    (until t (fun () -> Phase.equal End_step (I.phase t)) : Seat.t * Action.Prompt_kind.t);
  settle t;
  assert vampire.prepared;
  let artifact = top t "Chromatic Orrery" in
  colors t [ B; B ];
  main t;
  cast t Seat_0 vampire;
  choose t [ "Chromatic Orrery" ];
  settle t;
  [%test_eq: Zone.t] Hand artifact.zone;
  assert (not vampire.prepared)
;;

let%test_unit "Stingerquill prepares at upkeep, accepts red or black, and can hit only \
               opponents"
  =
  List.iter [ Card.Color.R; B ] ~f:(fun color ->
    let t = engine () in
    let goblin = play_resolve t "Stingerquill Voxmancer" [ color ] in
    assert (not goblin.prepared);
    I.set_phase t ~active:Seat_0 Untap;
    ignore
      (until t (fun () -> Phase.equal Upkeep (I.phase t)) : Seat.t * Action.Prompt_kind.t);
    settle t;
    assert goblin.prepared;
    colors t [ color ];
    main t;
    assert (Option.is_none (A.find t goblin ~target:(Player Seat_0) "Vicious Verse"));
    cast t Seat_0 goblin ~target:(Player Seat_1);
    settle t;
    life t Seat_1 39)
;;

let%test_unit "Ashling's red survives cleanup but Magecraft counts restart on a new turn" =
  let t = engine () in
  ignore (put t "Ashling, Flame Dancer" : Cr_object.t);
  let loot () =
    let card = List.hd_exn (I.hand t Seat_0) in
    bolt t Seat_1;
    choose t [ Cr_object.physical_name card ];
    settle t
  in
  loot ();
  loot ();
  loot ();
  colors t [ G ];
  I.set_phase t ~active:Seat_0 End_step;
  Cleanup_discard_test.next_upkeep t;
  [%test_eq: int] 4 (pool t).r;
  [%test_eq: int] 4 (Mana_pool.total (pool t));
  loot ();
  loot ();
  life t Seat_3 36
;;

let%test_unit "Starting Town counts a controller's actual turns, including extra turns" =
  let t = engine () in
  for number = 1 to 4 do
    let town = hand t "Starting Town" in
    main t;
    play_land t town;
    settle t;
    [%test_eq: bool] (number > 3) town.tapped;
    if number < 4
    then (
      I.grant_extra_turn t Seat_0;
      I.set_phase t ~active:Seat_0 End_step;
      ignore
        (until t (fun () -> Phase.equal Upkeep (I.phase t))
         : Seat.t * Action.Prompt_kind.t))
  done
;;

let%test_unit "Codie's trigger copies a countered prepared spell without moving its \
               source"
  =
  let t = engine () in
  let wizard = put t "Emeritus of Conflict" in
  let codie = put t "Codie, Ravenous Codex" in
  let dragon = put t ~owner:Seat_1 "Prismari, the Inspiration" in
  colors t [ W; U; B; R; G; R ];
  main t;
  activate t codie "Prepare each";
  settle t;
  cast t Seat_0 wizard ~target:(Permanent dragon.id);
  choose t [ "Decline" ];
  choose t [ "Seat_2" ];
  settle t;
  life t Seat_2 37;
  [%test_eq: int] 0 dragon.damage_marked;
  [%test_eq: Zone.t] Battlefield wizard.zone;
  assert (not wizard.prepared)
;;

let%test_unit "Veyran repeats Codie on a prepared cast. Each copy triggers Magecraft but \
               cannot recast itself"
  =
  let t = engine () in
  let singer = play_resolve t "Blazing Firesinger" [ R; R; R ] in
  ignore (put t "Codie, Ravenous Codex" : Cr_object.t);
  let veyran = put t "Veyran, Voice of Duality" in
  colors t [ R; R; R ];
  main t;
  cast t Seat_0 singer;
  choose_order t 4;
  choose_order t 2;
  choose_order t 2;
  settle t;
  [%test_eq: int] 15 (pool t).r;
  [%test_eq: int] 8 (A.power t veyran)
;;

let%test_unit "Twinning Staff adds one copy per Storm instruction and none to zero" =
  let t = engine () in
  ignore (put t "Twinning Staff" : Cr_object.t);
  let first = play_resolve t "Tendrils of Agony" [ B; B; B; B ] ~target:(Player Seat_1) in
  [%test_eq: Zone.t] Graveyard first.zone;
  life t Seat_0 42;
  ignore (play_resolve t "Goblin Glasswright" [ R; R ] : Cr_object.t);
  ignore (play t "Tendrils of Agony" [ B; B; B; B ] ~target:(Player Seat_1) : Cr_object.t);
  choose t [ "Seat_1" ];
  choose t [ "Seat_2" ];
  choose t [ "Seat_3" ];
  settle t;
  life t Seat_0 50;
  life t Seat_1 34;
  life t Seat_2 38;
  life t Seat_3 38
;;

let%test_unit "The compiler accepts every new definition as Full and retains its \
               zero-cost loop guard"
  =
  let exceptions =
    List.filter_map
      (Deck.cards (codie_deck ()))
      ~f:(fun oracle ->
        let def = D.lookup oracle in
        match I.Validator.lint_card_def ~oracle def with
        | Ok (checked, []) ->
          [%test_eq: D.Coverage_tier.t] Full checked.coverage;
          None
        | Ok (_, warnings) -> Some (def.name, warnings)
        | Error reasons -> Some (def.name, reasons))
  in
  (* The existing Equip
     {0}
     definition is a built-in. The runtime compiler deliberately rejects unrestricted
     zero-cost activations. *)
  [%test_eq: (string * string list) list]
    [ ( "Lightning Greaves"
      , [ "activated[0] is a repeatable zero-cost activated ability (infinite loop risk)"
        ] )
    ]
    exceptions
;;

let%test_unit "Raise Dead returns only a chosen creature from its caster's graveyard" =
  let t = engine () in
  let source = play_resolve t "Cheerful Osteomancer" [ B; B; B; B ] in
  let rock = grave t "Spell Satchel" in
  let mine = grave t "Dragonsguard Elite" in
  let other = I.put_in_graveyard t ~owner:Seat_1 (from_catalog "Goblin Glasswright") in
  colors t [ B ];
  main t;
  List.iter [ rock; other ] ~f:(fun obj ->
    assert (Option.is_none (A.find t source ~target:(Permanent obj.id) "Raise Dead")));
  cast t Seat_0 source ~target:(Permanent mine.id);
  settle t;
  [%test_eq: Zone.t] Hand mine.zone;
  List.iter [ rock; other ] ~f:(fun obj -> [%test_eq: Zone.t] Graveyard obj.zone)
;;

let%test_unit "Aqueous Aria makes a flying Elemental and Rocket Volley requires a \
               nonbasic land"
  =
  let t = engine () in
  let composer = play_resolve t "Campus Composer" [ U; U; U; U ] in
  mana t 4;
  colors t [ U ];
  main t;
  cast t Seat_0 composer;
  settle t;
  let elemental = List.hd_exn (tokens t) in
  let ev = eval t elemental in
  assert (E.has_keyword ev Flying && E.has_creature_type ev "Elemental");
  [%test_eq: int] 3 (A.power t elemental);
  [%test_eq: Card.Color.t list] [ U; R ] ev.colors;
  let source = play_resolve t "Maelstrom Artisan" [ R; R; R ] in
  let forest = put t ~owner:Seat_2 "Forest" in
  let town = put t ~owner:Seat_1 "Starting Town" in
  colors t [ R; R ];
  main t;
  assert (Option.is_none (A.find t source ~target:(Permanent forest.id) "Rocket Volley"));
  cast t Seat_0 source ~target:(Permanent town.id);
  settle t;
  [%test_eq: Zone.t] Graveyard town.zone;
  [%test_eq: Zone.t] Battlefield forest.zone
;;

let%test_unit "Jadzi discards the chosen card as a cost. The Gold Saucer consumes \
               exactly two selected artifacts"
  =
  let t = engine () in
  let oracle = put t "Jadzi, Oracle of Arcavios" in
  let card = hand t "Chromatic Orrery" in
  main t;
  activate t oracle "Discard a card";
  choose t [ "Chromatic Orrery" ];
  [%test_eq: Zone.t] Graveyard card.zone;
  [%test_eq: Zone.t] Battlefield oracle.zone;
  settle t;
  [%test_eq: Zone.t] Hand oracle.zone;
  let saucer = put t "The Gold Saucer" in
  let first = put t "Spell Satchel" in
  let second = put t "Twinning Staff" in
  let keep = put t "Lightning Greaves" in
  let drawn = top t "Island" in
  mana t 3;
  main t;
  activate t saucer "Sacrifice two";
  let labels, low, high = options t in
  [%test_eq: int * int * int] (3, 2, 2) (List.length labels, low, high);
  choose t [ "Spell Satchel"; "Twinning Staff" ];
  List.iter [ first; second ] ~f:(fun obj -> [%test_eq: Zone.t] Graveyard obj.zone);
  [%test_eq: Zone.t] Battlefield keep.zone;
  [%test_eq: Zone.t] Library drawn.zone;
  settle t;
  [%test_eq: Zone.t] Hand drawn.zone
;;

let%test_unit "A copied spell triggers independent pumps and drains from each Magecraft \
               permanent"
  =
  let t = engine () in
  let singer = play_resolve t "Blazing Firesinger" [ R; R; R ] in
  let codie = put t "Codie, Ravenous Codex" in
  ignore (put t "Leonin Lightscribe" : Cr_object.t);
  ignore (put t "Witherbloom Apprentice" : Cr_object.t);
  ignore (put t "Witherbloom Pledgemage" : Cr_object.t);
  let opposing = put t ~owner:Seat_1 "Goblin Glasswright" in
  colors t [ R; R; R ];
  main t;
  cast t Seat_0 singer;
  choose_order t 4;
  choose_order t 3;
  settle t;
  [%test_eq: int] 3 (A.power t codie);
  [%test_eq: int] 2 (A.power t opposing);
  life t Seat_0 44;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat -> life t seat 38)
;;

let%test_unit "Opening actions follow turn order. Declining keeps a Leyline private in \
               hand"
  =
  let t = Game_start_test.start [ Seat_0; Seat_1 ] in
  let first = hand t "Leyline of the Guildpact" in
  let second = hand ~owner:Seat_1 t "Leyline of the Guildpact" in
  Game_start_test.keep_all t;
  choose t [];
  choose t ~seat:Seat_1 [ "Leyline" ];
  [%test_eq: Zone.t] Hand first.zone;
  [%test_eq: Zone.t] Battlefield second.zone;
  I.check_hidden_info_invariant t
;;

let%test_unit "Hexhaven's cheaper ability needs sorcery timing and an actual attacker" =
  let t = engine () in
  let arena = put t "Hexhaven Dueling Arena" in
  let attack_source = put t "Emeritus of Conflict" in
  let idle = put t "Dirgur Focusmage" in
  attack t [ attack_source, Seat_1 ];
  Combat.finish t;
  I.set_phase t ~active:Seat_0 End_combat;
  mana t 2;
  let offered (o : Cr_object.t) =
    Option.is_some (A.find t arena ~target:(Permanent o.id) "attacked this turn")
  in
  assert (not (offered attack_source));
  I.set_phase t ~active:Seat_0 Postcombat_main;
  assert (not (offered idle));
  activate t arena ~target:(Permanent attack_source.id) "attacked this turn";
  settle t;
  assert (attack_source.prepared && (not idle.prepared) && arena.tapped)
;;

let%test_unit "Capital City's cycling ability discards it as a cost, then draws a card" =
  let t = engine () in
  let city = hand t "Capital City" in
  let next = top t "Twinning Staff" in
  mana t 2;
  main t;
  activate t city "Cycling";
  [%test_eq: Zone.t] Graveyard city.zone;
  [%test_eq: Zone.t] Library next.zone;
  count_stack t 1;
  settle t;
  [%test_eq: Zone.t] Hand next.zone
;;

let%test_unit "Each two-color Town enters tapped and produces only its printed colors" =
  let towns : (string * Card.Color.t list) list =
    [ "Gohn, Town of Ruin", [ B; G ]
    ; "Gongaga, Reactor Town", [ R; G ]
    ; "Guadosalam, Farplane Gateway", [ G; U ]
    ; "Insomnia, Crown City", [ W; B ]
    ; "Rabanastre, Royal City", [ R; W ]
    ; "Sharlayan, Nation of Scholars", [ W; U ]
    ; "Treno, Dark City", [ U; B ]
    ]
  in
  List.iter towns ~f:(fun (name, pair) ->
    let t = engine () in
    let town = hand t name in
    play_land t town;
    settle t;
    assert (town.tapped && List.mem (eval t town).subtypes Town ~equal:Subtype.equal);
    town.tapped <- false;
    List.iter Card.Color.all ~f:(fun color ->
      let spell = cost t ~colored:[ color ] 0 in
      main t;
      [%test_eq: bool] (List.mem pair color ~equal:Card.Color.equal) (can_cast t spell)))
;;

let%test_unit "Humility removes enters-prepared text. An external ability can still \
               prepare the creature"
  =
  let t = engine () in
  ignore (put t "Humility" : Cr_object.t);
  let firesinger = play_resolve t "Blazing Firesinger" [ R; R; R ] in
  assert (not firesinger.prepared);
  let waypoint = put t "Skycoach Waypoint" in
  mana t 3;
  main t;
  activate t waypoint ~target:(Permanent firesinger.id) "Prepare";
  settle t;
  assert firesinger.prepared;
  colors t [ R; R; R ];
  main t;
  cast t Seat_0 firesinger;
  settle t;
  assert (not firesinger.prepared);
  [%test_eq: int] 5 (pool t).r
;;
