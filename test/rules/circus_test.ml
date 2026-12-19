open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module E = Evaluated_characteristics
module D = Cr_card_dsl
module J = Investigation_test

let put = J.put
let hand = J.hand
let main = J.main
let colors = J.colors
let mana = J.mana
let play = J.play
let play_resolve = J.play_resolve
let eval = J.eval
let options = J.options
let choose = J.choose
let count t = List.length (I.stack_entries t)
let life t seat n = [%test_eq: int] n (I.life t seat)
let treasures t n = [%test_eq: int] n (J.token_count t Treasure)
let to_grave t name = I.put_in_graveyard t ~owner:Seat_0 (from_catalog name)
let top t name = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog name)
let same (a : Cr_object.t) (b : Cr_object.t) = Ids.Card_instance_id.equal a.id b.id

let parsed () =
  Quadrille_core.Decklist.of_file "../../decks/circus_of_value.txt" |> Or_error.ok_exn
;;

let import list = Deck.of_decklist ~catalog:(force catalog) ~allow_wishboard:true list
let deck () = import (parsed ()) |> Result.ok_or_failwith

let game ?(seed = 124) () =
  let decks = Deck.replace_seat (force pod) ~seat:Seat_0 ~deck:(deck ()) in
  let t = Cr_rules_test.make_test_engine ~decks ~seed () in
  Cr_engine.set_check_invariants t true;
  main t;
  List.iter (I.seats t) ~f:(fun s -> I.set_hold_priority t s true);
  I.check_hidden_info_invariant t;
  t
;;

let order ?(seat = Seat.Seat_0) t =
  let labels, low, high = options ~seat t in
  [%test_eq: int * int] (List.length labels, List.length labels) (low, high);
  act t seat (Choose_option_indices (List.range 0 high))
;;

let%test_unit "Attraction deck and Rule-0 wishboard are disjoint from the hundred" =
  let list = parsed () in
  assert (Result.is_error (Deck.of_decklist ~catalog:(force catalog) list));
  assert (
    Result.is_error (import { list with attractions = List.take list.attractions 9 }));
  let duplicate = List.hd_exn list.attractions in
  assert (
    Result.is_error (import { list with attractions = duplicate :: list.attractions }));
  let wrong = Quadrille_core.Decklist.Entry.make ~name:"Sol Ring" () in
  assert (Result.is_error (import { list with attractions = wrong :: list.attractions }));
  let d = deck () in
  [%test_eq: Deck.t] d (Deck.t_of_yojson (Deck.yojson_of_t d));
  let t = game () in
  [%test_eq: int * int * int * int]
    (1, 99, 22, 23)
    ( List.length (I.command_zone t Seat_0)
    , List.length (I.library t Seat_0) + List.length (I.hand t Seat_0)
    , List.length (I.attraction_deck t Seat_0)
    , List.length (I.wishboard t Seat_0) );
  let rides t = List.map (I.attraction_deck t Seat_0) ~f:Cr_object.physical_name in
  [%test_eq: string list] (rides t) (rides (game ()));
  assert (not (List.equal String.equal (rides t) (rides (game ~seed:125 ()))))
;;

let%test_unit "Wishboard opt-in excludes companion and maybeboard cards" =
  let text = In_channel.read_all "../../decks/circus_of_value.txt" in
  let replacing section =
    String.substr_replace_all text ~pattern:"Sideboard:" ~with_:section
    |> Quadrille_core.Decklist.of_string
    |> Or_error.ok_exn
    |> import
  in
  assert (Result.is_ok (replacing "Wishboard:"));
  List.iter
    [ "Companion:"
    ; "Maybeboard:"
    ; "[Considering]"
    ; "// Maybeboard (23)"
    ; "Sideboard:\nCompanion: Sol Ring"
    ; "Sideboard:\n1 Island [Maybeboard]"
    ]
    ~f:(fun section -> assert (Result.is_error (replacing section)))
;;

let%test_unit "Wishes choose a matching owned card, can decline, and exile on resolution" =
  List.iter
    [ "Burning Wish", [ Card.Color.R; R ], "Time Warp", "Big Score"
    ; "Cunning Wish", [ U; U; U ], "Big Score", "Time Warp"
    ]
    ~f:(fun (name, cost, choose_name, forbidden) ->
      let t = game () in
      let spell = play t name cost in
      let choices, _, _ = options t in
      assert (not (List.mem choices forbidden ~equal:String.equal));
      choose t [ choose_name ];
      settle t;
      [%test_eq: Zone.t] Exile spell.zone;
      [%test_eq: int] 22 (List.length (I.wishboard t Seat_0));
      assert (
        List.exists (I.hand t Seat_0) ~f:(fun o ->
          String.equal (Cr_object.name o) choose_name));
      let second = play t name cost in
      choose t [ "Decline" ];
      settle t;
      [%test_eq: Zone.t] Exile second.zone;
      [%test_eq: int] 22 (List.length (I.wishboard t Seat_0)))
;;

let%test_unit "Additional discards are chosen before payment and are never drawn cards" =
  List.iter
    [ "Big Score", 4, 2
    ; "Seize the Spoils", 3, 1
    ; "Unexpected Windfall", 4, 2
    ; "Thrill of Possibility", 2, 0
    ; "Pirate's Pillage", 4, 2
    ]
    ~f:(fun (name, n, expected) ->
      let t = engine () in
      let cost = hand t "Ancestral Vision" in
      let before = List.length (I.hand t Seat_0) in
      let spell = play t name (List.init n ~f:(Fn.const Card.Color.R)) in
      let labels, lo, hi = options t in
      [%test_eq: int * int] (1, 1) (lo, hi);
      assert (not (List.exists labels ~f:(String.is_substring ~substring:name)));
      choose t [ "Ancestral Vision" ];
      [%test_eq: Zone.t * Zone.t] (Graveyard, Stack) (cost.zone, spell.zone);
      settle t;
      [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0));
      treasures t expected)
;;

let%test_unit "Prismari Command keeps separate targets and both modes can choose one \
               player"
  =
  let t = engine () in
  let art = put t "Sol Ring" in
  ignore (play t "Prismari Command" [ U; R; R ] : Cr_object.t);
  choose t [ "Destroy target artifact"; "Deal 2" ];
  choose t [ "Seat_2" ];
  settle t;
  life t Seat_2 38;
  [%test_eq: Zone.t] Graveyard art.zone;
  ignore (play t "Prismari Command" [ U; R; R ] : Cr_object.t);
  choose t [ "Deal 2"; "creates a Treasure" ];
  choose t [ "Seat_0" ];
  choose t [ "Seat_0" ];
  settle t;
  life t Seat_0 38;
  treasures t 1
;;

let%test_unit "Izzet Charm allows the caster to pay, deals two, or draws before a chosen \
               discard"
  =
  List.iter [ true; false ] ~f:(fun pay ->
    let t = engine () in
    ignore (play ~target:(Player Seat_2) t "Lightning Bolt" [ R ] : Cr_object.t);
    ignore (play t "Izzet Charm" [ U; R; R; R ] : Cr_object.t);
    choose t [ "Counter a noncreature" ];
    choose t [ (if pay then "Pay {2}" else "Decline") ];
    settle t;
    life t Seat_2 (if pay then 37 else 40);
    [%test_eq: int] (if pay then 0 else 2) (I.mana_pool t Seat_0).r);
  let t = engine () in
  let creature = put ~owner:Seat_1 t "Young Pyromancer" in
  ignore (play t "Izzet Charm" [ U; R ] : Cr_object.t);
  choose t [ "Deal 2" ];
  settle t;
  [%test_eq: Zone.t] Graveyard creature.zone;
  let a, b = top t "Stock Up", top t "Windfall" in
  ignore (play t "Izzet Charm" [ U; R ] : Cr_object.t);
  choose t [ "Draw two" ];
  choose t [ "Stock Up"; "Windfall" ];
  settle t;
  [%test_eq: Zone.t * Zone.t] (Graveyard, Graveyard) (a.zone, b.zone)
;;

let%test_unit "Prismari Command prompts the player who drew and gives Treasure to the \
               other target"
  =
  let t = engine () in
  let first = I.put_on_top_of_library t ~owner:Seat_1 (from_catalog "Stock Up") in
  let second = I.put_on_top_of_library t ~owner:Seat_1 (from_catalog "Windfall") in
  ignore (play t "Prismari Command" [ U; R; R ] : Cr_object.t);
  choose t [ "draws two"; "creates a Treasure" ];
  choose t [ "Seat_1" ];
  choose t [ "Seat_2" ];
  choose t ~seat:Seat_1 [ "Stock Up"; "Windfall" ];
  settle t;
  [%test_eq: Zone.t * Zone.t] (Graveyard, Graveyard) (first.zone, second.zone);
  [%test_eq: Seat.t] Seat_2 (J.only t Treasure).controller
;;

let%test_unit "Thousand-Year Storm counts earlier spells at trigger time, including its \
               controller only"
  =
  let t = engine () in
  ignore (put t "Thousand-Year Storm" : Cr_object.t);
  ignore (play_resolve t "Pyretic Ritual" [ R; R ] : Cr_object.t);
  ignore (play ~target:(Player Seat_1) t "Lightning Bolt" [] : Cr_object.t);
  choose t [ "Seat_2" ];
  settle t;
  life t Seat_1 37;
  life t Seat_2 37;
  [%test_eq: int] 2 (I.mana_pool t Seat_0).r
;;

let%test_unit "Deflecting Swat is free with a commander, redirects spells and abilities" =
  let t = engine () in
  let commander = List.hd_exn (I.command_zone t Seat_0) in
  let c = (Cr_object.For_view.oracle commander).mana_cost in
  colors t c.colored;
  mana t c.generic;
  cast t Seat_0 commander;
  settle t;
  let swat = hand t "Deflecting Swat" in
  ignore (play ~target:(Player Seat_1) t "Lightning Bolt" [ R ] : Cr_object.t);
  let sid = (List.hd_exn (I.stack_entries t)).stack_id in
  cast ~target:(Stack_item sid) t Seat_0 swat;
  choose t [ "Seat_3" ];
  settle t;
  life t Seat_1 40;
  life t Seat_3 37
;;

let rolls t =
  List.filter_map (Cr_engine.events t) ~f:(fun e ->
    match e.payload with
    | Dice_rolled { seat; visit; rolls; result; attractions; _ } ->
      Some (seat, visit, rolls, result, attractions)
    | _ -> None)
;;

let last_roll t = List.last_exn (rolls t)

let result t =
  let _, _, _, n, _ = last_roll t in
  n
;;

let command t first second =
  ignore (play t "Command Performance" [ U; U ] : Cr_object.t);
  choose t [ first; second ]
;;

let visit t = command t "Roll to visit" "tickets"

let visit_resolve t =
  visit t;
  settle t
;;

let keyword t o kw = E.has_keyword (eval t o) kw

let trigger t =
  main t;
  I.set_phase t ~active:Seat_0 Draw;
  ignore
    (until t (fun () -> Phase.equal (I.phase t) Precombat_main)
     : Seat.t * Action.Prompt_kind.t)
;;

let%test_unit "Opening uses the top Attraction, tickets accumulate and a destroyed ride \
               goes to the junkyard"
  =
  let t = game () in
  let first = List.hd_exn (I.attraction_deck t Seat_0) in
  command t "Open" "tickets";
  settle t;
  [%test_eq: int] 2 (I.tickets t Seat_0);
  [%test_eq: Zone.t] Battlefield first.zone;
  assert (E.is_artifact (eval t first));
  [%test_eq: int] 21 (List.length (I.attraction_deck t Seat_0));
  ignore (play t "Abrade" [ R; R ] : Cr_object.t);
  choose t [ "Destroy target artifact" ];
  settle t;
  [%test_eq: Zone.t] Junkyard first.zone;
  assert (same first (List.hd_exn (I.junkyard t Seat_0)));
  trigger t;
  assert (List.is_empty (rolls t));
  let o = play_resolve t "Monitor Monitor" [ U; U; U; U ] in
  assert (E.is_creature (eval t o));
  [%test_eq: int] 20 (List.length (I.attraction_deck t Seat_0))
;;

let%test_unit "A player with just an open Attraction can see the empty deck and Junkyard" =
  let t = engine () in
  assert (Option.is_none (I.player_status t Seat_0));
  ignore (put t "Information Booth" : Cr_object.t);
  let status = Option.value_exn (I.player_status t Seat_0) in
  [%test_eq: int * string list] (0, []) (status.attraction_deck_count, status.junkyard)
;;

let%test_unit "Precombat main rolls before priority and each matching Attraction \
               triggers in chosen order"
  =
  let t = game () in
  let a = put t "Information Booth"
  and b = put t "Concession Stand" in
  ignore (put ~owner:Seat_1 t "Clown Extruder" : Cr_object.t);
  let rec loop n =
    assert (n > 0);
    trigger t;
    let s, v, rs, r, names = last_roll t in
    [%test_eq: Seat.t * bool * int list] (Seat_0, true, [ r ]) (s, v, rs);
    if List.mem (Deck.attraction_lights (Cr_object.name a)) r ~equal:Int.equal
    then (
      [%test_eq: int * int] (2, 2) (List.length names, I.visits_this_turn t Seat_0);
      assert (List.mem names (Cr_object.name b) ~equal:String.equal);
      order t;
      let before = List.length (I.hand t Seat_0) in
      settle t;
      [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0));
      [%test_eq: int] 1 (J.token_count t Food))
    else (
      assert (List.is_empty names);
      loop (n - 1))
  in
  loop 25
;;

let%test_unit "Roll replacements stack, ignoring three dice, and only one Wyll ability \
               triggers"
  =
  let t = engine () in
  List.iter [ "Barbarian Class"; "Pixie Guide" ] ~f:(fun n ->
    ignore (put t n : Cr_object.t));
  let w = put t "Wyll, Blade of Frontiers" in
  visit_resolve t;
  let _, _, rs, n, _ = last_roll t in
  [%test_eq: int] 4 (List.length rs);
  [%test_eq: int] (List.max_elt rs ~compare:Int.compare |> Option.value_exn) n;
  [%test_eq: int] 1 (J.counters w)
;;

let%test_unit "Beeble's controller chooses the ignored roll even on an opponent's turn" =
  let t = engine () in
  let b = put t "Bamboozling Beeble" in
  mana t 1;
  A.activate t b ~target:(Player Seat_1) "Choose a die";
  settle t;
  let roll () =
    let o = hand t ~owner:Seat_1 "Command Performance" in
    I.set_phase t ~active:Seat_1 Precombat_main;
    I.add_mana t Seat_1 (Color U) 2;
    cast t Seat_1 o;
    choose t ~seat:Seat_1 [ "Roll to visit"; "tickets" ]
  in
  roll ();
  let opts, _, _ = options t in
  [%test_eq: int] 2 (List.length opts);
  act t Seat_0 (Choose_option_indices [ 0 ]);
  settle t;
  let s, _, rs, n, _ = last_roll t in
  [%test_eq: Seat.t * int * int] (Seat_1, 2, List.last_exn rs) (s, List.length rs, n);
  roll ();
  settle t;
  let _, _, rs, _, _ = last_roll t in
  [%test_eq: int] 1 (List.length rs)
;;

let%test_unit "A paid reroll can be declined, then used once, and resumes the next \
               instruction"
  =
  let t = engine () in
  let _o = put t "Monitor Monitor" in
  mana t 3;
  visit t;
  choose t [ "Keep" ];
  settle t;
  visit t;
  choose t [ "Pay" ];
  settle t;
  let _, _, rs, r, _ = last_roll t in
  [%test_eq: int * int] (2, List.last_exn rs) (List.length rs, r);
  visit_resolve t;
  let _, _, rs, _, _ = last_roll t in
  [%test_eq: int * int * int]
    (3, 1, 6)
    (List.length (rolls t), List.length rs, I.tickets t Seat_0)
;;

let%test_unit "Choose a reroll source, then pay a different one on the same die" =
  let t = engine () in
  let a = put t "Monitor Monitor" in
  let b = put t "Monitor Monitor" in
  mana t 3;
  visit t;
  let source (o : Cr_object.t) = sprintf "(#%d)" (Ids.Card_instance_id.to_int o.id) in
  let opts, _, _ = options t in
  [%test_eq: int] 3 (List.length opts);
  choose t [ source a ];
  let opts, _, _ = options t in
  [%test_eq: int] 2 (List.length opts);
  choose t [ source b ];
  settle t;
  let _, _, rs, n, _ = last_roll t in
  [%test_eq: int * int] (3, n) (List.length rs, List.last_exn rs);
  visit_resolve t;
  let _, _, rs, _, _ = last_roll t in
  [%test_eq: int] 1 (List.length rs)
;;

let%test_unit "The roller orders Beeble and advantage before the dice are thrown" =
  let t = engine () in
  let b = put t "Bamboozling Beeble" in
  ignore (put t "Pixie Guide" : Cr_object.t);
  mana t 1;
  A.activate t b ~target:(Player Seat_0) "Choose a die";
  settle t;
  visit t;
  choose t [ "chooses a die"; "lowest" ];
  let opts, _, _ = options t in
  [%test_eq: int] 3 (List.length opts);
  act t Seat_0 (Choose_option_indices [ 1 ]);
  settle t;
  match last_roll t with
  | _, _, [ a; _; c ], n, _ -> [%test_eq: int] (Int.max a c) n
  | _ -> failwith "Expected three dice"
;;

let%test_unit "Two entry d6 set base characteristics and exchange works in both \
               directions"
  =
  let t = engine () in
  let o = play_resolve t "Vedalken Squirrel-Whacker" [ U; U; U; U ] in
  let p, q =
    match rolls t with
    | [ (_, false, [ a ], _, _); (_, false, [ b ], _, _) ] -> a, b
    | _ -> failwith "Expected two independent rolls"
  in
  let check a b =
    [%test_eq: int option * int option]
      (Some a, Some b)
      ((eval t o).base_power, (eval t o).base_toughness)
  in
  check p q;
  visit t;
  choose t [ "base power" ];
  settle t;
  let _, _, rs, n, _ = last_roll t in
  [%test_eq: int] p n;
  let p' = List.hd_exn rs in
  check p' q;
  visit t;
  choose t [ "base toughness" ];
  settle t;
  let _, _, rs, n, _ = last_roll t in
  [%test_eq: int] q n;
  check p' (List.hd_exn rs)
;;

let%test_unit "Class levels cannot be skipped and grant cumulative abilities" =
  let t = engine () in
  let c = put t "Barbarian Class"
  and o = put t "Young Pyromancer" in
  colors t [ R; R; R; R; R ];
  assert (Option.is_none (A.find t c "Level 3"));
  A.activate t c "Level 2";
  settle t;
  [%test_eq: int] 2 (I.level t c);
  assert (not (keyword t o Haste));
  assert (Option.is_none (A.find t c "Level 2"));
  A.activate t c "Level 3";
  settle t;
  assert (keyword t o Haste);
  visit t;
  choose t [ "Young Pyromancer" ];
  settle t;
  [%test_eq: int] 4 (E.effective_power (eval t o));
  assert (keyword t o Menace)
;;

(* A fresh main phase samples the engine's real stream. Stop at the first matching light
   without resolving or skipping any decision. *)
let visit_lit t o =
  let lights = Deck.attraction_lights (Cr_object.name o) in
  let rec loop n =
    assert (n > 0);
    trigger t;
    if not (List.mem lights (result t) ~equal:Int.equal)
    then (
      settle t;
      loop (n - 1))
  in
  loop 32
;;

let go_to_end ?(active = Seat.Seat_0) t =
  I.set_phase t ~active Postcombat_main;
  ignore
    (until t (fun () -> Phase.equal (I.phase t) End_step) : Seat.t * Action.Prompt_kind.t)
;;

let imprint t (myra : Cr_object.t) (ride : Cr_object.t) (target : Cr_object.t) =
  let mv =
    Cr_mana_cost.mana_value
      (Cr_mana_cost.of_protocol (Cr_object.For_view.oracle target).mana_cost)
  in
  mana t mv;
  main t;
  A.activate t myra ~target:(Permanent target.id) "midway";
  choose t [ Cr_object.name ride ];
  settle t;
  [%test_eq: Zone.t] Exile target.zone;
  [%test_eq: int] 1 (Cr_object.counter_count ride (Generic "midway"));
  assert (same target (List.hd_exn (I.visit_links t ride)))
;;

let%test_unit "Myra opens only on hand casts and imprints survive Myra's departure" =
  let t = game () in
  let myra = put t "Myra the Magnificent" in
  ignore (play_resolve t "Strike It Rich" [ R ] : Cr_object.t);
  [%test_eq: int] 21 (List.length (I.attraction_deck t Seat_0));
  let t = game () in
  let myra = put t (Cr_object.name myra)
  and ride = put t "Information Booth" in
  let card = to_grave t "Lightning Bolt" in
  assert (Option.is_none (A.find t myra ~target:(Permanent card.id) "midway"));
  imprint t myra ride card;
  ignore
    (play_resolve ~target:(Permanent myra.id) t "Swords to Plowshares" [ W ]
     : Cr_object.t);
  assert (Zone.equal myra.zone Exile);
  let v = put t "Veyran, Voice of Duality" in
  visit_lit t ride;
  order t;
  choose t [ "targeting Seat_2" ];
  order t;
  settle t;
  [%test_eq: int] 4 (E.effective_power (eval t v));
  [%test_eq: Zone.t] Exile card.zone;
  [%test_eq: int] 21 (List.length (I.attraction_deck t Seat_0));
  life t Seat_2 37
;;

let%test_unit "Rise and Shine uses a fixed group and only adds counters to the animated \
               artifacts"
  =
  List.iter [ true; false ] ~f:(fun overload ->
    let t = engine () in
    let a = put t "Sol Ring"
    and b = put t "Arcane Signet" in
    let enemy = put ~owner:Seat_1 t "Sol Ring" in
    let existing = put t "Ornithopter" in
    let spell = hand t "Rise and Shine" in
    colors t [ U; U; U; U; U; U ];
    if overload
    then A.activate t spell "Overload"
    else cast t Seat_0 spell ~target:(Permanent b.id);
    settle t;
    [%test_eq: int * int * int * int]
      ((if overload then 4 else 0), 4, 0, 0)
      (J.counters a, J.counters b, J.counters enemy, J.counters existing);
    [%test_eq: int * int]
      (4, 4)
      (E.effective_power (eval t b), E.effective_toughness (eval t b)))
;;

let%test_unit "Mastery lets its controller cast each copy in a chosen order and keeps \
               the cards exiled"
  =
  List.iter [ true; false ] ~f:(fun all ->
    let t = engine () in
    let a = to_grave t "Boltwave"
    and b = to_grave t "Strike It Rich"
    and c = to_grave t "Sol Ring" in
    let spell = hand t "Mizzix's Mastery" in
    colors t (List.init 8 ~f:(Fn.const Card.Color.R));
    if all
    then A.activate t spell "Overload"
    else cast t Seat_0 spell ~target:(Permanent a.id);
    if all then choose t [ "Strike It Rich" ];
    choose t [ "Boltwave" ];
    settle t;
    [%test_eq: Zone.t * Zone.t * Zone.t * Zone.t]
      (Exile, (if all then Exile else Graveyard), Graveyard, Exile)
      (a.zone, b.zone, c.zone, spell.zone);
    life t Seat_1 37;
    treasures t (Bool.to_int all))
;;

let%test_unit "Haunted House grants haste and exiles at its controller's next end step" =
  let t = engine () in
  let ride = put t "Haunted House"
  and victim = to_grave t "Young Pyromancer" in
  visit_lit t ride;
  settle t;
  [%test_eq: Zone.t] Battlefield victim.zone;
  assert (keyword t victim Haste);
  go_to_end ~active:Seat_1 t;
  settle t;
  [%test_eq: Zone.t] Battlefield victim.zone;
  go_to_end t;
  settle t;
  [%test_eq: Zone.t] Exile victim.zone
;;

let%test_unit "Storybook Ride counts all matching visits and orders still-exiled cards \
               at the next end step"
  =
  let t = engine () in
  let ride = put t "Storybook Ride" in
  ignore (put t "Storybook Ride" : Cr_object.t);
  visit_lit t ride;
  order t;
  let first = top t "Pyretic Ritual" in
  let second = top t "Strike It Rich" in
  settle t;
  [%test_eq: int] 2 (I.visits_this_turn t Seat_0);
  [%test_eq: int] 4 (List.length (I.exile t Seat_0));
  assert (I.has_play_permission t Seat_0 first);
  assert (I.has_play_permission t Seat_0 second);
  colors t [ R ];
  main t;
  cast t Seat_0 second;
  settle t;
  go_to_end t;
  order t;
  order t;
  settle t;
  [%test_eq: Zone.t * Zone.t] (Library, Graveyard) (first.zone, second.zone);
  [%test_eq: int] 0 (List.length (I.exile t Seat_0))
;;

let%test_unit "Storybook Ride skips the end step trigger after all its cards leave exile" =
  let t = engine () in
  let ride = put t "Storybook Ride" in
  visit_lit t ride;
  let card = top t "Strike It Rich" in
  settle t;
  [%test_eq: Zone.t] Exile card.zone;
  colors t [ R ];
  main t;
  cast t Seat_0 card;
  settle t;
  [%test_eq: Zone.t] Graveyard card.zone;
  go_to_end t;
  [%test_eq: int] 0 (count t)
;;

let%test_unit "Galazeth grants an artifact a nonsacrificing tap only for instant and \
               sorcery spells"
  =
  let t = engine () in
  ignore (play_resolve t "Galazeth Prismari" [ U; R; U; R ] : Cr_object.t);
  treasures t 1;
  let tr = J.only t Treasure in
  ignore (play_resolve ~target:(Player Seat_2) t "Lightning Bolt" [] : Cr_object.t);
  assert tr.tapped;
  treasures t 1;
  let rock = put t "Staff of the Flame Magus" in
  let creature = hand t "Young Pyromancer" in
  colors t [ R ];
  assert (Option.is_none (A.find t creature ""));
  ignore (play_resolve t "Pyretic Ritual" [] : Cr_object.t);
  assert rock.tapped;
  life t Seat_2 37
;;

let%test_unit "Lute produces two of one color and preserves the restriction on excess \
               mana"
  =
  let t = engine () in
  let lute = put t "Resonating Lute" in
  let mana_source = put t "Island" in
  let charm = hand t "Izzet Charm" in
  assert (Option.is_none (A.find t charm ""));
  ignore (play_resolve ~target:(Player Seat_2) t "Lightning Bolt" [] : Cr_object.t);
  assert mana_source.tapped;
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  let creature = hand t "Young Pyromancer" in
  mana t 1;
  assert (Option.is_none (A.find t creature ""));
  ignore (play_resolve ~target:(Player Seat_2) t "Lightning Bolt" [] : Cr_object.t);
  life t Seat_2 34;
  [%test_eq: int] 1 (Mana_pool.total (I.mana_pool t Seat_0));
  let before = List.length (I.hand t Seat_0) in
  for _ = 1 to 7 - before do
    ignore (hand t "Island" : Cr_object.t)
  done;
  A.activate t lute "Draw a card";
  settle t;
  [%test_eq: int] (Int.max 7 before + 1) (List.length (I.hand t Seat_0));
  let t = engine () in
  ignore (put t "Resonating Lute" : Cr_object.t);
  ignore (play ~target:(Player Seat_1) t "Lightning Bolt" [ R ] : Cr_object.t);
  let sid = (List.hd_exn (I.stack_entries t)).stack_id in
  let mana_source = put t "Mountain" in
  ignore (play_resolve ~target:(Stack_item sid) t "Counterspell" [] : Cr_object.t);
  assert mana_source.tapped;
  life t Seat_1 40
;;

let special t (card : Cr_object.t) action =
  let index =
    List.find_mapi_exn (priority t Seat_0) ~f:(fun i -> function
      | Special_action x
        when Ids.Card_instance_id.equal card.id x.card_id && Poly.equal action x.action ->
        Some i
      | _ -> None)
  in
  I.round_trip_suspension t;
  act t Seat_0 (Choose_legal_index { index; mana_constraint = None })
;;

let upkeep ?(active = Seat.Seat_0) t =
  I.set_phase t ~active Untap;
  ignore
    (until t (fun () -> Phase.equal (I.phase t) Upkeep) : Seat.t * Action.Prompt_kind.t)
;;

let%test_unit "Suspend and Myra can both cast a card with no mana cost but a normal hand \
               cast cannot"
  =
  List.iter [ false; true ] ~f:(fun imprinting ->
    List.iter
      [ "Ancestral Vision", 4, [ Card.Color.U ]; "Inevitable Betrayal", 3, [ U; U; U ] ]
      ~f:(fun (name, time, cost) ->
        let t = engine () in
        let victim =
          I.put_on_top_of_library t ~owner:Seat_2 (from_catalog "Young Pyromancer")
        in
        let before = List.length (I.hand t Seat_2) in
        let card = if imprinting then to_grave t name else hand t name in
        if imprinting
        then (
          let myra = put t "Myra the Magnificent" in
          let ride = put t "Information Booth" in
          imprint t myra ride card;
          visit_lit t ride;
          order t)
        else (
          assert (Option.is_none (A.find t card ~target:(Player Seat_2) ""));
          colors t cost;
          main t;
          special t card (`Suspend time);
          [%test_eq: int] 0 (count t);
          [%test_eq: Zone.t] Exile card.zone;
          let remaining n =
            [%test_eq: int] n (Cr_object.counter_count card (Generic "time"))
          in
          remaining time;
          upkeep t ~active:Seat_1;
          settle t;
          remaining time;
          for i = 1 to time do
            upkeep t;
            [%test_eq: int] 1 (count t);
            if i < time
            then (
              settle t;
              remaining (time - i))
          done);
        choose t [ "targeting Seat_2" ];
        if time = 3 then choose t [ "Young Pyromancer" ];
        settle t;
        [%test_eq: Zone.t] (if imprinting then Exile else Graveyard) card.zone;
        if time = 4
        then [%test_eq: int] (before + 3) (List.length (I.hand t Seat_2))
        else (
          [%test_eq: Zone.t] Battlefield victim.zone;
          [%test_eq: Seat.t] Seat_0 (eval t victim).controller)))
;;

let%test_unit "Foretell is a hidden special action, with later casting and stronger \
               damage from exile"
  =
  let t = engine () in
  let card = hand t "Delayed Blast Fireball" in
  mana t 2;
  special t card `Foretell;
  [%test_eq: int] 0 (count t);
  [%test_eq: Zone.t] Exile card.zone;
  assert (card.face_down && Card.Visibility.is_visible_to card.visibility Seat_0);
  assert (not (Card.Visibility.is_visible_to card.visibility Seat_1));
  I.check_hidden_info_invariant t;
  colors t [ R; R; R; R; R; R ];
  main t;
  assert (Option.is_none (A.find t card ""));
  go_to_end t;
  Cleanup_discard_test.next_upkeep t;
  let mine = put t "Young Pyromancer" in
  let enemy = put t ~owner:Seat_3 "Galazeth Prismari" in
  colors t [ R; R; R; R; R; R ];
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
    ignore (priority t s : Action.Legal_choice.t list);
    pass t s);
  A.activate t card "Foretold";
  assert (not card.face_down);
  settle t;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat -> life t seat 35);
  life t Seat_0 40;
  [%test_eq: Zone.t * Zone.t * Zone.t]
    (Graveyard, Battlefield, Graveyard)
    (card.zone, mine.zone, enemy.zone);
  let t = engine () in
  ignore (play_resolve t "Delayed Blast Fireball" [ R; R; R ] : Cr_object.t);
  life t Seat_2 38
;;

let%test_unit "Villainous choices finish in turn order and the caster announces an \
               opponent's exiled spell"
  =
  let t = engine () in
  let stack seat names =
    List.rev_map (List.rev names) ~f:(fun name ->
      I.put_on_top_of_library t ~owner:seat (from_catalog name))
  in
  let first = stack Seat_1 [ "Mountain"; "Island"; "Lightning Bolt" ] in
  let second =
    stack Seat_2 [ "Mountain"; "Sol Ring"; "Pyretic Ritual"; "Talrand, Sky Summoner" ]
  in
  let third = stack Seat_3 [ "Island"; "Young Pyromancer" ] in
  ignore (play t "Ensnared by the Mara" [ R; R; R; R ] : Cr_object.t);
  choose ~seat:Seat_1 t [ "nonland" ];
  choose t [ "targeting Seat_3" ];
  [%test_eq: Zone.t] Stack (List.last_exn first).zone;
  choose ~seat:Seat_2 t [ "four" ];
  life t Seat_2 33;
  choose ~seat:Seat_3 t [ "nonland" ];
  choose t [ "Decline" ];
  settle t;
  life t Seat_3 37;
  [%test_eq: Zone.t] Graveyard (List.last_exn first).zone;
  List.iter
    (List.take first 2 @ second @ third)
    ~f:(fun o -> [%test_eq: Zone.t] Exile o.zone)
;;

let%test_unit "All 145 preset cards have built-in rules. Only the two sticker \
               instructions are partial"
  =
  let d = deck () in
  Deck.validate_commander_legality d |> Result.ok_or_failwith;
  [%test_eq: string] "Myra the Magnificent" (Deck.commander_name d);
  [%test_eq: Card.Color.t list] [ U; R ] (Deck.color_identity d);
  [%test_eq: string list] [] (Deck_support.unsupported_names d);
  let report = D.Coverage_report.compute [ Seat_0, d ] in
  let reason = "Sticker placement requires Unfinity sticker sheets (not modeled)" in
  [%test_eq: (string * string) list]
    [ "Command Performance", reason; "Costume Shop", reason ]
    report.partial_entries;
  [%test_eq: string list] [] report.fallback_names;
  [%test_eq: int * int * int * int]
    (145, 143, 2, 0)
    (report.total_cards, report.full_cards, report.partial_cards, report.fallback_cards);
  (* The public compiler excludes quarantined effects and is deliberately stricter than
     the registry about free equip and delayed modal abilities. *)
  let builtin_only =
    String.Set.of_list
      [ "Tunnel of Love"
      ; "Chaos Warp"
      ; "Expressive Iteration"
      ; "Lightning Greaves"
      ; "Arcane Denial"
      ]
  in
  List.iter (Deck.cards d) ~f:(fun oracle ->
    match D.resolve oracle with
    | Builtin def ->
      if not (Set.mem builtin_only oracle.name)
      then (
        match I.Validator.lint_card_def ~oracle def with
        | Ok (checked, []) -> [%test_eq: D.Coverage_tier.t] def.coverage checked.coverage
        | Error errors | Ok (_, errors) ->
          raise_s [%message "Compiler lint" (oracle.name : string) (errors : string list)]);
      (match I.Validator.validate_bindings ~oracle def with
       | Ok () -> ()
       | Error errors ->
         raise_s
           [%message "Invalid definition" (oracle.name : string) (errors : string list)])
    | _ -> failwith oracle.name)
;;

let attack t (obj : Cr_object.t) =
  ignore (Attack_requirements_test.prompt t Seat_0 : Action.Prompt_kind.t);
  act t Seat_0 (Attack_requirements_test.attack obj Seat_1)
;;

let reach_phase t phase =
  match until t (fun () -> Phase.equal (I.phase t) phase) with
  | _, Priority _ -> ()
  | _, prompt -> raise_s [%message "Unexpected decision" (prompt : Action.Prompt_kind.t)]
;;

let%test_unit "Fiery Inscription advances the emblem without a creature, chooses a \
               bearer, and rewards spells"
  =
  let t = engine () in
  ignore (play_resolve t "Fiery Inscription" [ R; R; R ] : Cr_object.t);
  [%test_eq: int] 1 (I.ring_level t Seat_0);
  assert (Option.is_none (I.ring_bearer t Seat_0));
  let a = put t "Young Pyromancer"
  and b = put t "Pixie Guide" in
  ignore (play t "Fiery Inscription" [ R; R; R ] : Cr_object.t);
  choose t [ "Young Pyromancer" ];
  settle t;
  [%test_eq: int] 2 (I.ring_level t Seat_0);
  assert ((eval t a).is_legendary && not (eval t b).is_legendary);
  ignore (play t "Strike It Rich" [ R ] : Cr_object.t);
  order t;
  settle t;
  life t Seat_1 36;
  life t Seat_3 36;
  ignore (play t "Fiery Inscription" [ R; R; R ] : Cr_object.t);
  choose t [ "Pixie Guide" ];
  settle t;
  assert ((eval t b).is_legendary && not (eval t a).is_legendary);
  ignore (play ~target:(Permanent b.id) t "Swords to Plowshares" [ W ] : Cr_object.t);
  order t;
  settle t;
  assert (Option.is_none (I.ring_bearer t Seat_0))
;;

let%test_unit "The Ring checks blocker power, loots on attack, sacrifices surviving \
               blockers and drains on damage"
  =
  List.iter [ true; false ] ~f:(fun blocked ->
    let t = engine () in
    let bearer = put t "Young Pyromancer" in
    let big = put ~owner:Seat_1 t "Galazeth Prismari" in
    let small = if blocked then Some (put ~owner:Seat_1 t "Wall of Omens") else None in
    for n = 1 to 5 do
      ignore (play t "Fiery Inscription" [ R; R; R ] : Cr_object.t);
      choose t [ "Young Pyromancer" ];
      settle t;
      [%test_eq: int] (Int.min n 4) (I.ring_level t Seat_0)
    done;
    let drawn = top t "Ancestral Vision" in
    attack t bearer;
    choose t [ "Ancestral Vision" ];
    settle t;
    [%test_eq: Zone.t] Graveyard drawn.zone;
    Option.iter small ~f:(fun blocker ->
      (match until t (Fn.const false) with
       | Seat_1, Declare_blockers { eligible_blockers; _ } ->
         assert (not (List.mem eligible_blockers big.id ~equal:Ids.Card_instance_id.equal))
       | _ -> failwith "Expected the defender to declare blockers");
      act t Seat_1 (Declare_blockers [ { attacker = bearer.id; blocker = blocker.id } ]);
      settle t);
    reach_phase t End_combat;
    settle t;
    match small with
    | Some blocker ->
      [%test_eq: Zone.t] Graveyard blocker.zone;
      life t Seat_2 40
    | None ->
      life t Seat_1 35;
      life t Seat_2 37;
      life t Seat_3 37)
;;

let%test_unit "A prize uses the final die, creates three Treasures, retires the ride and \
               opens a new one"
  =
  let t = game () in
  let ride = put t "Pick-a-Beeble" in
  let next = List.hd_exn (I.attraction_deck t Seat_0) in
  Cr_object.add_counters ride (Generic "luck") 5;
  visit_lit t ride;
  settle t;
  let _, visit, _, _, _ = last_roll t in
  assert (not visit);
  treasures t 3;
  [%test_eq: Zone.t * Zone.t] (Junkyard, Battlefield) (ride.zone, next.zone);
  [%test_eq: int] 21 (List.length (I.attraction_deck t Seat_0))
;;

let%test_unit "A Ferris Wheel remembers the phased visit, and ordinary untap does not \
               return it"
  =
  let t = engine () in
  let ride = put t "Ferris Wheel" in
  let victim = put t ~owner:Seat_1 "Young Pyromancer" in
  visit_lit t ride;
  settle t;
  assert victim.phased_out;
  upkeep t ~active:Seat_1;
  settle t;
  assert victim.phased_out;
  let rec spin n =
    assert (n > 0);
    trigger t;
    settle t;
    if result t <= 3
    then assert (not victim.phased_out)
    else (
      assert victim.phased_out;
      spin (n - 1))
  in
  spin 32;
  visit_lit t ride;
  settle t;
  assert (not victim.phased_out)
;;

let%test_unit "Drop Tower ends on another player's roll of one, regardless of the turn" =
  let t = engine () in
  let ride = put t "Drop Tower" in
  let creature = put t "Young Pyromancer" in
  visit_lit t ride;
  settle t;
  assert (keyword t creature Flying);
  let rec spin n =
    assert (n > 0);
    let card = hand ~owner:Seat_1 t "Command Performance" in
    I.add_mana t Seat_1 (Color U) 2;
    I.set_phase t ~active:Seat_1 Precombat_main;
    cast t Seat_1 card;
    choose t ~seat:Seat_1 [ "Roll to visit"; "tickets" ];
    settle t;
    if result t = 1
    then assert (not (keyword t creature Flying))
    else (
      assert (keyword t creature Flying);
      spin (n - 1))
  in
  spin 40
;;

let%test_unit "Hall of Mirrors copies only the other existing creatures and the \
               exception ends at cleanup"
  =
  let t = engine () in
  let ride = put t "Hall of Mirrors" in
  ignore (put t "Reliquary Tower" : Cr_object.t);
  let original = put t "Knuckles the Echidna" in
  let copy = put t "Young Pyromancer" in
  let enemy = put ~owner:Seat_1 t "Young Pyromancer" in
  visit_lit t ride;
  choose t [ "Knuckles" ];
  settle t;
  assert (eval t original).is_legendary;
  assert (not (eval t copy).is_legendary);
  [%test_eq: string] (eval t original).name (eval t copy).name;
  assert (keyword t copy Double_strike && not (keyword t enemy Double_strike));
  let late = put t "Young Pyromancer" in
  assert (not (keyword t late Double_strike));
  go_to_end t;
  Cleanup_discard_test.next_upkeep t;
  [%test_eq: string] "Young Pyromancer" (eval t copy).name;
  assert (not (keyword t copy Double_strike))
;;

let%test_unit "Tunnel of Love's players choose in sequence, then fight or return \
               together at the next end step"
  =
  List.iter [ true; false ] ~f:(fun blink ->
    let t = engine () in
    let ride = put t "Tunnel of Love" in
    let mine = put t "Young Pyromancer" in
    let other = put ~owner:Seat_2 t "Guttersnipe" in
    let kept = put ~owner:Seat_2 t "Wall of Omens" in
    visit_lit t ride;
    choose t [ "Seat_2" ];
    choose t ~seat:Seat_2 [ "Guttersnipe" ];
    choose t [ "Young Pyromancer" ];
    choose t [ (if blink then "Exile" else "fight") ];
    settle t;
    [%test_eq: Zone.t] Battlefield kept.zone;
    List.iter [ mine; other ] ~f:(fun o ->
      [%test_eq: Zone.t] (if blink then Exile else Graveyard) o.zone);
    if blink
    then (
      go_to_end ~active:Seat_3 t;
      settle t;
      List.iter [ mine; other ] ~f:(fun o ->
        [%test_eq: Zone.t] Battlefield o.zone;
        [%test_eq: Seat.t] o.owner (eval t o).controller)))
;;

let%test_unit "Bounce Chamber sees all opposing creatures tied for lowest toughness, and \
               no others"
  =
  let t = engine () in
  let ride = put t "Bounce Chamber" in
  ignore (put t "Wyll, Blade of Frontiers" ~owner:Seat_2 : Cr_object.t);
  let chosen = put ~owner:Seat_1 t "Young Pyromancer" in
  ignore (put t "Young Pyromancer" : Cr_object.t);
  ignore (put ~owner:Seat_1 t "Wall of Omens" : Cr_object.t);
  visit_lit t ride;
  let labels, lo, hi = options t in
  [%test_eq: int * int * int] (2, 1, 1) (List.length labels, lo, hi);
  choose t [ "Young Pyromancer" ];
  settle t;
  [%test_eq: Zone.t] Hand chosen.zone;
  assert (List.exists (I.hand t Seat_1) ~f:(same chosen))
;;

let%test_unit "Swinging Ship inserts one combat and untaps only creatures that attacked" =
  let t = engine () in
  let ride = put t "Swinging Ship"
  and a = put t "Young Pyromancer" in
  let other = put t "Guttersnipe" in
  other.tapped <- true;
  visit_lit t ride;
  settle t;
  reach_phase t Begin_combat;
  attack t a;
  reach_phase t End_combat;
  assert (a.tapped && other.tapped);
  reach_phase t Begin_combat;
  settle t;
  assert ((not a.tapped) && other.tapped);
  attack t a;
  reach_phase t End_combat;
  reach_phase t Postcombat_main;
  life t Seat_1 36
;;

let%test_unit "Trash Bin mills two before choosing at random and replays the same result" =
  let run () =
    let t = engine () in
    let ride = put t "Trash Bin" in
    let a = top t "Lightning Bolt" in
    let b = top t "Ancestral Vision" in
    let c = to_grave t "Mountain" in
    visit_lit t ride;
    (* The draw step may consume the top of the library. Set the exact pair before
       resolution. *)
    let d = top t "Myra the Magnificent" in
    let e = top t "Burning Wish" in
    order t;
    settle t;
    [%test_eq: int] 2 (List.length (I.graveyard t Seat_0));
    let picked = List.find_exn [ c; d; e ] ~f:(fun obj -> Zone.equal obj.zone Hand) in
    List.iter [ a; b ] ~f:(fun o -> assert (not (Zone.equal o.zone Graveyard)));
    Cr_object.name picked
  in
  [%test_eq: string] (run ()) (run ())
;;

let%test_unit "Merry-Go-Round grants horsemanship based on current power and evades an \
               ordinary flier"
  =
  let t = engine () in
  let ride = put t "Merry-Go-Round" in
  let little = put t "Young Pyromancer" in
  let big = put t "Galazeth Prismari" in
  ignore (put ~owner:Seat_1 t "Galazeth Prismari" : Cr_object.t);
  visit_lit t ride;
  settle t;
  assert (keyword t little Horsemanship && not (keyword t big Horsemanship));
  attack t little;
  reach_phase t End_combat;
  life t Seat_1 38
;;

let%test_unit "Swat also redirects activated abilities on the stack" =
  let t = engine () in
  let activator = put t "Prodigal Pyromancer" in
  let spell = hand t "Deflecting Swat" in
  colors t [ R; R; R ];
  A.activate t activator ~target:(Player Seat_1) "Deal 1";
  let sid = (List.hd_exn (I.stack_entries t)).stack_id in
  cast t Seat_0 spell ~target:(Stack_item sid);
  choose t [ "Seat_3" ];
  settle t;
  life t Seat_1 40;
  life t Seat_3 39
;;

let%test_unit "Baral and Kari Zev offer a cheaper spell of the same type exactly once, \
               or create Ragavan"
  =
  List.iter [ true; false ] ~f:(fun accept ->
    let t = engine () in
    ignore (put t "Baral and Kari Zev" : Cr_object.t);
    let spell = hand t "Lightning Bolt" in
    ignore (hand t "Strike It Rich" : Cr_object.t);
    ignore (hand t "Deflecting Swat" : Cr_object.t);
    ignore (play t "Seething Song" [ R; R; R ] : Cr_object.t);
    let labels, _, _ = options t in
    List.iter [ "Strike It Rich"; "Deflecting Swat" ] ~f:(fun name ->
      assert (not (List.exists labels ~f:(String.is_substring ~substring:name))));
    choose t [ (if accept then "targeting Seat_2" else "Decline") ];
    settle t;
    let monkeys = J.token_type t (Creature_type "Monkey") in
    [%test_eq: int] (Bool.to_int (not accept)) (List.length monkeys);
    List.iter monkeys ~f:(fun o ->
      [%test_eq: string] "First Mate Ragavan" (eval t o).name;
      assert ((eval t o).is_legendary && keyword t o Haste));
    [%test_eq: Zone.t] (if accept then Graveyard else Hand) spell.zone;
    life t Seat_2 (if accept then 37 else 40);
    ignore (play_resolve t "Pyretic Ritual" [] : Cr_object.t);
    [%test_eq: int] 6 (I.mana_pool t Seat_0).r)
;;

let%test_unit "Knuckles counts player damage once per step and rechecks thirty artifacts \
               on upkeep"
  =
  let t = engine () in
  let knuckles = put t "Knuckles the Echidna" in
  let other = put t "Young Pyromancer" in
  assert (
    List.for_all [ Cr_keyword.Double_strike; Trample; Haste ] ~f:(keyword t knuckles));
  ignore (Attack_requirements_test.prompt t Seat_0 : Action.Prompt_kind.t);
  act
    t
    Seat_0
    (Declare_attackers
       [ { attacker = knuckles.id; defender = Seat_1 }
       ; { attacker = other.id; defender = Seat_1 }
       ]);
  reach_phase t End_combat;
  settle t;
  life t Seat_1 34;
  treasures t 2;
  for _ = 1 to 27 do
    ignore (put t "Sol Ring" : Cr_object.t)
  done;
  upkeep t;
  settle t;
  let last = put t "Sol Ring" in
  upkeep t;
  [%test_eq: int] 1 (count t);
  let destroy = hand t "Abrade" in
  colors t [ R; R ];
  I.set_phase t ~active:Seat_0 Upkeep;
  cast t Seat_0 destroy;
  choose t [ "Destroy target artifact" ];
  choose t [ sprintf "#%d" (Ids.Card_instance_id.to_int last.id) ];
  settle t;
  [%test_eq: Zone.t] Graveyard last.zone;
  assert (Option.is_none (I.outcome t));
  ignore (put t "Sol Ring" : Cr_object.t);
  upkeep t;
  List.iter [ Seat.Seat_0; Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
    ignore (priority t s : Action.Legal_choice.t list);
    pass t s);
  match I.outcome t with
  | Some (Winner Seat_0) -> ()
  | _ -> failwith "Expected an upkeep win"
;;

let%test_unit "Niv-Mizzet sees opponents' spells and targets the damage after each draw" =
  let t = engine () in
  ignore (put t "Niv-Mizzet, Parun" : Cr_object.t);
  let before = List.length (I.hand t Seat_0) in
  let bolt = hand t ~owner:Seat_1 "Lightning Bolt" in
  I.set_phase t ~active:Seat_1 Precombat_main;
  I.add_mana t Seat_1 (Color R) 1;
  cast ~target:(Player Seat_0) t Seat_1 bolt;
  choose t [ "Seat_3" ];
  settle t;
  [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0));
  life t Seat_3 39;
  life t Seat_0 37;
  let t = engine () in
  let niv = play t "Niv-Mizzet, Parun" [ U; U; U; R; R; R ] in
  let sid = (List.hd_exn (I.stack_entries t)).stack_id in
  ignore (play_resolve t ~target:(Stack_item sid) "Counterspell" [ U; U ] : Cr_object.t);
  [%test_eq: Zone.t] Battlefield niv.zone
;;

let%test_unit "See the Truth chooses one from hand but takes all three when cast as a \
               copy from exile"
  =
  List.iter [ true; false ] ~f:(fun normal ->
    let t = engine () in
    if not normal then ignore (to_grave t "See the Truth" : Cr_object.t);
    let a = top t "Lightning Bolt" in
    let b = top t "Pyretic Ritual" in
    let c = top t "Command Performance" in
    if normal
    then (
      ignore (play t "See the Truth" [ U; U ] : Cr_object.t);
      choose t [ "Pyretic Ritual" ];
      order t)
    else (
      let card = List.hd_exn (I.graveyard t Seat_0) in
      ignore
        (play t ~target:(Permanent card.id) "Mizzix's Mastery" [ R; R; R; R ]
         : Cr_object.t);
      choose t [ "See the Truth" ]);
    settle t;
    [%test_eq: Zone.t] Hand b.zone;
    List.iter [ a; c ] ~f:(fun o ->
      [%test_eq: Zone.t] (if normal then Library else Hand) o.zone))
;;

let%test_unit "Gamble includes the found card in the random discard and shuffles \
               deterministically"
  =
  let run () =
    let t = engine () in
    let desired = top t "Inevitable Betrayal" in
    let n = List.length (I.hand t Seat_0) in
    ignore (play t "Gamble" [ R ] : Cr_object.t);
    choose t [ "Inevitable Betrayal" ];
    settle t;
    [%test_eq: int] n (List.length (I.hand t Seat_0));
    assert (Zone.equal desired.zone Hand || Zone.equal desired.zone Graveyard);
    let ids objects =
      List.map objects ~f:(fun (o : Cr_object.t) -> Ids.Card_instance_id.to_int o.id)
    in
    ids (I.graveyard t Seat_0), ids (I.library t Seat_0)
  in
  [%test_eq: int list * int list] (run ()) (run ())
;;

let%test_unit "Windfall draws the largest individual discard for each player after \
               ordered private choices"
  =
  let t = engine () in
  ignore (hand t ~owner:Seat_2 "Island" : Cr_object.t);
  ignore (hand t ~owner:Seat_2 "Mountain" : Cr_object.t);
  let before = List.map (I.seats t) ~f:(fun s -> s, I.hand t s) in
  ignore (play t "Windfall" [ U; U; U ] : Cr_object.t);
  List.iter before ~f:(fun (seat, _) ->
    assert (List.is_empty (I.graveyard t Seat_0));
    order ~seat t);
  settle t;
  List.iter before ~f:(fun (seat, original) ->
    List.iter original ~f:(fun o -> [%test_eq: Zone.t] Graveyard o.zone);
    [%test_eq: int] 9 (List.length (I.hand t seat)))
;;

let%test_unit "Hall copies the two entry rolls, not a later exchanged die or +1/+1 \
               counter"
  =
  let t = engine () in
  let original = play_resolve t "Vedalken Squirrel-Whacker" [ U; U; U; U ] in
  let base card = (eval t card).base_power, (eval t card).base_toughness in
  let initial = base original in
  let rec swap n =
    assert (n > 0);
    visit t;
    choose t [ "base power" ];
    settle t;
    if Option.equal Int.equal (fst initial) (fst (base original)) then swap (n - 1)
  in
  swap 12;
  let exchanged = base original in
  Cr_object.add_counters original Plus_one 1;
  let ride = put t "Hall of Mirrors"
  and other = put t "Guttersnipe" in
  let rec spin n =
    assert (n > 0);
    trigger t;
    choose t [ "Keep the result" ];
    if not
         (List.mem
            (Deck.attraction_lights (Cr_object.name ride))
            (result t)
            ~equal:Int.equal)
    then (
      settle t;
      spin (n - 1))
  in
  spin 32;
  choose t [ "Squirrel-Whacker" ];
  settle t;
  [%test_eq: int option * int option] initial (base other);
  [%test_eq: int option * int option] exchanged (base original);
  [%test_eq: int] (Option.value_exn (fst initial)) (E.effective_power (eval t other));
  (* Both copies can exchange a result. Either can act first. *)
  visit t;
  let opts, _, _ = options t in
  [%test_eq: int] 5 (List.length opts);
  let key (o : Cr_object.t) = sprintf "(#%d)" (Ids.Card_instance_id.to_int o.id) in
  choose t [ key other ];
  let opts, _, _ = options t in
  [%test_eq: int] 3 (List.length opts);
  choose t [ key original ];
  [%test_eq: int] (Option.value_exn (fst exchanged)) (result t);
  [%test_eq: int option] (fst initial) (fst (base original))
;;

let%test_unit "Balloon Stand announces a mode, targets independently and sacrifices only \
               the chosen Balloon"
  =
  let t = engine () in
  let ride = put t "Balloon Stand"
  and creature = put t "Guttersnipe" in
  visit_lit t ride;
  choose t [ "Create a Balloon" ];
  settle t;
  let balloon = J.only t (Creature_type "Balloon") in
  assert (keyword t balloon Flying);
  [%test_eq: Card.Color.t list] [ R ] (eval t balloon).colors;
  visit_lit t ride;
  choose t [ "Sacrifice a Balloon" ];
  choose t [ "Guttersnipe" ];
  choose t [ "Balloon Token" ];
  settle t;
  assert (keyword t creature Flying);
  [%test_eq: int] 0 (J.token_count t (Creature_type "Balloon"))
;;

let%test_unit "Bumper Cars requires a legal block and a Robot cannot block a protected \
               Beeble"
  =
  let t = engine () in
  let ride = put t "Bumper Cars"
  and beeble = put t "Bamboozling Beeble" in
  let blocker = put ~owner:Seat_1 t "Wall of Omens" in
  visit_lit t ride;
  choose t [ "Bamboozling Beeble" ];
  settle t;
  attack t beeble;
  (match until t (Fn.const false) with
   | Seat_1, Declare_blockers _ -> ()
   | _ -> failwith "Missing block prompt");
  assert (Result.is_error (Cr_engine.apply_action t Seat_1 (Declare_blockers [])));
  act t Seat_1 (Declare_blockers [ { attacker = beeble.id; blocker = blocker.id } ]);
  reach_phase t End_combat;
  life t Seat_1 40;
  let t = engine () in
  let ride = put t "Clown Extruder" in
  visit_lit t ride;
  settle t;
  let robot = J.only t (Creature_type "Robot") in
  assert (E.is_artifact (eval t robot) && E.has_creature_type (eval t robot) "Clown");
  [%test_eq: Card.Color.t list] [ W ] (eval t robot).colors;
  let beeble = put ~owner:Seat_1 t "Bamboozling Beeble" in
  assert (E.protected_from (eval t beeble) (eval t robot))
;;

let%test_unit "Coasters fix their affected creatures at resolution, and the Kiosk gives \
               vigilance to the same target"
  =
  List.iter
    [ "Kiddie Coaster", 1; "Roller Coaster", 2; "Foam Weapons Kiosk", 1 ]
    ~f:(fun (name, bonus) ->
      let t = engine () in
      let ride = put t name
      and recipient = put t "Guttersnipe" in
      let opponent = put ~owner:Seat_1 t "Guttersnipe" in
      let kiosk = String.equal name "Foam Weapons Kiosk" in
      visit_lit t ride;
      settle t;
      let late = put t "Guttersnipe" in
      [%test_eq: int * int * int]
        (2 + bonus, 2, 2)
        ( E.effective_power (eval t recipient)
        , E.effective_power (eval t opponent)
        , E.effective_power (eval t late) );
      [%test_eq: int] (Bool.to_int kiosk) (J.counters recipient);
      [%test_eq: bool] kiosk (keyword t recipient Vigilance);
      ignore (put t "Reliquary Tower" : Cr_object.t);
      go_to_end t;
      Cleanup_discard_test.next_upkeep t;
      assert (not (keyword t recipient Vigilance));
      [%test_eq: int] (2 + Bool.to_int kiosk) (E.effective_power (eval t recipient)))
;;

let%test_unit "Spinny Ride taps only an opponent's creature and Fortune Teller gives an \
               actual scry choice"
  =
  let t = engine () in
  let ride = put t "Spinny Ride"
  and your = put t "Guttersnipe" in
  let their = put ~owner:Seat_1 t "Guttersnipe" in
  visit_lit t ride;
  settle t;
  assert (their.tapped && not your.tapped);
  let t = engine () in
  let ride = put t "Fortune Teller" in
  visit_lit t ride;
  let before = List.hd_exn (I.library t Seat_0) in
  let labels, lo, hi = options t in
  [%test_eq: int * int * int] (1, 0, 1) (List.length labels, lo, hi);
  act t Seat_0 (Choose_option_indices [ 0 ]);
  settle t;
  assert (same before (List.last_exn (I.library t Seat_0)))
;;

let%test_unit "A mass destroy or a bounce sends Attractions to the owner's Junkyard, \
               never a graveyard or hand"
  =
  let t = engine () in
  let ours = put t "Information Booth" in
  let theirs = put t ~owner:Seat_1 "Information Booth"
  and rock = put t ~owner:Seat_1 "Sol Ring" in
  let spell = hand t "Vandalblast" in
  colors t [ R; R; R; R; R ];
  A.activate t spell "Overload";
  settle t;
  [%test_eq: Zone.t * Zone.t * Zone.t]
    (Battlefield, Junkyard, Graveyard)
    (ours.zone, theirs.zone, rock.zone);
  let obj =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      ~controller:Seat_0
      (from_catalog "Clown Extruder")
  in
  ignore (play_resolve ~target:(Permanent obj.id) t "Boomerang" [ U; U ] : Cr_object.t);
  [%test_eq: Zone.t] Junkyard obj.zone;
  [%test_eq: int * int]
    (0, 2)
    (List.length (I.junkyard t Seat_0), List.length (I.junkyard t Seat_1))
;;

let play_land t name =
  let obj = hand t name in
  let index =
    List.find_mapi_exn (priority t Seat_0) ~f:(fun i -> function
      | Play_land { card_id; _ } when Ids.Card_instance_id.equal card_id obj.id -> Some i
      | _ -> None)
  in
  act t Seat_0 (Choose_legal_index { index; mana_constraint = None });
  obj
;;

let%test_unit "Scorched Geyser counts basic lands, is a Mountain, and Staff triggers \
               separately on red spells"
  =
  List.iter [ false; true ] ~f:(fun enough ->
    let t = engine () in
    ignore (put t "Staff of the Flame Magus" : Cr_object.t);
    ignore (put t "Island" : Cr_object.t);
    ignore (put t (if enough then "Mountain" else "Steam Vents") : Cr_object.t);
    let geyser = play_land t "Scorched Geyser" in
    settle t;
    [%test_eq: bool] (not enough) geyser.tapped;
    assert (
      E.has_basic_land_type (eval t geyser) Island
      && E.has_basic_land_type (eval t geyser) Mountain);
    life t Seat_0 41;
    ignore (play_resolve t "Seething Song" [ R; R; R ] : Cr_object.t);
    life t Seat_0 42;
    [%test_eq: int] 5 (I.mana_pool t Seat_0).r)
;;

let%test_unit "Temple scries on entry. Serum Visions draws before a separately ordered \
               scry"
  =
  let t = engine () in
  let a = top t "Ancestral Vision" in
  let temple = play_land t "Temple of Epiphany" in
  assert temple.tapped;
  choose t [];
  settle t;
  assert (same a (List.hd_exn (I.library t Seat_0)));
  let b = top t "Time Warp"
  and draw = top t "Gamble" in
  ignore (play t "Serum Visions" [ U ] : Cr_object.t);
  choose t [ "Ancestral Vision"; "Time Warp" ];
  settle t;
  [%test_eq: Zone.t] Hand draw.zone;
  let library = List.rev (I.library t Seat_0) in
  assert (same b (List.hd_exn library) && same a (List.nth_exn library 1))
;;

let%test_unit "Mystical Tutor and Solve the Equation reveal the chosen spell, or shuffle \
               after failing to find"
  =
  List.iter [ true; false ] ~f:(fun to_hand ->
    let t = engine () in
    let card = top t "Inevitable Betrayal" in
    let nonspell = top t "Pixie Guide" in
    let name = if to_hand then "Solve the Equation" else "Mystical Tutor" in
    let cost = if to_hand then [ Card.Color.U; U; U ] else [ U ] in
    ignore (play t name cost : Cr_object.t);
    let labels, lo, hi = options t in
    [%test_eq: int * int] (0, 1) (lo, hi);
    assert (not (List.exists labels ~f:(String.is_substring ~substring:"Pixie Guide")));
    choose t [ "Inevitable Betrayal" ];
    settle t;
    assert (Zone.equal nonspell.zone Library);
    if to_hand
    then assert (Zone.equal card.zone Hand)
    else assert (same card (List.hd_exn (I.library t Seat_0)));
    let size = List.length (I.library t Seat_0) in
    ignore (play t name cost : Cr_object.t);
    choose t [];
    settle t;
    [%test_eq: int] size (List.length (I.library t Seat_0)))
;;

let%test_unit "Flow State requires both types, and Stock Up takes two of five before the \
               player orders the rest"
  =
  List.iter
    [ false, false; true, false; false, true; true, true ]
    ~f:(fun (instant, sorcery) ->
      let t = engine () in
      if instant then ignore (to_grave t "Lightning Bolt" : Cr_object.t);
      if sorcery then ignore (to_grave t "Strike It Rich" : Cr_object.t);
      let a = top t "Ancestral Vision" in
      let b = top t "Gamble" in
      let c = top t "Pixie Guide" in
      ignore (play t "Flow State" [ U; U ] : Cr_object.t);
      if instant && sorcery
      then choose t [ "Gamble"; "Pixie Guide" ]
      else (
        choose t [ "Gamble" ];
        choose t [ "Pixie Guide"; "Ancestral Vision" ]);
      settle t;
      [%test_eq: Zone.t * Zone.t * Zone.t]
        (Library, Hand, if instant && sorcery then Hand else Library)
        (a.zone, b.zone, c.zone);
      assert (same a (List.last_exn (I.library t Seat_0))));
  let t = engine () in
  let names =
    [ "Scorched Geyser"; "Staff of the Flame Magus"; "Gamble"; "Pixie Guide"; "Boltwave" ]
  in
  let cards = List.map names ~f:(top t) in
  ignore (play t "Stock Up" [ U; U; U ] : Cr_object.t);
  choose t [ "Gamble"; "Scorched Geyser" ];
  choose t [ "Staff of the Flame Magus"; "Boltwave"; "Pixie Guide" ];
  settle t;
  [%test_eq: Zone.t list]
    [ Hand; Library; Hand; Library; Library ]
    (List.map cards ~f:(fun c -> c.zone));
  [%test_eq: string list]
    [ "Pixie Guide"; "Boltwave"; "Staff of the Flame Magus" ]
    (List.take (List.rev (I.library t Seat_0)) 3 |> List.map ~f:Cr_object.physical_name)
;;

let%test_unit "Snap offers untaps after the bounce and Dramatic Reversal never untaps \
               lands or an opposing rock"
  =
  let t = engine () in
  let victim = put ~owner:Seat_1 t "Guttersnipe" in
  let a = put t "Island"
  and b = put ~owner:Seat_1 t "Mountain"
  and c = put t "Command Tower" in
  List.iter [ a; b; c ] ~f:(fun o -> o.tapped <- true);
  ignore (play t "Snap" ~target:(Permanent victim.id) [ U; U ] : Cr_object.t);
  let _, lo, hi = options t in
  [%test_eq: int * int] (0, 2) (lo, hi);
  [%test_eq: Zone.t] Hand victim.zone;
  choose t [ "Mountain"; "Command Tower" ];
  settle t;
  assert (a.tapped && (not b.tapped) && not c.tapped);
  let ours = put t "Sol Ring"
  and theirs = put ~owner:Seat_1 t "Sol Ring" in
  ours.tapped <- true;
  theirs.tapped <- true;
  ignore (play_resolve t "Dramatic Reversal" [ U; U ] : Cr_object.t);
  assert (a.tapped && (not ours.tapped) && theirs.tapped)
;;

let%test_unit "Brass's Bounty counts your lands. Treasures enable Thoughtcast, and \
               Strike It Rich flashes back once"
  =
  let t = engine () in
  List.iter [ "Island"; "Mountain"; "Command Tower"; "Steam Vents" ] ~f:(fun name ->
    ignore (put t name : Cr_object.t));
  ignore (put ~owner:Seat_1 t "Island" : Cr_object.t);
  ignore
    (play_resolve t "Brass's Bounty" (List.init 7 ~f:(Fn.const Card.Color.R))
     : Cr_object.t);
  treasures t 4;
  List.iter (I.battlefield t) ~f:(fun o -> o.tapped <- true);
  let before = List.length (I.hand t Seat_0) in
  ignore (play_resolve t "Thoughtcast" [ U ] : Cr_object.t);
  [%test_eq: int] (before + 2) (List.length (I.hand t Seat_0));
  let strike = play_resolve t "Strike It Rich" [ R ] in
  colors t [ R; R; R ];
  main t;
  A.activate t strike "Flashback";
  settle t;
  [%test_eq: Zone.t] Exile strike.zone;
  treasures t 6
;;

let%test_unit "Elemental Eruption's storm copies make flying Dragon Elementals with \
               functional prowess"
  =
  let t = engine () in
  ignore (play_resolve t "Pyretic Ritual" [ R; R ] : Cr_object.t);
  ignore (play_resolve t "Elemental Eruption" [ R; R; R ] : Cr_object.t);
  let dragons = J.token_type t (Creature_type "Dragon") in
  [%test_eq: int] 2 (List.length dragons);
  List.iter dragons ~f:(fun o ->
    assert (
      keyword t o Flying
      && keyword t o Prowess
      && E.has_creature_type (eval t o) "Elemental"));
  ignore (play t "Boltwave" [ R ] : Cr_object.t);
  order t;
  settle t;
  List.iter dragons ~f:(fun o ->
    [%test_eq: int * int]
      (5, 5)
      (E.effective_power (eval t o), E.effective_toughness (eval t o)));
  life t Seat_1 37
;;

let%test_unit "Only casts make Drakes and Elementals or trigger Guttersnipe on a copied \
               spell"
  =
  let t = engine () in
  ignore (play_resolve t "Seething Song" [ R; R; R ] : Cr_object.t);
  List.iter
    [ "Young Pyromancer"; "Guttersnipe"; "Talrand, Sky Summoner"; "Thousand-Year Storm" ]
    ~f:(fun n -> ignore (put t n : Cr_object.t));
  ignore (play t "Boltwave" [] : Cr_object.t);
  let labels, _, _ = options t in
  [%test_eq: int] 4 (List.length labels);
  order t;
  settle t;
  life t Seat_1 32;
  let drake = J.only t (Creature_type "Drake") in
  let elemental = J.only t (Creature_type "Elemental") in
  assert (keyword t drake Flying);
  [%test_eq: int * int]
    (2, 1)
    (E.effective_power (eval t drake), E.effective_power (eval t elemental))
;;

let%test_unit "Extra turns respect the selected player. Opposite calls of the same coin \
               give opposite results"
  =
  let next t =
    ignore (put t "Reliquary Tower" : Cr_object.t);
    go_to_end t;
    reach_phase t Upkeep;
    I.active_seat t
  in
  List.iter
    [ "Temporal Manipulation"; "Capture of Jingzhou"; "Time Warp" ]
    ~f:(fun name ->
      let t = engine () in
      let target =
        Option.some_if (String.equal name "Time Warp") (Action.Target.Player Seat_3)
      in
      ignore (play_resolve ?target t name [ U; U; U; U; U ] : Cr_object.t);
      [%test_eq: Seat.t] (if Option.is_some target then Seat_3 else Seat_0) (next t));
  let call label =
    let t = engine () in
    ignore (play t "Stitch in Time" [ U; R; R ] : Cr_object.t);
    choose t [ label ];
    settle t;
    next t
  in
  [%test_eq: Seat.t list]
    [ Seat_0; Seat_1 ]
    (List.sort [ call "Heads"; call "Tails" ] ~compare:Seat.compare)
;;

let%test_unit "Lute and improvise cannot use the same artifact land twice" =
  let t = engine () in
  ignore (put t "Resonating Lute" : Cr_object.t);
  ignore (put t "Inspiring Statuary" : Cr_object.t);
  let seat = put t "Seat of the Synod" in
  let island = put t "Island" in
  let spell = hand t "Elemental Eruption" in
  cast t Seat_0 spell;
  let labels, lo, hi = options t in
  [%test_eq: int * int] (2, 2) (lo, hi);
  let slot name =
    List.findi_exn labels ~f:(fun _ label -> String.is_substring label ~substring:name)
    |> fst
  in
  assert (
    Result.is_error
      (Cr_engine.apply_action
         t
         Seat_0
         (Choose_option_indices [ slot "Seat of the Synod"; slot "Resonating Lute" ])));
  choose t [ "Inspiring Statuary"; "Resonating Lute" ];
  settle t;
  assert (seat.tapped && island.tapped);
  [%test_eq: int] 1 (J.token_count t (Creature_type "Dragon"))
;;

let%test_unit "An imprinted Visit survives removal but the departed Attraction cannot \
               trigger again"
  =
  let t = engine () in
  let myra = put t "Myra the Magnificent" in
  let ride = put t "Information Booth"
  and spell = to_grave t "Boltwave" in
  imprint t myra ride spell;
  visit_lit t ride;
  order t;
  [%test_eq: int] 2 (count t);
  ignore (play t "Abrade" [ R; R ] : Cr_object.t);
  choose t [ "Destroy target artifact" ];
  choose t [ "Boltwave" ];
  settle t;
  life t Seat_1 37;
  [%test_eq: Zone.t * Zone.t] (Junkyard, Exile) (ride.zone, spell.zone);
  assert (List.is_empty (I.visit_links t ride));
  let other = put t "Information Booth" in
  visit_lit t other;
  settle t;
  life t Seat_1 37
;;

let%test_unit "Declining a midway copy preserves both the badge and the next cast \
               permission"
  =
  let t = engine () in
  let ride = put t "Information Booth" in
  let spell = to_grave t "Boltwave" in
  imprint t (put t "Myra the Magnificent") ride spell;
  visit_lit t ride;
  order t;
  choose t [ "Decline" ];
  settle t;
  life t Seat_1 40;
  let badge = Option.value_exn (I.object_status t ride) in
  [%test_eq: string list] [ "Boltwave" ] badge.midway;
  visit_lit t ride;
  order t;
  choose t [ "Boltwave" ];
  settle t;
  life t Seat_1 37;
  [%test_eq: Zone.t] Exile spell.zone
;;

let%test_unit "Swat keeps both announced modes while their independent targets change" =
  let t = engine () in
  ignore (play t "Prismari Command" [ U; R; R ] : Cr_object.t);
  choose t [ "Deal 2"; "creates a Treasure" ];
  choose t [ "Seat_1" ];
  choose t [ "Seat_1" ];
  let sid = (List.hd_exn (I.stack_entries t)).stack_id in
  ignore (play t "Deflecting Swat" [ R; R; R ] ~target:(Stack_item sid) : Cr_object.t);
  choose t [ "Seat_2" ];
  choose t [ "Seat_3" ];
  settle t;
  life t Seat_1 40;
  life t Seat_2 38;
  [%test_eq: Seat.t] Seat_3 (J.only t Treasure).controller
;;

let%test_unit "Swat can redirect a counterspell to the resolving Swat itself" =
  let t = engine () in
  ignore (play t "Boltwave" [ R ] : Cr_object.t);
  let sid () = (List.hd_exn (I.stack_entries t)).stack_id in
  ignore (play t "Counterspell" [ U; U ] ~target:(Stack_item (sid ())) : Cr_object.t);
  ignore
    (play t "Deflecting Swat" [ R; R; R ] ~target:(Stack_item (sid ())) : Cr_object.t);
  choose t [ sprintf "Stack #%d" (Ids.Stack_item_id.to_int (sid ())) ];
  settle t;
  life t Seat_1 37
;;

let%test_unit "Overloaded Mastery resumes after a copied spell's mandatory discard and a \
               modal announcement"
  =
  let t = engine () in
  let a = to_grave t "Big Score"
  and b = to_grave t "Izzet Charm" in
  let payment = hand t "Time Warp" in
  let creature = put ~owner:Seat_1 t "Young Pyromancer" in
  let spell = hand t "Mizzix's Mastery" in
  colors t (List.init 8 ~f:(Fn.const Card.Color.R));
  A.activate t spell "Overload";
  choose t [ "Big Score" ];
  choose t [ "Time Warp" ];
  choose t [ "Izzet Charm" ];
  choose t [ "Deal 2" ];
  settle t;
  [%test_eq: Zone.t * Zone.t] (Exile, Exile) (a.zone, b.zone);
  [%test_eq: Zone.t * Zone.t] (Graveyard, Graveyard) (payment.zone, creature.zone);
  treasures t 2
;;

let%test_unit "Command Performance opens before visiting even when modes are chosen in \
               reverse order"
  =
  let visited =
    List.map (List.range 124 136) ~f:(fun seed ->
      let t = game ~seed () in
      let first = List.hd_exn (I.attraction_deck t Seat_0) in
      let spell = play t "Command Performance" [ U; U ] in
      choose t [ "Roll to visit"; "Open" ];
      ignore
        (until t (fun () -> Zone.equal spell.zone Graveyard)
         : Seat.t * Action.Prompt_kind.t);
      let _, visit, _, result, names = last_roll t in
      let name = Cr_object.physical_name first in
      assert visit;
      [%test_eq: Zone.t] Battlefield first.zone;
      let lit = List.mem (Deck.attraction_lights name) result ~equal:Int.equal in
      [%test_eq: string list] (if lit then [ name ] else []) names;
      [%test_eq: int * int]
        (Bool.to_int lit, 0)
        (I.visits_this_turn t Seat_0, I.tickets t Seat_0);
      lit)
  in
  [%test_eq: bool list]
    [ false; true ]
    (List.dedup_and_sort visited ~compare:Bool.compare)
;;

let%test_unit "Veyran doubles Myra's hand trigger and neither sees a Wish card as cast \
               yet"
  =
  let t = game () in
  ignore (put t "Myra the Magnificent" : Cr_object.t);
  let veyran = put t "Veyran, Voice of Duality" in
  ignore (play t "Burning Wish" [ R; R ] : Cr_object.t);
  order t;
  choose t [ "Boltwave" ];
  settle t;
  [%test_eq: int * int]
    (20, 22)
    (List.length (I.attraction_deck t Seat_0), List.length (I.wishboard t Seat_0));
  [%test_eq: int] 4 (E.effective_power (eval t veyran));
  life t Seat_1 40
;;

let%test_unit "A copied Wish changes the wishboard once and leaves its midway link intact"
  =
  let t = game () in
  let myra = put t "Myra the Magnificent" in
  let ride = put t "Information Booth" in
  let wish = to_grave t "Cunning Wish" in
  imprint t myra ride wish;
  visit_lit t ride;
  order t;
  choose t [ "Cunning Wish" ];
  choose t [ "Big Score" ];
  settle t;
  [%test_eq: Zone.t] Exile wish.zone;
  [%test_eq: int * int]
    (22, 22)
    (List.length (I.attraction_deck t Seat_0), List.length (I.wishboard t Seat_0));
  assert (same wish (List.hd_exn (I.visit_links t ride)));
  assert (
    List.exists (I.hand t Seat_0) ~f:(fun obj ->
      String.equal (Cr_object.name obj) "Big Score"));
  assert (
    not
      (List.exists (I.wishboard t Seat_0) ~f:(fun obj ->
         String.equal (Cr_object.name obj) "Big Score")))
;;

let%test_unit "Myra exiles the targeted spell even when no Attraction can take a counter" =
  let t = engine () in
  let myra = put t "Myra the Magnificent" in
  let spell = to_grave t "Ancestral Vision" in
  A.activate t myra ~target:(Permanent spell.id) "midway";
  settle t;
  [%test_eq: Zone.t] Exile spell.zone;
  [%test_eq: int] 0 (I.delayed_trigger_count t)
;;

let%test_unit "Declining a cast after Suspend leaves the card in exile with no future \
               upkeep trigger"
  =
  let t = engine () in
  let spell = hand t "Ancestral Vision" in
  colors t [ U ];
  special t spell (`Suspend 4);
  for _ = 1 to 3 do
    upkeep t;
    settle t
  done;
  upkeep t;
  choose t [ "Decline" ];
  settle t;
  [%test_eq: Zone.t] Exile spell.zone;
  [%test_eq: int] 0 (Cr_object.counter_count spell (Generic "time"));
  assert (Option.is_none (I.object_status t spell));
  assert (not (I.has_play_permission t Seat_0 spell));
  upkeep t;
  [%test_eq: int] 0 (count t)
;;

let%test_unit "If the first Prismari Command target leaves, the second mode keeps its \
               own target"
  =
  let t = engine () in
  let target = put ~owner:Seat_1 t "Young Pyromancer" in
  ignore (play t "Prismari Command" [ U; R; R ] : Cr_object.t);
  choose t [ "Deal 2"; "creates a Treasure" ];
  choose t [ "Young Pyromancer" ];
  choose t [ "Seat_2" ];
  ignore
    (play_resolve ~target:(Permanent target.id) t "Swords to Plowshares" [ W ]
     : Cr_object.t);
  [%test_eq: Zone.t] Exile target.zone;
  [%test_eq: Seat.t] Seat_2 (J.only t Treasure).controller;
  life t Seat_2 40
;;
