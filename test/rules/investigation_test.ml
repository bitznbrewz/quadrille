open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module E = Evaluated_characteristics
module D = Cr_card_dsl

let put ?(owner = Seat.Seat_0) t name = I.put_on_battlefield t ~owner (from_catalog name)
let hand ?(owner = Seat.Seat_0) t name = I.put_in_hand t ~owner (from_catalog name)
let main t = I.set_phase t ~active:Seat_0 Precombat_main
let mana t n = I.add_mana t Seat_0 Colorless n
let colors t cs = List.iter cs ~f:(fun c -> I.add_mana t Seat_0 (Color c) 1)
let eval = A.eval
let tokens t = List.filter (I.battlefield t) ~f:(fun obj -> obj.is_token)

let token_type t subtype =
  List.filter (tokens t) ~f:(fun obj ->
    List.mem (eval t obj).subtypes subtype ~equal:Subtype.equal)
;;

let token_count t subtype = List.length (token_type t subtype)
let only t subtype = Generated_token_test.only (token_type t subtype)
let counts t = token_count t Clue, token_count t Food, token_count t Treasure
let counters o = Cr_object.counter_count o Plus_one

let options ?(seat = Seat.Seat_0) t =
  match until t (Fn.const false) with
  | chooser, Choose_options { options; min_choices; max_choices; _ } ->
    [%test_eq: Seat.t] seat chooser;
    I.round_trip_suspension t;
    options, min_choices, max_choices
  | _, prompt -> raise_s [%message "Expected choice" (prompt : Action.Prompt_kind.t)]
;;

let choose ?(seat = Seat.Seat_0) t labels =
  let options, _, _ = options t ~seat in
  let indices =
    List.map labels ~f:(fun label ->
      List.findi options ~f:(fun _ txt -> String.is_substring txt ~substring:label)
      |> Option.value_exn
           ~message:
             (sprintf "%s not offered in %s" label (String.concat ~sep:", " options))
      |> fst)
  in
  act t seat (Choose_option_indices indices)
;;

let play ?target t name colors_to_pay =
  let obj = hand t name in
  colors t colors_to_pay;
  main t;
  cast ?target t Seat_0 obj;
  obj
;;

let play_resolve ?target t name cost =
  let obj = play ?target t name cost in
  settle t;
  obj
;;

let%test_unit "CR 616.1. The affected player orders replacements once per entire token \
               event"
  =
  List.iter
    [ "Academy Manufactor", (1, 1, 2); "Bilbo", (2, 2, 2) ]
    ~f:(fun (first, expected) ->
      let t = engine () in
      ignore (put t "Academy Manufactor" : Cr_object.t);
      ignore (put t "Bilbo, Fellow Conspirator" : Cr_object.t);
      let goose = play t "Gilded Goose" [ G ] in
      let choices, low, high = options t in
      [%test_eq: int * int * int] (2, 1, 1) (List.length choices, low, high);
      [%test_eq: int * int * int] (0, 0, 0) (counts t);
      [%test_eq: Zone.t] Battlefield goose.zone;
      assert (
        Result.is_error (Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 0 ])));
      choose t [ first ];
      settle t;
      [%test_eq: int * int * int] expected (counts t))
;;

let%test_unit "CR 614.5. A newly applicable rule runs, and manufacture does not recur" =
  let t = engine () in
  ignore (put t "Academy Manufactor" : Cr_object.t);
  ignore (put t "Bilbo, Fellow Conspirator" : Cr_object.t);
  ignore (play_resolve t "Hard Evidence" [ U ] : Cr_object.t);
  [%test_eq: int * int * int] (1, 1, 2) (counts t);
  [%test_eq: int] 1 (token_count t (Creature_type "Crab"))
;;

let%test_unit "CR 602, 605. Clues work tapped, Food needs a tap, sacrifice triggers see \
               the old subtypes"
  =
  let t = engine () in
  let tracker = put t "Tireless Tracker" in
  ignore (play_resolve t "Hard Evidence" [ U ] : Cr_object.t);
  let clue = only t Clue in
  clue.tapped <- true;
  mana t 2;
  main t;
  let hand_size = List.length (I.hand t Seat_0) in
  A.activate t clue "Sacrifice to draw";
  settle t;
  [%test_eq: int * int]
    (1, hand_size + 1)
    (counters tracker, List.length (I.hand t Seat_0));
  ignore (put t "Nuka-Cola Vending Machine" : Cr_object.t);
  ignore (play_resolve t "Gilded Goose" [ G ] : Cr_object.t);
  let food = only t Food in
  food.tapped <- true;
  mana t 2;
  main t;
  assert (Option.is_none (A.find t food "Sacrifice Food"));
  food.tapped <- false;
  main t;
  A.activate t food "Sacrifice Food";
  settle t;
  [%test_eq: int] 43 (I.life t Seat_0);
  assert (only t Treasure).tapped
;;

let%test_unit "CR 602. Forensic Gadgeteer reduces Clue costs, never below one, including \
               granted abilities"
  =
  let t = engine () in
  ignore (put t "Forensic Gadgeteer" : Cr_object.t);
  ignore (put t "Forensic Gadgeteer" : Cr_object.t);
  let peacock = put t "Senator Peacock" in
  let oven = put t "Witch's Oven" in
  assert (List.mem (eval t oven).subtypes Clue ~equal:Subtype.equal);
  assert (Option.is_none (A.find t oven "Sacrifice to draw"));
  mana t 1;
  main t;
  A.activate t oven "Sacrifice to draw";
  choose t [ "Senator Peacock" ];
  settle t;
  assert (not (E.can_be_blocked (eval t peacock)));
  [%test_eq: Zone.t] Graveyard oven.zone
;;

let%test_unit "CR 702. Evolve rechecks on resolution and counter events carry the whole \
               amount"
  =
  let t = engine () in
  let lonis = put t "Lonis, Genetics Expert" in
  let entrant = play t "Graf Mole" [ G; G; G ] in
  (match until t (fun () -> Zone.equal entrant.zone Battlefield) with
   | _, Priority _ -> ()
   | _, prompt -> raise_s [%message "Expected Evolve" (prompt : Action.Prompt_kind.t)]);
  [%test_eq: int] 1 (List.length (I.stack_entries t));
  Cr_object.add_counters lonis Plus_one 3;
  settle t;
  [%test_eq: int * int] (3, 0) (counters lonis, token_count t Clue);
  ignore (play_resolve t "Bosco, Just a Bear" [ G; G; G; G; G ] : Cr_object.t);
  [%test_eq: int * int] (3, 0) (counters lonis, token_count t Clue);
  let t = engine () in
  let lonis = put t "Lonis, Genetics Expert" in
  ignore (play_resolve t "Graf Mole" [ G; G; G ] : Cr_object.t);
  [%test_eq: int * int] (1, 1) (counters lonis, token_count t Clue)
;;

let%test_unit "CR 702. Gravestorm counts a sacrificed token and a destroyed creature, \
               not a spent spell"
  =
  let t = engine () in
  let victim = play_resolve t "Gilded Goose" [ G ] in
  mana t 2;
  main t;
  A.activate t (only t Food) "Sacrifice Food";
  settle t;
  ignore
    (play_resolve t "Infernal Grasp" [ B; B ] ~target:(Permanent victim.id) : Cr_object.t);
  ignore (play_resolve t "Follow the Bodies" [ U; U; U ] : Cr_object.t);
  [%test_eq: int] 3 (token_count t Clue)
;;

let%test_unit "Expend is a threshold across casts, and a second main creates a Food" =
  let t = engine () in
  let duo = put t "Bakersbane Duo" in
  ignore (put t "Ninja Pizza" : Cr_object.t);
  ignore (play_resolve t "Forecasting Fortune Teller" [ U; U ] : Cr_object.t);
  [%test_eq: int] 2 (A.power t duo);
  ignore (play_resolve t "Forecasting Fortune Teller" [ U; U ] : Cr_object.t);
  [%test_eq: int] 3 (A.power t duo);
  ignore (play_resolve t "Hard Evidence" [ U ] : Cr_object.t);
  [%test_eq: int] 3 (A.power t duo);
  I.set_phase t ~active:Seat_0 End_combat;
  ignore (until t (fun () -> token_count t Food = 1) : Seat.t * Action.Prompt_kind.t);
  [%test_eq: int] 1 (token_count t Food);
  ignore (play_resolve t "Hard Evidence" [] : Cr_object.t);
  [%test_eq: int] 0 (token_count t Food)
;;

let cast_option ?target t (obj : Cr_object.t) ~matches =
  let choices = priority t Seat_0 in
  let index =
    Cr_rules_test.find_choice_idx choices ~f:(function
      | Cast_spell { card_id; card_name; target = actual; _ } ->
        Ids.Card_instance_id.equal card_id obj.id
        && matches card_name
        && Option.equal Action.Target.equal target actual
      | _ -> false)
    |> Option.value_exn ~message:(Cr_object.name obj)
  in
  act t Seat_0 (Choose_legal_index { index; mana_constraint = None })
;;

let spell_names t (obj : Cr_object.t) =
  List.filter_map (priority t Seat_0) ~f:(function
    | Cast_spell { card_id; card_name; _ } when Ids.Card_instance_id.equal card_id obj.id
      -> Some card_name
    | _ -> None)
;;

let cast_face t obj name =
  cast_option t obj ~matches:(String.is_substring ~substring:name)
;;

let top t = (List.hd_exn (I.stack_entries t)).stack_id

let%test_unit "CR 715. Both halves are separate cast choices; successful Adventure \
               permits only its primary"
  =
  List.iter
    [ "Curious Pair", "Treats to Share"; "Hollow Scavenger", "Bakery Raid" ]
    ~f:(fun (name, adventure) ->
      let t = engine () in
      let obj = hand t name in
      colors t [ G; G; G; G ];
      [%test_eq: int] 2 (List.length (spell_names t obj));
      cast_face t obj adventure;
      let plan = I.stack_cast_plan t (top t) |> Option.value_exn in
      [%test_eq: string] adventure plan.face.oracle.name;
      [%test_eq: int] 1 (D.Cast_plan.mana_value plan);
      settle t;
      [%test_eq: Zone.t] Exile obj.zone;
      assert (I.has_play_permission t Seat_0 obj);
      assert (not (I.has_play_permission t Seat_1 obj));
      [%test_eq: string list] [ name ^ " [Exile]" ] (spell_names t obj);
      [%test_eq: int] 1 (token_count t Food);
      cast t Seat_0 obj;
      settle t;
      [%test_eq: Zone.t] Battlefield obj.zone;
      [%test_eq: int] 0 (I.play_permission_count t);
      [%test_eq: string] name (eval t obj).name)
;;

let%test_unit "CR 715. A countered Adventure goes to the graveyard with no permission" =
  let t = engine () in
  let obj = hand t "Curious Pair" in
  let counter = hand t "Confirm Suspicions" in
  colors t [ G; U; U; U; U; U ];
  cast_face t obj "Treats to Share";
  cast t Seat_0 counter ~target:(Stack_item (top t));
  settle t;
  [%test_eq: Zone.t] Graveyard obj.zone;
  [%test_eq: int] 0 (I.play_permission_count t);
  [%test_eq: int * int * int] (3, 0, 0) (counts t)
;;

let%test_unit "CR 702. Flashback uses the actual cast zone and exiles Secrets of the Key" =
  let t = engine () in
  let key = play_resolve t "Secrets of the Key" [ U ] in
  [%test_eq: int] 1 (token_count t Clue);
  colors t [ U; U; U; U ];
  main t;
  cast_face t key "Flashback";
  settle t;
  [%test_eq: Zone.t] Exile key.zone;
  [%test_eq: int] 3 (token_count t Clue)
;;

let%test_unit "CR 702. Kicker is announced before payment and changes only the \
               conditional instructions"
  =
  List.iter [ false; true ] ~f:(fun kicked ->
    let t = engine () in
    let victim = put t "Floodhound" ~owner:Seat_1 in
    victim.tapped <- true;
    let spell = hand t "Jet's Brainwashing" in
    colors t [ R; R; R; R ];
    cast_option t spell ~target:(Permanent victim.id) ~matches:(fun s ->
      Bool.equal kicked (String.is_substring s ~substring:"Kicked"));
    settle t;
    let ev = eval t victim in
    assert ev.cant_block;
    [%test_eq: bool] kicked (E.has_keyword ev Haste);
    [%test_eq: bool] (not kicked) victim.tapped;
    [%test_eq: Seat.t] (if kicked then Seat_0 else Seat_1) ev.controller;
    [%test_eq: int] (if kicked then 0 else 3) (Mana_pool.total (I.mana_pool t Seat_0));
    [%test_eq: int] 1 (token_count t Clue))
;;

let%test_unit "CR 707. Replicator copies the chosen token's printed abilities and enters \
               tapped"
  =
  let t = engine () in
  let copier = play_resolve t "Replicator" [ G; G ] in
  let food = only t Food in
  mana t 2;
  main t;
  A.activate t copier "Copy a token" ~target:(Permanent food.id);
  settle t;
  let copy = List.find_exn (tokens t) ~f:(fun o -> o.tapped) in
  assert (not food.tapped);
  [%test_eq: string] "Food Token" (eval t copy).name;
  copy.tapped <- false;
  mana t 2;
  main t;
  A.activate t copy "Sacrifice Food";
  settle t;
  [%test_eq: int] 43 (I.life t Seat_0)
;;

let font_token t font label =
  font.Cr_object.tapped <- false;
  main t;
  A.activate t font "Create a token";
  choose t [ label ];
  settle t
;;

let%test_unit "CR 111. Blood collects a discard and a tap before the draw resolves" =
  let t = engine () in
  let font = put t "Transmutation Font" in
  font_token t font "Blood";
  let blood = only t Blood in
  let discard = hand t "Unlucky Cabbage Merchant" in
  let hand_size = List.length (I.hand t Seat_0) in
  mana t 1;
  main t;
  A.activate t blood "Discard a card";
  choose t [ "Unlucky Cabbage Merchant" ];
  [%test_eq: Zone.t] Graveyard discard.zone;
  [%test_eq: Zone.t] Outside_game blood.zone;
  [%test_eq: int] (hand_size - 1) (List.length (I.hand t Seat_0));
  settle t;
  [%test_eq: int] hand_size (List.length (I.hand t Seat_0))
;;

let%test_unit "CR 602. Transmutation Font requires three different names and keeps \
               invalid payments reversible"
  =
  let t = engine () in
  let font = put t "Transmutation Font" in
  let found = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Hot Dog Cart") in
  List.iter [ "Clue"; "Clue"; "Food" ] ~f:(font_token t font);
  font.tapped <- false;
  mana t 3;
  main t;
  assert (Option.is_none (A.find t font "different names"));
  font_token t font "Blood";
  font.tapped <- false;
  main t;
  A.activate t font "different names";
  let opts, low, high = options t in
  [%test_eq: int * int * int] (4, 3, 3) (List.length opts, low, high);
  let duplicate =
    List.filter_mapi opts ~f:(fun i opt ->
      Option.some_if (not (String.is_substring opt ~substring:"Blood")) i)
  in
  assert (
    Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices duplicate)));
  [%test_eq: int] 3 (Mana_pool.total (I.mana_pool t Seat_0));
  assert (not font.tapped);
  choose t [ "Clue"; "Food"; "Blood" ];
  choose t [ "Hot Dog Cart" ];
  settle t;
  [%test_eq: Zone.t] Battlefield found.zone;
  [%test_eq: int * int * int] (1, 1, 0) (counts t)
;;

let%test_unit "CR 602. Tamiyo's Journal sacrifices exactly three Clues to tutor into hand"
  =
  let t = engine () in
  let journal = put t "Tamiyo's Journal" in
  let font = put t "Transmutation Font" in
  let found =
    I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Jet's Brainwashing")
  in
  List.iter [ "Clue"; "Clue"; "Clue"; "Clue" ] ~f:(font_token t font);
  A.activate t journal "three Clues";
  let _, low, high = options t in
  [%test_eq: int * int] (3, 3) (low, high);
  act t Seat_0 (Choose_option_indices [ 1; 2; 3 ]);
  choose t [ "Jet's Brainwashing" ];
  settle t;
  [%test_eq: Zone.t] Hand found.zone;
  [%test_eq: int] 1 (token_count t Clue)
;;

let%test_unit "CR 608. Witch's Oven uses the sacrificed creature's final toughness, \
               including counters"
  =
  List.iter
    [ 0, 1; 2, 2 ]
    ~f:(fun (added, n) ->
      let t = engine () in
      let oven = put t "Witch's Oven" in
      let victim = put t "Gilded Goose" in
      Cr_object.add_counters victim Plus_one added;
      A.activate t oven "Sacrifice a creature";
      choose t [ "Gilded Goose" ];
      I.round_trip_suspension t;
      settle t;
      [%test_eq: int] n (token_count t Food);
      [%test_eq: Zone.t] Graveyard victim.zone)
;;

let%test_unit "CR 111. Boars have their own death triggers, independent of the spell" =
  let t = engine () in
  ignore (play_resolve t "Wolf's Quarry" [ G; G; G; G; G; G ] : Cr_object.t);
  let boars = token_type t (Creature_type "Boar") in
  [%test_eq: int] 3 (List.length boars);
  ignore
    (play_resolve t "Infernal Grasp" [ B; B ] ~target:(Permanent (List.hd_exn boars).id)
     : Cr_object.t);
  [%test_eq: int] 1 (token_count t Food)
;;

let%test_unit "CR 701. Declining a search is distinct from failing to find, and only \
               searching returns the Merchant"
  =
  List.iter [ None; Some true; Some false ] ~f:(fun search ->
    let t = engine () in
    let merchant = play_resolve t "Unlucky Cabbage Merchant" [ G; G ] in
    let selected_land = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Forest") in
    let food = only t Food in
    mana t 2;
    main t;
    A.activate t food "Sacrifice Food";
    choose t [ (if Option.is_none search then "Decline" else "Accept") ];
    Option.iter search ~f:(fun found ->
      choose t [ (if found then "Forest" else "Fail to find") ]);
    settle t;
    [%test_eq: Zone.t]
      (if Option.is_some search then Library else Battlefield)
      merchant.zone;
    [%test_eq: Zone.t]
      (if Option.value search ~default:false then Battlefield else Library)
      selected_land.zone;
    if Zone.equal selected_land.zone Battlefield
    then assert selected_land.tapped
    else if Option.is_none search
    then
      [%test_eq: Ids.Card_instance_id.t]
        selected_land.id
        (List.hd_exn (I.library t Seat_0)).id)
;;

let%test_unit "CR 614. Gingerbread Cabin and The Shire evaluate the existing \
               battlefield, then apply entry triggers"
  =
  List.iter [ 2; 3 ] ~f:(fun n ->
    let t = engine () in
    for _ = 1 to n do
      ignore (put t "Forest" : Cr_object.t)
    done;
    let cabin = hand t "Gingerbread Cabin" in
    Deck_card_test.play_land t cabin;
    settle t;
    [%test_eq: bool] (n = 2) cabin.tapped;
    [%test_eq: int] (n - 2) (token_count t Food));
  List.iter [ false; true ] ~f:(fun legendary ->
    let t = engine () in
    let creature = put t (if legendary then "Briarbridge Tracker" else "Graf Mole") in
    let ally =
      if legendary then Some (put t "Piper Wright, Publick Reporter") else None
    in
    let shire = hand t "The Shire" in
    Deck_card_test.play_land t shire;
    settle t;
    [%test_eq: bool] (not legendary) shire.tapped;
    Option.iter ally ~f:(fun ally ->
      colors t [ G; G ];
      main t;
      A.activate t shire "Tap a creature";
      choose t [ "Piper Wright" ];
      settle t;
      assert (ally.tapped && shire.tapped && not creature.tapped);
      [%test_eq: Zone.t] Battlefield ally.zone;
      [%test_eq: int] 1 (token_count t Food)))
;;

let%test_unit "CR 106. The Diary counts itself as a Clue and floats every unused blue \
               mana"
  =
  let t = engine () in
  let diary = play_resolve t "Five Hundred Year Diary" [ U; U; U; U ] in
  assert diary.tapped;
  ignore (play_resolve t "Hard Evidence" [ U ] : Cr_object.t);
  diary.tapped <- false;
  ignore (play_resolve t "Hard Evidence" [] : Cr_object.t);
  assert diary.tapped;
  [%test_eq: int] 1 (Mana_pool.get (I.mana_pool t Seat_0) (Color U));
  mana t 1;
  main t;
  A.activate t diary "Sacrifice to draw";
  settle t;
  [%test_eq: Zone.t] Graveyard diary.zone
;;

let%test_unit "CR 106. Spending mana on an intermediate ability never triggers the \
               spell's scry"
  =
  List.iter [ false; true ] ~f:(fun via_ability ->
    let t = Partner_test.with_deck (Partner_test.deck ()) in
    let path = put t "Path of Ancestry" in
    let original = (List.hd_exn (I.library t Seat_0)).id in
    if via_ability then ignore (put t "Izzet Signet" : Cr_object.t) else mana t 1;
    let piper = play t "Piper Wright, Publick Reporter" [] in
    assert path.tapped;
    if not via_ability
    then (
      let _, lo, hi = options t in
      [%test_eq: int * int] (0, 1) (lo, hi);
      [%test_eq: Zone.t] Stack piper.zone;
      act t Seat_0 (Choose_option_indices [ 0 ]));
    settle t;
    let library = I.library t Seat_0 in
    let position = if via_ability then List.hd_exn library else List.last_exn library in
    [%test_eq: Ids.Card_instance_id.t] original position.id);
  let t = Partner_test.with_deck (Partner_test.deck ()) in
  let path = put t "Path of Ancestry" in
  mana t 1;
  ignore (play_resolve t "Knowledge Seeker" [] : Cr_object.t);
  assert path.tapped
;;

let%test_unit "CR 106. Restricted mana pays for artifacts and their activations, \
               including Signet input"
  =
  let t = engine () in
  let source = put t "Osgood, Operation Double" in
  source.summoning_sick <- false;
  let seeker = hand t "Knowledge Seeker" in
  colors t [ U ];
  assert (List.is_empty (spell_names t seeker));
  let copy = play_resolve t "Replicator" [] in
  assert source.tapped;
  source.tapped <- false;
  mana t 1;
  main t;
  A.activate t (only t Food) "Sacrifice Food";
  settle t;
  assert source.tapped;
  [%test_eq: int] 43 (I.life t Seat_0);
  source.tapped <- false;
  let signet = put t "Izzet Signet" in
  main t;
  cast t Seat_0 seeker;
  settle t;
  assert (source.tapped && signet.tapped && not copy.tapped)
;;

let%test_unit "CR 707. The cast trigger copies Osgood, and each permanent sees non-hand \
               casts once"
  =
  let t = engine () in
  let osgood = play_resolve t "Osgood, Operation Double" [ U; U; U; U ] in
  let copy = only t (Creature_type "Alien") in
  assert ((eval t osgood).is_legendary && not (eval t copy).is_legendary);
  let key = play_resolve t "Secrets of the Key" [ U ] in
  [%test_eq: int] 1 (token_count t Clue);
  colors t [ U; U; U; U ];
  main t;
  cast_face t key "Flashback";
  let _, lo, hi = options t in
  [%test_eq: int * int] (2, 2) (lo, hi);
  act t Seat_0 (Choose_option_indices [ 1; 0 ]);
  settle t;
  [%test_eq: int] 5 (token_count t Clue)
;;

let%test_unit "CR 702.126. Archway has an Island condition and grants improvise exactly \
               once"
  =
  List.iter [ false; true ] ~f:(fun island ->
    let t = engine () in
    if island then ignore (put t "Island" : Cr_object.t);
    let archway = hand t "Archway of Innovation" in
    Deck_card_test.play_land t archway;
    settle t;
    [%test_eq: bool] (not island) archway.tapped);
  let t = engine () in
  let archway = put t "Archway of Innovation" in
  let a = put t "Transmutation Font"
  and b = put t "Witch's Oven" in
  let spare = put t "Tamiyo's Journal" in
  colors t [ U ];
  A.activate t archway "improvise";
  settle t;
  assert archway.tapped;
  let cart = play t "Hot Dog Cart" [ G ] in
  let options, min_choices, max_choices = options t in
  [%test_eq: int * int * int] (3, 2, 3) (List.length options, min_choices, max_choices);
  let suggested =
    Action.Prompt_kind.suggested_options ~min_choices ~max_choices options
  in
  assert (Option.is_some suggested);
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 0 ])));
  assert (not (a.tapped || b.tapped));
  choose t [ "Font"; "Oven" ];
  settle t;
  [%test_eq: int] 1 cart.mana_spent_total;
  assert (a.tapped && b.tapped && not spare.tapped);
  spare.tapped <- true;
  a.tapped <- false;
  b.tapped <- false;
  let second = hand t "Hot Dog Cart" in
  main t;
  assert (List.is_empty (spell_names t second))
;;

let%test_unit "CR 702.126. Improvise is optional even if tapping a token would be cheaper"
  =
  let t = engine () in
  let archway = put t "Archway of Innovation" in
  let other = put t "Witch's Oven" in
  colors t [ U ];
  A.activate t archway "improvise";
  settle t;
  let spell = play t "Knowledge Seeker" [ U; U ] in
  choose t [];
  settle t;
  [%test_eq: int] 2 spell.mana_spent_total;
  assert (not other.tapped)
;;

let attack t attackers =
  Attack_tax_test.start t;
  act t Seat_0 (Attack_tax_test.declare (List.map attackers ~f:(fun o -> o, Seat.Seat_1)))
;;

let blockers t =
  match until t (Fn.const false) with
  | Seat_1, Declare_blockers _ -> ()
  | _, prompt -> raise_s [%message "Expected blocks" (prompt : Action.Prompt_kind.t)]
;;

let block pairs =
  Action.Declare_blockers
    (List.map pairs ~f:(fun ((blocker : Cr_object.t), (attacker : Cr_object.t)) ->
       { Action.Block_assignment.blocker = blocker.id; attacker = attacker.id }))
;;

let grant t (obj : Cr_object.t) keyword =
  I.add_continuous_effect
    t
    { id = 1201
    ; source_id = None
    ; source_controller = Seat_0
    ; timestamp = 1201
    ; duration = Until_end_of_turn
    ; from_static_ability = false
    ; filter = Specific obj.id
    ; modification = Add_keyword keyword
    }
;;

let%test_unit "CR 508, 509. Training and first strike happen before Vastra kills her \
               required blocker"
  =
  let t = engine () in
  let jenny = put t "Jenny Flint" in
  let vastra = put t "Madame Vastra" in
  let guard = Combat_assignment_test.put t Seat_1 1 3 "Guard" in
  attack t [ jenny; vastra ];
  blockers t;
  [%test_eq: int] 1 (counters jenny);
  assert (E.has_keyword (eval t jenny) First_strike);
  List.iter
    [ []; [ guard, jenny ] ]
    ~f:(fun blocks ->
      assert (Result.is_error (Cr_engine.apply_action t Seat_1 (block blocks))));
  act t Seat_1 (block [ guard, vastra ]);
  Combat_assignment_test.at_priority t Combat_damage;
  [%test_eq: int] 37 (I.life t Seat_1);
  [%test_eq: int] 0 guard.damage_marked;
  Combat_assignment_test.at_priority t End_combat;
  [%test_eq: Zone.t] Graveyard guard.zone;
  [%test_eq: int * int * int] (1, 1, 0) (counts t);
  ignore (put t "Knowledge Seeker" : Cr_object.t);
  List.iter
    [ Subtype.Clue, "Sacrifice to draw"; Food, "Sacrifice Food" ]
    ~f:(fun (subtype, label) ->
      mana t 2;
      main t;
      A.activate t (only t subtype) label;
      let offered, _, _ = options t in
      [%test_eq: int] 2 (List.length offered);
      assert (not (List.exists offered ~f:(String.is_substring ~substring:"Jenny")));
      choose t [ "Madame Vastra" ];
      settle t);
  [%test_eq: int * int] (1, 2) (counters jenny, counters vastra)
;;

let%test_unit "CR 509. Restrictions beat requirements and menace needs two eligible \
               blockers"
  =
  List.iter
    [ Cr_keyword.Cant_be_blocked, 2, false
    ; Flying, 2, false
    ; Menace, 1, false
    ; Menace, 2, true
    ]
    ~f:(fun (kw, n, required) ->
      let t = engine () in
      let vastra = put t "Madame Vastra" in
      grant t vastra kw;
      let weaker = Combat_assignment_test.put t Seat_0 1 2 "Scout" in
      let guards =
        List.init n ~f:(fun _ -> Combat_assignment_test.put t Seat_1 2 2 "Guard")
      in
      attack t [ vastra; weaker ];
      blockers t;
      [%test_eq: bool]
        required
        (Result.is_error (Cr_engine.apply_action t Seat_1 (block [])));
      if required then act t Seat_1 (block (List.map guards ~f:(fun g -> g, vastra))))
;;

let%test_unit "CR 700.1. One patrol hitting two blockers investigates just once" =
  let t = engine () in
  let patrol = put t "Briarbridge Patrol" in
  Cr_object.add_counters patrol Plus_one 1;
  let guard () = Combat_assignment_test.put t Seat_1 1 6 "Guard" in
  let a = guard ()
  and b = guard () in
  Combat_assignment_test.declare t [ patrol, [ a; b ] ];
  let _, n = Combat_assignment_test.assignment t in
  [%test_eq: int] 5 n;
  act t Seat_0 (Choose_option_indices [ 2 ]);
  Combat_assignment_test.at_priority t End_combat;
  assert (a.damage_marked > 0 && b.damage_marked > 0);
  [%test_eq: int] 1 (token_count t Clue)
;;

let%test_unit "CR 603. Vastra recognizes a later death only for a creature she actually \
               damaged"
  =
  List.iter [ false; true ] ~f:(fun hit ->
    let t = engine () in
    let vastra = put t "Madame Vastra" in
    let guard = Combat_assignment_test.put t Seat_1 1 4 "Guard" in
    Combat_assignment_test.declare t [ vastra, [ guard ] ];
    Combat_assignment_test.at_priority t End_combat;
    [%test_eq: int] 3 guard.damage_marked;
    let victim =
      if hit then guard else Combat_assignment_test.put t Seat_1 1 4 "Bystander"
    in
    ignore
      (play_resolve t "Infernal Grasp" [ B; B ] ~target:(Permanent victim.id)
       : Cr_object.t);
    let n = Bool.to_int hit in
    [%test_eq: int * int * int] (n, n, 0) (counts t))
;;

let%test_unit "CR 120.10. Twice X must exceed remaining toughness after earlier damage" =
  List.iter
    [ 4, 0, 0; 4, 1, 1; 5, 0, 0; 3, 0, 1 ]
    ~f:(fun (toughness, marked, clues) ->
      let t = engine () in
      let victim = Combat_assignment_test.put t Seat_1 2 toughness "Guard" in
      victim.damage_marked <- marked;
      let torch = play ~target:(Permanent victim.id) t "Torch the Witness" [ R; R; R ] in
      choose t [ "X = 2" ];
      [%test_eq: int] 3 torch.mana_spent_total;
      settle t;
      [%test_eq: int] clues (token_count t Clue))
;;

let%test_unit "CR 701. Multiple Clue sacrifices cannot turn a transformed Sleuth back \
               again"
  =
  let t = engine () in
  let sleuth = put t "Daring Sleuth" in
  let journal = put t "Tamiyo's Journal" in
  let font = put t "Transmutation Font" in
  List.iter [ "Clue"; "Clue"; "Clue" ] ~f:(font_token t font);
  A.activate t journal "three Clues";
  ignore (options t : string list * int * int);
  act t Seat_0 (Choose_option_indices [ 0; 1; 2 ]);
  let _, lo, hi = options t in
  [%test_eq: int * int] (3, 3) (lo, hi);
  act t Seat_0 (Choose_option_indices [ 0; 1; 2 ]);
  let _, _, _ = options t in
  act t Seat_0 (Choose_option_indices [ 0 ]);
  settle t;
  [%test_eq: string] "Bearer of Overwhelming Truths" (eval t sleuth).name;
  assert (E.has_keyword (eval t sleuth) Prowess);
  ignore (play_resolve t "Hard Evidence" [ U ] : Cr_object.t);
  [%test_eq: int] 4 (A.power t sleuth);
  attack t [ sleuth ];
  Combat_assignment_test.at_priority t End_combat;
  [%test_eq: int] 2 (token_count t Clue)
;;

let grave t name = I.put_in_graveyard t ~owner:Seat_0 (from_catalog name)

let%test_unit "CR 603.3c. Galadriel announces a legal mode first, then a target before \
               priority"
  =
  let t = engine () in
  let gift = play t "Galadriel, Gift-Giver" [ G; G; G; G; G ] in
  let modes, _, _ = options t in
  [%test_eq: string list] [ "Create a Food"; "Create a Treasure" ] modes;
  choose t [ "Food" ];
  settle t;
  [%test_eq: int] 1 (token_count t Food);
  gift.summoning_sick <- false;
  let ally = put t "Graf Mole" in
  let other = put t "Floodhound" in
  attack t [ gift ];
  choose t [ "another creature" ];
  choose t [ "Graf Mole" ];
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  [%test_eq: Action.Target.t option]
    (Some (Permanent ally.id))
    (List.hd_exn (I.stack_entries t)).target;
  [%test_eq: int] 0 (counters ally);
  settle t;
  [%test_eq: int * int] (1, 0) (counters ally, counters other)
;;

let%test_unit "CR 603.12. Campsite chooses Foods before targets, then rechecks surviving \
               attackers"
  =
  List.iter [ false; true ] ~f:(fun accept ->
    let t = engine () in
    let campsite = play_resolve t "Campsite Cuisine" [ G; G ] in
    let a = play_resolve t "Piper Wright, Publick Reporter" [ U; U ] in
    a.summoning_sick <- false;
    let b = put t "Graf Mole" in
    ignore (put t "Floodhound" : Cr_object.t);
    [%test_eq: int] 2 (token_count t Food);
    attack t [ a; b ];
    choose t [ (if accept then "Accept" else "Decline") ];
    if accept
    then (
      let candidates, lo, hi = options t in
      [%test_eq: int * int * int] (2, 0, 2) (List.length candidates, lo, hi);
      act t Seat_0 (Choose_option_indices [ 1; 0 ]);
      let choices, lo, hi = options t in
      [%test_eq: int * int * int] (2, 0, 2) (List.length choices, lo, hi);
      [%test_eq: int] 0 (token_count t Food);
      choose t [ "Piper Wright"; "Graf Mole" ];
      [%test_eq: Ids.Card_instance_id.t]
        campsite.id
        (List.hd_exn (I.stack_entries t)).source_card_id;
      let kill = hand t "Infernal Grasp" in
      colors t [ B; B ];
      cast t Seat_0 kill ~target:(Permanent a.id);
      settle t;
      [%test_eq: Zone.t] Graveyard a.zone;
      [%test_eq: int] 5 (A.power t b);
      List.iter [ Cr_keyword.Trample; Indestructible ] ~f:(fun kw ->
        assert (E.has_keyword (eval t b) kw)))
    else (
      settle t;
      [%test_eq: int] 2 (token_count t Food);
      [%test_eq: int] 2 (A.power t b)))
;;

let%test_unit "CR 603.12. A Clue can be sacrificed without legal targets and flashback \
               has its own cost"
  =
  List.iter [ `Decline; `No_target; `Cast ] ~f:(fun mode ->
    let t = engine () in
    let doctor = play_resolve t "The Fugitive Doctor" [ G; G; G; R; R ] in
    doctor.summoning_sick <- false;
    let chosen =
      match mode with
      | `Cast ->
        ignore (grave t "Many Partings" : Cr_object.t);
        Some (grave t "Hard Evidence")
      | _ -> None
    in
    attack t [ doctor ];
    choose t [ (if Poly.equal mode `Decline then "Decline" else "Accept") ];
    if not (Poly.equal mode `Decline) then choose t [ "Clue" ];
    Option.iter chosen ~f:(fun _ -> choose t [ "Hard Evidence" ]);
    settle t;
    [%test_eq: int] (Bool.to_int (Poly.equal mode `Decline)) (token_count t Clue);
    Option.iter chosen ~f:(fun card ->
      main t;
      colors t [ G; R; G ];
      assert (List.is_empty (spell_names t card));
      mana t 1;
      main t;
      cast_face t card "Flashback";
      settle t;
      [%test_eq: Zone.t] Exile card.zone;
      [%test_eq: int] 1 (token_count t Clue)))
;;

let%test_unit "CR 714. The Vine mills three, supports zero or two targets and checks the \
               graveyard at III"
  =
  List.iter [ false; true ] ~f:(fun creature ->
    let t = engine () in
    let a = put t "Graf Mole"
    and b = put t "Floodhound" in
    ignore (put t "Gilded Goose" ~owner:Seat_1 : Cr_object.t);
    List.iter
      [ (if creature then "Graf Mole" else "Island"); "Forest"; "Mountain" ]
      ~f:(fun n ->
        ignore (I.put_on_top_of_library t ~owner:Seat_0 (from_catalog n) : Cr_object.t));
    let saga = play t "Leaves from the Vine" [ G; G ] in
    ignore (options t : string list * int * int);
    Cr_rules_test.order_graveyard t Seat_0 3;
    settle t;
    [%test_eq: int] 3 (List.length (I.graveyard t Seat_0));
    [%test_eq: int] 1 (token_count t Food);
    I.set_phase t ~active:Seat_0 Draw;
    let candidates, lo, hi = options t in
    [%test_eq: int * int * int] (2, 0, 2) (List.length candidates, lo, hi);
    act t Seat_0 (Choose_option_indices (if creature then [ 1; 0 ] else []));
    settle t;
    let n = Bool.to_int creature in
    [%test_eq: int * int] (n, n) (counters a, counters b);
    let before = List.length (I.hand t Seat_0) in
    I.set_phase t ~active:Seat_0 Draw;
    ignore
      (until t (fun () -> Zone.equal saga.zone Graveyard) : Seat.t * Action.Prompt_kind.t);
    [%test_eq: Zone.t] Graveyard saga.zone;
    [%test_eq: int] (before + 1 + n) (List.length (I.hand t Seat_0)))
;;

let walker t =
  let oko = play_resolve t "Oko, Thief of Crowns" [ G; G; U ] in
  assert (eval t oko).is_planeswalker;
  [%test_eq: int] 4 (Cr_object.counter_count oko Loyalty);
  oko
;;

let%test_unit "CR 613. Losing the discount changes all granted Clue costs on the next \
               priority menu"
  =
  let t = engine () in
  let gadgeteer = put t "Forensic Gadgeteer" in
  ignore (put t "Senator Peacock" : Cr_object.t);
  let artifacts = [ put t "Witch's Oven"; put t "Transmutation Font" ] in
  let oko = walker t in
  let check expected =
    main t;
    List.iter artifacts ~f:(fun artifact ->
      assert (List.mem (eval t artifact).subtypes Clue ~equal:Subtype.equal);
      [%test_eq: bool] expected (Option.is_some (A.find t artifact "Sacrifice to draw")))
  in
  mana t 1;
  check true;
  A.activate t oko "+1" ~target:(Permanent gadgeteer.id);
  settle t;
  assert (eval t gadgeteer).abilities_removed;
  check false;
  mana t 1;
  check true
;;

let%test_unit "CR 606, 613. Oko grants Food or a permanent green 3/3 Elk, with a single \
               loyalty use"
  =
  let t = engine () in
  let oko = walker t in
  A.activate t oko "+2";
  [%test_eq: int] 6 (Cr_object.counter_count oko Loyalty);
  settle t;
  let food = only t Food in
  assert (Option.is_none (A.find t oko "+1" ~target:(Permanent food.id)));
  let t = engine () in
  let oven = put t "Witch's Oven" in
  let oko = walker t in
  A.activate t oko "+1" ~target:(Permanent oven.id);
  settle t;
  let elk = eval t oven in
  [%test_eq: Card.Card_type.t list] [ Creature ] elk.types;
  [%test_eq: Subtype.t list] [ Creature_type "Elk" ] elk.subtypes;
  [%test_eq: Card.Color.t list] [ G ] elk.colors;
  [%test_eq: int * int] (3, 3) (E.effective_power elk, E.effective_toughness elk);
  assert (elk.abilities_removed && Option.is_none (A.find t oven "Sacrifice a creature"));
  [%test_eq: int] 5 (Cr_object.counter_count oko Loyalty)
;;

let%test_unit "CR 701. Exchange requires both targets, different controllers and no \
               shared card type"
  =
  List.iter [ false; true ] ~f:(fun becomes_illegal ->
    let t = engine () in
    let oven = put t "Witch's Oven" in
    let oko = walker t in
    let target = Action.Target.Permanent oven.id in
    Cr_object.add_counters oko Loyalty 1;
    ignore (Combat_assignment_test.put t Seat_1 4 4 "Too big" : Cr_object.t);
    main t;
    assert (Option.is_none (A.find t oko "-5" ~target));
    let small = Combat_assignment_test.put t Seat_1 3 3 "Small" in
    main t;
    A.activate t oko "-5" ~target;
    let opts, _, _ = options t in
    [%test_eq: int] 1 (List.length opts);
    [%test_eq: int] 5 (Cr_object.counter_count oko Loyalty);
    choose t [ "Small" ];
    [%test_eq: int] 0 (Cr_object.counter_count oko Loyalty);
    [%test_eq: Zone.t] Graveyard oko.zone;
    if becomes_illegal then Cr_object.add_counters small Plus_one 1;
    settle t;
    [%test_eq: Seat.t * Seat.t]
      (if becomes_illegal then Seat_0, Seat_1 else Seat_1, Seat_0)
      ((eval t oven).controller, (eval t small).controller))
;;

let%test_unit "CR 120, 608. Stew uses the chosen creature as source, then creates a Food" =
  List.iter [ `Kill; `Source_left; `Victim_left ] ~f:(fun which ->
    let t = engine () in
    let vastra = put t "Madame Vastra" in
    let stew = hand t "Stew the Coneys" in
    colors t [ G; G; G ];
    assert (List.is_empty (spell_names t stew));
    let victim = Combat_assignment_test.put t Seat_1 1 3 "Victim" in
    main t;
    cast t Seat_0 stew ~target:(Permanent vastra.id);
    choose t [ "Victim" ];
    let item = List.hd_exn (I.stack_entries t) in
    [%test_eq: Action.Target.t list] [ Permanent victim.id ] item.additional_targets;
    (match which with
     | `Kill -> ()
     | `Source_left | `Victim_left ->
       let target = if Poly.equal which `Source_left then vastra.id else victim.id in
       let kill = hand t "Infernal Grasp" in
       colors t [ B; B ];
       cast t Seat_0 kill ~target:(Permanent target));
    settle t;
    [%test_eq: int * int * int]
      (if Poly.equal which `Kill then 1, 2, 0 else 0, 1, 0)
      (counts t);
    [%test_eq: Zone.t]
      (if Poly.equal which `Source_left then Battlefield else Graveyard)
      victim.zone)
;;

let%test_unit "CR 701. Lonis reveals X to every seat and hides the randomized remainder, \
               even on a decline"
  =
  List.iter [ false; true ] ~f:(fun accept ->
    let t = engine () in
    let lonis = put t "Lonis, Cryptozoologist" in
    let font = put t "Transmutation Font" in
    for _ = 1 to 5 do
      font_token t font "Clue"
    done;
    let top name = I.put_on_top_of_library t ~owner:Seat_1 (from_catalog name) in
    let forest = top "Forest" in
    let costly = top "Wolf's Quarry" in
    let permanent = top "Galadriel, Gift-Giver" in
    let eligible = top "Bakersbane Duo" in
    let outside = top "Hard Evidence" in
    let revealed = [ outside; eligible; permanent; costly ] in
    let check_visible expected =
      List.iter (I.seats t) ~f:(fun seat ->
        let view = Cr_engine.project_for_seat t seat in
        let shown = view.privately_revealed_to_me in
        let visible (obj : Cr_object.t) =
          List.exists shown ~f:(fun (s, c) ->
            Seat.equal s Seat_1 && Ids.Card_instance_id.equal c.instance_id obj.id)
        in
        List.iter revealed ~f:(fun obj -> [%test_eq: bool] expected (visible obj));
        assert (not (visible forest)))
    in
    check_visible false;
    A.activate t lonis "Sacrifice X" ~target:(Player Seat_1);
    let opts, lo, hi = options t in
    [%test_eq: int * int * int] (5, 0, 5) (List.length opts, lo, hi);
    act t Seat_0 (Choose_option_indices [ 1; 2; 3; 4 ]);
    [%test_eq: int] 1 (token_count t Clue);
    let options, lo, hi = options t in
    [%test_eq: int * int * int] (1, 0, 1) (List.length options, lo, hi);
    check_visible true;
    choose t (if accept then [ "Bakersbane Duo" ] else []);
    if accept
    then (
      ignore (until t (Fn.const false) : Seat.t * Action.Prompt_kind.t);
      Cr_rules_test.order_triggers t Seat_0 2);
    settle t;
    check_visible false;
    let library = I.library t Seat_1 in
    [%test_eq: Ids.Card_instance_id.t] forest.id (List.hd_exn library).id;
    let remaining = List.filter revealed ~f:(fun obj -> Zone.equal obj.zone Library) in
    let ids cards =
      List.map cards ~f:(fun (c : Cr_object.t) -> c.id)
      |> List.sort ~compare:Ids.Card_instance_id.compare
    in
    [%test_eq: Ids.Card_instance_id.t list]
      (ids remaining)
      (ids (List.take (List.rev library) (List.length remaining)));
    [%test_eq: Zone.t] (if accept then Battlefield else Library) eligible.zone;
    if accept
    then (
      [%test_eq: Seat.t * Seat.t] (Seat_1, Seat_0) (eligible.owner, eligible.controller);
      [%test_eq: int * int * int] (2, 1, 0) (counts t)))
;;

let%test_unit "CR 107.3. Lonis may choose zero with or without Clues, without revealing \
               any cards"
  =
  List.iter [ false; true ] ~f:(fun clue ->
    let t = engine () in
    let lonis = put t "Lonis, Cryptozoologist" in
    if clue then font_token t (put t "Transmutation Font") "Clue";
    let before = List.map (I.library t Seat_1) ~f:(fun c -> c.id) in
    A.activate t lonis "Sacrifice X" ~target:(Player Seat_1);
    if clue then choose t [];
    settle t;
    [%test_eq: Ids.Card_instance_id.t list]
      before
      (List.map (I.library t Seat_1) ~f:(fun c -> c.id));
    assert lonis.tapped;
    [%test_eq: int] (Bool.to_int clue) (token_count t Clue))
;;

let scholar t =
  let student = put t "Tamiyo, Inquisitive Student" in
  let stamp = student.timestamp in
  ignore (play_resolve t "Harmonize" [ G; G; G; G ] : Cr_object.t);
  let ev = eval t student in
  assert (ev.is_planeswalker && not (E.is_creature ev));
  [%test_eq: string] "Tamiyo, Seasoned Scholar" ev.name;
  assert (not (Timestamp.equal stamp student.timestamp));
  [%test_eq: int] 2 (Cr_object.counter_count student Loyalty);
  student
;;

let%test_unit "Tamiyo investigates on attack. The second and third draws trigger \
               independently"
  =
  let t = engine () in
  let student = put t "Tamiyo, Inquisitive Student" in
  assert (E.has_keyword (eval t student) Flying);
  attack t [ student ];
  settle t;
  [%test_eq: int] 1 (token_count t Clue);
  let t = engine () in
  let seeker = put t "Knowledge Seeker" in
  let student = put t "Tamiyo, Inquisitive Student" in
  let font = put t "Transmutation Font" in
  for i = 1 to 3 do
    font_token t font "Clue";
    mana t 2;
    main t;
    A.activate t (only t Clue) "Sacrifice to draw";
    settle t;
    [%test_eq: int] (Bool.to_int (i >= 2)) (counters seeker);
    [%test_eq: bool] (i = 3) (eval t student).is_planeswalker
  done
;;

let%test_unit "Tamiyo returns a chosen instant or sorcery. Only green cards offer a mana \
               color"
  =
  List.iter [ false; true ] ~f:(fun green ->
    let t = engine () in
    let tamiyo = scholar t in
    let target = grave t (if green then "Many Partings" else "Hard Evidence") in
    let ineligible = grave t "Graf Mole" in
    Cr_object.add_counters tamiyo Loyalty 1;
    main t;
    assert (Option.is_none (A.find t tamiyo "-3" ~target:(Permanent ineligible.id)));
    A.activate t tamiyo "-3" ~target:(Permanent target.id);
    if green then choose t [ "U" ];
    settle t;
    [%test_eq: Zone.t] Graveyard tamiyo.zone;
    [%test_eq: Zone.t] Hand target.zone;
    [%test_eq: int] (Bool.to_int green) (Mana_pool.get (I.mana_pool t Seat_0) (Color U)))
;;

let%test_unit "Tamiyo rounds up, and her emblem prevents cleanup discards after she has \
               left"
  =
  let t = engine () in
  let tamiyo = scholar t in
  Cr_object.add_counters tamiyo Loyalty 5;
  let lib () = List.length (I.library t Seat_0) in
  if lib () % 2 = 0
  then
    ignore (I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Forest") : Cr_object.t);
  let draw = (lib () + 1) / 2 in
  let hand_size () = List.length (I.hand t Seat_0) in
  let n = hand_size () in
  main t;
  A.activate t tamiyo "-7";
  settle t;
  [%test_eq: Zone.t] Graveyard tamiyo.zone;
  [%test_eq: int] (draw - 1) (lib ());
  [%test_eq: int] (n + draw) (hand_size ());
  let view = Cr_engine.project_for_seat t Seat_2 in
  [%test_eq: string list]
    [ "Tamiyo, Seasoned Scholar — No maximum hand size" ]
    (List.hd_exn view.players).emblems;
  I.set_phase t ~active:Seat_0 End_step;
  (match until t (fun () -> Phase.equal (I.phase t) Upkeep) with
   | Seat_1, Priority _ -> ()
   | _, prompt -> raise_s [%message "Unexpected discard" (prompt : Action.Prompt_kind.t)]);
  [%test_eq: int] (n + draw) (hand_size ())
;;

let%test_unit "A delayed attack trigger protects the player and their walkers until \
               their next turn"
  =
  List.iter [ `Player; `Planeswalker; `Elsewhere; `Expired ] ~f:(fun target ->
    let t = engine () in
    let tamiyo = scholar t in
    A.activate t tamiyo "+2";
    settle t;
    [%test_eq: int] 4 (Cr_object.counter_count tamiyo Loyalty);
    if Poly.equal target `Expired
    then (
      I.set_phase t ~active:Seat_3 End_step;
      ignore
        (until t (fun () -> Phase.equal (I.phase t) Upkeep)
         : Seat.t * Action.Prompt_kind.t);
      [%test_eq: Seat.t] Seat_0 (I.active_seat t));
    let attacker = Combat_assignment_test.put t Seat_1 3 4 "Guard" in
    I.set_phase t ~active:Seat_1 Declare_attackers;
    (match decision t with
     | Seat_1, Declare_attackers _ -> ()
     | _ -> failwith "Expected attack");
    let defender = if Poly.equal target `Elsewhere then Seat.Seat_2 else Seat_0 in
    act t Seat_1 (Attack_tax_test.declare [ attacker, defender ]);
    if Seat.equal defender Seat_0
    then
      choose
        t
        ~seat:Seat_1
        [ (if Poly.equal target `Planeswalker
           then "Seasoned Scholar"
           else Seat.to_string Seat_0)
        ];
    settle t;
    let ev = eval t attacker in
    [%test_eq: int * int]
      ( (match target with
         | `Player | `Planeswalker -> 2
         | _ -> 3)
      , 4 )
      (E.effective_power ev, E.effective_toughness ev))
;;

let advance_phase t phase =
  match until t (fun () -> Phase.equal (I.phase t) phase) with
  | _, Priority _ -> ()
  | _, prompt ->
    raise_s [%message "Unexpected phase prompt" (prompt : Action.Prompt_kind.t)]
;;

let%test_unit "CR 613. Removing abilities cannot lift an Aura's restrictions or an \
               evasion effect"
  =
  let t = engine () in
  let goose = play_resolve t "Gilded Goose" [ G ] in
  goose.summoning_sick <- false;
  let passage = put t "Rogue's Passage" in
  mana t 4;
  main t;
  A.activate t passage "Cannot be blocked" ~target:(Permanent goose.id);
  settle t;
  assert (not (E.can_be_blocked (eval t goose)));
  let hold =
    play_resolve t "Hold for Questioning" [ U; U; U; U ] ~target:(Permanent goose.id)
  in
  assert (goose.tapped && Option.is_some hold.attached_to);
  [%test_eq: int] 1 (token_count t Clue);
  let oko = walker t in
  A.activate t oko "+1" ~target:(Permanent goose.id);
  settle t;
  let ev = eval t goose in
  assert (ev.abilities_removed && E.restricted ev Activate && E.restricted ev Untap_step);
  assert (not (E.can_be_blocked ev));
  Cr_object.add_counters goose Stun 1;
  I.set_phase t ~active:Seat_3 End_step;
  advance_phase t Upkeep;
  assert (goose.tapped && E.can_be_blocked (eval t goose));
  [%test_eq: int] 1 (Cr_object.counter_count goose Stun);
  ignore
    (play_resolve t "Beast Within" [ G; G; G ] ~target:(Permanent hold.id) : Cr_object.t);
  I.set_phase t ~active:Seat_3 End_step;
  advance_phase t Upkeep;
  assert (goose.tapped && Cr_object.counter_count goose Stun = 0);
  I.set_phase t ~active:Seat_3 End_step;
  advance_phase t Upkeep;
  assert (not goose.tapped)
;;

let%test_unit "Hold for Questioning disables loyalty and activated mana even when \
               untapped"
  =
  let t = engine () in
  let oko = walker t in
  ignore
    (play_resolve t "Hold for Questioning" [ U; U; U; U ] ~target:(Permanent oko.id)
     : Cr_object.t);
  assert (oko.tapped && Option.is_none (A.find t oko "+2"));
  let druid = put t "Llanowar Elves" in
  ignore
    (play_resolve t "Hold for Questioning" [ U; U; U; U ] ~target:(Permanent druid.id)
     : Cr_object.t);
  druid.tapped <- false;
  main t;
  let spell = hand t "Gilded Goose" in
  assert (List.is_empty (spell_names t spell))
;;

let%test_unit "CR 605. Gilded Goose sacrifices a chosen Food, produces chosen mana \
               immediately, and leaves Food life gain separate"
  =
  let t = engine () in
  let goose = play_resolve t "Gilded Goose" [ G ] in
  let neelix = play_resolve t "Neelix, Moral Support" [ G; G ] in
  let selected = List.hd_exn (token_type t Food) in
  goose.summoning_sick <- false;
  main t;
  A.activate t goose "Sacrifice a Food";
  choose t [ sprintf "#%d" (Ids.Card_instance_id.to_int selected.id) ];
  choose t [ "R" ];
  [%test_eq: int] 1 (Mana_pool.get (I.mana_pool t Seat_0) (Color R));
  assert (goose.tapped && List.is_empty (I.stack_entries t));
  [%test_eq: Zone.t] Outside_game selected.zone;
  [%test_eq: int] 0 (counters neelix);
  mana t 1;
  main t;
  A.activate t (only t Food) "Sacrifice Food";
  settle t;
  [%test_eq: int] 1 (counters neelix)
;;

let end_step t =
  I.set_phase t ~active:Seat_0 Postcombat_main;
  advance_phase t End_step
;;

let%test_unit "One Fae Offering event applies each chosen replacement once to the full \
               batch"
  =
  List.iter
    [ "Academy", (3, 3, 6); "Bilbo", (4, 4, 4) ]
    ~f:(fun (label, expected) ->
      let t = engine () in
      ignore (play_resolve t "Fae Offering" [ G; G; G ] : Cr_object.t);
      ignore (play_resolve t "Graf Mole" [ G; G; G ] : Cr_object.t);
      ignore (put t "Academy Manufactor" : Cr_object.t);
      ignore (put t "Bilbo, Fellow Conspirator" : Cr_object.t);
      end_step t;
      choose t [ label ];
      settle t;
      [%test_eq: int * int * int] expected (counts t));
  let t = engine () in
  ignore (put t "Fae Offering" : Cr_object.t);
  ignore (play_resolve t "Graf Mole" [ G; G; G ] : Cr_object.t);
  end_step t;
  settle t;
  [%test_eq: int * int * int] (0, 0, 0) (counts t)
;;

let%test_unit "Raid needs an attack. Its second-main trigger targets before creating Food"
  =
  List.iter [ false; true ] ~f:(fun attacked ->
    let t = engine () in
    let ninja = put t "Michelangelo, the Heart" in
    let ally = put t "Starfleet Security" in
    if attacked then attack t [ ninja ] else I.set_phase t ~active:Seat_0 End_combat;
    if attacked
    then (
      choose t [ "Starfleet Security" ];
      [%test_eq: int] 0 (token_count t Food))
    else advance_phase t Postcombat_main;
    settle t;
    [%test_eq: Phase.t] Postcombat_main (I.phase t);
    let n = Bool.to_int attacked in
    [%test_eq: int * int] (n, n) (token_count t Food, counters ally))
;;

let%test_unit "Briarbridge Patrol tracks sacrifices before it entered and lets its \
               controller decline"
  =
  List.iter
    [ 2, false; 3, false; 3, true ]
    ~f:(fun (n, accept) ->
      let t = engine () in
      let font = put t "Transmutation Font" in
      for _ = 1 to n do
        font_token t font "Clue";
        mana t 2;
        main t;
        A.activate t (only t Clue) "Sacrifice to draw";
        settle t
      done;
      let held = hand t "Bakersbane Duo" in
      ignore (put t "Briarbridge Patrol" : Cr_object.t);
      end_step t;
      if n = 3 then choose t (if accept then [ "Bakersbane Duo" ] else []);
      settle t;
      [%test_eq: Zone.t] (if accept then Battlefield else Hand) held.zone;
      [%test_eq: int] (Bool.to_int accept) (token_count t Food))
;;

let%test_unit "Elanor offers a search only on her controller's end step after a Food \
               sacrifice"
  =
  List.iter [ `No_cost; `Accept; `Decline ] ~f:(fun mode ->
    let t = engine () in
    ignore (play_resolve t "Elanor Gardner" [ G; G; G; G ] : Cr_object.t);
    let forest = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Forest") in
    let paid = not (Poly.equal mode `No_cost) in
    if paid
    then (
      mana t 2;
      main t;
      A.activate t (only t Food) "Sacrifice Food";
      settle t);
    end_step t;
    let accepted = Poly.equal mode `Accept in
    if paid then choose t [ (if accepted then "Search" else "Decline") ];
    if accepted then choose t [ "Forest" ];
    settle t;
    [%test_eq: Zone.t] (if accepted then Battlefield else Library) forest.zone;
    [%test_eq: bool] accepted forest.tapped)
;;

let%test_unit "A land or artifact on an Adventure is playable once as its primary face" =
  let adventure = (D.lookup (from_catalog "Curious Pair")).faces in
  List.iter
    [ "Forest", true; "Sol Ring", false ]
    ~f:(fun (front, is_land) ->
      let original = from_catalog front in
      let name = "Destination " ^ front in
      let card = { original with name } in
      let def = { (D.lookup original) with name; faces = adventure } in
      let t = engine ~extra_defs:(String.Map.singleton name def) () in
      let obj = I.put_in_hand t ~owner:Seat_0 card in
      colors t [ G; G ];
      cast_face t obj "Treats to Share";
      settle t;
      [%test_eq: Zone.t] Exile obj.zone;
      [%test_eq: int] 1 (token_count t Food);
      assert (I.has_play_permission t Seat_0 obj);
      if is_land
      then (
        [%test_eq: string list] [] (spell_names t obj);
        Deck_card_test.play_land t obj)
      else (
        [%test_eq: string list] [ name ^ " [Exile]" ] (spell_names t obj);
        cast t Seat_0 obj);
      settle t;
      [%test_eq: Zone.t] Battlefield obj.zone;
      [%test_eq: bool] is_land (E.is_land (eval t obj));
      [%test_eq: int] 0 (I.play_permission_count t))
;;

let%test_unit "Path of Ancestry can make blue mana and scry for only the second \
               commander's type"
  =
  let deck =
    Partner_test.pair "The Fugitive Doctor" "Martha Jones" |> Result.ok_or_failwith
  in
  let t = Partner_test.with_deck deck in
  let path = put t "Path of Ancestry" in
  mana t 1;
  let human = play t "Piper Wright, Publick Reporter" [] in
  let _, lo, hi = options t in
  [%test_eq: int * int] (0, 1) (lo, hi);
  assert (path.tapped && Zone.equal Stack human.zone);
  act t Seat_0 (Choose_option_indices []);
  settle t;
  [%test_eq: Zone.t] Battlefield human.zone
;;

let%test_unit "A cast trigger can copy the spell after that spell was countered" =
  let t = engine () in
  let osgood = play t "Osgood, Operation Double" [ U; U; U; U ] in
  ignore
    (until t (fun () -> List.length (I.stack_entries t) = 2)
     : Seat.t * Action.Prompt_kind.t);
  let spell =
    List.find_exn (I.stack_entries t) ~f:(fun item ->
      Option.is_some (I.stack_cast_plan t item.stack_id))
  in
  let counter = hand t "Confirm Suspicions" in
  colors t [ U; U; U; U; U ];
  main t;
  cast t Seat_0 counter ~target:(Stack_item spell.stack_id);
  settle t;
  [%test_eq: Zone.t] Graveyard osgood.zone;
  let copy = only t (Creature_type "Alien") in
  assert (not (eval t copy).is_legendary);
  let key = play_resolve t "Secrets of the Key" [ U ] in
  colors t [ U; U; U; U ];
  main t;
  cast_face t key "Flashback";
  settle t;
  [%test_eq: int] 7 (token_count t Clue)
;;

let%test_unit "Replacements apply to a tapped token copy without changing the original" =
  let t = engine () in
  let copier = play_resolve t "Replicator" [ G; G ] in
  let original = only t Food in
  ignore (put t "Academy Manufactor" : Cr_object.t);
  ignore (put t "Bilbo, Fellow Conspirator" : Cr_object.t);
  mana t 2;
  main t;
  A.activate t copier "Copy a token" ~target:(Permanent original.id);
  choose t [ "Bilbo" ];
  settle t;
  [%test_eq: int * int * int] (2, 3, 2) (counts t);
  assert (not original.tapped);
  [%test_eq: int] 6 (List.count (tokens t) ~f:(fun token -> token.tapped))
;;

let%test_unit "A Clue sacrifice always frees Martha and may also free another creature" =
  List.iter [ false; true ] ~f:(fun pick ->
    let t = engine () in
    let martha = play_resolve t "Martha Jones" [ U; U; U ] in
    let other = put ~owner:Seat_1 t "Graf Mole" in
    mana t 2;
    main t;
    A.activate t (only t Clue) "Sacrifice to draw";
    let candidates, lo, hi = options t in
    [%test_eq: int * int * int] (1, 0, 1) (List.length candidates, lo, hi);
    choose t (if pick then [ "Graf Mole" ] else []);
    settle t;
    assert (not (E.can_be_blocked (eval t martha)));
    [%test_eq: bool] (not pick) (E.can_be_blocked (eval t other)))
;;

let%test_unit "The Third Doctor distinguishes noncreature tokens from Briarbridge \
               Tracker's tokens"
  =
  List.iter
    [ "Food", Subtype.Food; "Clue", Clue; "Treasure", Treasure ]
    ~f:(fun (label, subtype) ->
      let t = engine () in
      let tracker = put t "Briarbridge Tracker" in
      let doctor = play t "The Third Doctor" [ G; G; U; U ] in
      [%test_eq: int] 2 (A.power t tracker);
      choose t [ label ];
      settle t;
      [%test_eq: int] 1 (token_count t subtype);
      [%test_eq: int * int] (3, 4) (A.power t doctor, A.power t tracker);
      ignore (play_resolve t "Hard Evidence" [ U ] : Cr_object.t);
      [%test_eq: int * int] (4, 4) (A.power t doctor, A.power t tracker))
;;

let%test_unit "Foods pay green mana before the enchantment is sacrificed. The effect \
               snapshots Food count"
  =
  let t = engine () in
  let night = play_resolve t "Night of the Sweets' Revenge" [ G; G; G; G ] in
  let goose = play_resolve t "Gilded Goose" [ G ] in
  let foods = token_type t Food in
  mana t 5;
  I.set_phase t ~active:Seat_0 Begin_combat;
  assert (Option.is_none (A.find t night "+X/+X"));
  main t;
  A.activate t night "+X/+X";
  settle t;
  assert (List.for_all foods ~f:(fun o -> o.tapped));
  [%test_eq: Zone.t] Graveyard night.zone;
  [%test_eq: int] 2 (A.power t goose);
  let food = List.hd_exn foods in
  food.tapped <- false;
  mana t 2;
  main t;
  A.activate t food "Sacrifice Food";
  settle t;
  [%test_eq: int] 1 (token_count t Food);
  [%test_eq: int] 2 (A.power t goose)
;;

let%test_unit "Creeping Crystal Coating grants the attack trigger to the enchanted \
               creature"
  =
  let t = engine () in
  let attacker = put t "Graf Mole" in
  let before = E.effective_toughness (eval t attacker) in
  ignore
    (play_resolve t "Creeping Crystal Coating" [ G; G; G ] ~target:(Permanent attacker.id)
     : Cr_object.t);
  [%test_eq: int] (before + 3) (E.effective_toughness (eval t attacker));
  attack t [ attacker ];
  settle t;
  [%test_eq: int] 1 (token_count t Food)
;;

let%test_unit "Sharp-Eyed Rookie compares either characteristic and investigates once on \
               success"
  =
  let t = engine () in
  let rookie = put t "Sharp-Eyed Rookie" in
  ignore (play_resolve t "Knowledge Seeker" [ U; U ] : Cr_object.t);
  [%test_eq: int * int] (0, 0) (counters rookie, token_count t Clue);
  ignore (play_resolve t "Graf Mole" [ G; G; G ] : Cr_object.t);
  [%test_eq: int * int] (1, 1) (counters rookie, token_count t Clue)
;;

let%test_unit "Return from the Wilds announces two different modes and can omit the \
               search"
  =
  let t = engine () in
  let library = List.map (I.library t Seat_0) ~f:(fun o -> o.id) in
  ignore (play t "Return from the Wilds" [ G; G; G ] : Cr_object.t);
  let modes, lo, hi = options t in
  [%test_eq: int * int * int] (3, 2, 2) (List.length modes, lo, hi);
  assert (
    Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 1; 1 ])));
  choose t [ "Human"; "Food" ];
  settle t;
  [%test_eq: int * int] (1, 1) (token_count t (Creature_type "Human"), token_count t Food);
  [%test_eq: Ids.Card_instance_id.t list]
    library
    (List.map (I.library t Seat_0) ~f:(fun o -> o.id))
;;

let%test_unit "Combat tricks count the new Clue, lock in the boost and expire at cleanup" =
  let t = engine () in
  let mole = put t "Graf Mole" in
  let power = A.power t mole
  and toughness = E.effective_toughness (eval t mole) in
  let target = Action.Target.Permanent mole.id in
  ignore (play_resolve ~target t "Cunning Maneuver" [ R; R ] : Cr_object.t);
  [%test_eq: int * int] (power + 3, 1) (A.power t mole, token_count t Clue);
  ignore (play_resolve ~target t "Confront the Unknown" [ G ] : Cr_object.t);
  [%test_eq: int * int]
    (power + 5, toughness + 3)
    (A.power t mole, E.effective_toughness (eval t mole));
  mana t 2;
  main t;
  A.activate t (List.hd_exn (token_type t Clue)) "Sacrifice to draw";
  settle t;
  [%test_eq: int * int] (power + 5, 1) (A.power t mole, token_count t Clue);
  I.set_phase t ~active:Seat_0 End_step;
  let _, lo, hi = options t in
  [%test_eq: int * int] (1, 1) (lo, hi);
  act t Seat_0 (Choose_option_indices [ 0 ]);
  advance_phase t Upkeep;
  [%test_eq: int] power (A.power t mole)
;;

let%test_unit "Artifact sacrifice and Clue sacrifice are distinct, and the target orders \
               its own mill"
  =
  let t = engine () in
  let drake = play_resolve t "Gleaming Geardrake" [ U; R ] in
  ignore (play_resolve t "Gilded Goose" [ G ] : Cr_object.t);
  ignore (put t "Fleeting Memories" : Cr_object.t);
  mana t 4;
  main t;
  A.activate t (only t Food) "Sacrifice Food";
  settle t;
  [%test_eq: int] 1 (counters drake);
  A.activate t (only t Clue) "Sacrifice to draw";
  let _, lo, hi = options t in
  [%test_eq: int * int] (2, 2) (lo, hi);
  act t Seat_0 (Choose_option_indices [ 1; 0 ]);
  choose t [ "Seat_2" ];
  ignore (options ~seat:Seat_2 t : string list * int * int);
  Cr_rules_test.order_graveyard t Seat_2 3;
  settle t;
  [%test_eq: int * int] (2, 3) (counters drake, List.length (I.graveyard t Seat_2))
;;

let%test_unit "A nontoken death investigates. Sacrificing that Clue makes a Human Soldier"
  =
  let t = engine () in
  ignore (put t "Ulvenwald Mysteries" : Cr_object.t);
  let victim = put t "Floodhound" in
  let kill obj =
    ignore
      (play_resolve t "Infernal Grasp" [ B; B ] ~target:(Permanent obj.Cr_object.id)
       : Cr_object.t)
  in
  kill victim;
  mana t 2;
  main t;
  A.activate t (only t Clue) "Sacrifice to draw";
  settle t;
  let creature = only t (Creature_type "Soldier") in
  assert (E.has_creature_type (eval t creature) "Human");
  kill creature;
  [%test_eq: int] 0 (token_count t Clue)
;;

let%test_unit "Opponent casts and active-player deaths observe the appropriate controller"
  =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun active ->
    let t = engine () in
    ignore (put ~owner:Seat_1 t "Sam Kirk, Xenoanthropologist" : Cr_object.t);
    let crew = play_resolve t "Starfleet Security" [ R ] in
    let clue = only t Clue in
    [%test_eq: Seat.t] Seat_1 (eval t clue).controller;
    let kill = hand ~owner:active t "Infernal Grasp" in
    I.set_phase t ~active Precombat_main;
    I.add_mana t active (Color B) 2;
    cast t active kill ~target:(Permanent crew.id);
    settle t;
    [%test_eq: int] (if Seat.equal active Seat_0 then 2 else 1) (token_count t Clue))
;;

let%test_unit "Room lands and Magnifying Glass tap to investigate" =
  List.iter [ "Dining Room"; "Kitchen"; "Library"; "Magnifying Glass" ] ~f:(fun name ->
    let t = engine () in
    let source =
      if String.equal name "Magnifying Glass"
      then put t name
      else (
        let room = hand t name in
        Deck_card_test.play_land t room;
        settle t;
        assert room.tapped;
        room.tapped <- false;
        room)
    in
    mana t 4;
    main t;
    A.activate t source "Investigate";
    settle t;
    assert source.tapped;
    [%test_eq: int] 1 (token_count t Clue))
;;

let%test_unit "Shock, reveal and scry lands ask before payment, disclosure or \
               rearrangement"
  =
  List.iter [ false; true ] ~f:(fun accept ->
    let t = engine () in
    let pool = hand t "Breeding Pool" in
    Deck_card_test.play_land t pool;
    choose t [ (if accept then "Pay 2 life" else "Enter tapped") ];
    settle t;
    [%test_eq: bool * int]
      (not accept, if accept then 38 else 40)
      (pool.tapped, I.life t Seat_0);
    let t = engine () in
    ignore (hand t "Ketria Triome" : Cr_object.t);
    ignore (hand t "Forest" : Cr_object.t);
    let snarl = hand t "Vineglimmer Snarl" in
    Deck_card_test.play_land t snarl;
    let choices, lo, hi = options t in
    assert (List.length choices >= 2 && lo = 0 && hi = 1);
    choose t (if accept then [ "Ketria Triome" ] else []);
    settle t;
    [%test_eq: bool] (not accept) snarl.tapped;
    let t = engine () in
    let top = List.hd_exn (I.library t Seat_0) in
    let temple = hand t "Temple of Mystery" in
    Deck_card_test.play_land t temple;
    ignore (options t : string list * int * int);
    act t Seat_0 (Choose_option_indices (if accept then [ 0 ] else []));
    settle t;
    assert temple.tapped;
    let library = I.library t Seat_0 in
    let card = if accept then List.last_exn library else List.hd_exn library in
    [%test_eq: Ids.Card_instance_id.t] top.id card.id)
;;

let%test_unit "Conditional lands look at earlier lands and the number of opponents" =
  List.iter
    [ "Rejuvenating Springs", [], false
    ; "Frontier Bivouac", [], true
    ; "Ketria Triome", [], true
    ; "Dreamroot Cascade", [ "Forest" ], true
    ; "Dreamroot Cascade", [ "Island"; "Forest" ], false
    ; "Hinterland Harbor", [ "Mountain" ], true
    ; "Hinterland Harbor", [ "Ketria Triome" ], false
    ]
    ~f:(fun (name, previous, tapped) ->
      let t = engine () in
      List.iter previous ~f:(fun name -> ignore (put t name : Cr_object.t));
      let obj = hand t name in
      Deck_card_test.play_land t obj;
      settle t;
      [%test_eq: bool] tapped obj.tapped);
  List.iter [ false; true ] ~f:(fun colored ->
    let t = engine () in
    let coast = put t "Yavimaya Coast" in
    ignore
      (play_resolve t (if colored then "Gilded Goose" else "Sol Ring") [] : Cr_object.t);
    assert coast.tapped;
    [%test_eq: int] (if colored then 39 else 40) (I.life t Seat_0))
;;

let%test_unit "A basic land search puts the specified land in tapped, then investigates" =
  let t = engine () in
  ignore (I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Forest") : Cr_object.t);
  ignore (play t "They Went This Way" [ G; G; G ] : Cr_object.t);
  choose t [ "Forest" ];
  settle t;
  let forest =
    List.find_exn (I.battlefield t) ~f:(fun o -> String.equal (eval t o).name "Forest")
  in
  assert forest.tapped;
  [%test_eq: int] 1 (token_count t Clue)
;;

let%test_unit "Controlling only the second commander unlocks free casting and both modes" =
  let t = Partner_test.with_deck (Partner_test.deck ()) in
  let vastra = List.last_exn (I.command_zone t Seat_0) in
  let tower = put t "Command Tower" in
  mana t 2;
  colors t [ U ];
  cast t Seat_0 vastra;
  choose t [ "Seat_0" ];
  choose t [ "Decline" ];
  settle t;
  assert (tower.tapped && Zone.equal vastra.zone Battlefield);
  [%test_eq: int] 1 (List.length (I.command_zone t Seat_0));
  let spell = play t "Rhystic Study" [ U; U; U ] in
  let counter = hand t "Fierce Guardianship" in
  main t;
  cast_option
    ~target:(Stack_item (top t))
    t
    counter
    ~matches:(String.is_substring ~substring:"Free");
  settle t;
  [%test_eq: Zone.t] Graveyard spell.zone;
  ignore (put t "Mountain" ~owner:Seat_1 : Cr_object.t);
  let orchard = put t "Exotic Orchard" in
  mana t 2;
  ignore (play t "Jeska's Will" [] : Cr_object.t);
  let _, lo, hi = options t in
  [%test_eq: int * int] (1, 2) (lo, hi);
  choose t [ "Exile top 3"; "Add {R}" ];
  choose t [ "Seat_1" ];
  settle t;
  assert orchard.tapped;
  [%test_eq: int] 3 (I.play_permission_count t);
  [%test_eq: int] (List.length (I.hand t Seat_1)) (I.mana_pool t Seat_0).r
;;
