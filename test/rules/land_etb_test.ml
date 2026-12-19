open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Deck_card_test
module Dsl = Cr_card_dsl

(* Activation_test.setup enables Cr_engine invariants. *)
let with_defs defs =
  setup
    ~extra_defs:
      (String.Map.of_alist_exn
         (List.map defs ~f:(fun (def : Dsl.Card_def.t) -> def.name, def)))
    ()
;;

let trigger
  ?(body = Dsl.Effect.Core Nop)
  ?(requires_untapped = false)
  ?(condition = Dsl.Trigger_condition.Always)
  event
  label
  : Dsl.Trigger_def.t
  =
  { event
  ; label
  ; body
  ; once_per_turn = false
  ; requires_untapped
  ; condition
  ; optional_payment = None
  }
;;

let enchantment t owner name =
  I.put_on_battlefield t ~owner (mk_card ~types:[ Enchantment ] name)
;;

type entry_event =
  | Paid of int * string
  | Played of string
  | Resolved
  | Eliminated
[@@deriving sexp, compare]

let history t =
  Cr_engine.events t
  |> List.filter_map ~f:(fun (event : Event.t) ->
    match event.payload with
    | Life_changed { seat = Seat_0; old_life; new_life; reason; cause = Life_payment } ->
      Some (Paid (old_life - new_life, reason))
    | Land_played { seat = Seat_0; card_name; _ } -> Some (Played card_name)
    | Stack_resolved _ -> Some Resolved
    | Player_eliminated { seat = Seat_0; reason = Zero_life } -> Some Eliminated
    | _ -> None)
;;

let choice t seat =
  match Cr_engine.advance t with
  | Needs_decision { seat = chooser; prompt = Choose_options { header; options; _ }; _ }
    when Seat.equal seat chooser -> header, options
  | other ->
    raise_s
      [%message
        "Expected a land or target choice"
          (seat : Seat.t)
          (other : Engine_intf.Step_result.t)]
;;

let%test_unit "A pending shock land is still in hand, even on a repeated or rejected \
               prompt"
  =
  let t = setup () in
  ignore (enchantment t Seat_1 "Polluted Bonds" : Cr_object.t);
  let shrine = land_in_hand t "Godless Shrine" in
  play_land t shrine;
  let check () =
    let header, _ = choice t Seat_0 in
    [%test_eq: string] header "Godless Shrine";
    [%test_eq: string list] (I.stack_labels t) [];
    [%test_eq: entry_event list] (history t) [];
    assert (Zone.equal shrine.zone Hand && Option.is_none (I.evaluated_object t shrine.id));
    I.check_hidden_info_invariant t
  in
  check ();
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 2 ])));
  check ();
  choose t [ "Enter tapped" ];
  assert (shrine.tapped && I.life t Seat_0 = 40);
  [%test_eq: entry_event list] (history t) [ Played "Godless Shrine" ];
  [%test_eq: string list] (I.stack_labels t) [ "Polluted Bonds drain 2" ]
;;

let%test_unit "Citadel does not expose the next card before the top land enters" =
  let t = setup () in
  ignore (artifact t "Bolas's Citadel" : Cr_object.t);
  let top name = I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] name) in
  let next = top "Island" in
  let field = top "Hallowed Fountain" in
  let visible () = (Option.value_exn (I.visible_library_top t Seat_0)).id in
  play_land t field;
  assert (Ids.Card_instance_id.equal (visible ()) field.id);
  choose t [ "Pay 2 life" ];
  assert (Ids.Card_instance_id.equal (visible ()) next.id);
  assert (I.life t Seat_0 = 38 && not field.tapped)
;;

let%test_unit "Bolt MDFCs use the chosen face for the prompt, payment, play and permanent"
  =
  List.iter
    [ "Boggart Trawler", "Boggart Bog", Card.Card_type.Creature
    ; "Pinnacle Monk", "Mystic Peak", Creature
    ; "Witch Enchanter", "Witch-Blessed Meadow", Creature
    ; "Sink into Stupor", "Soporific Springs", Instant
    ; "Fell the Profane", "Fell Mire", Instant
    ; "Sea Gate Restoration", "Sea Gate, Reborn", Sorcery
    ]
    ~f:(fun (front, back, typ) ->
      let t = setup () in
      let card =
        I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ typ ] (front ^ " // " ^ back))
      in
      play_land t card;
      let header, _ = choice t Seat_0 in
      [%test_eq: string] header back;
      assert (Zone.equal card.zone Hand && Option.is_none card.copy_of);
      choose t [ "Pay 3 life" ];
      [%test_eq: entry_event list] (history t) [ Paid (3, back); Played back ];
      [%test_eq: string] (eval t card).name back;
      assert ((not card.tapped) && I.life t Seat_0 = 37);
      assert (List.is_empty (I.stack_entries t) && I.open_mana_sources t Seat_0 = 1))
;;

let%test_unit "Payment precedes the entry event and triggers see the final tapped state" =
  let name = "Threshold land" in
  let land_def =
    { (Dsl.Card_def.default ~name ~coverage:Full) with
      land_etb = Shock_pay_2_life
    ; triggers =
        [ trigger (Dsl.Trigger_event.Life_change (You, `Pay)) "Cannot see its own payment"
        ; trigger (Dsl.Trigger_event.Life_change (You, `Lose)) "Cannot see its own loss"
        ; trigger ~requires_untapped:true (Dsl.Trigger_event.enters Self) "Entered untapped"
        ]
    }
  in
  let witness =
    { (Dsl.Card_def.default ~name:"Witness" ~coverage:Full) with
      triggers =
        [ trigger (Dsl.Trigger_event.enters ~controller:You (Has_type Land)) "Landfall"
        ; trigger
            ~condition:Opp_lost_at_least_2_life_this_turn
            (Dsl.Trigger_event.enters ~controller:Opponent (Has_type Land))
            "Paid before entry"
        ]
    }
  in
  List.iter [ true; false ] ~f:(fun pay ->
    let t = with_defs [ land_def; witness ] in
    List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun s ->
      ignore (enchantment t s witness.name : Cr_object.t));
    let field = land_in_hand t name in
    play_land t field;
    choose t [ (if pay then "Pay 2 life" else "Enter tapped") ];
    if pay then order_triggers t Seat_0 2;
    [%test_eq: string list]
      (I.stack_labels t |> List.sort ~compare:String.compare)
      (if pay
       then [ "Entered untapped"; "Landfall"; "Paid before entry" ]
       else [ "Landfall" ]);
    [%test_eq: entry_event list]
      (history t)
      (if pay then [ Paid (2, name); Played name ] else [ Played name ]))
;;

let%test_unit "Life and land triggers share one APNAP batch, with the actual payment \
               amount"
  =
  let t = setup () in
  let font = enchantment t Seat_0 "Font of Agonies" in
  ignore (creature t "Vilis, Broker of Blood" 8 : Cr_object.t);
  ignore (enchantment t Seat_1 "Exquisite Blood" : Cr_object.t);
  ignore (enchantment t Seat_2 "Polluted Bonds" : Cr_object.t);
  let field = land_in_hand t "Steam Vents" in
  let hand_size = List.length (I.hand t Seat_0) in
  play_land t field;
  choose t [ "Pay 2 life" ];
  order_triggers t Seat_0 2;
  [%test_eq: Seat.t list]
    (List.map (I.stack_entries t) ~f:(fun e -> e.controller))
    [ Seat_2; Seat_1; Seat_0; Seat_0 ];
  I.resolve_all_stack t;
  [%test_eq: int] (Cr_object.counter_count font Blood) 2;
  [%test_eq: int] (List.length (I.hand t Seat_0)) (hand_size - 1 + 4);
  [%test_eq: int list]
    (List.map [ Seat.Seat_0; Seat_1; Seat_2 ] ~f:(I.life t))
    [ 36; 44; 42 ]
;;

let%test_unit "Paying the last life removes the payer before landfall targets are chosen" =
  let watcher =
    { (Dsl.Card_def.default ~name:"Targeted landfall" ~coverage:Full) with
      triggers =
        [ trigger
            ~body:(Core (Require_target (`Player Player_rel.Opponent)))
            (Dsl.Trigger_event.enters ~controller:Opponent (Has_type Land))
            "Choose a survivor"
        ]
    }
  in
  List.iter
    [ "Godless Shrine", Card.Card_type.Land, "Godless Shrine", 2
    ; "Boggart Trawler", Creature, "Boggart Bog", 3
    ]
    ~f:(fun (name, typ, face, life) ->
      let t = with_defs [ watcher ] in
      ignore (enchantment t Seat_0 "Font of Agonies" : Cr_object.t);
      ignore (enchantment t Seat_1 watcher.name : Cr_object.t);
      ignore (enchantment t Seat_2 "Exquisite Blood" : Cr_object.t);
      I.set_life t Seat_0 life;
      let card = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ typ ] name) in
      play_land t card;
      choose t [ sprintf "Pay %d life" life ];
      assert ((not (I.is_alive t Seat_0)) && Zone.equal card.zone Outside_game);
      let _, options = choice t Seat_1 in
      [%test_eq: string list]
        (List.sort options ~compare:String.compare)
        [ "Seat_2"; "Seat_3" ];
      Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 0 ])
      |> Result.ok_or_failwith;
      [%test_eq: string list]
        (I.stack_labels t)
        [ "Exquisite Blood gain"; "Choose a survivor" ];
      [%test_eq: entry_event list]
        (history t)
        [ Paid (life, face); Played face; Eliminated ];
      I.resolve_all_stack t;
      [%test_eq: int] (I.life t Seat_2) (40 + life))
;;

let%test_unit "Insufficient life and Teferi's Protection both prohibit positive payments" =
  List.iter
    [ "Watery Grave", Card.Card_type.Land, 2; "Sea Gate Restoration", Sorcery, 3 ]
    ~f:(fun (name, typ, cost) ->
      List.iter [ true; false ] ~f:(fun protect ->
        let t = setup () in
        if protect then Control_change_test.protect t else I.set_life t Seat_0 (cost - 1);
        let total = I.life t Seat_0 in
        let field = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ typ ] name) in
        play_land t field;
        assert (Option.is_none (I.pending_prompt t));
        assert (Zone.equal field.zone Battlefield && field.tapped);
        [%test_eq: int] (I.life t Seat_0) total))
;;

let%test_unit "Polluted Bonds gains two even if a shock payer leaves or cannot lose life" =
  List.iter [ true; false ] ~f:(fun protect ->
    let t = setup () in
    ignore (enchantment t Seat_1 "Polluted Bonds" : Cr_object.t);
    if protect then Control_change_test.protect t else I.set_life t Seat_0 2;
    play_land t (land_in_hand t "Godless Shrine");
    if not protect then choose t [ "Pay 2 life" ];
    [%test_eq: string list] (I.stack_labels t) [ "Polluted Bonds drain 2" ];
    I.resolve_all_stack t;
    [%test_eq: int] (I.life t Seat_1) 42;
    [%test_eq: int] (I.life t Seat_0) (if protect then 40 else 0))
;;

let%test_unit "Blood Moon removes entry text before it can apply, including on a chosen \
               land face"
  =
  List.iter
    [ "Watery Grave", Card.Card_type.Land
    ; "Sea Gate Restoration", Sorcery
    ; "Frostboil Snarl", Land
    ; "Izzet Boilerworks", Land
    ]
    ~f:(fun (name, typ) ->
      let t = setup () in
      ignore (enchantment t Seat_1 "Blood Moon" : Cr_object.t);
      ignore (land_in_hand t "Mountain" : Cr_object.t);
      let field = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ typ ] name) in
      play_land t field;
      assert (Option.is_none (I.pending_prompt t) && not field.tapped);
      assert (Evaluated_characteristics.has_basic_land_type (eval t field) Mountain);
      assert (List.is_empty (I.stack_entries t) && I.life t Seat_0 = 40))
;;

let%test_unit "Blind Obedience still taps an artifact land whose controller pays life" =
  let name = "Artifact bolt land" in
  let def =
    { (Dsl.Card_def.default ~name ~coverage:Full) with land_etb = Bolt_pay_3_life }
  in
  let t = with_defs [ def ] in
  ignore (enchantment t Seat_1 "Blind Obedience" : Cr_object.t);
  let field = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Artifact; Land ] name) in
  play_land t field;
  let _, options = choice t Seat_0 in
  choose t [ "Pay 3 life" ];
  assert (field.tapped && I.life t Seat_0 = 37);
  assert (not (List.exists options ~f:(String.is_substring ~substring:"untapped")))
;;

let%test_unit "Blind Obedience sees a shock land made an artifact as it enters" =
  let t = setup () in
  ignore (enchantment t Seat_1 "Blind Obedience" : Cr_object.t);
  I.add_continuous_effect
    t
    { id = 820
    ; timestamp = 820
    ; source_id = None
    ; source_controller = Seat_1
    ; duration = Permanent_indefinite
    ; filter = Has_type Land
    ; modification = Add_type Artifact
    ; from_static_ability = true
    };
  let field = land_in_hand t "Steam Vents" in
  play_land t field;
  choose t [ "Pay 2 life" ];
  assert (Evaluated_characteristics.is_artifact (eval t field));
  assert (field.tapped && I.life t Seat_0 = 38)
;;

let%test_unit "Scalding Tarn resolves after the searched shock's entry, without using a \
               land play"
  =
  let t = setup () in
  let tarn = put t (mk_card ~types:[ Land ] "Scalding Tarn") in
  let shock =
    I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] "Steam Vents")
  in
  let normal = land_in_hand t "Island" in
  activate t tarn "Fetch Island or Mountain";
  I.resolve_all_stack t;
  let before = history t in
  choose t [ "Steam Vents" ];
  assert (Zone.equal shock.zone Library);
  [%test_eq: entry_event list] (history t) before;
  choose t [ "Pay 2 life" ];
  assert (Zone.equal shock.zone Battlefield && not shock.tapped);
  [%test_eq: int] (I.life t Seat_0) 37;
  [%test_eq: entry_event list] (history t) (before @ [ Paid (2, "Steam Vents"); Resolved ]);
  play_land t normal;
  assert (Zone.equal normal.zone Battlefield)
;;

let%test_unit "A tapped land search may pay the last life before the next instruction saves the \
               player"
  =
  let name = "Search then gain" in
  let def =
    { (Dsl.Card_def.default ~name ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Sequence
                [ Search_library
                    { who = Controller
                    ; filter = And [ Has_type Land; Has_basic_land_type Swamp ]
                    ; to_zone = Battlefield
                    ; to_top = false
                    ; tapped = true
                    ; count = 1
                    ; reveal = true
                    ; optional = false; shuffle = true; by_controller = false
                    }
                ; Gain_life (Controller, Const 1)
                ]))
    }
  in
  let t = with_defs [ def ] in
  I.set_life t Seat_0 2;
  let shrine =
    I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] "Godless Shrine")
  in
  let font = enchantment t Seat_0 "Font of Agonies" in
  activate t (I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Sorcery ] name)) name;
  I.resolve_all_stack t;
  choose t [ "Godless Shrine" ];
  let _, options = choice t Seat_0 in
  assert (not (List.exists options ~f:(String.is_substring ~substring:"untapped")));
  assert (I.life t Seat_0 = 2 && List.is_empty (history t));
  choose t [ "Pay 2 life" ];
  assert (Zone.equal shrine.zone Battlefield && shrine.tapped);
  assert (I.life t Seat_0 = 1 && I.is_alive t Seat_0);
  [%test_eq: entry_event list] (history t) [ Paid (2, "Godless Shrine"); Resolved ];
  I.resolve_all_stack t;
  [%test_eq: int] (Cr_object.counter_count font Blood) 2
;;

let%test_unit "Pendant can put a shock from hand but cannot select an MDFC's land back" =
  let t = setup_snarl () in
  let pendant =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      ~controller:Seat_0
      (mk_card ~types:[ Artifact ] "Pendant of Prosperity")
  in
  let trawler =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Creature ] "Boggart Trawler // Boggart Bog")
  in
  let shrine = land_in_hand t "Godless Shrine" in
  I.add_mana t Seat_0 Colorless 2;
  activate t pendant "Draw and drop land";
  I.resolve_all_stack t;
  let _, options = choice t Seat_0 in
  [%test_eq: string list] options [ "Godless Shrine"; "Decline" ];
  choose t [ "Godless Shrine" ];
  choose t [ "Pay 2 life" ];
  assert (Zone.equal trawler.zone Hand && Zone.equal shrine.zone Battlefield);
  [%test_eq: entry_event list] (history t) [ Paid (2, "Godless Shrine"); Resolved ];
  play_land t trawler;
  choose t [ "Enter tapped" ];
  assert (Zone.equal trawler.zone Battlefield && trawler.tapped)
;;

let%test_unit "Oath of Lieges only offers actual basics and waits for the search to \
               finish"
  =
  let t = setup_oath [ Seat_0 ] in
  let top name = I.put_on_top_of_library t ~owner:Seat_1 (mk_card ~types:[ Land ] name) in
  let shrine = top "Godless Shrine" in
  let plains = top "Plains" in
  Card_mechanic_test.advance_to t Upkeep;
  I.set_phase t ~active:Seat_1 Upkeep;
  I.resolve_all_stack t;
  Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let header, options = choice t Seat_1 in
  [%test_eq: string] header "Search for a land";
  assert (not (List.mem options "Godless Shrine" ~equal:String.equal));
  [%test_eq: entry_event list] (history t) [];
  Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  assert (Zone.equal shrine.zone Library && Zone.equal plains.zone Battlefield);
  [%test_eq: entry_event list] (history t) [ Resolved ]
;;

module Drop = struct
  type t =
    | Shock of bool
    | Bolt of bool
  [@@deriving enumerate, sexp_of]

  let payment = function
    | Shock pay -> "Godless Shrine", 2, pay
    | Bolt pay -> "Bolt land", 3, pay
  ;;

  let gen =
    let open Quickcheck.Generator.Let_syntax in
    let%bind n = Int.gen_incl 1 6 in
    Quickcheck.Generator.list_with_length n (Quickcheck.Generator.of_list all)
  ;;

  (* Drop entire cards or simplify a payment, rebuilding the library and recalculating
     affordability from the reduced list on every run. *)
  let shrinker =
    List.quickcheck_shrinker
      (Quickcheck.Shrinker.create (function
        | Bolt pay -> Sequence.singleton (Shock pay)
        | Shock true -> Sequence.singleton (Shock false)
        | Shock false -> Sequence.empty))
  ;;
end

let%test_unit "Multiple tapped lands never spend the same life twice or lose a nested choice" =
  Quickcheck.test
    Drop.gen
    ~shrinker:Drop.shrinker
    ~seed:(`Deterministic "land entry payments")
    ~trials:60
    ~sexp_of:[%sexp_of: Drop.t list]
    ~f:(fun drops ->
      let ramp =
        { (Dsl.Card_def.default ~name:"Ramp" ~coverage:Full) with
          spell =
            Resolve
              (Core
                 (Search_library
                    { who = Controller
                    ; filter = Has_type Land
                    ; to_zone = Battlefield
                    ; to_top = false
                    ; tapped = true
                    ; count = List.length drops
                    ; reveal = true
                    ; optional = false; shuffle = true; by_controller = false
                    }))
        }
      in
      let bolt =
        { (Dsl.Card_def.default ~name:"Bolt land" ~coverage:Full) with
          land_etb = Bolt_pay_3_life
        ; triggers =
            [ trigger (Dsl.Trigger_event.Life_change (You, `Pay)) "Premature payment"
            ; trigger (Dsl.Trigger_event.enters ~controller:You (Has_type Land)) "Landfall"
            ]
        }
      in
      let t = with_defs [ ramp; bolt ] in
      let fields =
        List.rev_map (List.rev drops) ~f:(fun d ->
          let name, _, _ = Drop.payment d in
          I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] name))
      in
      let library () = List.map (I.library t Seat_0) ~f:(fun o -> o.id) in
      let before = library () in
      I.set_life t Seat_0 5;
      ignore (enchantment t Seat_1 "Polluted Bonds" : Cr_object.t);
      activate t (I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Sorcery ] ramp.name)) ramp.name;
      I.resolve_all_stack t;
      (* Select the seeded lands in order before their individual entry choices. *)
      action t (Choose_option_indices (List.init (List.length drops) ~f:Fn.id));
      let remaining =
        List.fold drops ~init:5 ~f:(fun life drop ->
          let name, cost, pay = Drop.payment drop in
          if cost > life
          then life
          else (
            let header, _ = choice t Seat_0 in
            [%test_eq: string] header name;
            [%test_eq: Ids.Card_instance_id.t list] (library ()) before;
            List.iter fields ~f:(fun field -> assert (Zone.equal field.zone Library));
            (* The resolving spell remains on the stack. No landfall trigger can be put there
               during the entry choices. *)
            [%test_eq: string list] [ ramp.name ] (I.stack_labels t);
            assert (I.is_alive t Seat_0);
            choose t [ (if pay then sprintf "Pay %d life" cost else "Enter tapped") ];
            if pay then life - cost else life))
      in
      if List.length drops > 1 then order_entries t Seat_0 (List.length drops);
      [%test_eq: int] (I.life t Seat_0) remaining;
      [%test_eq: bool] (I.is_alive t Seat_0) (remaining > 0);
      let bolts =
        List.count drops ~f:(function
          | Drop.Bolt _ -> true
          | Shock _ -> false)
      in
      let lands = List.length drops in
      if remaining > 0 && bolts * lands > 1 then order_triggers t Seat_0 (bolts * lands);
      if lands > 1 then order_triggers t Seat_1 lands;
      assert (Option.is_none (I.pending_prompt t));
      let labels = I.stack_labels t in
      let count label = List.count labels ~f:(String.equal label) in
      [%test_eq: int] (count "Premature payment") 0;
      [%test_eq: int] (count "Polluted Bonds drain 2") (List.length drops);
      [%test_eq: int] (count "Landfall") (if remaining > 0 then bolts * List.length drops else 0);
      if remaining > 0
      then
        List.iter fields ~f:(fun field ->
          assert (Zone.equal field.zone Battlefield && field.tapped));
      Cr_engine.invariant t)
;;

let%test_unit "Path to Exile's token ceases to exist only after its controller searches" =
  let t = setup () in
  let spell name target =
    let card = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] name) in
    activate t ~target:(Permanent target) card name;
    I.resolve_all_stack t
  in
  spell "Generous Gift" (artifact t "Relic").id;
  let token = List.find_exn (I.battlefield t) ~f:(fun o -> o.is_token) in
  let basic =
    I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] "Island")
  in
  spell "Path to Exile" token.id;
  choose t [ "Search" ];
  let header, _ = choice t Seat_0 in
  [%test_eq: string] header "Search for a land";
  assert (Zone.equal token.zone Exile);
  choose t [ "Island" ];
  assert (
    Zone.equal token.zone Outside_game
    && Zone.equal basic.zone Battlefield
    && basic.tapped)
;;

let%test_unit "Path detaches Sigil before searching, but the Aura waits for SBAs" =
  let t = setup () in
  let ghyrson = creature t "Ghyrson Starn, Kelermorph" 2 in
  let sigil = enchantment t Seat_0 "Sigil of Sleep" in
  I.attach_to t ~attachment_id:sigil.id ~target_id:ghyrson.id;
  ignore
    (I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] "Plains")
     : Cr_object.t);
  let path = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] "Path to Exile") in
  activate t ~target:(Permanent ghyrson.id) path (Cr_object.physical_name path);
  I.resolve_all_stack t;
  choose t [ "Search" ];
  let header, _ = choice t Seat_0 in
  [%test_eq: string] header "Search for a land";
  assert (Zone.equal ghyrson.zone Exile && Zone.equal sigil.zone Battlefield);
  assert (Option.is_none sigil.attached_to);
  choose t [ "Plains" ];
  assert (Zone.equal sigil.zone Graveyard)
;;

let nonland_until_exiled t ~owner ~controller name =
  let field = I.put_on_battlefield t ~owner ~controller (mk_card ~types:[ Land ] name) in
  let id = 821 + Seat.to_int owner in
  (* Grasp only targets nonlands. A type-changing effect can make one a legal target, but
     no longer applies to the card returning from exile. *)
  I.add_continuous_effect
    t
    { id
    ; timestamp = id
    ; source_id = None
    ; source_controller = controller
    ; duration = Until_end_of_turn
    ; filter = Specific field.id
    ; modification = Set_types_and_subtypes { types = [ Artifact ]; subtypes = [] }
    ; from_static_ability = false
    };
  field
;;

let cast_grasp t names =
  let grasp =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Enchantment ] "Grasp of Fate")
  in
  activate t grasp "Grasp of Fate";
  I.resolve_all_stack t;
  List.iter names ~f:(fun name -> choose t [ name ]);
  I.resolve_all_stack t;
  grasp
;;

let%test_unit "Grasp returns lands together, with payment choices in APNAP order" =
  let t = setup () in
  (* The exile order is reversed because each player controls the other's land. *)
  let shrine = nonland_until_exiled t ~owner:Seat_2 ~controller:Seat_1 "Godless Shrine" in
  let vents = nonland_until_exiled t ~owner:Seat_1 ~controller:Seat_2 "Steam Vents" in
  let grasp = cast_grasp t [ "Godless Shrine"; "Steam Vents" ] in
  let bounce = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] "Boomerang") in
  activate t ~target:(Permanent grasp.id) bounce (Cr_object.physical_name bounce);
  I.resolve_all_stack t;
  List.iter
    [ Seat.Seat_1, vents; Seat_2, shrine ]
    ~f:(fun (seat, field) ->
      let header, _ = choice t seat in
      [%test_eq: string] header (Cr_object.physical_name field);
      assert (
        Zone.equal grasp.zone Hand
        && Zone.equal shrine.zone Exile
        && Zone.equal vents.zone Exile);
      Cr_engine.apply_action t seat (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith);
  List.iter [ vents; shrine ] ~f:(fun field ->
    assert (Zone.equal field.zone Battlefield && Seat.equal field.owner field.controller);
    [%test_eq: int] (I.life t field.owner) 38)
;;

let%test_unit "Losing to a shock releases Grasp of Fate and waits for the returning land" =
  let t = setup () in
  let vents = nonland_until_exiled t ~owner:Seat_1 ~controller:Seat_1 "Steam Vents" in
  let grasp = cast_grasp t [ "Steam Vents" ] in
  assert (Zone.equal vents.zone Exile);
  ignore (enchantment t Seat_2 "Exquisite Blood" : Cr_object.t);
  I.set_life t Seat_0 2;
  play_land t (land_in_hand t "Godless Shrine");
  choose t [ "Pay 2 life" ];
  assert ((not (I.is_alive t Seat_0)) && Zone.equal grasp.zone Outside_game);
  let header, _ = choice t Seat_1 in
  [%test_eq: string] header "Steam Vents";
  assert (Zone.equal vents.zone Exile && List.is_empty (I.stack_entries t));
  Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
  assert (Zone.equal vents.zone Battlefield && (not vents.tapped) && I.life t Seat_1 = 38);
  order_triggers t Seat_2 2;
  [%test_eq: string list]
    (I.stack_labels t)
    [ "Exquisite Blood gain"; "Exquisite Blood gain" ];
  I.resolve_all_stack t;
  [%test_eq: int] (I.life t Seat_2) 44
;;

let%test_unit "A controller-changing replacement precedes the entering land's payment" =
  let name = "Donated shock land" in
  let def =
    { (Dsl.Card_def.default ~name ~coverage:Full) with
      statics = [ (Entry Under_opponent_control) ]
    ; land_etb = Shock_pay_2_life
    }
  in
  let t = with_defs [ def ] in
  ignore (enchantment t Seat_0 "Blind Obedience" : Cr_object.t);
  ignore (enchantment t Seat_1 "Font of Agonies" : Cr_object.t);
  let field = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Land; Artifact ] name) in
  play_land t field;
  choose t [ "Seat_1" ];
  let header, _ = choice t Seat_1 in
  [%test_eq: string] header name;
  assert (Zone.equal field.zone Hand);
  Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
  assert (Seat.equal field.controller Seat_1 && field.tapped);
  [%test_eq: int list] [ I.life t Seat_0; I.life t Seat_1 ] [ 40; 38 ];
  [%test_eq: entry_event list] (history t) [ Played name ];
  [%test_eq: int] (List.length (I.stack_entries t)) 1
;;

let%test_unit "Pendant's chosen controller determines whether it enters tapped" =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun controller ->
    let t = setup () in
    ignore (enchantment t controller "Blind Obedience" : Cr_object.t);
    let name = "Pendant of Prosperity" in
    let pendant = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Artifact ] name) in
    activate t pendant name;
    I.resolve_all_stack t;
    (* Casting Pendant also triggers Extort if the caster controls Blind Obedience. *)
    let extort = if Seat.equal controller Seat_0 then [ Resolved ] else [] in
    [%test_eq: entry_event list] (history t) extort;
    assert (Zone.equal pendant.zone Stack);
    choose t [ "Seat_1" ];
    assert (Seat.equal pendant.controller Seat_1);
    [%test_eq: bool] pendant.tapped (Seat.equal controller Seat_0);
    [%test_eq: entry_event list] (history t) (extort @ [ Resolved ]))
;;

let%test_unit "Struggle's as-entry choice precedes placement and resolution" =
  let t = setup () in
  let name = "Struggle for Project Purity" in
  let card = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Enchantment ] name) in
  activate t card name;
  I.resolve_all_stack t;
  assert (Zone.equal card.zone Stack && List.is_empty (history t));
  choose t [ "Brotherhood" ];
  assert (Zone.equal card.zone Battlefield);
  assert (Option.equal Int.equal card.chosen_mode (Some 0));
  [%test_eq: entry_event list] (history t) [ Resolved ]
;;
