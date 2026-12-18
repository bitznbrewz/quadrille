open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module Dsl = Cr_card_dsl

let oracle = Cr_rules_test.mk_card ~types:[ Enchantment ] "Compound cost"
let label = "Pay all costs"

let definition cost =
  let ability : Dsl.Activated_ability_def.t =
    { label
    ; cost
    ; timing = Instant_speed
    ; body = (Core (Gain_life (Controller, Const 1)))
    ; resolution_text = None
    ; from_zone = Battlefield
    ; once_per_turn = false
    }
  in
  { (Dsl.Card_def.default ~name:oracle.name ~coverage:Full) with activated = [ ability ] }
;;

let setup ?(sources = []) cost =
  let checked, _ =
    Cr_engine.validate_card_def ~oracle (definition cost)
    |> Result.map_error ~f:(String.concat ~sep:" ")
    |> Result.ok_or_failwith
  in
  let extra_defs =
    String.Map.of_alist_exn
      ((oracle.name, checked) :: ("Treasure", Cr_rules_test.treasure_def) :: sources)
  in
  let t = engine ~extra_defs () in
  t, A.put t oracle
;;

let options_for t count =
  match decision t with
  | Seat_0, Choose_options { min_choices; max_choices; options; _ } ->
    [%test_eq: int * int] (count, count) (min_choices, max_choices);
    Cleanup_discard_test.discard_index options
  | _ -> failwith "Expected activation payment"
;;

let opt t = I.put_in_hand t ~owner:Seat_0 (from_catalog "Opt")
let grave t = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Opt")
let choose t ids = act t Seat_0 (Choose_option_indices ids)

let reject t ids =
  let prompt = decision t in
  let before = Cr_engine.project_for_seat t Seat_0 in
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices ids)));
  [%test_eq: Seat.t * Action.Prompt_kind.t] prompt (decision t);
  (* The rejected action itself is recorded. *)
  let after = Cr_engine.project_for_seat t Seat_0 in
  assert (
    View.Seat_view.equal
      before
      { after with recent_public_log = before.recent_public_log });
  assert (List.is_empty (I.stack_entries t))
;;

let%test_unit "CR 118.3. Discard plus sacrifice needs a card even with a creature \
               available"
  =
  let t, source =
    setup { Dsl.Activation_cost.empty with discard_card = true; sacrifice_creatures = 1 }
  in
  let frog = A.put t (from_catalog "Psychic Frog") in
  List.iter (I.hand t Seat_0) ~f:(fun _ ->
    A.activate t frog "Discard";
    choose t [ 0 ];
    settle t);
  assert (List.is_empty (I.hand t Seat_0));
  assert (Option.is_none (A.find t source label))
;;

let%test_unit "CR 601.2h. Two discards or two sacrifices cannot pay one of each" =
  let t, source =
    setup
      { Dsl.Activation_cost.empty with
        mana = Cr_mana_cost.make ~generic:1 []
      ; tap_self = true
      ; pay_life = 2
      ; discard_card = true
      ; sacrifice_creatures = 1
      }
  in
  let a = opt t
  and b = opt t in
  let bear () = A.put t (from_catalog "Grizzly Bears") in
  let x = bear ()
  and y = bear () in
  I.add_mana t Seat_0 Colorless 1;
  A.activate t source label;
  let index = options_for t 2 in
  List.iter
    [ [ index a; index a ]; [ index a; index b ]; [ index y; index x ] ]
    ~f:(reject t);
  assert (not source.tapped);
  [%test_eq: int * int] (40, 1) (I.life t Seat_0, Mana_pool.total (I.mana_pool t Seat_0));
  choose t [ index b; index x ];
  assert source.tapped;
  [%test_eq: int * int] (38, 0) (I.life t Seat_0, Mana_pool.total (I.mana_pool t Seat_0));
  [%test_eq: Zone.t list]
    [ Hand; Graveyard; Graveyard; Battlefield ]
    [ a.zone; b.zone; x.zone; y.zone ];
  settle t;
  [%test_eq: int] 39 (I.life t Seat_0)
;;

let%test_unit "CR 602.2b. Discard and graveyard exile keep their own quantities and \
               destinations"
  =
  let cost = { Dsl.Activation_cost.empty with discard_card = true; exile_gy_cards = 2 } in
  let t, source = setup cost in
  let a = opt t
  and b = opt t in
  let x = grave t
  and y = grave t
  and z = grave t in
  A.activate t source label;
  let index = options_for t 3 in
  reject t [ index a; index b; index x ];
  reject t [ index x; index y; index z ];
  choose t [ index z; index a; index y ];
  [%test_eq: Zone.t list]
    [ Graveyard; Hand; Graveyard; Exile; Exile ]
    [ a.zone; b.zone; x.zone; y.zone; z.zone ];
  settle t;
  [%test_eq: int] 41 (I.life t Seat_0);
  let t, source = setup cost in
  ignore (opt t : Cr_object.t);
  assert (Option.is_none (A.find t source label))
;;

let%test_unit "A default choice pays every component including multiple sacrifices" =
  let t, source =
    setup
      { Dsl.Activation_cost.empty with
        sacrifice_artifacts = 2
      ; discard_card = true
      ; exile_gy_cards = 1
      }
  in
  let x = A.artifact t "A"
  and y = A.artifact t "B" in
  let z = grave t in
  let before = List.length (I.hand t Seat_0) in
  A.activate t source label;
  choose t [ 0; 1; 2; 3 ];
  [%test_eq: Zone.t list] [ Graveyard; Graveyard; Exile ] [ x.zone; y.zone; z.zone ];
  [%test_eq: int] (before - 1) (List.length (I.hand t Seat_0));
  settle t;
  [%test_eq: int] 41 (I.life t Seat_0)
;;

let%test_unit "CR 118.10. A Treasure cannot pay for mana and a nonland sacrifice" =
  let cost =
    { Dsl.Activation_cost.empty with
      mana = Cr_mana_cost.make ~generic:1 []
    ; sacrifice_self = true
    ; sacrifice_nonlands = 1
    ; discard_card = true
    }
  in
  let t, source = setup cost in
  let treasure = A.artifact t "Treasure" in
  assert (Option.is_none (A.find t source label));
  let spare = A.artifact t "Spare"
  and discard = opt t in
  I.set_phase t ~active:Seat_0 Precombat_main;
  A.activate t source label;
  let index = options_for t 2 in
  reject t [ index treasure; index discard ];
  choose t [ index spare; index discard ];
  [%test_eq: Zone.t list]
    (List.init 4 ~f:(fun _ -> Zone.Graveyard))
    [ source.zone; treasure.zone; spare.zone; discard.zone ];
  settle t;
  [%test_eq: int] 41 (I.life t Seat_0)
;;

let%test_unit "CR 601.2g. Sai can tap Sol Ring for mana before sacrificing it" =
  let t = engine () in
  let sai = A.put t (from_catalog "Sai, Master Thopterist") in
  let ring = A.put t (from_catalog "Sol Ring")
  and spare = A.artifact t "Spare" in
  let before = List.length (I.hand t Seat_0) in
  I.add_mana t Seat_0 (Color U) 1;
  A.activate t sai "Sacrifice 2";
  A.choose t [ "Spare"; "Sol Ring" ];
  [%test_eq: Zone.t list] [ Graveyard; Graveyard ] [ ring.zone; spare.zone ];
  [%test_eq: int] 1 (Mana_pool.total (I.mana_pool t Seat_0));
  settle t;
  [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0))
;;

let%test_unit "CR 601.2g. Reserve the artifact that does not supply the required color" =
  let stone name color =
    ( name
    , { (Dsl.Card_def.default ~name ~coverage:Full) with
        mana_abilities =
          [ Colored_amount
              { colors = [ color ]
              ; amount = 1
              ; life_cost = 0
              ; sacrifice_self = true
              ; any_color = false
              }
          ]
      } )
  in
  let sources = [ stone "Red stone" R; stone "Blue stone" U ] in
  List.iter
    [ sources; List.rev sources ]
    ~f:(fun order ->
      let t, source =
        setup
          ~sources
          { Dsl.Activation_cost.empty with
            sacrifice_artifacts = 1
          ; mana = Cr_mana_cost.make [ R ]
          }
      in
      let stones = List.map order ~f:(fun (name, _) -> A.artifact t name) in
      A.activate t source label;
      let red =
        List.find_exn stones ~f:(fun stone -> String.equal (Cr_object.physical_name stone) "Red stone")
      in
      let index = options_for t 1 in
      reject t [ index red ];
      choose t [ 0 ];
      List.iter stones ~f:(fun stone -> [%test_eq: Zone.t] Graveyard stone.zone);
      settle t;
      [%test_eq: int] 41 (I.life t Seat_0))
;;

let%test_unit "The validator reports the prepayment-zone constraint on compound costs" =
  let def =
    definition { Dsl.Activation_cost.empty with discard_card = true; exile_gy_cards = 1 }
  in
  match Cr_engine.Inspect.Validator.lint_card_def ~oracle def with
  | Ok ({ coverage = Partial reason; _ }, _) ->
    assert (String.is_substring reason ~substring:"starting zones")
  | _ -> failwith "Expected the compiler to describe the payment order limit"
;;

let%test_unit "An unchecked artifact-creature cannot supply two different sacrifices" =
  let def =
    definition
      { Dsl.Activation_cost.empty with sacrifice_artifacts = 1; sacrifice_creatures = 1 }
  in
  let t = engine ~extra_defs:(String.Map.singleton oracle.name def) () in
  let source = A.put t oracle in
  ignore
    (A.put
       t
       (Cr_rules_test.mk_card
          ~types:[ Artifact; Creature ]
          ~power:1
          ~toughness:1
          "Thopter")
     : Cr_object.t);
  assert (Option.is_none (A.find t source label))
;;

let%test_unit "The compiler rejects overlapping sacrifice categories and X plus card \
               choices"
  =
  let open Dsl.Activation_cost in
  List.iter
    [ { empty with sacrifice_artifacts = 1; sacrifice_creatures = 1 }
    ; { empty with sacrifice_creatures = 1; sacrifice_nonlands = 2 }
    ; { empty with sacrifice_token_named = Some "Thopter"; sacrifice_artifacts = 1 }
    ; { empty with discard_card = true; mana = Cr_mana_cost.make ~x_count:1 [] }
    ]
    ~f:(fun cost ->
      match Cr_engine.validate_card_def ~oracle (definition cost) with
      | Error reasons ->
        assert (
          List.exists reasons ~f:(String.is_substring ~substring:"activated[0].cost"))
      | Ok _ -> failwith "Unsupported payment was accepted")
;;
