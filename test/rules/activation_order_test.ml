open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Graveyard_order_test
module A = Cr_rules_test.Activation_test
module Cost = Activation_combined_cost_test

let controlled t owner name =
  I.put_on_battlefield t ~owner ~controller:Seat_0 (from_catalog name)
;;

let select t seat cards =
  match decision t with
  | actor, Choose_options { options; _ } ->
    [%test_eq: Seat.t] seat actor;
    let picks = List.map cards ~f:(Cleanup_discard_test.discard_index options) in
    act t seat (Choose_option_indices picks)
  | _ -> failwith "Expected a card choice"
;;

let%test_unit "CR 404.3, 603.3b. Owners order Sai's sacrifices independently of their \
               controller's triggers"
  =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun owner ->
    List.iter [ false; true ] ~f:(fun reverse ->
      let t = engine () in
      let sai = controlled t Seat_0 "Sai, Master Thopterist" in
      let a = controlled t owner "Ichor Wellspring" in
      let b = controlled t owner "Ichor Wellspring" in
      let older = I.put_in_graveyard t ~owner (from_catalog "Grizzly Bears") in
      let before = List.length (I.hand t Seat_0) in
      I.add_mana t Seat_0 (Color U) 2;
      A.activate t sai "Sacrifice 2";
      let chosen = if reverse then [ b; a ] else [ a; b ] in
      if Seat.equal owner Seat_0
      then (
        (match decision t with
         | Seat_0, Choose_options { header; _ } ->
           assert (String.is_substring header ~substring:"bottom first")
         | _ -> failwith "Expected ordered payment");
        select t Seat_0 (List.rev chosen))
      else (
        select t Seat_0 [ a; b ];
        [%test_eq: int] 2 (Mana_pool.total (I.mana_pool t Seat_0));
        assert (List.is_empty (I.stack_entries t));
        order t owner chosen);
      [%test_eq: Ids.Card_instance_id.t list] (ids (chosen @ [ older ])) (grave t owner);
      [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
      let triggers = decision t in
      (match triggers with
       | Seat_0, Choose_options { header; _ } ->
         assert (String.is_prefix header ~prefix:"Order your triggers")
       | _ -> failwith "The controller orders death triggers");
      select t Seat_0 [ a; b ];
      ignore (priority t Seat_0 : Action.Legal_choice.t list);
      [%test_eq: Ids.Card_instance_id.t list]
        (ids [ b; a; sai ])
        (List.map (I.stack_entries t) ~f:(fun s -> s.source_card_id));
      settle t;
      [%test_eq: int] (before + 3) (List.length (I.hand t Seat_0))))
;;

let%test_unit "CR 101.4b, 117.3c, 708.9. Citadel waits for each owner in turn order and \
               conceals a departing face"
  =
  let t = engine () in
  let falcon = I.put_in_hand t ~owner:Seat_0 (from_catalog "Coveted Falcon") in
  I.add_mana t Seat_0 Colorless 3;
  A.activate t falcon "Disguise";
  settle t;
  let source = controlled t Seat_0 "Bolas's Citadel" in
  let bears owner n = List.init n ~f:(fun _ -> controlled t owner "Grizzly Bears") in
  let first = bears Seat_3 2
  and own = falcon :: bears Seat_0 1
  and last = bears Seat_2 6 in
  I.set_phase t ~active:Seat_3 Precombat_main;
  ignore (priority t Seat_3 : Action.Legal_choice.t list);
  pass t Seat_3;
  A.activate t source "Sacrifice 10";
  let costs = last @ own @ first in
  select t Seat_0 costs;
  let check_public text =
    assert (String.is_substring text ~substring:"Face-down creature");
    assert (String.is_substring text ~substring:"Bolas's Citadel");
    assert (not (String.is_substring text ~substring:(Cr_object.physical_name falcon)));
    List.iter (last @ first) ~f:(fun card ->
      assert (String.is_substring text ~substring:(label card)))
  in
  (match decision t with
   | Seat_3, Choose_options { header; _ } -> check_public header
   | _ -> failwith "Expected first owner");
  List.iter (I.seats t) ~f:(fun viewer ->
    check_public (List.last_exn (Cr_engine.project_for_seat t viewer).recent_public_log));
  order t Seat_3 first;
  order ~prior:first t Seat_0 own;
  (match decision t with
   | Seat_2, Choose_options { header; _ } ->
     assert (String.is_substring header ~substring:"Face-down creature");
     assert (not (String.is_substring header ~substring:(Cr_object.physical_name falcon)))
   | _ -> failwith "Expected final owner");
  assert (falcon.face_down && (not source.tapped) && List.is_empty (I.stack_entries t));
  List.iter costs ~f:(fun o -> [%test_eq: Zone.t] Battlefield o.zone);
  order t Seat_2 last;
  assert (source.tapped && not falcon.face_down);
  List.iter
    [ Seat.Seat_3, first; Seat_0, own; Seat_2, last ]
    ~f:(fun (s, cards) -> [%test_eq: Ids.Card_instance_id.t list] (ids cards) (grave t s));
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  settle t;
  [%test_eq: int] 30 (I.life t Seat_3)
;;

let%test_unit "CR 601.2h, 602.2b. A compound activation remains unpaid during the \
               owner's decision"
  =
  let t, source =
    Cost.setup
      { Cr_card_dsl.Activation_cost.empty with
        mana = Cr_mana_cost.make ~generic:1 []
      ; tap_self = true
      ; discard_card = true
      ; pay_life = 2
      ; sacrifice_creatures = 2
      }
  in
  let a = controlled t Seat_2 "Grizzly Bears"
  and b = controlled t Seat_2 "Shivan Dragon" in
  let discard = Cost.opt t in
  I.add_mana t Seat_0 Colorless 1;
  A.activate t source Cost.label;
  select t Seat_0 [ a; discard; b ];
  let check () =
    [%test_eq: Zone.t list]
      [ Battlefield; Hand; Battlefield ]
      [ a.zone; discard.zone; b.zone ];
    [%test_eq: int * int] (40, 1) (I.life t Seat_0, Mana_pool.total (I.mana_pool t Seat_0));
    assert ((not source.tapped) && List.is_empty (I.stack_entries t))
  in
  check ();
  let prompt = decision t in
  (match prompt with
   | Seat_2, Choose_options { header; _ } ->
     assert (not (String.is_substring header ~substring:(Cr_object.physical_name discard)))
   | _ -> failwith "Expected owner's choice");
  assert (
    Result.is_error (Cr_engine.apply_action t Seat_2 (Choose_option_indices [ 0; 0 ])));
  [%test_eq: Seat.t * Action.Prompt_kind.t] prompt (decision t);
  check ();
  order t Seat_2 [ a; b ];
  assert source.tapped;
  [%test_eq: Ids.Card_instance_id.t list] (ids [ a; b ]) (grave t Seat_2);
  [%test_eq: Ids.Card_instance_id.t list] (ids [ discard ]) (grave t Seat_0);
  [%test_eq: int * int] (38, 0) (I.life t Seat_0, Mana_pool.total (I.mana_pool t Seat_0));
  settle t;
  [%test_eq: int] 39 (I.life t Seat_0)
;;

let%test_unit "CR 404.3, 614.6. No order for separate graves, a token or exiled payments" =
  List.iter [ `Split; `Token; `Exile ] ~f:(fun mode ->
    let t = engine () in
    let sai = controlled t Seat_0 "Sai, Master Thopterist" in
    let a, b =
      match mode with
      | `Token ->
        let ring = I.put_in_hand t ~owner:Seat_0 (from_catalog "Sol Ring") in
        I.add_mana t Seat_0 Colorless 1;
        cast t Seat_0 ring;
        settle t;
        ring, List.find_exn (I.battlefield t) ~f:(fun o -> o.is_token)
      | `Split -> controlled t Seat_0 "Sol Ring", controlled t Seat_1 "Arcane Signet"
      | `Exile ->
        ignore (controlled t Seat_2 "Rest in Peace" : Cr_object.t);
        controlled t Seat_2 "Sol Ring", controlled t Seat_2 "Arcane Signet"
    in
    I.set_phase t ~active:Seat_0 Precombat_main;
    let before = List.length (I.hand t Seat_0) in
    I.add_mana t Seat_0 (Color U) 2;
    A.activate t sai "Sacrifice 2";
    select t Seat_0 [ a; b ];
    settle t;
    [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0));
    let expected =
      match mode with
      | `Split -> [ Zone.Graveyard; Graveyard ]
      | `Token -> [ Graveyard; Outside_game ]
      | `Exile -> [ Exile; Exile ]
    in
    [%test_eq: Zone.t list] expected [ a.zone; b.zone ])
;;

let%test_unit "CR 601.2g, 614.6. A source sacrificed for mana can supply or suppress a graveyard \
               replacement"
  =
  let module D = Cr_card_dsl in
  List.iter [ false; true ] ~f:(fun suppress ->
    let payer = Cr_rules_test.mk_card ~types:[ Enchantment ] "Mana enchantment" in
    let replacement = Cr_rules_test.mk_card ~types:[ Creature ] ~power:2 ~toughness:2 "Exiler" in
    let check (card : Card.Oracle_card.t) def =
      let def, _ =
        Cr_engine.validate_card_def ~oracle:card def
        |> Result.map_error ~f:(String.concat ~sep:" ")
        |> Result.ok_or_failwith
      in
      card.name, def
    in
    let sources =
      [ check
          payer
          { (D.Card_def.default ~name:payer.name ~coverage:Full) with
            mana_abilities =
              [ Colored_amount
                  { colors = [ U ]
                  ; amount = 1
                  ; any_color = false
                  ; life_cost = 0
                  ; sacrifice_self = true
                  }
              ]
          ; statics =
              [ (if suppress
                 then
                   Continuous_grant
                     { cond = Always
                     ; filter = Has_type Creature
                     ; mods = [ Remove_all_abilities ]
                     }
                 else Replace_graveyard_with_exile)
              ]
          }
      ; check
          replacement
          { (D.Card_def.default ~name:replacement.name ~coverage:Full) with
            statics = [ Replace_graveyard_with_exile ]
          }
      ]
    in
    let t, source =
      Cost.setup
        ~sources
        { D.Activation_cost.empty with mana = Cr_mana_cost.make [ U ]; sacrifice_artifacts = 2 }
    in
    let mana = A.put t payer in
    if suppress then ignore (A.put t replacement : Cr_object.t);
    let artifact name =
      I.put_on_battlefield
        t
        ~owner:Seat_1
        ~controller:Seat_0
        (Cr_rules_test.mk_card ~types:[ Artifact ] name)
    in
    let a = artifact "Alpha"
    and b = artifact "Beta" in
    A.activate t source Cost.label;
    A.choose t [ "Alpha"; "Beta" ];
    if not suppress
    then (
      [%test_eq: Zone.t] Battlefield mana.zone;
      order t Seat_1 [ a; b ]);
    settle t;
    [%test_eq: Zone.t list]
      (if suppress then [ Zone.Exile; Exile ] else [ Graveyard; Graveyard ])
      [ a.zone; b.zone ];
    [%test_eq: Zone.t] (if suppress then Graveyard else Exile) mana.zone;
    [%test_eq: Ids.Card_instance_id.t list]
      (ids (if suppress then [ mana ] else []))
      (grave t Seat_0);
    [%test_eq: Ids.Card_instance_id.t list]
      (ids (if suppress then [] else [ a; b ]))
      (grave t Seat_1))
;;
