open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module E = Evaluated_characteristics

let eval t (o : Cr_object.t) = I.evaluated_object t o.id |> Option.value_exn
let hand t name = I.put_in_hand t ~owner:Seat.Seat_0 (from_catalog name)

let enchant t spell (creature : Cr_object.t) =
  cast t Seat_0 spell ~target:(Permanent creature.id);
  settle t
;;

(* Captain of the Watch, Oracle 9f2af06d-8fb7-4276-bb92-3559a6d1fa18. *)
let%test_unit "CR 613.8a. Removing the Captain's ability also removes vigilance from \
               Soldiers"
  =
  List.iter [ "Darksteel Mutation"; "Imprisoned in the Moon" ] ~f:(fun name ->
    let t = engine () in
    let captain = hand t "Captain of the Watch" in
    let aura = hand t name in
    let gift = hand t "Generous Gift" in
    I.add_mana t Seat_0 (Color W) 11;
    I.add_mana t Seat_0 (Color U) 1;
    cast t Seat_0 captain;
    settle t;
    let soldiers = List.filter (I.battlefield t) ~f:(fun o -> o.is_token) in
    [%test_eq: int] 3 (List.length soldiers);
    let check power vigilance =
      List.iter soldiers ~f:(fun o ->
        let ev = eval t o in
        [%test_eq: int] power (E.effective_power ev);
        [%test_eq: bool] vigilance (E.has_keyword ev Vigilance))
    in
    check 2 true;
    enchant t aura captain;
    check 1 false;
    cast t Seat_0 gift ~target:(Permanent aura.id);
    settle t;
    check 2 true)
;;

let%test_unit "CR 613.7. Removing abilities from only the recipient still uses timestamps"
  =
  List.iter [ false; true ] ~f:(fun grant_last ->
    let t = engine () in
    let bear = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
    let lord = hand t "Khenra Charioteer" in
    let mutation = hand t "Darksteel Mutation" in
    I.add_mana t Seat_0 (Color W) 3;
    I.add_mana t Seat_0 (Color G) 1;
    I.add_mana t Seat_0 (Color R) 1;
    let grant () =
      cast t Seat_0 lord;
      settle t
    in
    if not grant_last then grant ();
    enchant t mutation bear;
    if grant_last then grant ();
    assert (E.has_keyword (eval t lord) Trample);
    assert (E.has_keyword (eval t bear) Indestructible);
    [%test_eq: bool] grant_last (E.has_keyword (eval t bear) Trample))
;;

let%test_unit "eval_cache invalidates on same-size graveyard exchange, commander casts, and creatures died reset" =
  let make_probe_oracle name : Card.Oracle_card.t =
    { name
    ; mana_cost = Card.Mana_cost.make ~generic:1 []
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let make_probe_defs name (qty : Quantity.t) =
    let def : Cr_card_dsl.Card_def.t =
      { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with
        statics =
          [ Continuous_grant
              { cond = Always
              ; filter = Self
              ; mods = [ Modify_pt (qty, Const 0) ]
              }
          ]
      }
    in
    String.Map.singleton (Cr_card_dsl.normalize_name name) def
  in
  (* 1. Same-size graveyard exchange (Count_graveyard Instant):
     Start with 1 Instant in graveyard (length 1 -> power 2), then cast a Sorcery that
     returns that Instant to hand and enters the graveyard itself (still length 1, 0 Instants -> power 1). *)
  let gy_probe_name = "Graveyard Cache Probe" in
  let recover_name = "Recover Instant" in
  let recover_oracle : Card.Oracle_card.t =
    { name = recover_name
    ; mana_cost = Card.Mana_cost.make ~generic:1 []
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = "Return target instant card from your graveyard to your hand."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = External
    }
  in
  let recover_def : Cr_card_dsl.Card_def.t =
    { (Cr_card_dsl.Card_def.default ~name:recover_name ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Move_object
                (From_graveyard (`Own_gy_card (Has_type Instant), `Hand))))
    }
  in
  let gy_defs =
    Map.set
      (make_probe_defs gy_probe_name (Count_graveyard (Has_type Instant)))
      ~key:(Cr_card_dsl.normalize_name recover_name)
      ~data:recover_def
  in
  let t1 = engine ~extra_defs:gy_defs () in
  let probe1 = I.put_on_battlefield t1 ~owner:Seat_0 (make_probe_oracle gy_probe_name) in
  let bolt = I.put_in_graveyard t1 ~owner:Seat_0 (from_catalog "Lightning Bolt") in
  let recover = I.put_in_hand t1 ~owner:Seat_0 recover_oracle in
  (* Warm eval_cache with 1 Instant in graveyard -> power = 1 + 1 = 2 *)
  [%test_eq: int] 2 (E.effective_power (eval t1 probe1));
  I.add_mana t1 Seat_0 Colorless 1;
  cast t1 Seat_0 recover ~target:(Permanent bolt.id);
  settle t1;
  [%test_eq: int] 1 (List.length (I.graveyard t1 Seat_0));
  [%test_eq: int] 1 (E.effective_power (eval t1 probe1));

  (* 2. Commander_casts invalidation *)
  let cmd_probe_name = "Commander Cache Probe" in
  let t2 = engine ~extra_defs:(make_probe_defs cmd_probe_name Commander_casts) () in
  let probe2 = I.put_on_battlefield t2 ~owner:Seat_0 (make_probe_oracle cmd_probe_name) in
  [%test_eq: int] 1 (E.effective_power (eval t2 probe2));
  let cmdr = List.hd_exn (I.commanders t2 Seat_0) in
  I.add_mana t2 Seat_0 (Color W) 2;
  I.add_mana t2 Seat_0 (Color U) 2;
  I.add_mana t2 Seat_0 (Color R) 2;
  cast t2 Seat_0 cmdr;
  settle t2;
  [%test_eq: int] 1 (I.commander_casts t2 Seat_0);
  [%test_eq: int] 2 (E.effective_power (eval t2 probe2));

  (* 3. Creatures_died_this_turn invalidation across cleanup into an extra turn *)
  let died_probe_name = "Died Cache Probe" in
  let t3 =
    engine ~extra_defs:(make_probe_defs died_probe_name Creatures_died_this_turn) ()
  in
  let probe3 = I.put_on_battlefield t3 ~owner:Seat_0 (make_probe_oracle died_probe_name) in
  let victim = I.put_on_battlefield t3 ~owner:Seat_0 (from_catalog "Grizzly Bears") in
  [%test_eq: int] 1 (E.effective_power (eval t3 probe3));
  let bolt3 = hand t3 "Lightning Bolt" in
  I.add_mana t3 Seat_0 (Color R) 1;
  cast t3 Seat_0 bolt3 ~target:(Permanent victim.id);
  settle t3;
  [%test_eq: int] 2 (E.effective_power (eval t3 probe3));
  I.grant_extra_turn t3 Seat_0;
  I.set_phase t3 ~active:Seat_0 End_step;
  ignore (until t3 (fun () -> Phase.equal Upkeep (I.phase t3)) : Seat.t * Action.Prompt_kind.t);
  [%test_eq: Phase.t] Upkeep (I.phase t3);
  [%test_eq: Seat.t] Seat_0 (I.active_seat t3);
  [%test_eq: int] 1 (E.effective_power (eval t3 probe3))
;;

let%test_unit "Cr_card_dsl.lookup_by_name prefers normalized extra_defs key over raw key" =
  let raw_def = Cr_card_dsl.Card_def.default ~name:"Example" ~coverage:(Partial "raw") in
  let norm_def = Cr_card_dsl.Card_def.default ~name:"example" ~coverage:Full in
  let extra_defs =
    String.Map.of_alist_exn [ "Example", raw_def; "example", norm_def ]
  in
  let found = Cr_card_dsl.lookup_by_name ~extra_defs "Example" |> Option.value_exn in
  [%test_eq: Cr_card_dsl.Coverage_tier.t] Full found.coverage
;;
