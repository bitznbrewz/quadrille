open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Activation_combined_cost_test

let%test_unit "Sai with three sacrificial mana sources still has an exact payment in all \
               permanent orders"
  =
  let make name typ color =
    let card = Cr_rules_test.mk_card ~types:[ typ ] name in
    let def =
      { (Dsl.Card_def.default ~name ~coverage:Full) with
        mana_abilities =
          [ Colored_amount
              { colors = [ color ]
              ; amount = 1
              ; any_color = false
              ; life_cost = 0
              ; sacrifice_self = true
              }
          ]
      }
    in
    let compiled, _ =
      Cr_engine.validate_card_def ~oracle:card def
      |> Result.map_error ~f:(String.concat ~sep:" ")
      |> Result.ok_or_failwith
    in
    card, (name, compiled)
  in
  let red_land, l = make "Red land" Land R
  and red, r = make "Red artifact" Artifact R
  and blue, b = make "Blue artifact" Artifact U in
  let rec perms = function
    | [] -> [ [] ]
    | xs ->
      List.concat_map xs ~f:(fun key ->
        List.map
          (perms (List.filter xs ~f:(fun i -> i <> key)))
          ~f:(fun rem -> key :: rem))
  in
  let run keys =
    let t = engine ~extra_defs:(String.Map.of_alist_exn [ l; r; b ]) () in
    let sai = A.put t (from_catalog "Sai, Master Thopterist") in
    let objects =
      List.map keys ~f:(fun key ->
        let o =
          match key with
          | 0 -> A.put t red_land
          | 1 -> A.put t red
          | 2 -> A.put t blue
          | _ -> A.artifact t "Spare"
        in
        key, o)
    in
    let obj n = List.Assoc.find_exn objects n ~equal:Int.equal in
    let before = List.length (I.hand t Seat_0) in
    let label = "Sacrifice 2" in
    if Option.is_none (A.find t sai label)
    then false
    else (
      A.activate t sai label;
      let i = options_for t 2 in
      reject t [ i (obj 2); i (obj 3) ];
      choose t [ i (obj 1); i (obj 3) ];
      settle t;
      [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0));
      assert (List.for_all objects ~f:(fun (_, o) -> Zone.equal o.zone Graveyard));
      true)
  in
  let failed = List.filter (perms [ 0; 1; 2; 3 ]) ~f:(fun xs -> not (run xs)) in
  [%test_eq: int list list] [] failed
;;

let counter_source ~tap_self ~sac_as_mana ~charge_count ~reserve ~floating =
  let base =
    definition
      { Dsl.Activation_cost.empty with
        mana = Cr_mana_cost.make [ R ]
      ; discard_card = true
      ; tap_self
      ; remove_counters = Option.some_if reserve (Counter_kind.Charge, 1)
      }
  in
  let ab = List.hd_exn base.activated in
  let make =
    { ab with
      label = "Make mana"
    ; cost = { Dsl.Activation_cost.empty with remove_counters = Some (Charge, 1) }
    ; body = (Core (Add_mana { mana = Fixed (Color R); amount = Const 1; retention = Until_step_end }))
    }
  in
  let def =
    if sac_as_mana
    then
      { base with
        mana_abilities =
          [ Colored_amount
              { colors = [ R ]
              ; amount = 1
              ; life_cost = 0
              ; sacrifice_self = true
              ; any_color = false
              }
          ]
      }
    else { base with activated = [ make; ab ] }
  in
  let checked, _ =
    Cr_engine.validate_card_def ~oracle def
    |> Result.map_error ~f:(String.concat ~sep:" ")
    |> Result.ok_or_failwith
  in
  let t = engine ~extra_defs:(String.Map.singleton oracle.name checked) () in
  let source = A.put t oracle
  and card = opt t in
  Cr_object.add_counters source Charge charge_count;
  if floating then I.add_mana t Seat_0 (Color R) 1;
  let offered = Option.is_some (A.find t source label) in
  if offered
  then (
    A.activate t source label;
    let index = options_for t 1 in
    choose t [ index card ];
    settle t);
  let charged = Cr_object.counter_count source Charge in
  offered, I.life t Seat_0, charged, card.zone, source.zone
;;

let%test_unit "One charge cannot pay for its own automatic mana and another activation \
               cost"
  =
  [%test_eq: bool * int * int * Zone.t * Zone.t]
    (false, 40, 1, Hand, Battlefield)
    (counter_source
       ~tap_self:false
       ~sac_as_mana:false
       ~charge_count:1
       ~reserve:true
       ~floating:false)
;;

let%test_unit "Two charges pay separately" =
  [%test_eq: bool * int * int * Zone.t * Zone.t]
    (true, 41, 0, Graveyard, Battlefield)
    (counter_source
       ~tap_self:false
       ~sac_as_mana:false
       ~charge_count:2
       ~reserve:true
       ~floating:false)
;;

let%test_unit "One charge plus floating red pays" =
  [%test_eq: bool * int * int * Zone.t * Zone.t]
    (true, 41, 0, Graveyard, Battlefield)
    (counter_source
       ~tap_self:false
       ~sac_as_mana:false
       ~charge_count:1
       ~reserve:true
       ~floating:true)
;;

let%test_unit "Tapping the source should not prevent spending a different charge for \
               automatic mana"
  =
  [%test_eq: bool * int * int * Zone.t * Zone.t]
    (true, 41, 0, Graveyard, Battlefield)
    (counter_source
       ~tap_self:true
       ~sac_as_mana:false
       ~charge_count:1
       ~reserve:false
       ~floating:false)
;;

let%test_unit "A sacrificed mana source cannot later pay a counter removal" =
  [%test_eq: bool * int * int * Zone.t * Zone.t]
    (false, 40, 1, Hand, Battlefield)
    (counter_source
       ~tap_self:false
       ~sac_as_mana:true
       ~charge_count:1
       ~reserve:true
       ~floating:false)
;;

let%test_unit "A sacrificial mana source may be sacrificed with no payment remaining on \
               itself"
  =
  [%test_eq: bool * int * int * Zone.t * Zone.t]
    (true, 41, 0, Graveyard, Graveyard)
    (counter_source
       ~tap_self:false
       ~sac_as_mana:true
       ~charge_count:0
       ~reserve:false
       ~floating:false)
;;

let%test_unit "Equivalent Treasures cannot be counted again as sacrifice payments" =
  List.iter [ 23; 24 ] ~f:(fun count ->
    let t, source =
      setup
        { Dsl.Activation_cost.empty with
          mana = Cr_mana_cost.make ~generic:12 []
        ; sacrifice_artifacts = 12
        }
    in
    List.iter (List.range 0 count) ~f:(fun _ ->
      ignore (A.artifact t "Treasure" : Cr_object.t));
    [%test_eq: bool] (count = 24) (Option.is_some (A.find t source label)))
;;

(* Only Inspect can change these resources between an offer and its answer. *)
let stale label_ invalidate =
  let cost =
    { Dsl.Activation_cost.empty with
      tap_self = true
    ; pay_life = 3
    ; remove_counters = Some (Charge, 1)
    ; mana = Cr_mana_cost.make ~generic:1 []
    ; discard_card = true
    ; sacrifice_creatures = 1
    ; exile_gy_cards = 1
    }
  in
  let t, source = setup cost in
  Cr_object.add_counters source Charge 1;
  let bear = A.put t (from_catalog "Grizzly Bears") in
  let hand = opt t
  and yard = grave t in
  let ring = A.put t (from_catalog "Sol Ring") in
  A.activate t source label;
  let index = options_for t 3 in
  let ids = List.map [ bear; hand; yard ] ~f:index in
  let prompt = decision t in
  let reset = invalidate t source bear ring in
  let result = Cr_engine.apply_action t Seat_0 (Choose_option_indices ids) in
  if Result.is_ok result
  then
    failwithf
      "%s accepted. Life %d, counters %d, source tapped %b, ring tapped %b, bear %s, \
       hand %s, yard %s"
      label_
      (I.life t Seat_0)
      (Cr_object.counter_count source Charge)
      source.tapped
      ring.tapped
      (Zone.to_string bear.zone)
      (Zone.to_string hand.zone)
      (Zone.to_string yard.zone)
      ();
  [%test_eq: Seat.t * Action.Prompt_kind.t] prompt (decision t);
  [%test_eq: Zone.t list]
    [ Battlefield; Hand; Graveyard ]
    [ bear.zone; hand.zone; yard.zone ];
  assert (List.is_empty (I.stack_entries t));
  reset ();
  choose t ids;
  assert (source.tapped && ring.tapped);
  [%test_eq: int] 0 (Cr_object.counter_count source Charge);
  [%test_eq: int] 37 (I.life t Seat_0);
  [%test_eq: Zone.t list]
    [ Graveyard; Graveyard; Exile ]
    [ bear.zone; hand.zone; yard.zone ];
  settle t;
  [%test_eq: int] 38 (I.life t Seat_0)
;;

let%test_unit "Recheck a pending activation after a change to mana" =
  stale "no mana" (fun _ _ _ ring ->
    ring.tapped <- true;
    fun () -> ring.tapped <- false)
;;

let%test_unit "Recheck a pending activation after a change to life" =
  stale "no life" (fun t _ _ _ ->
    I.set_life t Seat_0 2;
    fun () -> I.set_life t Seat_0 40)
;;

let%test_unit "Recheck a pending activation after the source becomes tapped" =
  stale "already tapped" (fun _ source _ _ ->
    source.tapped <- true;
    fun () -> source.tapped <- false)
;;

let%test_unit "Recheck a pending activation after a change to counters" =
  stale "no charge" (fun _ source _ _ ->
    ignore (Cr_object.remove_counters source Charge 1 : int);
    fun () -> Cr_object.add_counters source Charge 1)
;;

let%test_unit "Recheck a pending activation after a change of control" =
  stale "opponent's sacrifice" (fun _ _ bear _ ->
    bear.controller <- Seat_1;
    fun () -> bear.controller <- Seat_0)
;;

let%test_unit "Recheck a pending activation after phasing" =
  stale "phased sacrifice" (fun _ _ bear _ ->
    bear.phased_out <- true;
    fun () -> bear.phased_out <- false)
;;
