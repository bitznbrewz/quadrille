open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module M = Cr_mana

let put t name = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name)
let exact = [ Card.Color.U; G; W; U ]

let%test_unit "CR 605.3. Dimir Signet can feed Twilight Mire before Azorius Signet" =
  List.iter [ false; true ] ~f:(fun reverse ->
    let t = engine () in
    let names = [ "Dimir Signet"; "Twilight Mire"; "Azorius Signet" ] in
    let sources = List.map (if reverse then List.rev names else names) ~f:(put t) in
    let make colored =
      I.put_in_hand
        t
        ~owner:Seat_0
        (Cr_rules_test.mk_card ~types:[ Instant ] ~colored "Three conversions")
    in
    let spell = make exact in
    let cycle = make [ U; G; W ] in
    (* The Mire can tap for colorless, but it can't also make the green. *)
    assert (Option.is_none (cast_index (priority t Seat_0) cycle));
    I.add_mana t Seat_0 (Color W) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    cast t Seat_0 spell;
    [%test_eq: int] 4 spell.mana_spent_total;
    [%test_eq: Card.Color.t list] [ W; U; G ] spell.mana_spent_colors;
    [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
    List.iter sources ~f:(fun o -> assert o.tapped))
;;

let%test_unit "The first Signet needs a real input even when life or reservations \
               constrain it"
  =
  let t = engine () in
  I.set_life t Seat_0 2;
  let seed = put t "Sunbaked Canyon" in
  List.iter [ "Dimir Signet"; "Azorius Signet"; "Twilight Mire" ] ~f:(fun name ->
    ignore (put t name : Cr_object.t));
  let spell =
    I.put_in_hand
      t
      ~owner:Seat_0
      (Cr_rules_test.mk_card ~types:[ Instant ] ~colored:exact "Three conversions")
  in
  let index = cast_index (priority t Seat_0) spell |> Option.value_exn in
  let result =
    Cr_engine.apply_action
      t
      Seat_0
      (Choose_legal_index { index; mana_constraint = Some { leave_open = [ W ] } })
  in
  assert (Result.is_error result && not seed.tapped);
  [%test_eq: int] 2 (I.life t Seat_0);
  cast t Seat_0 spell;
  assert seed.tapped;
  [%test_eq: int] 1 (I.life t Seat_0)
;;

let id = Ids.Card_instance_id.of_int
let dimir i = M.Mana_source.signet_source (id i) ~name:"Dimir" U B
let azorius i = M.Mana_source.signet_source (id i) ~name:"Azorius" W U
let mire = M.Mana_source.filter_land_source (id 3) ~name:"Twilight Mire" B G

let pay ?(generic = 0) sources colored =
  let pool = Mana_pool.empty () in
  Mana_pool.add pool (Color W) 1;
  M.solve_payment ~pool ~sources ~cost:(Cr_mana_cost.make ~generic colored) ()
;;

let order plan =
  let (plan : M.Payment_plan.t) = Option.value_exn plan in
  assert (List.is_empty plan.leftover_to_pool);
  [%test_eq: Mana_symbol.t list] [ Color W ] plan.pool_spent;
  List.map plan.activations ~f:(fun a -> a.source_id)
;;

let%test_unit "The recorded order pays W to UB, B to GG, then G to WU" =
  let sources = [ azorius 2; mire; dimir 1 ] in
  [%test_eq: Ids.Card_instance_id.t list] [ id 1; id 3; id 2 ] (order (pay sources exact));
  assert (Option.is_none (pay ~generic:1 sources exact))
;;

let%test_unit "A group of Signets spends an intermediate output before the last Signet" =
  let boros = M.Mana_source.signet_source (id 2) ~name:"Boros" R W in
  List.iter
    [ [ dimir 1; boros ]; [ boros; dimir 1 ] ]
    ~f:(fun sources ->
      (* Only Boros can pay for the next activation while preserving U and B. *)
      [%test_eq: Ids.Card_instance_id.t list]
        [ id 2; id 1 ]
        (order (pay sources [ U; B; W ])))
;;

let%test_unit "Repeated Signets can straddle a filter without enumerating every order" =
  let pairs =
    List.concat_map (List.range 0 12) ~f:(fun i ->
      [ azorius (10 + (2 * i)); dimir (11 + (2 * i)) ])
  in
  let sources = mire :: pairs in
  let cost = Card.Color.G :: W :: List.init 24 ~f:(fun _ -> Card.Color.U) in
  let taps = order (pay sources cost) in
  [%test_eq: int] 25 (List.length taps);
  assert (not (List.contains_dup taps ~compare:Ids.Card_instance_id.compare));
  assert (Option.is_none (pay ~generic:1 sources cost))
;;

let%test_unit "A Signet and a filter on the same permanent still share one tap" =
  let first = dimir 1 in
  let both = { first with modes = first.modes @ mire.modes } in
  let cost = [ Card.Color.U; G; G ] in
  assert (Option.is_none (pay [ both ] cost));
  List.iter
    [ [ both; mire ]; [ mire; both ] ]
    ~f:(fun sources ->
      [%test_eq: Ids.Card_instance_id.t list] [ id 1; id 3 ] (order (pay sources cost)))
;;
