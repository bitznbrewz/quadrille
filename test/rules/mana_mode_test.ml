open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put t name = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name)
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let can_cast t spell = Option.is_some (cast_index (priority t Seat_0) spell)

let select_improviser t name =
  match decision t with
  | Seat_0, Choose_options { header; options; _ } ->
    assert (String.is_substring header ~substring:"Improvise");
    let i = List.find_mapi_exn options ~f:(fun i label ->
      Option.some_if (String.is_substring label ~substring:name) i) in
    act t Seat_0 (Choose_option_indices [i])
  | _ -> failwith "Expected an improvise payment"
;;

let setup () =
  let t = engine () in
  ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
  t, put t "Sol Ring"
;;

let%test_unit "CR 118.3, 605.3. One Sol Ring taps for CC or Urza's U, never both" =
  List.iter [ None; Some Mana_symbol.Colorless; Some (Color U) ] ~f:(fun extra ->
    let t, ring = setup () in
    let blue = hand t "Ponder" in
    let generic = hand t "Mind Stone" in
    let both = hand t "Dress Down" in
    Option.iter extra ~f:(fun mana -> I.add_mana t Seat_0 mana 1);
    assert (can_cast t blue && can_cast t generic);
    [%test_eq: bool] (Option.is_some extra) (can_cast t both);
    assert (not ring.tapped);
    Option.iter extra ~f:(fun mana ->
      cast t Seat_0 both;
      assert ring.tapped;
      [%test_eq: int]
        (if Mana_symbol.equal mana Colorless then 0 else 1)
        (I.mana_pool t Seat_0).c))
;;

let%test_unit "An available alternative source still has to pay its cost" =
  let t, ring = setup () in
  let islet = put t "Fiery Islet" in
  cast t Seat_0 (hand t "Dress Down");
  assert (ring.tapped && islet.tapped);
  [%test_eq: int] 39 (I.life t Seat_0)
;;

let%test_unit "Reserving Urza's U keeps Sol Ring untapped even when paying generic mana" =
  List.iter [ 1; 2 ] ~f:(fun amount ->
    let t, ring = setup () in
    I.add_mana t Seat_0 Colorless amount;
    let spell = hand t "Mind Stone" in
    let index = cast_index (priority t Seat_0) spell |> Option.value_exn in
    let result =
      Cr_engine.apply_action
        t
        Seat_0
        (Choose_legal_index { index; mana_constraint = Some { leave_open = [ U ] } })
    in
    [%test_eq: bool] (amount = 2) (Result.is_ok result);
    assert (not ring.tapped);
    [%test_eq: int] (if amount = 2 then 0 else 1) (I.mana_pool t Seat_0).c;
    if amount = 1 then assert (can_cast t spell))
;;

let%test_unit "CR 702.51 and 702.126. An artifact creature may convoke for W or \
               improvise once"
  =
  List.iter [ 0; 1 ] ~f:(fun amount ->
    let t = engine () in
    let sentinel = put t "Esper Sentinel" in
    let statuary = put t "Inspiring Statuary" in
    I.add_mana t Seat_0 (Color W) 1;
    I.add_mana t Seat_0 Colorless amount;
    let spell = hand t "Clever Concealment" in
    [%test_eq: bool] (amount = 1) (can_cast t spell);
    if amount = 1
    then (
      cast t Seat_0 spell;
      (match decision t with
       | Seat_0, Choose_options { min_choices = 0; _ } ->
         act t Seat_0 (Choose_option_indices [])
       | _ -> assert false);
      select_improviser t "Inspiring Statuary";
      assert (statuary.tapped && sentinel.tapped)))
;;

let%test_unit "CR 601.2g-h. A nontapping mana ability still allows its creature to \
               convoke"
  =
  List.iter [ 1; 2; 3 ] ~f:(fun n ->
    let t = engine () in
    let vivi = put t "Vivi Ornitier" in
    Cr_object.add_counters vivi Plus_one n;
    I.add_mana t Seat_0 (Color W) 3;
    I.add_mana t Seat_0 Colorless (3 - n);
    cast t Seat_0 (hand t "Hour of Reckoning");
    assert (vivi.tapped && vivi.activated_this_turn = 1))
;;

let%test_unit "A filter can fuel a Signet while another artifact improvises" =
  List.iter [ 0; 1; 2 ] ~f:(fun generic ->
    let t = engine () in
    let filter = put t "Sunken Ruins" in
    let signet = put t "Boros Signet" in
    let statuary = put t "Inspiring Statuary" in
    I.add_mana t Seat_0 (Color U) 1;
    let spell =
      I.put_in_hand
        t
        ~owner:Seat_0
        (Cr_rules_test.mk_card ~types:[ Instant ] ~generic ~colored:[ B; R; W ] "Payment")
    in
    [%test_eq: bool] (generic <= 1) (can_cast t spell);
    if generic <= 1
    then (
      cast t Seat_0 spell;
      if generic = 1 then select_improviser t "Inspiring Statuary";
      assert (filter.tapped && signet.tapped);
      [%test_eq: bool] (generic = 1) statuary.tapped))
;;

module M = Cr_mana

let id = Ids.Card_instance_id.of_int
let ring i = M.Mana_source.colorless_source (id i) ~name:"Sol Ring" ~amount:2 ()

let%test_unit "Alternative multi-mana modes never mix even if only one pip of each is \
               needed"
  =
  let pair first second =
    M.Mana_mode.Produce_pair { first; second; activation_generic = 0; tap_self = true }
  in
  let source = { (ring 1) with modes = [ pair W U; pair B R ] } in
  let solve colored =
    M.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources:[ source ]
      ~cost:(Cr_mana_cost.make colored)
      ()
  in
  assert (Option.is_none (solve [ W; R ]));
  assert (Option.is_some (solve [ R; B ]));
  let plan = Option.value_exn (solve [ W ]) in
  [%test_eq: Mana_symbol.t list] [ Color U ] plan.leftover_to_pool
;;

let%test_unit "A multi-mana source can convoke instead of tapping for mana" =
  let solve generic =
    M.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources:[ ring 1 ]
      ~cost:(Cr_mana_cost.make ~generic [ W ])
      ~improvise_artifacts:[ id 1 ]
      ~convoke_creatures:[ id 1, [ W ] ]
      ()
  in
  let plan = Option.value_exn (solve 0) in
  assert (List.is_empty plan.activations && List.is_empty plan.improvise_tap);
  [%test_eq: Ids.Card_instance_id.t list] [ id 1 ] plan.convoke_tap;
  assert (Option.is_none (solve 1))
;;

let%test_unit "Identical modal artifacts support reservation and the exact maximum X" =
  let sources =
    List.init 24 ~f:(fun i ->
      let ring = ring i in
      let blue = M.Mana_source.simple_land (id i) ~name:"Urza" [ U ] in
      { ring with modes = blue.modes @ ring.modes })
  in
  let pool = Mana_pool.empty () in
  let cost = Cr_mana_cost.make ~x_count:1 (List.init 12 ~f:(fun _ -> Card.Color.U)) in
  [%test_eq: int] 24 (M.max_affordable_x ~pool ~sources ~cost ());
  let solve x = M.solve_payment ~pool ~sources ~cost ~x ~leave_open:[ U ] () in
  assert (Option.is_none (solve 23));
  let plan = Option.value_exn (solve 22) in
  [%test_eq: int] 23 (List.length plan.activations);
  assert (
    not
      (List.contains_dup
         (List.map plan.activations ~f:(fun a -> a.source_id))
         ~compare:Ids.Card_instance_id.compare))
;;

let%test_unit "Urza's U can feed Sunken Ruins, then Boros Signet, then Fire-Lit Thicket" =
  let t, ring = setup () in
  let ruins = put t "Sunken Ruins" in
  let signet = put t "Boros Signet" in
  let thicket = put t "Fire-Lit Thicket" in
  let spell =
    I.put_in_hand
      t
      ~owner:Seat_0
      (Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ B; W; G; G ] "Payment")
  in
  cast t Seat_0 spell;
  List.iter [ ring; ruins; signet; thicket ] ~f:(fun o -> assert o.tapped);
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0))
;;

let%test_unit "CR 605.3. Urza taps one Signet to start a second Signet" =
  List.iter [ false; true ] ~f:(fun reverse ->
    let t = engine () in
    ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
    let first, second =
      if reverse then "Boros Signet", "Orzhov Signet" else "Orzhov Signet", "Boros Signet"
    in
    let a = put t first in
    let lotho = hand t "Lotho, Corrupt Shirriff" in
    assert (not (can_cast t lotho));
    let b = put t second in
    I.set_phase t ~active:Seat_0 Precombat_main;
    cast t Seat_0 lotho;
    assert (a.tapped && b.tapped);
    [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0)))
;;

let%test_unit "A Signet reserved for Urza cannot also make mana for the current spell" =
  List.iter [ 1; 0 ] ~f:(fun mana ->
    let t = engine () in
    ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
    let boros = put t "Boros Signet" in
    let orzhov = put t "Orzhov Signet" in
    let lotho = hand t "Lotho, Corrupt Shirriff" in
    I.add_mana t Seat_0 Colorless mana;
    let index = cast_index (priority t Seat_0) lotho |> Option.value_exn in
    let result =
      Cr_engine.apply_action
        t
        Seat_0
        (Choose_legal_index { index; mana_constraint = Some { leave_open = [ U ] } })
    in
    [%test_eq: bool] (mana = 1) (Result.is_ok result);
    assert (not boros.tapped);
    [%test_eq: bool] (mana = 1) orzhov.tapped;
    if mana = 0 then assert (can_cast t lotho))
;;

let%test_unit "Interleaved identical Signets support multiple direct taps and a reserved \
               color"
  =
  let sources =
    List.init 24 ~f:(fun i ->
      let signet =
        M.Mana_source.signet_source (id i) ~name:"Signet" W (if i mod 2 = 0 then B else R)
      in
      let urza = M.Mana_source.simple_land (id i) ~name:"Urza" [ U ] in
      { signet with modes = urza.modes @ signet.modes })
  in
  let solve generic =
    M.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources
      ~leave_open:[ U ]
      ~cost:(Cr_mana_cost.make ~generic [ W; B; U; U; U; U; U; U ])
      ()
  in
  let plan = Option.value_exn (solve 15) in
  let taps = List.map plan.activations ~f:(fun a -> a.source_id) in
  [%test_eq: int] 23 (List.length taps);
  assert (not (List.contains_dup taps ~compare:Ids.Card_instance_id.compare));
  assert (Option.is_none (solve 16))
;;

let%test_unit "Spell-only surplus cannot pay a Signet activation or a filter input" =
  let mana = [ Mana_symbol.Color U, [ Card.Card_type.Instant; Sorcery ] ] in
  List.iter
    [ M.Mana_source.signet_source (id 1) ~name:"Signet" U R
    ; M.Mana_source.filter_land_source (id 1) ~name:"Filter" U R
    ]
    ~f:(fun src ->
      let solve ~pool ~restricted_pool =
        M.solve_payment
          ~pool
          ~sources:[ src ]
          ~restricted_pool
          ~cost:(Cr_mana_cost.make [ U; R ])
          ()
      in
      assert (Option.is_none (solve ~pool:(Mana_pool.empty ()) ~restricted_pool:mana));
      let pool = Mana_pool.empty () in
      Mana_pool.add pool (Color U) 1;
      assert (Option.is_some (solve ~pool ~restricted_pool:[])))
;;

let%test_unit "A filter adds one net mana alongside independent activations on the \
               same source"
  =
  let source : M.Mana_source.t =
    { source_id = id 1
    ; name = "Filter with counters"
    ; modes =
        [ Nontapping { options = [ Color U ]; amount = 2; uses = 2 }
        ; Filter_pair { color_a = U; color_b = R; tap_self = true }
        ]
    }
  in
  let solve ~leave_open x =
    M.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources:[ source ]
      ~cost:(Cr_mana_cost.make ~x_count:1 [ R; R ])
      ~x
      ~leave_open
      ()
  in
  let plan = Option.value_exn (solve ~leave_open:[] 3) in
  [%test_eq: M.Source_activation.tap_cost list]
    [ No_tap; No_tap; Tap_symbol ]
    (List.map plan.activations ~f:(fun a -> a.tap_cost));
  assert (Option.is_none (solve ~leave_open:[] 4));
  (* Reserving U sets aside one whole two-mana activation. *)
  assert (Option.is_some (solve ~leave_open:[ U ] 1));
  assert (Option.is_none (solve ~leave_open:[ U ] 2))
;;

let%test_unit "A spare Signet cannot overflow the estimate and hide a filter payment" =
  let pool = Mana_pool.empty () in
  Mana_pool.add pool (Color W) (Int.max_value - 1);
  let sources =
    [ M.Mana_source.filter_land_source (id 1) ~name:"Mystic Gate" W U
    ; M.Mana_source.signet_source (id 2) ~name:"Rakdos Signet" B R
    ]
  in
  let plan =
    M.solve_payment ~pool ~sources ~cost:(Cr_mana_cost.make [ U; U ]) ()
    |> Option.value_exn
  in
  [%test_eq: Mana_symbol.t list] [ Color W ] plan.pool_spent;
  [%test_eq: Ids.Card_instance_id.t list]
    [ id 1 ]
    (List.map plan.activations ~f:(fun a -> a.source_id))
;;

let%test_unit "Seven filter lands and a Plains need one more mana for Blasphemous Act" =
  let t = engine () in
  let lands =
    List.map
      [ "Plains"
      ; "Mystic Gate"
      ; "Cascade Bluffs"
      ; "Fetid Heath"
      ; "Twilight Mire"
      ; "Fire-Lit Thicket"
      ; "Sunken Ruins"
      ; "Rugged Prairie"
      ]
      ~f:(put t)
  in
  let spell = hand t "Blasphemous Act" in
  assert (not (can_cast t spell));
  I.add_mana t Seat_0 Colorless 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  cast t Seat_0 spell;
  [%test_eq: int] 9 spell.mana_spent_total;
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  List.iter lands ~f:(fun o -> assert o.tapped)
;;

let%test_unit "Interchangeable two-mana modes preserve the choice to improvise" =
  let types = [ Card.Card_type.Instant; Sorcery ] in
  let mode : M.Mana_mode.t =
    Conditional
      { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
      ; spend = `Spell (2, types)
      ; abilities = []
      }
  in
  let sources =
    List.init 24 ~f:(fun i ->
      let colors =
        List.filteri Card.Color.all ~f:(fun j _ -> (i + 1) land (1 lsl j) <> 0)
      in
      let src = M.Mana_source.simple_land (id i) ~name:"Land" colors in
      { src with modes = mode :: src.modes })
  in
  let solve generic =
    M.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources
      ~cost:(Cr_mana_cost.make ~generic [ U; R ])
      ~improvise_artifacts:[ id 1 ]
      ~improvise_bound:(`At_least 1)
      ()
  in
  let plan = Option.value_exn (solve 45) in
  [%test_eq: Ids.Card_instance_id.t list] [ id 1 ] plan.improvise_tap;
  [%test_eq: int] 23 (List.length plan.activations);
  List.iter plan.activations ~f:(fun a ->
    assert (not (Ids.Card_instance_id.equal a.source_id (id 1)));
    match a.produced with
    | [ x; y ] -> [%test_eq: Mana_symbol.t] x y
    | _ -> failwith "Expected two of one color");
  assert (Option.is_none (solve 46))
;;
