open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

let choices t seat =
  match decision t with
  | s, Choose_options { options; min_choices = 1; max_choices = 1; _ }
    when Seat.equal seat s -> options
  | _, prompt ->
    raise_s [%message "Expected one payment choice" (prompt : Action.Prompt_kind.t)]
;;

let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let counters kin = Cr_object.counter_count kin Plus_one
let choose t seat index = act t seat (Choose_option_indices [ index ])
let x_range n = List.init (n + 1) ~f:(fun i -> sprintf "X = %d" (n - i))

let%test_unit "CR 605.3a. Join forces rechecks the selected contribution before resuming" =
  let t = engine () in
  let kin = I.put_on_battlefield t ~owner:Seat_2 (from_catalog "Runaway Steam-Kin") in
  Cr_object.add_counters kin Plus_one 6;
  let spell = hand t "Minds Aglow" in
  I.add_mana t Seat_0 (Color U) 2;
  cast t Seat_0 spell;
  let before = List.map (I.seats t) ~f:(fun s -> List.length (I.hand t s)) in
  let resolutions () =
    List.count (Cr_engine.events t) ~f:(fun e ->
      match e.payload with
      | Stack_resolved { card_name = "Minds Aglow"; _ } -> true
      | _ -> false)
  in
  ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
  choose t Seat_0 1;
  choose t Seat_1 0;
  let prompt = decision t in
  [%test_eq: string list]
    (List.init 7 ~f:(fun n -> sprintf "Pay {%d}" n))
    (choices t Seat_2);
  (* No intervening priority. Vary the cost inputs deliberately to exercise revalidation
     while an earlier player's payment is already committed. *)
  ignore (Cr_object.remove_counters kin Plus_one 3 : int);
  assert (Result.is_error (Cr_engine.apply_action t Seat_2 (Choose_option_indices [ 6 ])));
  [%test_eq: Seat.t * Action.Prompt_kind.t] prompt (decision t);
  [%test_eq: int] 0 (resolutions ());
  [%test_eq: int] 3 (counters kin);
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_2));
  choose t Seat_2 2;
  choose t Seat_3 0;
  settle t;
  [%test_eq: int] 1 (resolutions ());
  [%test_eq: int] 0 (counters kin);
  [%test_eq: int] 1 (I.mana_pool t Seat_2).r;
  List.iter2_exn (I.seats t) before ~f:(fun s n ->
    [%test_eq: int] (n + 3) (List.length (I.hand t s)))
;;

let%test_unit "X remains descending with reservations and repeated three-mana activations"
  =
  let t = engine () in
  let kin = Mana_multiuse_test.kin_with t 8 in
  let spell = hand t "Exsanguinate" in
  I.add_mana t Seat_0 (Color B) 2;
  assert (not (Mana_multiuse_test.reserve t spell [ R; R; R ]));
  assert (Mana_multiuse_test.reserve t spell [ R ]);
  [%test_eq: string list] (x_range 3) (choices t Seat_0);
  [%test_eq: int] 8 (counters kin);
  choose t Seat_0 1;
  [%test_eq: int] 5 (counters kin);
  [%test_eq: int] 1 (I.mana_pool t Seat_0).r;
  settle t;
  [%test_eq: int] 38 (I.life t Seat_1)
;;

let%test_unit "An XX activation offers only whole multiples with no second tap or cap" =
  let t = engine () in
  let kin = Mana_multiuse_test.kin_with t 303 in
  let vault = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Treasure Vault") in
  A.activate t vault "Create X Treasure";
  [%test_eq: string list] (x_range 151) (choices t Seat_0);
  assert (not vault.tapped);
  [%test_eq: int] 303 (counters kin);
  choose t Seat_0 149;
  [%test_eq: int] 297 (counters kin);
  [%test_eq: int] 2 (I.mana_pool t Seat_0).r;
  [%test_eq: Zone.t] Graveyard vault.zone;
  settle t;
  [%test_eq: int] 2 (List.count (I.battlefield t) ~f:(fun o -> o.is_token))
;;

let%test_unit "Mana-source life gain can make X positive without allowing a zero payment" =
  (* Give Folio a synthetic [{X}], [{T}], pay 2 life activation. The Tomb's damage and
     doubled lifelink must precede the life payment. *)
  let original = Cr_card_dsl.lookup (from_catalog "Folio of Fancies") in
  let base = List.hd_exn original.activated in
  let name = "Life and X" in
  let cost = { base.cost with mana = Cr_mana_cost.make ~x_count:1 []; pay_life = 2 } in
  let def = { original with name; activated = [ { base with cost } ] } in
  let t = engine ~extra_defs:(String.Map.singleton name def) () in
  let source =
    I.put_on_battlefield t ~owner:Seat_0 (Cr_rules_test.mk_card ~types:[ Artifact ] name)
  in
  let tomb = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Ancient Tomb") in
  ignore
    (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "The Wind Crystal") : Cr_object.t);
  Ability_target_test.give t tomb (Add_keyword Lifelink);
  I.set_life t Seat_0 1;
  A.activate t source "Each player draws X";
  [%test_eq: string list] [ "X = 2"; "X = 1" ] (choices t Seat_0);
  choose t Seat_0 1;
  [%test_eq: int] 1 (I.life t Seat_0);
  assert (source.tapped && tomb.tapped);
  [%test_eq: int] 1 (Mana_pool.total (I.mana_pool t Seat_0));
  settle t
;;

let%test_unit "CR 605.3. Mana crossing a Signet stage remains available above 10,000" =
  List.iter [ 10_001; 10_002 ] ~f:(fun n ->
    let t = engine () in
    let rock = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Dimir Signet") in
    I.add_mana t Seat_1 Colorless n;
    let spell = hand t "Minds Aglow" in
    I.add_mana t Seat_0 (Color U) 1;
    cast t Seat_0 spell;
    ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
    choose t Seat_0 0;
    let options = choices t Seat_1 in
    [%test_eq: int] (n + 2) (List.length options);
    [%test_eq: string] (sprintf "Pay {%d}" (n + 1)) (List.last_exn options);
    choose t Seat_1 (n + 1);
    assert rock.tapped;
    [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_1));
    [%test_eq: string list] [ "Pay {0}" ] (choices t Seat_2))
;;

let%test_unit "CR 601.2g. The first affordable X may lie above the midpoint" =
  (* A second Tomb activation funds the life payment even if we keep one of its two mana.
     Use a checked synthetic cost on Folio's activation. *)
  let original = Cr_card_dsl.lookup (from_catalog "Folio of Fancies") in
  let base = List.hd_exn original.activated in
  let name = "Two Tombs" in
  let oracle = Cr_rules_test.mk_card ~types:[ Artifact ] name in
  let cost = { base.cost with mana = Cr_mana_cost.make ~x_count:1 []; pay_life = 5 } in
  let ability = { base with cost; label = name; body = (Core (Gain_life (Controller, Const 1))) } in
  let def, _ =
    Cr_engine.validate_card_def ~oracle { original with name; activated = [ ability ] }
    |> Result.map_error ~f:(String.concat ~sep:" ")
    |> Result.ok_or_failwith
  in
  List.iter [ 1; 2 ] ~f:(fun n ->
    let t = engine ~extra_defs:(String.Map.singleton name def) () in
    let put = A.put t in
    let source = put oracle in
    ignore (put (from_catalog "The Wind Crystal") : Cr_object.t);
    let tombs =
      List.init n ~f:(fun _ ->
        let tomb = put (from_catalog "Ancient Tomb") in
        Ability_target_test.give t tomb (Add_keyword Lifelink);
        tomb)
    in
    I.set_life t Seat_0 2;
    if n = 1
    then assert (Option.is_none (A.find t source name))
    else (
      A.activate t source name;
      [%test_eq: string list] [ "X = 4"; "X = 3" ] (choices t Seat_0);
      choose t Seat_0 1;
      assert (source.tapped && List.for_all tombs ~f:(fun tomb -> tomb.tapped));
      [%test_eq: int] 1 (I.life t Seat_0);
      [%test_eq: int] 1 (Mana_pool.total (I.mana_pool t Seat_0));
      settle t;
      [%test_eq: int] 3 (I.life t Seat_0)))
;;

let%test_unit "CR 605.3. A five-filter chain can use its colors in either entry order" =
  List.iter
    [ false, false; true, false; true, true ]
    ~f:(fun (swap, printed) ->
      let t = engine () in
      let red = "Fire-Lit Thicket"
      and blue = "Cascade Bluffs" in
      let order =
        [ "Fetid Heath"; "Mystic Gate" ]
        @ (if swap then [ red; blue ] else [ blue; red ])
        @ [ "Twilight Mire" ]
      in
      let filters =
        List.map (List.rev order) ~f:(fun name -> A.put t (from_catalog name))
      in
      let six =
        I.put_in_hand
          t
          ~owner:Seat_0
          (Cr_rules_test.mk_card
             ~types:[ Instant ]
             ~colored:[ W; U; R; G; B; B ]
             "Five filters")
      in
      let debt = hand t "Debt to the Deathless" in
      assert (Option.is_none (cast_index (priority t Seat_0) six));
      I.add_mana t Seat_0 (Color B) 1;
      I.set_phase t ~active:Seat_0 Precombat_main;
      let spell = if printed then debt else six in
      cast t Seat_0 spell;
      if printed
      then (
        [%test_eq: string list] (x_range 2) (choices t Seat_0);
        choose t Seat_0 0);
      [%test_eq: int] 6 spell.mana_spent_total;
      [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
      List.iter filters ~f:(fun o -> assert o.tapped))
;;
