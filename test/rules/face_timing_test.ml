open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

(* Birgi // Harnfel — fb81e4d3-1d8c-4779-be62-87cf49277e51 Coveted Falcon —
   4c495e94-3194-47c7-8129-dd0a0f915daa Revival // Revenge —
   836ecd67-6487-4f3d-9e08-013746be829a *)
let birgi = "Birgi, God of Storytelling"
let harnfel = "Harnfel, Horn of Bounty"
let falcon = "Coveted Falcon"
let arbiter = "Grand Arbiter Augustin IV"
let liberator = "Liberator, Urza's Battlethopter"
let citadel = "Bolas's Citadel"
let forge = "Mystic Forge"
let put ?(owner = Seat.Seat_0) t name = I.put_on_battlefield t ~owner (from_catalog name)
let board t name = ignore (put t name : Cr_object.t)
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let top t name = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog name)
let has t obj label = Option.is_some (A.find t obj label)
let money t = Mana_pool.total (I.mana_pool t Seat_0)

let labels t (obj : Cr_object.t) =
  List.filter_map (priority t Seat_0) ~f:(function
    | Cast_spell { card_id; card_name; _ } when Ids.Card_instance_id.equal card_id obj.id
      -> Some card_name
    | _ -> None)
;;

let%test_unit "CR 601.2f, 712.8c. Tezzeret gives affinity only to Birgi" =
  List.iter [ 2; 4; 5 ] ~f:(fun red ->
    let t = engine () in
    Cr_object.add_counters (put t "Tezzeret, Master of the Bridge") Loyalty 5;
    board t "Ornithopter";
    let obj = hand t birgi in
    I.add_mana t Seat_0 (Color R) red;
    [%test_eq: bool] (red = 5) (has t obj harnfel);
    A.activate t obj (if red = 5 then harnfel else birgi);
    [%test_eq: int] (if red = 5 then 5 else 2) obj.mana_spent_total;
    settle t;
    let ev = Option.value_exn (I.evaluated_object t obj.id) in
    [%test_eq: bool] (red = 5) (Evaluated_characteristics.is_artifact ev))
;;

let%test_unit "CR 702.168b. Disguise costs three under Grand Arbiter and has no front \
               color"
  =
  List.iter [ 2; 3 ] ~f:(fun blue ->
    let t = engine () in
    board t arbiter;
    let obj = hand t falcon in
    I.add_mana t Seat_0 (Color U) blue;
    assert (has t obj falcon);
    [%test_eq: bool] (blue = 3) (has t obj "Disguise");
    A.activate t obj (if blue = 3 then "Disguise" else falcon);
    [%test_eq: int] blue obj.mana_spent_total;
    [%test_eq: bool] (blue = 3) obj.face_down;
    [%test_eq: int] 0 (money t))
;;

let%test_unit "Inspiring Statuary grants improvise only to the spell's selected form" =
  List.iter
    [ birgi, 3; birgi, 1; falcon, 1 ]
    ~f:(fun (name, amount) ->
      let t = engine () in
      let statuary = put t "Inspiring Statuary" in
      let thopter = put t "Ornithopter" in
      let obj = hand t name in
      I.add_mana t Seat_0 (Color R) amount;
      if amount = 3
      then assert (not (has t obj harnfel))
      else (
        A.activate t obj (if String.equal name birgi then birgi else "Disguise");
        assert (statuary.tapped && thopter.tapped);
        [%test_eq: int] 1 obj.mana_spent_total))
;;

let%test_unit "CR 601.3b. Liberator permits only Harnfel during an end step" =
  List.iter [ false; true ] ~f:(fun flash ->
    let t = engine ~phase:End_step () in
    if flash then board t liberator;
    let obj = hand t birgi in
    I.add_mana t Seat_0 (Color R) 5;
    [%test_eq: int] (Bool.to_int flash) (List.length (labels t obj));
    if flash
    then (
      A.activate t obj harnfel;
      [%test_eq: string] harnfel (Cr_object.current_face obj).name;
      [%test_eq: int] 5 obj.mana_spent_total))
;;

let%test_unit "CR 601.3e. Mystic Forge checks Harnfel, including a Liberator flash cast" =
  List.iter
    [ Phase.Precombat_main, false, true; End_step, false, false; End_step, true, true ]
    ~f:(fun (phase, flash, legal) ->
      let t = engine ~phase () in
      board t forge;
      if flash then board t liberator;
      let obj = top t birgi in
      I.add_mana t Seat_0 (Color R) 5;
      [%test_eq: int] (Bool.to_int legal) (List.length (labels t obj));
      if legal
      then (
        A.activate t obj harnfel;
        [%test_eq: Zone.t] Stack obj.zone;
        [%test_eq: int] 5 obj.mana_spent_total))
;;

let%test_unit "A rejected Harnfel submission preserves both library permissions and the \
               front"
  =
  let t = engine () in
  List.iter [ forge; citadel ] ~f:(board t);
  let obj = top t birgi in
  I.add_mana t Seat_0 (Color R) 5;
  let before = labels t obj in
  [%test_eq: int] 3 (List.length before);
  let label tag = sprintf "[%s] [%s]" tag harnfel in
  let index = A.find t obj (label "Top") |> Option.value_exn in
  let reject seat index mana_constraint =
    let result =
      Cr_engine.apply_action t seat (Choose_legal_index { index; mana_constraint })
    in
    assert (Result.is_error result);
    [%test_eq: string list] before (labels t obj);
    [%test_eq: Zone.t] Library obj.zone;
    assert (Option.is_none obj.copy_of && not obj.face_down);
    [%test_eq: int] 40 (I.life t Seat_0);
    [%test_eq: int] 5 (money t)
  in
  reject Seat_1 index None;
  reject Seat_0 9999 None;
  reject Seat_0 index (Some { leave_open = [ W ] });
  A.activate t obj (label "Citadel");
  [%test_eq: int] 35 (I.life t Seat_0);
  [%test_eq: int] 5 (money t);
  [%test_eq: string] harnfel (Cr_object.current_face obj).name
;;

let%test_unit "CR 712.8b. Citadel uses each printed face value and still charges \
               opposing tax"
  =
  List.iter [ false; true ] ~f:(fun back ->
    let t = engine () in
    board t citadel;
    ignore (put ~owner:Seat_1 t arbiter : Cr_object.t);
    let obj = top t birgi in
    assert (List.is_empty (labels t obj));
    I.add_mana t Seat_0 Colorless 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t obj (if back then harnfel else birgi);
    [%test_eq: int] (if back then 35 else 37) (I.life t Seat_0);
    [%test_eq: int] 1 obj.mana_spent_total)
;;

let%test_unit "CR 709.3a. Citadel permits Revenge without a Revival target and charges \
               six life"
  =
  List.iter [ 5; 6; 40 ] ~f:(fun life ->
    let t = engine () in
    board t citadel;
    let obj = I.put_on_top_of_library t ~owner:Seat_0 (card "Revival") in
    I.set_life t Seat_0 life;
    let target = Action.Target.Player Seat_2 in
    let choices = priority t Seat_0 in
    [%test_eq: bool] (life >= 6) (Option.is_some (cast_index choices obj ~target));
    if life >= 6
    then (
      cast t Seat_0 obj ~target;
      [%test_eq: int] (life - 6) (I.life t Seat_0);
      [%test_eq: int] 0 obj.mana_spent_total;
      if life > 6
      then (
        settle t;
        [%test_eq: int] 68 (I.life t Seat_0);
        [%test_eq: int] 20 (I.life t Seat_2))))
;;

let%test_unit "Citadel retains the front-half creature target and its two-life cost" =
  let t = engine () in
  board t citadel;
  let bear = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
  let obj = I.put_on_top_of_library t ~owner:Seat_0 (card "Revival") in
  cast t Seat_0 obj ~target:(Permanent bear.id);
  [%test_eq: int] 38 (I.life t Seat_0);
  settle t;
  [%test_eq: Zone.t] Battlefield bear.zone
;;

let%test_unit "CR 118.9a. Citadel cannot combine its life payment with Disguise or \
               Overload"
  =
  List.iter
    [ falcon, "Disguise"; "Cyclonic Rift", "Overload" ]
    ~f:(fun (name, label) ->
      let t = engine () in
      board t citadel;
      ignore (put ~owner:Seat_1 t "Grizzly Bears" : Cr_object.t);
      let obj = top t name in
      I.add_mana t Seat_0 (Color U) 7;
      let choices = labels t obj in
      assert (not (List.is_empty choices));
      assert (
        not (List.exists choices ~f:(fun s -> String.is_substring s ~substring:label))))
;;

let%test_unit "The attached Reality Chip grants ordinary access to both faces" =
  let t = engine () in
  let chip = I.put_on_battlefield t ~owner:Seat_0 (card "The Reality Chip") in
  let wearer = put t "Grizzly Bears" in
  I.add_mana t Seat_0 (Color U) 3;
  A.activate t chip "Reconfigure" ~target:(Permanent wearer.id);
  settle t;
  let obj = top t birgi in
  I.add_mana t Seat_0 (Color R) 5;
  I.set_phase t ~active:Seat_0 Precombat_main;
  [%test_eq: int] 2 (List.length (labels t obj));
  A.activate t obj harnfel;
  [%test_eq: int] 40 (I.life t Seat_0);
  [%test_eq: int] 5 obj.mana_spent_total
;;

let%test_unit "Joined Oracle names still select Harnfel and the correct Revenge target" =
  let t = engine () in
  board t forge;
  let obj =
    I.put_on_top_of_library
      t
      ~owner:Seat_0
      { (from_catalog birgi) with name = birgi ^ " // " ^ harnfel }
  in
  I.add_mana t Seat_0 (Color R) 5;
  A.activate t obj ("[" ^ harnfel ^ "]");
  [%test_eq: string] harnfel (Cr_object.current_face obj).name;
  let t = engine () in
  board t arbiter;
  let obj =
    I.put_in_hand t ~owner:Seat_0 { (card "Revival") with name = "Revival // Revenge" }
  in
  I.add_mana t Seat_0 (Color W) 4;
  I.add_mana t Seat_0 (Color B) 1;
  cast t Seat_0 obj ~target:(Player Seat_2);
  [%test_eq: int] 5 obj.mana_spent_total;
  settle t;
  [%test_eq: int] 80 (I.life t Seat_0);
  [%test_eq: int] 20 (I.life t Seat_2)
;;

let%test_unit "Forge and Liberator allow a colorless disguise while Citadel permits the \
               front"
  =
  let t = engine ~phase:End_step () in
  List.iter [ forge; liberator; citadel ] ~f:(board t);
  let obj = top t falcon in
  I.add_mana t Seat_0 Colorless 3;
  [%test_eq: int] 2 (List.length (labels t obj));
  assert (has t obj "[Citadel]");
  assert (not (has t obj "[Citadel] [Disguise]"));
  A.activate t obj "[Top] [Disguise]";
  assert obj.face_down;
  [%test_eq: int] 3 obj.mana_spent_total;
  [%test_eq: int] 40 (I.life t Seat_0)
;;

let%test_unit "CR 709.3b. The cast half is public through resolution and the card keeps \
               its identity"
  =
  List.iter [ "Revival"; "Revival // Revenge" ] ~f:(fun printed ->
    List.iter [ false; true ] ~f:(fun back ->
      let t = engine () in
      let card = I.put_in_hand t ~owner:Seat_0 { (card "Revival") with name = printed } in
      let bear = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
      I.add_mana t Seat_0 (Color W) 5;
      I.add_mana t Seat_0 (Color B) 1;
      let name, target, text =
        if back
        then "Revenge", Action.Target.Player Seat_1, "Double your life total"
        else "Revival", Action.Target.Permanent bear.id, "Return target creature card"
      in
      cast t Seat_0 ~target card;
      [%test_eq: string] name (Cr_object.current_face card).name;
      [%test_eq: int]
        (if back then 6 else 2)
        (Card.Oracle_card.mana_value (Cr_object.current_face card));
      List.iter Seat.all ~f:(fun s ->
        let item = List.hd_exn (Cr_engine.project_for_seat t s).stack in
        [%test_eq: string] name item.card_name;
        assert (String.is_substring item.oracle_text ~substring:text);
        [%test_eq: Action.Target.t option] (Some target) item.target);
      settle t;
      let names =
        List.filter_map (Cr_engine.events t) ~f:(fun e ->
          match e.payload with
          | Spell_cast { card_name; _ } -> Some card_name
          | Stack_resolved { card_name; effect_summary; _ } ->
            [%test_eq: string] name effect_summary;
            Some card_name
          | _ -> None)
      in
      [%test_eq: string list] [ name; name ] names;
      [%test_eq: string] printed (Cr_object.current_face card).name;
      [%test_eq: int] 8 (Card.Oracle_card.mana_value (Cr_object.current_face card));
      [%test_eq: Zone.t] Graveyard card.zone;
      [%test_eq: Zone.t] (if back then Graveyard else Battlefield) bear.zone;
      [%test_eq: int] (if back then 20 else 40) (I.life t Seat_1)))
;;

let%test_unit "CR 712.8c. Harnfel carries its back-face rules text on the stack" =
  let t = engine () in
  let obj = hand t birgi in
  I.add_mana t Seat_0 (Color R) 5;
  A.activate t obj harnfel;
  let shown = List.hd_exn (Cr_engine.project_for_seat t Seat_1).stack in
  [%test_eq: string] harnfel shown.card_name;
  assert (String.is_substring shown.oracle_text ~substring:"Exile the top two cards");
  settle t;
  [%test_eq: string] harnfel (Cr_object.current_face obj).name
;;
