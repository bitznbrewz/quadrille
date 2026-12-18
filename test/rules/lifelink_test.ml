open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Combat_assignment_test

let gains t owner =
  List.filter_map (Cr_engine.events t) ~f:(fun e ->
    match e.payload with
    | Life_changed { seat; old_life; new_life; cause = Life_gain; _ }
      when Seat.equal seat owner -> Some (new_life - old_life)
    | _ -> None)
;;

let choose t seat substring =
  match decision t with
  | chooser, (Choose_options { options; min_choices = 1; max_choices = 1; _ } as prompt)
    ->
    [%test_eq: Seat.t] seat chooser;
    let i =
      List.find_mapi_exn options ~f:(fun i text ->
        Option.some_if (String.is_substring text ~substring) i)
    in
    let action = Action.Choose_option_indices [ i ] in
    assert (Result.is_error (Cr_engine.apply_action t (Seat.next seat) action));
    [%test_eq: Seat.t * Action.Prompt_kind.t] (seat, prompt) (decision t);
    act t seat action
  | _, prompt -> raise_s [%message "Expected choice" (prompt : Action.Prompt_kind.t)]
;;

let karlov t = put t Seat_0 2 2 "Karlov of the Ghost Council"

let check_karlov t (k : Cr_object.t) =
  [%test_eq: string list] [ "Karlov +2/+2 counters" ] (I.stack_labels t);
  settle t;
  [%test_eq: int] 2 (Cr_object.counter_count k Plus_one)
;;

let%test_unit "CR 119.9, 510.2. Splitting one source between blockers gives one gain" =
  List.iter [ "0"; "1"; "2" ] ~f:(fun split ->
    let t = engine () in
    let k = karlov t in
    let _, b, c = double_block t ~keywords:[ Lifelink ] ~power:2 ~toughness:5 () in
    ignore (assignment t : Action.Prompt_kind.t * int);
    [%test_eq: int list] [] (gains t Seat_0);
    choose t Seat_0 split;
    at_priority t Combat_damage;
    [%test_eq: int] 2 (b.damage_marked + c.damage_marked);
    [%test_eq: int list] [ 2 ] (gains t Seat_0);
    check_karlov t k)
;;

let%test_unit "CR 119.9. Equal names do not merge gains from attackers and blockers" =
  let t = engine () in
  let k = karlov t in
  let source owner power = put t owner ~keywords:[ Lifelink ] power 8 "Warrior" in
  let a = source Seat_0 2
  and b = source Seat_0 3 in
  let x = source Seat_1 1
  and y = source Seat_1 1 in
  declare t [ a, [ x; y ]; b, [] ];
  ignore (assignment t : Action.Prompt_kind.t * int);
  choose t Seat_0 "1";
  Cr_rules_test.order_triggers t Seat_0 2;
  at_priority t Combat_damage;
  [%test_eq: int list] [ 2; 3 ] (List.sort (gains t Seat_0) ~compare:Int.compare);
  [%test_eq: int list] [ 1; 1 ] (gains t Seat_1);
  [%test_eq: int * int] (45, 39) (I.life t Seat_0, I.life t Seat_1);
  settle t;
  [%test_eq: int] 4 (Cr_object.counter_count k Plus_one)
;;

let%test_unit "CR 702.15, 702.19. Trample gains only the damage that gets through \
               prevention"
  =
  List.iter [ `None; `One; `All ] ~f:(fun prevent ->
    let t = engine () in
    let a = put t Seat_0 ~keywords:[ Lifelink; Trample ] 5 9 "Attacker" in
    let b =
      put
        t
        Seat_1
        0
        2
        (match prevent with
         | `One -> "Khârn the Betrayer"
         | _ -> "Guard")
    in
    let brume = I.put_in_hand t ~owner:Seat_0 (from_catalog "Batwing Brume") in
    declare t [ a, [ b ] ];
    (match prevent with
     | `All ->
       I.add_mana t Seat_0 (Color W) 2;
       cast t Seat_0 brume;
       settle t
     | _ -> ());
    ignore (assignment t : Action.Prompt_kind.t * int);
    choose t Seat_0 "3";
    (match prevent with
     | `One -> Combat_prevention_test.donate t ~chooser:Seat_1 ~recipient:Seat_2
     | _ -> ());
    at_priority t Combat_damage;
    [%test_eq: int list]
      (match prevent with
       | `None -> [ 5 ]
       | `One -> [ 3 ]
       | `All -> [])
      (gains t Seat_0);
    [%test_eq: int] (if Poly.equal prevent `All then 40 else 37) (I.life t Seat_1))
;;

let%test_unit "CR 510.4. One double striker gains again in the second damage step" =
  let t = engine () in
  let a = put t Seat_0 ~keywords:[ Lifelink ] 2 6 "Duellist" in
  Ability_target_test.give t a (Add_keyword Double_strike);
  let b = put t Seat_1 0 8 "Guard" in
  declare t [ a, [ b ] ];
  at_priority t Combat_damage;
  [%test_eq: int list] [ 2 ] (gains t Seat_0);
  at_priority t End_combat;
  [%test_eq: int list] [ 2; 2 ] (gains t Seat_0)
;;

let%test_unit "CR 702.15c, 608.2h. One trigger hits three opponents after its source \
               leaves"
  =
  let t = engine () in
  let k = karlov t in
  let roast = put t Seat_0 ~keywords:[ Lifelink ] 3 2 "Witty Roastmaster" in
  let ally =
    I.put_in_hand t ~owner:Seat_0 (Cr_rules_test.mk_card ~power:1 ~toughness:1 "Ally")
  in
  let bounce = I.put_in_hand t ~owner:Seat_1 (card "Cyclonic Rift") in
  cast t Seat_0 ally;
  ignore
    (until t (fun () -> Zone.equal ally.zone Battlefield) : Seat.t * Action.Prompt_kind.t);
  pass t Seat_0;
  I.add_mana t Seat_1 (Color U) 2;
  cast t Seat_1 bounce ~target:(Permanent roast.id);
  ignore (until t (fun () -> I.life t Seat_1 = 39) : Seat.t * Action.Prompt_kind.t);
  [%test_eq: Zone.t] Hand roast.zone;
  [%test_eq: int list] [ 3 ] (gains t Seat_0);
  check_karlov t k
;;

(* Explicit lifelink on the spell isolates the damage instruction from any card that would
   grant the keyword. Separate resolutions stay separate events. *)
let spell t name =
  I.put_in_hand
    t
    ~owner:Seat_0
    (Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ R ] ~keywords:[ Lifelink ] name)
;;

let%test_unit "CR 119.9, 702.15. Two volleys give one gain each across two creatures" =
  let t = engine () in
  let k = karlov t in
  let a = put t Seat_1 1 4 "First"
  and b = put t Seat_2 1 4 "Second" in
  let spells = List.init 2 ~f:(fun _ -> spell t "Blazing Volley") in
  I.add_mana t Seat_0 (Color R) 2;
  List.iter spells ~f:(fun volley ->
    cast t Seat_0 volley;
    settle t);
  [%test_eq: int * int] (2, 2) (a.damage_marked, b.damage_marked);
  [%test_eq: int list] [ 2; 2 ] (gains t Seat_0);
  [%test_eq: int] 4 (Cr_object.counter_count k Plus_one)
;;

let%test_unit "CR 119.9, 120.7. Forked Bolt gains once but Ghyrson still sees both hits" =
  let t = engine () in
  let a = put t Seat_1 1 6 "Left"
  and b = put t Seat_1 1 6 "Right" in
  ignore (put t Seat_0 3 2 "Ghyrson Starn, Kelermorph" : Cr_object.t);
  let bolt = spell t "Forked Bolt" in
  I.add_mana t Seat_0 (Color R) 1;
  cast t Seat_0 bolt ~target:(Permanent a.id);
  choose t Seat_0 "Split with Right";
  ignore
    (until t (fun () -> Zone.equal bolt.zone Graveyard) : Seat.t * Action.Prompt_kind.t);
  Cr_rules_test.order_triggers t Seat_0 2;
  [%test_eq: int list] [ 2 ] (gains t Seat_0);
  settle t;
  [%test_eq: int * int] (3, 3) (a.damage_marked, b.damage_marked)
;;

let%test_unit "CR 615.5, 119.10. A mixed hit gains once before the prevented hits' \
               transfers"
  =
  let t = engine () in
  let first = put t Seat_1 5 1 "Khârn the Betrayer" in
  let second = put t Seat_2 5 1 "Khârn the Betrayer" in
  let guard = put t Seat_3 1 5 "Guard" in
  ignore
    (I.put_on_battlefield
       t
       ~owner:Seat_0
       (Cr_rules_test.mk_card ~types:[ Artifact ] "The Wind Crystal")
     : Cr_object.t);
  let burn = spell t "End the Festivities" in
  I.add_mana t Seat_0 (Color R) 1;
  cast t Seat_0 burn;
  ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
  [%test_eq: Zone.t] Stack burn.zone;
  (* Three opponents and the one unprotected creature. The Wind Crystal doubles that
     single gain. Both donations follow damage (CR 615.5). *)
  [%test_eq: int list] [ 8 ] (gains t Seat_0);
  [%test_eq: int * int * int]
    (0, 0, 1)
    (first.damage_marked, second.damage_marked, guard.damage_marked);
  let controllers () =
    Combat_prevention_test.controller t first, Combat_prevention_test.controller t second
  in
  choose t Seat_1 (Seat.to_string Seat_3);
  [%test_eq: Seat.t * Seat.t] (Seat_1, Seat_2) (controllers ());
  choose t Seat_2 (Seat.to_string Seat_0);
  settle t;
  [%test_eq: Zone.t] Graveyard burn.zone;
  [%test_eq: Seat.t * Seat.t] (Seat_3, Seat_0) (controllers ());
  [%test_eq: int list] [ 8 ] (gains t Seat_0)
;;

let%test_unit "CR 120.4, 704.5a. Damage to all players gives life before checking for \
               losses"
  =
  let t = engine ~active:Seat_3 ~phase:End_step () in
  I.set_life t Seat_0 1;
  ignore (put t Seat_0 ~keywords:[ Lifelink ] 5 5 "Rumbling Slum" : Cr_object.t);
  at_priority t Upkeep;
  settle t;
  [%test_eq: int list] [ 4 ] (gains t Seat_0);
  [%test_eq: int list] [ 4; 39; 39; 39 ] (List.map (I.seats t) ~f:(I.life t))
;;

let%test_unit "CR 608.2c, 702.2, 702.15. Two damage instructions in one spell stay separate" =
  let probe = Cr_rules_test.mk_card ~types:[ Sorcery ] "Two waves" in
  let def =
    { (Cr_card_dsl.lookup probe) with
      extra_keywords = [ Lifelink; Deathtouch ]
    ; spell =
        Resolve
          (Core
             (Sequence
                [ Deal_damage_each
                    { players = None; objects = Some (Has_type Creature); amount = Const 1 }
                ; Deal_damage_each
                    { players = None; objects = Some (Has_type Creature); amount = Const 1 }
                ]))
    }
  in
  let t = engine ~extra_defs:(String.Map.singleton probe.name def) () in
  let a = put t Seat_0 1 5 "Ally"
  and b = put t Seat_1 1 5 "Guard" in
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 probe);
  settle t;
  (* Both creatures remain for the second instruction, then die to deathtouch. *)
  [%test_eq: int list] [ 2; 2 ] (gains t Seat_0);
  [%test_eq: Zone.t * Zone.t] (Graveyard, Graveyard) (a.zone, b.zone)
;;
