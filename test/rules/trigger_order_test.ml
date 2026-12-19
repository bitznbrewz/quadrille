open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let cast_strix t seat =
  let strix = I.put_in_hand t ~owner:seat (card "Baleful Strix") in
  I.add_mana t seat (Color U) 1;
  I.add_mana t seat (Color B) 1;
  cast t seat strix;
  until t (fun () -> Zone.equal strix.zone Battlefield)
;;

let order_prompt expected = function
  | ( seat
    , (Action.Prompt_kind.Choose_options
         { header; min_choices = 2; max_choices = 2; options } as prompt) ) ->
    [%test_eq: Seat.t] expected seat;
    [%test_eq: int] 2 (List.length options);
    assert (String.is_substring header ~substring:"bottom");
    assert (String.is_substring header ~substring:"top");
    prompt, options
  | seat, prompt ->
    raise_s
      [%message "Missing trigger order" (seat : Seat.t) (prompt : Action.Prompt_kind.t)]
;;

let index options name =
  List.findi_exn options ~f:(fun _ text -> String.is_substring text ~substring:name)
  |> fst
;;

let submit t seat options ~bottom =
  let i = index options bottom in
  act t seat (Choose_option_indices [ i; 1 - i ])
;;

let%test_unit "CR 603.3b. Both Strix and Soul Warden orders are legal, with exactly one \
               resolution each"
  =
  List.iter [ false; true ] ~f:(fun warden_first ->
    let t = engine () in
    let warden = I.put_on_battlefield t ~owner:Seat_0 (card "Soul Warden") in
    let before = List.length (I.hand t Seat_0) in
    let prompt, options = order_prompt Seat_0 (cast_strix t Seat_0) in
    let label = List.nth_exn options (index options "Soul Warden") in
    assert (
      String.is_substring
        label
        ~substring:(sprintf "#%d" (Ids.Card_instance_id.to_int warden.id)));
    List.iter
      [ Seat.Seat_1, [ 1; 0 ]
      ; Seat_0, [ 1 ]
      ; Seat_0, [ 0; 0 ]
      ; Seat_0, [ 1; 2 ]
      ; Seat_0, [ 0; 1; 2 ]
      ]
      ~f:(fun (seat, indices) ->
        assert (
          Result.is_error (Cr_engine.apply_action t seat (Choose_option_indices indices)));
        [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_0, prompt) (decision t);
        assert (List.is_empty (I.stack_entries t));
        [%test_eq: int] before (List.length (I.hand t Seat_0)));
    let gain = "Soul Warden gain 1"
    and draw = "Baleful Strix ETB" in
    let top, bottom = if warden_first then gain, draw else draw, gain in
    submit t Seat_0 options ~bottom;
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    [%test_eq: string list] [ top; bottom ] (I.stack_labels t);
    (match until t (fun () -> List.length (I.stack_entries t) = 1) with
     | Seat_0, Priority _ -> ()
     | _ -> failwith "missing priority after first trigger");
    [%test_eq: int] (if warden_first then 41 else 40) (I.life t Seat_0);
    [%test_eq: int]
      (if warden_first then before else before + 1)
      (List.length (I.hand t Seat_0));
    settle t;
    [%test_eq: int] 41 (I.life t Seat_0);
    [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0)))
;;

let%test_unit "CR 603.3b. A single trigger needs no decision" =
  let t = engine () in
  match cast_strix t Seat_0 with
  | Seat_0, Priority _ ->
    [%test_eq: string list] [ "Baleful Strix ETB" ] (I.stack_labels t);
    settle t
  | _ -> failwith "single trigger should already be on the stack"
;;

let%test_unit "CR 603.3b and 704.5a. Ordering Zedruu and Arena at one life determines \
               survival"
  =
  List.iter [ true; false ] ~f:(fun survive ->
    let t = engine ~phase:Untap () in
    I.set_life t Seat_0 1;
    ignore
      (I.put_on_battlefield t ~owner:Seat_0 (card "Zedruu the Greathearted")
       : Cr_object.t);
    ignore
      (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Phyrexian Arena")
       : Cr_object.t);
    ignore
      (I.put_on_battlefield t ~owner:Seat_0 ~controller:Seat_2 (card "Sol Ring")
       : Cr_object.t);
    let _, options = order_prompt Seat_0 (decision t) in
    submit t Seat_0 options ~bottom:(if survive then "Phyrexian Arena" else "Zedruu");
    settle t;
    [%test_eq: bool] survive (I.is_alive t Seat_0);
    if survive then [%test_eq: int] 1 (I.life t Seat_0))
;;

let%test_unit "CR 603.3b. Finish targeting in APNAP order, then stack the ward it caused" =
  let name = "Mark" in
  let trigger =
    Ability_target_test.trigger
      name
      (Cr_card_dsl.Trigger_event.enters (And [ Has_type Creature; Not Self ]))
      (Core (Sequence [ Require_target (`Creature Object_filter.Any); Draw (Controller, Const 1) ]))
  in
  let t = engine ~active:Seat_2 ~extra_defs:(String.Map.singleton name trigger) () in
  ignore
    (I.put_on_battlefield
       t
       ~owner:Seat_2
       (Cr_rules_test.mk_card ~power:1 ~toughness:1 name)
     : Cr_object.t);
  let ghyrson = I.put_on_battlefield t ~owner:Seat_0 (card "Ghyrson Starn, Kelermorph") in
  List.iter [ "Authority of the Consuls"; "Soul Warden" ] ~f:(fun n ->
    ignore (I.put_on_battlefield t ~owner:Seat_0 (card n) : Cr_object.t));
  let _, options = order_prompt Seat_2 (cast_strix t Seat_2) in
  submit t Seat_2 options ~bottom:name;
  (match decision t with
   | Seat_2, Choose_options { header; options; min_choices = 1; max_choices = 1 } ->
     assert (String.is_substring header ~substring:name);
     [%test_eq: string list] [ name ] (I.stack_labels t);
     act t Seat_2 (Choose_option_indices [ index options "Ghyrson" ])
   | _ -> failwith "target must be chosen before another trigger is placed");
  let _, options = order_prompt Seat_0 (decision t) in
  [%test_eq: string list] [ "Baleful Strix ETB"; name ] (I.stack_labels t);
  [%test_eq: Action.Target.t option]
    (Some (Permanent ghyrson.id))
    (List.last_exn (I.stack_entries t)).target;
  submit t Seat_0 options ~bottom:"Soul Warden";
  ignore (priority t Seat_2 : Action.Legal_choice.t list);
  match I.stack_labels t with
  | ward :: rest ->
    assert (String.is_substring ward ~substring:"Ward");
    [%test_eq: string list]
      [ "Authority of the Consuls gain 1"
      ; "Soul Warden gain 1"
      ; "Baleful Strix ETB"
      ; name
      ]
      rest
  | [] -> failwith "missing ward"
;;

(* Historian's Boon, ce1e6ae2-78c1-4bc6-bb73-bb025dd67a90. Only the second clause belongs
   to this test definition. Its trigger is placed after every player's normal triggers,
   even the next player's. *)
let%test_unit "CR 603.3b. The Great Work's final chapter triggers the second APNAP pass" =
  let name = "Historian's Boon" in
  let token =
    { Cr_card_dsl.Token_spec.bird_2_2 with
      name = "Angel Token"
    ; subtypes = [ Creature_type "Angel" ]
    ; colors = [ W ]
    ; power = Some 4
    ; toughness = Some 4
    ; keywords = [ Flying; Vigilance ]
    }
  in
  let def =
    Ability_target_test.trigger
      name
      (Cr_card_dsl.Trigger_event.Final_chapter You)
      (Core (Create_token { who = Controller; tokens = `Batch [ token ]; count = Const 1 }))
  in
  let def = { def with coverage = Partial "Omits the enchantment entry trigger" } in
  List.iter [ 2; 3 ] ~f:(fun chapter ->
    let t = engine ~extra_defs:(String.Map.singleton name def) () in
    ignore (I.put_on_battlefield t ~owner:Seat_0 (from_catalog name) : Cr_object.t);
    let saga = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Urabrask") in
    Audit_scenario.set_reverse_face saga;
    saga.last_lore <- chapter - 1;
    Cr_object.add_counters saga (Generic "Lore") chapter;
    let shooter =
      I.put_on_battlefield t ~owner:Seat_1 ~tapped:true (card "Goblin Sharpshooter")
    in
    let victim = I.put_on_battlefield t ~owner:Seat_2 (card "Soul Warden") in
    victim.damage_marked <- 1;
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    let normal =
      [ "Goblin Sharpshooter untap"; sprintf "The Great Work — chapter %d" chapter ]
    in
    [%test_eq: string list]
      (if chapter = 3 then name :: normal else normal)
      (I.stack_labels t);
    settle t;
    assert (not shooter.tapped);
    let angels =
      List.filter (I.battlefield t) ~f:(fun (o : Cr_object.t) ->
        String.equal (Cr_object.physical_name o) token.name)
    in
    match chapter, angels with
    | 2, [] -> ()
    | 3, [ angel ] ->
      assert (
        Evaluated_characteristics.has_keyword
          (I.evaluated_object t angel.id |> Option.value_exn)
          Vigilance)
    | _ -> failwith "The Angel belongs to the final chapter only")
;;

let%test_unit "CR 603.3b. Final chapter listeners go above every ordinary trigger and below the \
               ward they cause"
  =
  let listener name body =
    name, Ability_target_test.trigger name (Cr_card_dsl.Trigger_event.Final_chapter You) body
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ listener
          "Observer"
          (Core
             (Sequence
                [ Require_target (`Creature Object_filter.Any); Draw (Controller, Const 1) ]))
      ; listener "Listener" (Core (Draw (Controller, Const 1)))
      ]
  in
  let t = engine ~extra_defs () in
  let creature name =
    I.put_on_battlefield t ~owner:Seat_0 (Cr_rules_test.mk_card ~power:1 ~toughness:3 name)
  in
  List.iter [ "Observer"; "Listener" ] ~f:(fun name -> ignore (creature name : Cr_object.t));
  ignore (I.put_on_battlefield t ~owner:Seat_1 (card "Ghyrson Starn, Kelermorph") : Cr_object.t);
  ignore (I.put_on_battlefield t ~owner:Seat_2 (card "Goblin Sharpshooter") : Cr_object.t);
  (* A second controller has an ordinary trigger waiting at the same check. *)
  (creature "Dying").damage_marked <- 3;
  let work =
    I.put_on_battlefield t ~owner:Seat_0 (Cr_rules_test.mk_card ~types:[ Enchantment ] "Urabrask")
  in
  Audit_scenario.set_reverse_face work;
  work.last_lore <- 2;
  Cr_object.add_counters work (Generic "Lore") 3;
  let _, options = order_prompt Seat_0 (decision t) in
  let ordinary = [ "Goblin Sharpshooter untap"; "The Great Work — chapter 3" ] in
  [%test_eq: string list] ordinary (I.stack_labels t);
  submit t Seat_0 options ~bottom:"Observer";
  (match decision t with
   | Seat_0, Choose_options { options; min_choices = 1; max_choices = 1; _ } ->
     [%test_eq: string list] ("Observer" :: ordinary) (I.stack_labels t);
     act t Seat_0 (Choose_option_indices [ index options "Ghyrson" ])
   | _ -> failwith "Missing Observer target");
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  match I.stack_labels t with
  | ward :: rest ->
    assert (String.is_substring ward ~substring:"Ward");
    [%test_eq: string list] ("Listener" :: "Observer" :: ordinary) rest
  | [] -> failwith "Missing ward"
;;
