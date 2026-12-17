open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

(* Grapeshot ebd2d760-5ad8-4027-b124-171822f3edfe. *)
let shot = "Grapeshot"
let storm = "Grapeshot (Storm)"
let copy = "Grapeshot (Storm copy)"
let hand t seat name = I.put_in_hand t ~owner:seat (from_catalog name)
let labels t expected = [%test_eq: string list] expected (I.stack_labels t)

let prepare ?(prior = 1) () =
  let t = engine () in
  let bolt = hand t Seat_0 shot in
  let spells = List.init prior ~f:(fun _ -> hand t Seat_0 "Lightning Bolt") in
  I.add_mana t Seat_0 (Color R) (2 + prior);
  List.iter spells ~f:(fun spell ->
    cast t Seat_0 ~target:(Player Seat_3) spell;
    settle t);
  I.set_phase t ~active:Seat_0 Precombat_main;
  t, bolt
;;

let pick t name =
  match until t (fun () -> false) with
  | Seat_0, Choose_options { header; min_choices = 1; max_choices = 1; options } ->
    assert (String.is_substring header ~substring:copy);
    let i = Trigger_order_test.index options name in
    act t Seat_0 (Choose_option_indices [ i ])
  | _, prompt -> raise_s [%message "Expected copy target" (prompt : Action.Prompt_kind.t)]
;;

let%test_unit "CR 702.40a. Storm triggers even with no previous spells, no copies" =
  let t, spell = prepare ~prior:0 () in
  cast t Seat_0 ~target:(Player Seat_1) spell;
  labels t [ storm; shot ];
  settle t;
  [%test_eq: int] 39 (I.life t Seat_1)
;;

let%test_unit "CR 702.40a, 704.5d. Spent Treasure disappears before priority over Storm" =
  let t = engine () in
  let spell = hand t Seat_0 shot in
  let bolt = hand t Seat_0 "Lightning Bolt" in
  let vault = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Treasure Vault") in
  I.add_mana t Seat_0 Colorless 2;
  Cr_rules_test.Activation_test.activate t vault "Create X Treasure";
  Cr_rules_test.Activation_test.choose t [ "X = 1" ];
  settle t;
  let treasure = List.find_exn (I.battlefield t) ~f:(fun o -> o.is_token) in
  I.add_mana t Seat_0 (Color R) 2;
  I.set_phase t ~active:Seat_0 Precombat_main;
  cast t Seat_0 ~target:(Player Seat_3) bolt;
  settle t;
  cast t Seat_0 ~target:(Player Seat_1) spell;
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  [%test_eq: Zone.t] Outside_game treasure.zone;
  labels t [ storm; shot ];
  pick t "Seat_2";
  labels t [ copy; shot ];
  settle t;
  [%test_eq: int] 39 (I.life t Seat_1);
  [%test_eq: int] 39 (I.life t Seat_2)
;;

let%test_unit "CR 113.7a. Countering the original does not counter Storm or add another \
               copy"
  =
  let t, spell = prepare () in
  let counter = hand t Seat_1 "Counterspell" in
  I.add_mana t Seat_1 (Color U) 2;
  cast t Seat_0 ~target:(Player Seat_1) spell;
  let trigger, original =
    match I.stack_entries t with
    | [ a; b ] -> a.stack_id, b.stack_id
    | _ -> failwith "Missing storm ability"
  in
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  pass t Seat_0;
  assert (
    Option.is_none (cast_index ~target:(Stack_item trigger) (priority t Seat_1) counter));
  cast t Seat_1 ~target:(Stack_item original) counter;
  pick t "Seat_2";
  labels t [ copy ];
  [%test_eq: Zone.t] Graveyard spell.zone;
  settle t;
  [%test_eq: int] 40 (I.life t Seat_1);
  [%test_eq: int] 39 (I.life t Seat_2);
  [%test_eq: Zone.t] Graveyard spell.zone
;;

let%test_unit "CR 707.10c. Leave a departed target unchanged or choose a legal new one" =
  List.iter [ false; true ] ~f:(fun keep ->
    let t, spell = prepare () in
    let victim = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Grizzly Bears") in
    let bounce = hand t Seat_1 "Boomerang" in
    I.add_mana t Seat_1 (Color U) 2;
    cast t Seat_0 ~target:(Permanent victim.id) spell;
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    pass t Seat_0;
    cast t Seat_1 ~target:(Permanent victim.id) bounce;
    pick t (if keep then "Keep" else "Seat_2");
    [%test_eq: Zone.t] Hand victim.zone;
    labels t [ copy; shot ];
    settle t;
    [%test_eq: int] (if keep then 40 else 39) (I.life t Seat_2))
;;

let%test_unit "CR 707.10. Copy choices are independent, copies are not cast" =
  let t, spell = prepare ~prior:2 () in
  cast t Seat_0 ~target:(Player Seat_1) spell;
  labels t [ storm; shot ];
  pick t "Seat_2";
  pick t "Seat_3";
  labels t [ copy; copy; shot ];
  settle t;
  [%test_eq: int] 39 (I.life t Seat_1);
  [%test_eq: int] 39 (I.life t Seat_2);
  [%test_eq: int] 33 (I.life t Seat_3);
  [%test_eq: int]
    3
    (List.count (Cr_engine.events t) ~f:(fun e ->
       match e.payload with
       | Spell_cast _ -> true
       | _ -> false))
;;

let%test_unit "CR 603.3b. Cast magecraft and Storm can be ordered before copy magecraft" =
  let t, spell = prepare () in
  ignore
    (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Storm-Kiln Artist")
     : Cr_object.t);
  cast t Seat_0 ~target:(Player Seat_1) spell;
  let _, options = Trigger_order_test.order_prompt Seat_0 (decision t) in
  Trigger_order_test.submit t Seat_0 options ~bottom:"Artist";
  labels t [ storm; "Storm-Kiln Artist Treasure"; shot ];
  pick t "Seat_1";
  labels t [ "Storm-Kiln Artist Treasure"; copy; "Storm-Kiln Artist Treasure"; shot ];
  settle t;
  [%test_eq: int] 2 (List.count (I.battlefield t) ~f:(fun o -> o.is_token));
  [%test_eq: int] 38 (I.life t Seat_1)
;;

let%test_unit "CR 702.21a. A copy targeting Ghyrson gets its own ward trigger" =
  let t, spell = prepare () in
  let ghyrson = I.put_on_battlefield t ~owner:Seat_1 (card "Ghyrson Starn, Kelermorph") in
  cast t Seat_0 ~target:(Player Seat_2) spell;
  pick t "Ghyrson";
  labels t [ "Ghyrson Starn, Kelermorph Ward {2}"; copy; shot ];
  settle t;
  [%test_eq: int] 0 ghyrson.damage_marked;
  [%test_eq: int] 39 (I.life t Seat_2)
;;

let%test_unit "CR 707.10c. Keep a redirected target after it leaves play" =
  let t, spell = prepare () in
  let victim = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Grizzly Bears") in
  let trick = hand t Seat_0 "Untimely Malfunction" in
  let bounce = hand t Seat_0 "Boomerang" in
  let counter = hand t Seat_0 "Counterspell" in
  I.add_mana t Seat_0 (Color R) 2;
  I.add_mana t Seat_0 (Color U) 6;
  cast t Seat_0 ~target:(Player Seat_1) spell;
  let sid = (List.last_exn (I.stack_entries t)).stack_id in
  cast t Seat_0 trick;
  Cr_rules_test.Activation_test.choose t [ "Redirect" ];
  (match until t (fun () -> false) with
   | Seat_0, Choose_options { options; _ } ->
     act
       t
       Seat_0
       (Choose_option_indices [ Trigger_order_test.index options "Grizzly Bears" ])
   | _ -> failwith "Missing redirect choice");
  cast t Seat_0 ~target:(Permanent victim.id) bounce;
  ignore (until t (fun () -> Zone.equal victim.zone Hand) : Seat.t * Action.Prompt_kind.t);
  cast t Seat_0 ~target:(Stack_item sid) counter;
  pick t "Keep";
  labels t [ copy ];
  settle t;
  [%test_eq: int] 40 (I.life t Seat_1)
;;

let stack t seat =
  List.map (Cr_engine.project_for_seat t seat).stack ~f:(fun o -> o.card_name)
;;

let choose t name = Cr_rules_test.Activation_test.choose t [ name ]

let redirect_case index =
  let t, spell = prepare ~prior:2 () in
  let trick = hand t Seat_0 "Untimely Malfunction" in
  I.add_mana t Seat_0 (Color R) 2;
  cast t Seat_0 spell ~target:(Player Seat_1);
  pick t "Seat_2";
  pick t "Seat_3";
  labels t [ copy; copy; shot ];
  cast t Seat_0 trick;
  choose t "Redirect";
  let opts =
    match decision t with
    | Seat_0, Choose_options { options; _ } -> options
    | _, p -> raise_s [%message "Missing selected mode" (p : Action.Prompt_kind.t)]
  in
  act t Seat_0 (Choose_option_indices [ index ]);
  ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
  choose t "Seat_0";
  settle t;
  Cr_engine.invariant t;
  [%test_eq: int] 39 (I.life t Seat_0);
  [%test_eq: int] (if index = 2 then 40 else 39) (I.life t Seat_1);
  [%test_eq: int] (if index = 1 then 40 else 39) (I.life t Seat_2);
  [%test_eq: int] (if index = 0 then 34 else 33) (I.life t Seat_3);
  opts
;;

let%test_unit "Redirecting the top copy, lower copy or original changes exactly that \
               spell."
  =
  List.iter [ 0; 1; 2 ] ~f:(fun i -> ignore (redirect_case i : string list))
;;

let%test_unit "Untimely Malfunction can distinguish two different copied spells by label."
  =
  let opts = redirect_case 0 in
  assert (not (List.contains_dup opts ~compare:String.compare));
  assert (String.is_substring (List.nth_exn opts 0) ~substring:"Seat_3");
  assert (String.is_substring (List.nth_exn opts 1) ~substring:"Seat_2")
;;

let%test_unit "CR 405.2 and 608.2n. The first copy is above the resolving Storm ability \
               while choosing the second."
  =
  let t, spell = prepare ~prior:2 () in
  cast t Seat_0 spell ~target:(Player Seat_1);
  labels t [ storm; shot ];
  pick t "Seat_2";
  let a = stack t Seat_0
  and b = stack t Seat_1 in
  let before = decision t in
  assert (Result.is_error (Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 0 ])));
  assert (
    Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 999 ])));
  [%test_eq: Seat.t * Action.Prompt_kind.t] before (decision t);
  [%test_eq: string list] a (stack t Seat_0);
  pick t "Seat_3";
  labels t [ copy; copy; shot ];
  settle t;
  [%test_eq: int] 39 (I.life t Seat_1);
  [%test_eq: int] 39 (I.life t Seat_2);
  [%test_eq: int] 33 (I.life t Seat_3);
  [%test_eq: string list] a b;
  [%test_eq: string list] [ copy; storm; shot ] a
;;

let go t seat =
  let rec f n =
    if n = 0
    then failwith "Missing priority"
    else (
      match decision t with
      | s, Priority _ when Seat.equal s seat -> ()
      | s, Priority _ ->
        pass t s;
        f (n - 1)
      | _, p -> raise_s [%message "Prompt" (p : Action.Prompt_kind.t)])
  in
  f 4
;;

let seq e = Ids.Event_seq.to_int (e : Event.t).seq

let as_seq t f =
  List.find_map_exn (Cr_engine.events t) ~f:(fun e ->
    Option.some_if (f e.payload) (seq e))
;;

let when_cast t who name =
  as_seq t (function
    | Spell_cast { seat; card_name; _ } ->
      Seat.equal seat who && String.equal name card_name
    | _ -> false)
;;

let cancel t seat response id =
  go t seat;
  cast t seat response ~target:(Stack_item id)
;;

let top t = (List.hd_exn (I.stack_entries t)).stack_id
let bottom t = (List.last_exn (I.stack_entries t)).stack_id

let fresh t seat =
  I.add_mana t seat (Color U) 2;
  hand t seat "Counterspell"
;;

let check t =
  Cr_engine.invariant t;
  I.check_hidden_info_invariant t
;;

let verdict ~created_seq ~max_seq deeds =
  let module L = Table_talk.Social_ledger in
  let d : Table_talk.Deal_entry.t =
    { proposer = Seat_0
    ; counterparty = Seat_1
    ; kind = Truce
    ; summary = "no attacks"
    ; turn_made = 1
    ; expires_turn = 3
    ; status = Active
    ; created_seq
    }
  in
  let ledger = L.record_deal (L.empty ~self:Seat_0) d in
  let _, results =
    L.reconcile_with_deeds ledger ~self:Seat_0 ~current_turn:1 ~max_seq ~deeds
  in
  match results with
  | [] -> Table_talk.Deal_status.Active
  | (d, _, _) :: _ -> d.status
;;

let checkpoint t =
  let tr = Event.Deed_tracker.create () in
  let before, _ = Event.Deed_tracker.advance tr (Cr_engine.events t) in
  ( before
  , fun () ->
      let max_seq, deeds = Event.Deed_tracker.advance tr (Cr_engine.events t) in
      [%test_eq: int * Table_talk.Public_deed.t list]
        (max_seq, deeds)
        (Event.extract_public_deeds_since ~after_seq:before (Cr_engine.events t));
      max_seq, deeds )
;;

let sink t seat =
  I.add_mana t seat (Color U) 3;
  hand t seat "Sink into Stupor"
;;

let stamp deeds actor victim name =
  List.find_map_exn deeds ~f:(function
    | Table_talk.Public_deed.Countered_spell { seq; actor = a; victim = v; card_name }
      when Seat.equal a actor && Seat.equal v victim && String.equal card_name name ->
      Some seq
    | _ -> None)
;;

let ward_countered_probe ?(bounce = false) counter_seat =
  let t, spell = prepare () in
  ignore
    (I.put_on_battlefield t ~owner:Seat_1 (card "Ghyrson Starn, Kelermorph")
     : Cr_object.t);
  let missed = fresh t counter_seat in
  let reply = if bounce then sink t Seat_2 else fresh t Seat_2 in
  cast t Seat_0 spell ~target:(Player Seat_3);
  cancel t counter_seat missed (bottom t);
  let old = when_cast t counter_seat "Counterspell" in
  cancel t Seat_2 reply (top t);
  pick t "Ghyrson";
  labels t [ "Ghyrson Starn, Kelermorph Ward {2}"; copy; shot ];
  [%test_eq: Zone.t] (if bounce then Hand else Graveyard) missed.zone;
  let before, resume = checkpoint t in
  settle t;
  check t;
  let ward =
    as_seq t (function
      | Stack_countered_with_source { card_name; countered_by = Seat_1; _ } ->
        String.equal card_name copy
      | _ -> false)
  in
  let max_seq, deeds = resume () in
  let stamped = stamp deeds Seat_1 Seat_0 copy in
  [%test_eq: Table_talk.Deal_status.t] Broken (verdict ~created_seq:before ~max_seq deeds);
  assert (old < before && before < ward);
  [%test_eq: int] 36 (I.life t Seat_3);
  [%test_eq: int] ward stamped
;;

let%test_unit "Ward deed uses own fallback when a different player's attempted counter \
               was itself countered"
  =
  ward_countered_probe Seat_3
;;

let%test_unit "Ward deed must not borrow the failed counter cast sequence from the same \
               seat"
  =
  ward_countered_probe Seat_1
;;

let%test_unit "Returning the counterspell to hand cannot backdate Ward on a copy" =
  ward_countered_probe ~bounce:true Seat_1
;;

let%test_unit "A live counter on the original and Ward on a copy are distinct attempts" =
  let t, spell = prepare () in
  ignore
    (I.put_on_battlefield t ~owner:Seat_1 (card "Ghyrson Starn, Kelermorph")
     : Cr_object.t);
  let trick = hand t Seat_0 "Untimely Malfunction" in
  let counter = fresh t Seat_1 in
  I.add_mana t Seat_0 (Color R) 2;
  cast t Seat_0 spell ~target:(Player Seat_3);
  pick t "Seat_2";
  cancel t Seat_1 counter (bottom t);
  let original_attempt = when_cast t Seat_1 "Counterspell" in
  go t Seat_0;
  cast t Seat_0 trick;
  choose t "Redirect";
  choose t copy;
  ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
  choose t "Ghyrson";
  let before, resume = checkpoint t in
  settle t;
  check t;
  let instant name =
    as_seq t (function
      | Stack_countered_with_source { card_name; countered_by = Seat_1; _ } ->
        String.equal card_name name
      | _ -> false)
  in
  let ward = instant copy
  and countered = instant shot in
  let max_seq, deeds = resume () in
  let copy_stamp = stamp deeds Seat_1 Seat_0 copy
  and orig_stamp = stamp deeds Seat_1 Seat_0 shot in
  assert (original_attempt < before && before < ward && ward < countered);
  [%test_eq: Table_talk.Deal_status.t] Broken (verdict ~created_seq:before ~max_seq deeds);
  [%test_eq: int * int] (ward, original_attempt) (copy_stamp, orig_stamp)
;;

let%test_unit "Successful counter after a redirection keeps the cast timestamp" =
  let t = engine () in
  I.add_mana t Seat_0 (Color R) 4;
  let bolt () = hand t Seat_0 "Lightning Bolt" in
  let a = bolt ()
  and b = bolt () in
  let trick = hand t Seat_0 "Untimely Malfunction" in
  let counter = fresh t Seat_1 in
  cast t Seat_0 a ~target:(Player Seat_3);
  let first = top t in
  cast t Seat_0 b ~target:(Player Seat_2);
  cancel t Seat_1 counter (top t);
  let original_attempt = when_cast t Seat_1 "Counterspell" in
  go t Seat_0;
  cast t Seat_0 trick;
  choose t "Redirect";
  choose t "Counterspell";
  ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
  choose t ("Stack #" ^ Ids.Stack_item_id.to_string first);
  let before, resume = checkpoint t in
  settle t;
  check t;
  [%test_eq: int list] [ 40; 40; 37; 40 ] (List.map (I.seats t) ~f:(I.life t));
  let max_seq, deeds = resume () in
  let received = stamp deeds Seat_1 Seat_0 "Lightning Bolt" in
  [%test_eq: Table_talk.Deal_status.t] Active (verdict ~created_seq:before ~max_seq deeds);
  [%test_eq: int] original_attempt received
;;
