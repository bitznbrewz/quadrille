open! Core
open Quadrille_table

let make_card ?(type_line = "Creature — Bear") ?(mana_cost = "{1}{G}") name =
  Card_ref.simple ~type_line ~mana_cost name
;;

let apply_exn state ~actor cmd =
  match State.apply state ~actor cmd with
  | Ok (s, logs) -> s, logs
  | Error err -> failwithf "apply failed: %s" (Error.to_string_hum err) ()
;;

let hist_apply_exn hist ~actor cmd =
  match History.apply hist ~actor cmd with
  | Ok (h, logs) -> h, logs
  | Error err -> failwithf "History.apply failed: %s" (Error.to_string_hum err) ()
;;

let%expect_test "priority and stack sequences: response on top of response + empty-stack step advance" =
  let s =
    State.create ~seed:100 ~player_names:[ "Alice"; "Bob"; "Cara" ] |> Or_error.ok_exn
  in
  let bear = make_card ~type_line:"Creature — Bear" "Grizzly Bears" in
  let bolt = make_card ~type_line:"Instant" "Lightning Bolt" in
  let counter = make_card ~type_line:"Instant" "Counterspell" in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = []
         ; mainboard = [ bear ]
         ; shuffle_and_draw_opening = false
         })
  in
  let s, _ =
    apply_exn
      s
      ~actor:1
      (Command.Load_deck
         { commanders = []
         ; mainboard = [ bolt ]
         ; shuffle_and_draw_opening = false
         })
  in
  let s, _ =
    apply_exn
      s
      ~actor:2
      (Command.Load_deck
         { commanders = []
         ; mainboard = [ counter ]
         ; shuffle_and_draw_opening = false
         })
  in
  let s, _ = apply_exn s ~actor:0 (Command.Draw { seat = 0; count = 1 }) in
  let s, _ = apply_exn s ~actor:1 (Command.Draw { seat = 1; count = 1 }) in
  let s, _ = apply_exn s ~actor:2 (Command.Draw { seat = 2; count = 1 }) in
  let bear_id = (State.objects_in_zone s (Zone.Hand 0) |> List.hd_exn).id in
  let bolt_id = (State.objects_in_zone s (Zone.Hand 1) |> List.hd_exn).id in
  let counter_id = (State.objects_in_zone s (Zone.Hand 2) |> List.hd_exn).id in
  (* Alice casts Grizzly Bears -> priority resets to Alice *)
  let s, _ = apply_exn s ~actor:0 (Command.Cast { object_id = bear_id; targets = [] }) in
  printf "after_cast_bear: stack=%d priority=%s\n"
    (List.length s.stack)
    (Option.value_map s.priority ~default:"none" ~f:Int.to_string);
  (* Alice passes -> priority goes to Bob *)
  let s, _ = apply_exn s ~actor:0 Command.Pass_priority in
  printf "after_alice_pass: priority=%s\n"
    (Option.value_map s.priority ~default:"none" ~f:Int.to_string);
  (* Bob responds with Lightning Bolt on top -> passes reset, priority goes to Bob *)
  let s, _ = apply_exn s ~actor:1 (Command.Cast { object_id = bolt_id; targets = [] }) in
  printf "after_bob_bolt: stack=%d priority=%s passed=%d\n"
    (List.length s.stack)
    (Option.value_map s.priority ~default:"none" ~f:Int.to_string)
    (List.length s.passed_seats);
  (* Bob passes -> Cara gets priority -> Cara responds with Counterspell + a trigger placeholder *)
  let s, _ = apply_exn s ~actor:1 Command.Pass_priority in
  let s, _ = apply_exn s ~actor:2 (Command.Cast { object_id = counter_id; targets = [] }) in
  let s, _ =
    apply_exn
      s
      ~actor:2
      (Command.Add_stack_placeholder
         { label = "Rhystic Study trigger"; source_object_id = None; targets = [] })
  in
  printf "after_cara_responses: stack=%d priority=%s\n"
    (List.length s.stack)
    (Option.value_map s.priority ~default:"none" ~f:Int.to_string);
  (* All three pass in turn order starting from Cara (2 -> 0 -> 1) -> top placeholder resolves *)
  let s, _ = apply_exn s ~actor:2 Command.Pass_priority in
  let s, _ = apply_exn s ~actor:0 Command.Pass_priority in
  let s, logs = apply_exn s ~actor:1 Command.Pass_priority in
  printf "resolve_1: stack=%d priority=%s last=%s\n"
    (List.length s.stack)
    (Option.value_map s.priority ~default:"none" ~f:Int.to_string)
    (List.last_exn logs).public_text;
  (* Active player (Alice=0) has priority now; 0 -> 1 -> 2 pass -> Counterspell resolves to Cara's GY *)
  let s, _ = apply_exn s ~actor:0 Command.Pass_priority in
  let s, _ = apply_exn s ~actor:1 Command.Pass_priority in
  let s, logs = apply_exn s ~actor:2 Command.Pass_priority in
  printf "resolve_2: stack=%d cara_gy=%d last=%s\n"
    (List.length s.stack)
    (List.length (State.objects_in_zone s (Zone.Graveyard 2)))
    (List.last_exn logs).public_text;
  (* 0 -> 1 -> 2 pass -> Lightning Bolt resolves to Bob's GY *)
  let s, _ = apply_exn s ~actor:0 Command.Pass_priority in
  let s, _ = apply_exn s ~actor:1 Command.Pass_priority in
  let s, logs = apply_exn s ~actor:2 Command.Pass_priority in
  printf "resolve_3: stack=%d bob_gy=%d last=%s\n"
    (List.length s.stack)
    (List.length (State.objects_in_zone s (Zone.Graveyard 1)))
    (List.last_exn logs).public_text;
  (* 0 -> 1 -> 2 pass -> Grizzly Bears resolves to Alice's battlefield *)
  let s, _ = apply_exn s ~actor:0 Command.Pass_priority in
  let s, _ = apply_exn s ~actor:1 Command.Pass_priority in
  let s, logs = apply_exn s ~actor:2 Command.Pass_priority in
  printf "resolve_4: stack=%d alice_bf=%d last=%s\n"
    (List.length s.stack)
    (List.length (State.objects_in_zone s (Zone.Battlefield 0)))
    (List.last_exn logs).public_text;
  (* Stack is now empty in First_main. All 3 pass -> advances to Beginning_of_combat *)
  let s, _ = apply_exn s ~actor:0 Command.Pass_priority in
  let s, _ = apply_exn s ~actor:1 Command.Pass_priority in
  let s, _ = apply_exn s ~actor:2 Command.Pass_priority in
  printf "after_empty_pass: step=%s priority=%s\n"
    (Step.to_string s.step)
    (Option.value_map s.priority ~default:"none" ~f:Int.to_string);
  (* Bob says "Hold on, I have a response!" -> reopens Main 1 with priority on Bob *)
  let s, logs = apply_exn s ~actor:1 Command.Reopen_priority in
  printf "after_reopen: step=%s priority=%s msg=%s\n"
    (Step.to_string s.step)
    (Option.value_map s.priority ~default:"none" ~f:Int.to_string)
    (List.last_exn logs).public_text;
  [%expect
    {|
    after_cast_bear: stack=1 priority=0
    after_alice_pass: priority=1
    after_bob_bolt: stack=2 priority=1 passed=0
    after_cara_responses: stack=4 priority=2
    resolve_1: stack=3 priority=0 last=Stack: 'Rhystic Study trigger' resolves.
    resolve_2: stack=2 cara_gy=1 last=Stack: Counterspell resolves to Cara's graveyard.
    resolve_3: stack=1 bob_gy=1 last=Stack: Lightning Bolt resolves to Bob's graveyard.
    resolve_4: stack=0 alice_bf=1 last=Stack: Grizzly Bears resolves to Alice's battlefield.
    after_empty_pass: step=Begin Combat priority=0
    after_reopen: step=Main 1 priority=1 msg=Bob says: Hold on, I have a response! Priority reopened (reopened Main 1).
    |}]
;;

let%expect_test "turn-based actions: automatic untap (respecting does_not_untap) and automatic draw" =
  let s =
    State.create ~seed:7 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn
  in
  let s, _ =
    apply_exn
      s
      ~actor:1
      (Command.Load_deck
         { commanders = []
         ; mainboard =
             [ make_card ~type_line:"Artifact" "Mana Vault"
             ; make_card ~type_line:"Land" "Island"
             ; make_card ~type_line:"Instant" "Opt"
             ]
         ; shuffle_and_draw_opening = false
         })
  in
  (* Put Mana Vault and Island on Bob's battlefield tapped; mark Mana Vault does_not_untap *)
  let s, _ =
    apply_exn
      s
      ~actor:1
      (Command.Move_from_library
         { seat = 1
         ; index = 0
         ; destination = Zone_destination.Battlefield { seat = 1; position = None }
         ; face_down = None
         })
  in
  let s, _ =
    apply_exn
      s
      ~actor:1
      (Command.Move_from_library
         { seat = 1
         ; index = 0
         ; destination = Zone_destination.Battlefield { seat = 1; position = None }
         ; face_down = None
         })
  in
  let bf = State.objects_in_zone s (Zone.Battlefield 1) in
  let vault = List.find_exn bf ~f:(fun o -> String.equal o.card.name "Mana Vault") in
  let island = List.find_exn bf ~f:(fun o -> String.equal o.card.name "Island") in
  let s, _ = apply_exn s ~actor:1 (Command.Tap { object_id = vault.id }) in
  let s, _ = apply_exn s ~actor:1 (Command.Tap { object_id = island.id }) in
  let s, _ =
    apply_exn
      s
      ~actor:1
      (Command.Set_does_not_untap { object_id = vault.id; does_not_untap = true })
  in
  (* End Alice's turn -> enters Bob's Untap (untaps Island, keeps Vault tapped) -> Upkeep *)
  let s, _ = apply_exn s ~actor:0 Command.End_turn in
  let vault_after = State.find_object s vault.id |> Option.value_exn in
  let island_after = State.find_object s island.id |> Option.value_exn in
  printf "turn=%d active=%d step=%s vault_tapped=%b island_tapped=%b bob_hand=%d\n"
    s.turn_number
    s.active_player
    (Step.to_string s.step)
    vault_after.tapped
    island_after.tapped
    (List.length (State.objects_in_zone s (Zone.Hand 1)));
  (* Advance to Draw step -> Bob automatically draws Opt *)
  let s, _ = apply_exn s ~actor:1 Command.Next_step in
  let drawn = State.objects_in_zone s (Zone.Hand 1) |> List.map ~f:(fun o -> o.card.name) in
  printf "draw_step: step=%s bob_hand=%s\n"
    (Step.to_string s.step)
    (String.concat ~sep:"," drawn);
  [%expect
    {|
    turn=2 active=1 step=Upkeep vault_tapped=true island_tapped=false bob_hand=0
    draw_step: step=Draw bob_hand=Opt
    |}]
;;

let%expect_test "auto-pass modes: Until_stack_changes, Until_end_of_turn, Until_my_next_turn, and opponent-stack interrupt" =
  let s =
    State.create ~seed:55 ~player_names:[ "Alice"; "Bob"; "Cara" ] |> Or_error.ok_exn
  in
  (* 1. Until_stack_changes: Bob & Cara auto-pass -> Alice's single pass advances step *)
  let s1, _ =
    apply_exn s ~actor:1 (Command.Set_auto_pass { mode = Auto_pass.Until_stack_changes })
  in
  let s1, _ =
    apply_exn s1 ~actor:2 (Command.Set_auto_pass { mode = Auto_pass.Until_stack_changes })
  in
  let s1, _ = apply_exn s1 ~actor:0 Command.Pass_priority in
  printf "case1_step=%s priority=%s\n"
    (Step.to_string s1.step)
    (Option.value_map s1.priority ~default:"none" ~f:Int.to_string);
  (* Alice adds placeholder to stack -> interrupts Bob & Cara's auto-pass *)
  let s1, _ =
    apply_exn
      s1
      ~actor:0
      (Command.Add_stack_placeholder
         { label = "Combat trigger"; source_object_id = None; targets = [] })
  in
  let bob_ap = (State.find_player s1 1 |> Option.value_exn).auto_pass in
  let cara_ap = (State.find_player s1 2 |> Option.value_exn).auto_pass in
  printf "after_opp_stack: bob_ap=%s cara_ap=%s\n"
    (Auto_pass.to_string bob_ap)
    (Auto_pass.to_string cara_ap);
  (* 2. Until_end_of_turn: all 3 set Until_end_of_turn -> advances to Cleanup, resets to Off, stops at Turn 2 Upkeep *)
  let s2, _ =
    apply_exn s ~actor:1 (Command.Set_auto_pass { mode = Auto_pass.Until_end_of_turn })
  in
  let s2, _ =
    apply_exn s2 ~actor:2 (Command.Set_auto_pass { mode = Auto_pass.Until_end_of_turn })
  in
  let s2, _ =
    apply_exn s2 ~actor:0 (Command.Set_auto_pass { mode = Auto_pass.Until_end_of_turn })
  in
  let aps =
    List.map s2.players ~f:(fun p -> Auto_pass.to_string p.auto_pass)
    |> String.concat ~sep:","
  in
  printf "case2_eot: turn=%d active=%d step=%s priority=%s aps=%s\n"
    s2.turn_number
    s2.active_player
    (Step.to_string s2.step)
    (Option.value_map s2.priority ~default:"none" ~f:Int.to_string)
    aps;
  (* 3. Until_my_next_turn: Bob sets Until_my_next_turn on Alice's turn; stays active through Alice's turn and resets on Bob's turn *)
  let s3, _ =
    apply_exn s ~actor:1 (Command.Set_auto_pass { mode = Auto_pass.Until_my_next_turn })
  in
  let s3, _ =
    apply_exn s3 ~actor:2 (Command.Set_auto_pass { mode = Auto_pass.Until_end_of_turn })
  in
  let s3, _ =
    apply_exn s3 ~actor:0 (Command.Set_auto_pass { mode = Auto_pass.Until_end_of_turn })
  in
  let bob_ap3 = (State.find_player s3 1 |> Option.value_exn).auto_pass in
  printf "case3_my_turn: turn=%d active=%d step=%s bob_ap=%s\n"
    s3.turn_number
    s3.active_player
    (Step.to_string s3.step)
    (Auto_pass.to_string bob_ap3);
  (* 4. Opponent adding to stack cancels Until_my_next_turn too *)
  let s4, _ =
    apply_exn s ~actor:2 (Command.Set_auto_pass { mode = Auto_pass.Until_my_next_turn })
  in
  let s4, _ =
    apply_exn
      s4
      ~actor:0
      (Command.Add_stack_placeholder
         { label = "Sol Ring tap"; source_object_id = None; targets = [] })
  in
  let cara_ap4 = (State.find_player s4 2 |> Option.value_exn).auto_pass in
  printf "case4_interrupt_my_turn: cara_ap=%s\n" (Auto_pass.to_string cara_ap4);
  [%expect
    {|
    case1_step=Begin Combat priority=0
    after_opp_stack: bob_ap=Off cara_ap=Off
    case2_eot: turn=2 active=1 step=Upkeep priority=1 aps=Off,Off,Off
    case3_my_turn: turn=2 active=1 step=Upkeep bob_ap=Off
    case4_interrupt_my_turn: cara_ap=Off
    |}]
;;

let%expect_test "undo restores exact prior state including RNG, and publicly notes hidden-info peeks" =
  let s0 = State.create ~seed:999 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
  let h0 = History.create s0 in
  let h1, _ =
    hist_apply_exn
      h0
      ~actor:0
      (Command.Load_deck
         { commanders = []
         ; mainboard =
             [ make_card "Card A"; make_card "Card B"; make_card "Card C" ]
         ; shuffle_and_draw_opening = false
         })
  in
  let state_before_roll = History.state h1 in
  (* Roll d20, undo, roll d20 again -> MUST yield identical roll and state *)
  let h2, roll_logs_1 = hist_apply_exn h1 ~actor:0 (Command.Roll_die { sides = 20 }) in
  let h3, _ = hist_apply_exn h2 ~actor:1 Command.Undo in
  printf "exact_state_equal_after_undo=%b\n"
    (State.equal state_before_roll (History.state h3));
  let _h4, roll_logs_2 = hist_apply_exn h3 ~actor:0 (Command.Roll_die { sides = 20 }) in
  printf "roll1=%s\nroll2=%s\n"
    (List.hd_exn roll_logs_1).public_text
    (List.hd_exn roll_logs_2).public_text;
  (* Draw a card (shows hidden info to Alice), then undo -> log publicly records hidden info exposure *)
  let state_before_draw = History.state h3 in
  let h_draw, _ = hist_apply_exn h3 ~actor:0 (Command.Draw { seat = 0; count = 1 }) in
  let h_undone, undo_logs = hist_apply_exn h_draw ~actor:0 Command.Undo in
  printf "state_equal_after_draw_undo=%b\n"
    (State.equal state_before_draw (History.state h_undone));
  printf "undo_log=%s\n" (List.hd_exn undo_logs).public_text;
  (* Look at top 2, then undo -> log publicly records hidden info exposure *)
  let h_look, _ = hist_apply_exn h_undone ~actor:0 (Command.Look_top_library { count = 2 }) in
  let _h_look_undo, look_undo_logs = hist_apply_exn h_look ~actor:1 Command.Undo in
  printf "look_undo_log=%s\n" (List.hd_exn look_undo_logs).public_text;
  [%expect
    {|
    exact_state_equal_after_undo=true
    roll1=Alice rolls a d20: 9.
    roll2=Alice rolls a d20: 9.
    state_equal_after_draw_undo=true
    undo_log=Alice undid Alice's action (draw 1). [NOTE: undone action had shown hidden information to Alice]
    look_undo_log=Bob undid Alice's action (look at top 2 of library). [NOTE: undone action had shown hidden information to Alice]
    |}]
;;

let%expect_test "deterministic shuffles from seed and fresh library IDs on shuffle" =
  let cards = List.init 15 ~f:(fun i -> make_card (sprintf "Card_%02d" i)) in
  let run_shuffle seed =
    let s = State.create ~seed ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
    let s, _ =
      apply_exn
        s
        ~actor:0
        (Command.Load_deck { commanders = []; mainboard = cards; shuffle_and_draw_opening = false })
    in
    let ids_before =
      State.objects_in_zone s (Zone.Library 0) |> List.map ~f:(fun o -> o.id)
    in
    let s, _ = apply_exn s ~actor:0 (Command.Shuffle { seat = 0 }) in
    let lib_after = State.objects_in_zone s (Zone.Library 0) in
    let ids_after = List.map lib_after ~f:(fun o -> o.id) in
    let names_after = List.map lib_after ~f:(fun o -> o.card.name) in
    let overlap =
      Set.inter (Int.Set.of_list ids_before) (Int.Set.of_list ids_after) |> Set.length
    in
    names_after, overlap
  in
  let order_a1, overlap_a = run_shuffle 42 in
  let order_a2, _ = run_shuffle 42 in
  let order_b, _ = run_shuffle 43 in
  printf "same_seed_equal=%b\n" (List.equal String.equal order_a1 order_a2);
  printf "diff_seed_diff=%b\n" (not (List.equal String.equal order_a1 order_b));
  printf "shuffle_id_overlap=%d\n" overlap_a;
  [%expect
    {|
    same_seed_equal=true
    diff_seed_diff=true
    shuffle_id_overlap=0
    |}]
;;

let%expect_test "permissions: cross-seat public actions logged with actor; hidden zones strictly protected" =
  let s = State.create ~seed:12 ~player_names:[ "Alice"; "Bob"; "Cara" ] |> Or_error.ok_exn in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = [ make_card ~type_line:"Legendary Creature" "Aesi" ]
         ; mainboard = [ make_card "Secret Hand Card"; make_card "Morph Card" ]
         ; shuffle_and_draw_opening = false
         })
  in
  let s, _ = apply_exn s ~actor:0 (Command.Draw { seat = 0; count = 2 }) in
  let hand_objs = State.objects_in_zone s (Zone.Hand 0) in
  let secret_id = (List.find_exn hand_objs ~f:(fun o -> String.equal o.card.name "Secret Hand Card")).id in
  let morph_id = (List.find_exn hand_objs ~f:(fun o -> String.equal o.card.name "Morph Card")).id in
  (* Alice puts Morph Card onto battlefield face-down, and Aesi onto battlefield face-up *)
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_object
         { object_id = morph_id
         ; destination = Zone_destination.Battlefield { seat = 0; position = None }
         ; face_down = Some true
         })
  in
  let aesi_id = (State.objects_in_zone s (Zone.Command 0) |> List.hd_exn).id in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_object
         { object_id = aesi_id
         ; destination = Zone_destination.Battlefield { seat = 0; position = None }
         ; face_down = None
         })
  in
  let morph_bf =
    State.objects_in_zone s (Zone.Battlefield 0)
    |> List.find_exn ~f:(fun o -> o.face_down)
  in
  (* Bob CAN tap Alice's public permanent Aesi; log clearly says Bob did it *)
  let s, logs = apply_exn s ~actor:1 (Command.Tap { object_id = aesi_id }) in
  printf "public_cross_seat=%s\n" (List.hd_exn logs).public_text;
  (* Bob CANNOT draw from Alice's library *)
  printf "bob_draw_alice=%b\n"
    (Result.is_error (State.apply s ~actor:1 (Command.Draw { seat = 0; count = 1 })));
  (* Bob CANNOT move a card from Alice's hand *)
  printf "bob_move_alice_hand=%b\n"
    (Result.is_error
       (State.apply
          s
          ~actor:1
          (Command.Move_object
             { object_id = secret_id
             ; destination = Zone_destination.Graveyard 0
             ; face_down = None
             })));
  (* Bob CANNOT turn Alice's face-down morph face-up *)
  printf "bob_flip_alice_morph=%b\n"
    (Result.is_error
       (State.apply
          s
          ~actor:1
          (Command.Set_face_down { object_id = morph_bf.id; face_down = false })));
  (* Bob CANNOT copy Alice's face-down morph *)
  printf "bob_copy_alice_morph=%b\n"
    (Result.is_error
       (State.apply s ~actor:1 (Command.Copy_object { object_id = morph_bf.id; position = None })));
  (* Alice reveals Secret Hand Card to Bob ONLY -> Bob sees it, Cara & Spectator do NOT *)
  let s, rev_logs =
    apply_exn
      s
      ~actor:0
      (Command.Reveal_objects
         { object_ids = [ secret_id ]; audience = Reveal_audience.Seats [ 1 ] })
  in
  let log_entry = List.hd_exn rev_logs in
  printf "rev_log_bob=%s\n" (Log_entry.for_viewer log_entry (Viewer.Seat 1)).text;
  printf "rev_log_cara=%s\n" (Log_entry.for_viewer log_entry (Viewer.Seat 2)).text;
  let bob_view = View.for_viewer s (Viewer.Seat 1) in
  let cara_view = View.for_viewer s (Viewer.Seat 2) in
  let spec_view = View.for_viewer s Viewer.Spectator in
  let alice_from_bob = List.nth_exn bob_view.players 0 in
  let alice_from_cara = List.nth_exn cara_view.players 0 in
  let alice_from_spec = List.nth_exn spec_view.players 0 in
  printf "bob_sees_revealed=%d cara_sees_revealed=%d spec_sees_revealed=%d\n"
    (List.length alice_from_bob.revealed_hand_cards)
    (List.length alice_from_cara.revealed_hand_cards)
    (List.length alice_from_spec.revealed_hand_cards);
  [%expect
    {|
    public_cross_seat=Bob taps Aesi (Alice's).
    bob_draw_alice=true
    bob_move_alice_hand=true
    bob_flip_alice_morph=true
    bob_copy_alice_morph=true
    rev_log_bob=Alice reveals Secret Hand Card to Bob.
    rev_log_cara=Alice reveals 1 card to Bob.
    bob_sees_revealed=1 cara_sees_revealed=0 spec_sees_revealed=0
    |}]
;;

(* Helper to extract every integer value under key "id" in a JSON tree,
   excluding stack item IDs if needed. Actually, let's collect all Visible_object IDs
   directly from the typed View.t AND also scan raw JSON for any leaked hidden card names! *)
let collect_visible_object_ids (v : View.t) : Int.Set.t =
  let from_player (p : View.Player_view.t) =
    List.concat [ p.hand; p.battlefield; p.graveyard; p.exile; p.command ]
    |> List.map ~f:(fun (o : View.Visible_object.t) -> o.id)
  in
  let from_stack =
    List.filter_map v.stack ~f:(fun (item : View.Visible_stack_item.t) ->
      match item.kind with
      | Stack_item_kind.Card cid -> Some cid
      | Placeholder _ -> None)
  in
  let from_arrows =
    List.concat_map v.arrows ~f:(fun a ->
      let s =
        match a.source with
        | Arrow_source.Object oid -> [ oid ]
        | Stack_item _ -> []
      in
      let t =
        match a.target with
        | Target.Object oid -> [ oid ]
        | Player _ -> []
      in
      s @ t)
  in
  Int.Set.of_list (List.concat_map v.players ~f:from_player @ from_stack @ from_arrows @ v.castable_ids)
;;

let%expect_test "hidden-information property test: long random command sequence never leaks hidden names or hidden object IDs" =
  let init_state =
    State.create ~seed:2026 ~player_names:[ "P0"; "P1"; "P2"; "P3" ] |> Or_error.ok_exn
  in
  let hist = ref (History.create init_state) in
  (* Give each of the 4 seats 25 uniquely named cards (100 unique names total) *)
  for seat = 0 to 3 do
    let commander =
      make_card ~type_line:"Legendary Creature" (sprintf "UNIQUE_CMDR_S%d" seat)
    in
    let mainboard =
      List.init 24 ~f:(fun i ->
        let type_line =
          match i mod 4 with
          | 0 -> "Basic Land"
          | 1 -> "Creature — Elf"
          | 2 -> "Instant"
          | _ -> "Artifact"
        in
        make_card ~type_line (sprintf "UNIQUE_CARD_S%d_%02d" seat i))
    in
    let h, _ =
      hist_apply_exn
        !hist
        ~actor:seat
        (Command.Load_deck { commanders = [ commander ]; mainboard; shuffle_and_draw_opening = true })
    in
    hist := h
  done;
  (* Track all object IDs ever seen along the current timeline (popping on Undo)
     to prove that entering a hidden zone or shuffling ALWAYS mints a brand-new ID
     that has never been used anywhere earlier on the timeline. *)
  let initial_ids =
    (History.state !hist).objects |> List.map ~f:(fun o -> o.id) |> Int.Set.of_list
  in
  let id_timeline_stack = ref [ initial_ids ] in
  let check_fresh_hidden_ids ~(prev_state : State.t) (st : State.t) ~(was_undo : bool) =
    if was_undo
    then (
      match !id_timeline_stack with
      | _ :: (_ :: _ as rest) -> id_timeline_stack := rest
      | _ -> ())
    else (
      let prev_seen = List.hd_exn !id_timeline_stack in
      let prev_hidden_ids =
        List.filter_map prev_state.objects ~f:(fun o ->
          if Zone.is_hidden o.zone then Some (o.id, o.zone) else None)
        |> Int.Map.of_alist_exn
      in
      let next_seen =
        List.fold st.objects ~init:prev_seen ~f:(fun acc o ->
          if Zone.is_hidden o.zone
          then (
            (* If this object was NOT already in the same hidden zone with the same id,
               its id MUST be strictly brand-new (never in prev_seen)! *)
            match Map.find prev_hidden_ids o.id with
            | Some prev_z when Zone.equal prev_z o.zone -> acc
            | _ ->
              assert (not (Set.mem prev_seen o.id));
              Set.add acc o.id)
          else Set.add acc o.id)
      in
      id_timeline_stack := next_seen :: !id_timeline_stack)
  in
  let viewers =
    [ Viewer.Seat 0; Viewer.Seat 1; Viewer.Seat 2; Viewer.Seat 3; Viewer.Spectator ]
  in
  let hidden_cards_for (st : State.t) (viewer : Viewer.t) : Table_object.t list =
    List.filter st.objects ~f:(fun obj ->
      match obj.zone with
      | Zone.Library owner ->
        (match viewer with
         | Viewer.Seat s when s = owner ->
           (match List.find st.library_views ~f:(fun lv -> lv.seat = s) with
            | None -> true
            | Some { count = None; _ } -> false
            | Some { count = Some n; _ } ->
              let lib = State.objects_in_zone st (Zone.Library s) in
              let visible_slice = List.take lib n in
              not (List.exists visible_slice ~f:(fun x -> x.id = obj.id)))
         | _ -> true)
      | Zone.Hand owner ->
        (match viewer with
         | Viewer.Seat s when s = owner -> false
         | _ -> not (Table_object.is_revealed_to obj viewer))
      | Zone.Battlefield _ | Zone.Graveyard _ | Zone.Exile _ | Zone.Command _ | Zone.Stack ->
        if obj.face_down
        then (
          match viewer with
          | Viewer.Seat s when s = obj.controller -> false
          | _ -> not (Table_object.is_revealed_to obj viewer))
        else false)
  in
  let hidden_zone_ids_for (st : State.t) (viewer : Viewer.t) : Int.Set.t =
    List.filter_map st.objects ~f:(fun obj ->
      match obj.zone with
      | Zone.Library _ -> Some obj.id (* Library object IDs are NEVER exposed to anyone *)
      | Zone.Hand owner ->
        (match viewer with
         | Viewer.Seat s when s = owner -> None
         | _ -> Some obj.id)
      | _ -> None)
    |> Int.Set.of_list
  in
  let verify_invariants ~(prev_state : State.t) (st : State.t) (new_logs : Log_entry.t list) =
    List.iter viewers ~f:(fun viewer ->
      let view = View.for_viewer st viewer in
      let view_json = View.yojson_of_t view |> Yojson.Safe.to_string in
      let new_logs_json =
        List.map new_logs ~f:(fun l ->
          Log_entry.for_viewer l viewer |> Visible_log_entry.yojson_of_t)
        |> fun xs -> Yojson.Safe.to_string (`List xs)
      in
      let hidden_now = hidden_cards_for st viewer in
      let hidden_before_names =
        hidden_cards_for prev_state viewer
        |> List.map ~f:(fun o -> o.card.name)
        |> String.Set.of_list
      in
      List.iter hidden_now ~f:(fun obj ->
        let name = obj.card.name in
        if String.is_substring view_json ~substring:name
        then
          failwithf
            "HIDDEN LEAK IN VIEW for %s: card %s in zone %s appeared in view JSON!"
            (Sexp.to_string (Viewer.sexp_of_t viewer))
            name
            (Zone.to_string obj.zone)
            ();
        if Set.mem hidden_before_names name && String.is_substring new_logs_json ~substring:name
        then
          failwithf
            "HIDDEN LEAK IN LOG for %s: card %s in zone %s appeared in new log JSON: %s"
            (Sexp.to_string (Viewer.sexp_of_t viewer))
            name
            (Zone.to_string obj.zone)
            new_logs_json
            ());
      let exposed_ids = collect_visible_object_ids view in
      let forbidden_ids = hidden_zone_ids_for st viewer in
      let leaked_ids = Set.inter exposed_ids forbidden_ids in
      if not (Set.is_empty leaked_ids)
      then
        failwithf
          "HIDDEN ZONE OBJECT ID LEAK for %s: ids=%s"
          (Sexp.to_string (Viewer.sexp_of_t viewer))
          (Sexp.to_string (Int.Set.sexp_of_t leaked_ids))
          ())
  in
  (* Verify initial state *)
  verify_invariants ~prev_state:(History.state !hist) (History.state !hist) [];
  (* Deterministic pseudo-random driver for 400 commands *)
  let driver_rng = ref (Rng.create ~seed:1337) in
  let rand bound =
    let v, r = Rng.next_int !driver_rng ~bound in
    driver_rng := r;
    v
  in
  let succeeded = ref 0 in
  let rejected = ref 0 in
  for _step = 1 to 400 do
    let st = History.state !hist in
    let actor = rand 4 in
    let hand = State.objects_in_zone st (Zone.Hand actor) in
    let bf = State.objects_in_zone st (Zone.Battlefield actor) in
    let all_objs = st.objects in
    let pick_opt lst =
      if List.is_empty lst then None else Some (List.nth_exn lst (rand (List.length lst)))
    in
    let cmd =
      match rand 22 with
      | 0 -> Command.Draw { seat = actor; count = 1 }
      | 1 -> Command.Shuffle { seat = rand 4 }
      | 2 -> Command.Mill { seat = rand 4; count = 1 + rand 2 }
      | 3 -> Command.Look_top_library { count = 1 + rand 4 }
      | 4 -> Command.Search_library
      | 5 -> Command.Close_library_view
      | 6 ->
        (match pick_opt hand with
         | Some o ->
           Command.Move_object
             { object_id = o.id
             ; destination = Zone_destination.Battlefield { seat = actor; position = None }
             ; face_down = Some (rand 2 = 0)
             }
         | None -> Command.Pass_priority)
      | 7 ->
        (match pick_opt hand with
         | Some o ->
           let audience =
             if rand 2 = 0
             then Reveal_audience.Seats [ (actor + 1) mod 4 ]
             else Reveal_audience.Everyone
           in
           Command.Reveal_objects { object_ids = [ o.id ]; audience }
         | None -> Command.Pass_priority)
      | 8 ->
        (match pick_opt hand with
         | Some o ->
           Command.Move_object
             { object_id = o.id
             ; destination = Zone_destination.Library_top actor
             ; face_down = None
             }
         | None -> Command.Pass_priority)
      | 9 ->
        (match pick_opt bf with
         | Some o ->
           Command.Move_object
             { object_id = o.id
             ; destination = Zone_destination.Hand actor
             ; face_down = None
             }
         | None -> Command.Pass_priority)
      | 10 ->
        (match pick_opt bf with
         | Some o -> Command.Set_face_down { object_id = o.id; face_down = not o.face_down }
         | None -> Command.Pass_priority)
      | 11 ->
        (match pick_opt hand with
         | Some o -> Command.Cast { object_id = o.id; targets = [] }
         | None -> Command.Pass_priority)
      | 12 -> Command.Pass_priority
      | 13 -> Command.Next_step
      | 14 ->
        (* Intentionally attempt cross-seat operations on random objects to verify permissions hold *)
        (match pick_opt all_objs with
         | Some o ->
           Command.Move_object
             { object_id = o.id
             ; destination = Zone_destination.Graveyard o.owner
             ; face_down = None
             }
         | None -> Command.Pass_priority)
      | 15 ->
        (match pick_opt all_objs with
         | Some o -> Command.Set_face_down { object_id = o.id; face_down = false }
         | None -> Command.Pass_priority)
      | 16 ->
        (match pick_opt bf with
         | Some o -> Command.Tap { object_id = o.id }
         | None -> Command.Pass_priority)
      | 17 -> Command.Mulligan { free = true }
      | 18 -> Command.Roll_die { sides = 20 }
      | 19 ->
        if rand 3 = 0 then Command.Undo else Command.Pass_priority
      | 20 ->
        Command.Move_from_library
          { seat = actor
          ; index = 0
          ; destination = Zone_destination.Battlefield { seat = actor; position = None }
          ; face_down = Some true
          }
      | _ ->
        Command.Reveal_hand { audience = Reveal_audience.Seats [ (actor + 2) mod 4 ] }
    in
    let was_undo =
      match cmd with
      | Command.Undo -> true
      | _ -> false
    in
    match History.apply !hist ~actor cmd with
    | Error _ -> incr rejected
    | Ok (h', new_logs) ->
      incr succeeded;
      hist := h';
      check_fresh_hidden_ids ~prev_state:st (History.state h') ~was_undo;
      verify_invariants ~prev_state:st (History.state h') new_logs
  done;
  printf "property_test_ok=true commands_run=400 succeeded_gt_250=%b rejected_gt_0=%b\n"
    (!succeeded > 250)
    (!rejected > 0);
  [%expect {| property_test_ok=true commands_run=400 succeeded_gt_250=true rejected_gt_0=true |}]
;;

let%expect_test "M4 soft assistance: castable hand/commander hints via Quadrille_core.Mana and non-blocking life/commander alerts" =
  let s = State.create ~seed:77 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
  let forest =
    Card_ref.simple ~type_line:"Basic Land — Forest" ~oracle_text:"({T}: Add {G}.)" "Forest"
  in
  let sol_ring =
    Card_ref.simple ~type_line:"Artifact" ~mana_cost:"{1}" ~oracle_text:"{T}: Add {C}{C}." "Sol Ring"
  in
  let bear =
    Card_ref.simple ~type_line:"Creature — Bear" ~mana_cost:"{1}{G}" "Grizzly Bears"
  in
  let counterspell =
    Card_ref.simple ~type_line:"Instant" ~mana_cost:"{U}{U}" "Counterspell"
  in
  let cmdr =
    Card_ref.simple ~type_line:"Legendary Creature" ~mana_cost:"{2}{G}" "Azusa"
  in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = [ cmdr ]
         ; mainboard = [ forest; sol_ring; bear; counterspell ]
         ; shuffle_and_draw_opening = false
         })
  in
  (* Put Forest and Sol Ring onto battlefield; draw Grizzly Bears and Counterspell *)
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_from_library
         { seat = 0
         ; index = 0
         ; destination = Zone_destination.Battlefield { seat = 0; position = None }
         ; face_down = None
         })
  in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_from_library
         { seat = 0
         ; index = 0
         ; destination = Zone_destination.Battlefield { seat = 0; position = None }
         ; face_down = None
         })
  in
  let s, _ = apply_exn s ~actor:0 (Command.Draw { seat = 0; count = 2 }) in
  let v_alice = View.for_viewer s (Viewer.Seat 0) in
  let v_bob = View.for_viewer s (Viewer.Seat 1) in
  let hand_names_castable =
    List.filter_map (List.nth_exn v_alice.players 0).hand ~f:(fun o ->
      if List.mem v_alice.castable_ids o.id ~equal:Int.equal
      then Option.map o.card ~f:(fun c -> c.name)
      else None)
  in
  let cmd_castable_before_tax =
    let cid = (List.hd_exn (List.nth_exn v_alice.players 0).command).id in
    List.mem v_alice.castable_ids cid ~equal:Int.equal
  in
  (* With 1 prior commander cast (+2 tax -> needs {4}{G}), 3 mana ({G}{C}{C}) is no longer enough *)
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Adjust_commander_casts { seat = 0; commander_name = "Azusa"; delta = 1 })
  in
  let v_alice_taxed = View.for_viewer s (Viewer.Seat 0) in
  let cmd_castable_after_tax =
    let cid = (List.hd_exn (List.nth_exn v_alice_taxed.players 0).command).id in
    List.mem v_alice_taxed.castable_ids cid ~equal:Int.equal
  in
  (* Trigger non-blocking alerts at 0 life and 21 commander damage, and verify player can still act! *)
  let s, _ = apply_exn s ~actor:1 (Command.Set_life { seat = 1; life = 0 }) in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Adjust_commander_damage
         { target_seat = 0
         ; source_seat = 1
         ; commander_name = "Prosper"
         ; delta = 21
         ; also_adjust_life = false
         })
  in
  let s, _ = apply_exn s ~actor:1 Command.Pass_priority in
  let v_alerts = View.for_viewer s Viewer.Spectator in
  printf "alice_hand_castable=%s bob_castable_count=%d\n"
    (String.concat ~sep:"," hand_names_castable)
    (List.length v_bob.castable_ids);
  printf "cmd_castable: before_tax=%b after_tax=%b\n"
    cmd_castable_before_tax
    cmd_castable_after_tax;
  List.iter v_alerts.alerts ~f:(fun a -> printf "alert: %s\n" a);
  [%expect
    {|
    alice_hand_castable=Grizzly Bears bob_castable_count=0
    cmd_castable: before_tax=true after_tax=false
    alert: Alice has taken 21 commander damage from Prosper (21+).
    alert: Bob is at 0 life.
    |}]
;;
