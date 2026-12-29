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
        | Player _ | Stack_item _ -> []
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
  let room_catalog = View.Card_catalog.create () in
  let unique_prefix = String.Search_pattern.create "UNIQUE_" in
  let index_unique_substrings text =
    let seen = String.Hash_set.create () in
    let len = String.length text in
    let rec scan pos =
      match String.Search_pattern.index unique_prefix ~pos ~in_:text with
      | None -> ()
      | Some idx ->
        if idx + 14 <= len && String.is_substring_at text ~pos:idx ~substring:"UNIQUE_CMDR_S"
        then Hash_set.add seen (String.sub text ~pos:idx ~len:14);
        if idx + 17 <= len && String.is_substring_at text ~pos:idx ~substring:"UNIQUE_CARD_S"
        then Hash_set.add seen (String.sub text ~pos:idx ~len:17);
        scan (idx + 1)
    in
    scan 0;
    seen
  in
  let contains_card_name ~indexed ~raw name =
    let nlen = String.length name in
    if (nlen = 14 && String.is_prefix name ~prefix:"UNIQUE_CMDR_S")
       || (nlen = 17 && String.is_prefix name ~prefix:"UNIQUE_CARD_S")
    then Hash_set.mem indexed name
    else String.is_substring raw ~substring:name
  in
  let verify_invariants
    ~(prev_state : State.t)
    (st : State.t)
    (new_logs : Log_entry.t list)
    (new_events : Table_event.t list)
    =
    List.iter viewers ~f:(fun viewer ->
      let view = View.for_viewer st viewer in
      let interned_view, catalog_entries =
        View.for_viewer_interned ~catalog:room_catalog st viewer
      in
      let view_json = View.yojson_of_t view |> Yojson.Safe.to_string in
      let interned_json = View.yojson_of_t interned_view |> Yojson.Safe.to_string in
      let catalog_json =
        `List (List.map catalog_entries ~f:Card_catalog_entry.yojson_of_t)
        |> Yojson.Safe.to_string
      in
      let redacted_events =
        List.map new_events ~f:(fun ev -> Table_event.for_viewer ev viewer)
      in
      let events_json =
        `List (List.map redacted_events ~f:Table_event.yojson_of_t)
        |> Yojson.Safe.to_string
      in
      let new_logs_json =
        List.map new_logs ~f:(fun l ->
          Log_entry.for_viewer l viewer |> Visible_log_entry.yojson_of_t)
        |> fun xs -> Yojson.Safe.to_string (`List xs)
      in
      (* Verify interned view has card=None on all Visible_objects and Visible_stack_items
         and every card_id referenced exists in catalog_entries *)
      let catalog_ids =
        List.map catalog_entries ~f:(fun e -> e.card_id) |> Int.Set.of_list
      in
      List.iter interned_view.players ~f:(fun p ->
        List.iter (List.concat [ p.hand; p.battlefield; p.graveyard; p.exile; p.command ]) ~f:(fun o ->
          assert (Option.is_none o.card);
          Option.iter o.card_id ~f:(fun cid -> assert (Set.mem catalog_ids cid))));
      List.iter interned_view.stack ~f:(fun item ->
        assert (Option.is_none item.card);
        Option.iter item.card_id ~f:(fun cid -> assert (Set.mem catalog_ids cid)));
      let hidden_now = hidden_cards_for st viewer in
      let hidden_before_names =
        hidden_cards_for prev_state viewer
        |> List.map ~f:(fun o -> o.card.name)
        |> String.Set.of_list
      in
      let view_names = index_unique_substrings view_json in
      let interned_names = index_unique_substrings interned_json in
      let catalog_names = index_unique_substrings catalog_json in
      let logs_names = index_unique_substrings new_logs_json in
      let events_names = index_unique_substrings events_json in
      List.iter hidden_now ~f:(fun obj ->
        let name = obj.card.name in
        if contains_card_name ~indexed:view_names ~raw:view_json name
           || contains_card_name ~indexed:interned_names ~raw:interned_json name
        then
          failwithf
            "HIDDEN LEAK IN VIEW for %s: card %s in zone %s appeared in view JSON!"
            (Sexp.to_string (Viewer.sexp_of_t viewer))
            name
            (Zone.to_string obj.zone)
            ();
        if contains_card_name ~indexed:catalog_names ~raw:catalog_json name
        then
          failwithf
            "HIDDEN LEAK IN CARD CATALOG for %s: card %s in zone %s appeared in catalog JSON!"
            (Sexp.to_string (Viewer.sexp_of_t viewer))
            name
            (Zone.to_string obj.zone)
            ();
        if Set.mem hidden_before_names name
           && (contains_card_name ~indexed:logs_names ~raw:new_logs_json name
               || contains_card_name ~indexed:events_names ~raw:events_json name)
        then
          failwithf
            "HIDDEN LEAK IN LOG/EVENTS for %s: card %s in zone %s appeared in log/events JSON!"
            (Sexp.to_string (Viewer.sexp_of_t viewer))
            name
            (Zone.to_string obj.zone)
            ());
      let exposed_ids = collect_visible_object_ids view in
      let event_exposed_ids =
        List.concat_map redacted_events ~f:(function
          | Table_event.Moved { object_id; old_object_id; _ } ->
            List.filter_opt [ object_id; old_object_id ]
          | Table_event.Tapped { object_id; _ }
          | Table_event.Counter_changed { object_id; _ } -> [ object_id ]
          | Table_event.Spell_cast { object_id; _ } -> Option.to_list object_id
          | Table_event.Token_created { object_ids; _ } -> object_ids
          | Table_event.Attackers_declared { attacker_ids; _ } -> attacker_ids
          | Table_event.Arrow_added { arrow } ->
            let s =
              match arrow.source with
              | Arrow_source.Object oid -> [ oid ]
              | Stack_item _ -> []
            in
            let t =
              match arrow.target with
              | Target.Object oid -> [ oid ]
              | Player _ | Stack_item _ -> []
            in
            s @ t
          | _ -> [])
        |> Int.Set.of_list
      in
      let forbidden_ids = hidden_zone_ids_for st viewer in
      let leaked_ids = Set.inter (Set.union exposed_ids event_exposed_ids) forbidden_ids in
      if not (Set.is_empty leaked_ids)
      then
        failwithf
          "HIDDEN ZONE OBJECT ID LEAK for %s: ids=%s"
          (Sexp.to_string (Viewer.sexp_of_t viewer))
          (Sexp.to_string (Int.Set.sexp_of_t leaked_ids))
          ())
  in
  (* Verify initial state *)
  verify_invariants ~prev_state:(History.state !hist) (History.state !hist) [] [];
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
    match History.apply_with_events !hist ~actor cmd with
    | Error _ -> incr rejected
    | Ok (h', new_logs, new_events) ->
      incr succeeded;
      hist := h';
      check_fresh_hidden_ids ~prev_state:st (History.state h') ~was_undo;
      verify_invariants ~prev_state:st (History.state h') new_logs new_events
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

let%expect_test "Move_position and Move_positions undo coalescing" =
  let s = State.create ~seed:11 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
  let h = History.create s in
  let h, _ =
    hist_apply_exn
      h
      ~actor:0
      (Command.Create_token
         { card = Card_ref.token ~name:"Soldier" (); count = 2; position = Some { x = 1.0; y = 1.0 } })
  in
  let bf = State.objects_in_zone (History.state h) (Zone.Battlefield 0) in
  let o1 = List.nth_exn bf 0 in
  let o2 = List.nth_exn bf 1 in
  let orig_pos1 = o1.position in
  let orig_pos2 = o2.position in
  let depth_before = History.undo_depth h in
  (* 5 consecutive Move_position drags by seat 0 on o1 -> should coalesce into 1 undo frame *)
  let h =
    List.fold [ 2.0; 3.0; 4.0; 5.0; 6.0 ] ~init:h ~f:(fun acc x ->
      fst (hist_apply_exn acc ~actor:0 (Command.Move_position { object_id = o1.id; position = { x; y = 1.5 } })))
  in
  let depth_after_5_drags = History.undo_depth h in
  let pos_after_drag = (State.find_object (History.state h) o1.id |> Option.value_exn).position in
  let h_undone, _ = hist_apply_exn h ~actor:0 Command.Undo in
  let pos_after_undo = (State.find_object (History.state h_undone) o1.id |> Option.value_exn).position in
  (* Different seat dragging same object pushes a new frame *)
  let h2, _ = hist_apply_exn h ~actor:1 (Command.Move_position { object_id = o1.id; position = { x = 7.0; y = 1.5 } }) in
  let depth_diff_seat = History.undo_depth h2 in
  (* Consecutive Move_positions on {o1, o2} by seat 0 coalesce into 1 frame and undo restores both *)
  let h3, _ =
    hist_apply_exn
      h_undone
      ~actor:0
      (Command.Move_positions { moves = [ o1.id, { x = 3.0; y = 0.5 }; o2.id, { x = 4.0; y = 0.5 } ] })
  in
  let h3, _ =
    hist_apply_exn
      h3
      ~actor:0
      (Command.Move_positions { moves = [ o2.id, { x = 9.0; y = 2.0 }; o1.id, { x = 8.0; y = 2.0 } ] })
  in
  let depth_after_multi = History.undo_depth h3 in
  let h3_undone, _ = hist_apply_exn h3 ~actor:0 Command.Undo in
  let o1_restored = (State.find_object (History.state h3_undone) o1.id |> Option.value_exn).position in
  let o2_restored = (State.find_object (History.state h3_undone) o2.id |> Option.value_exn).position in
  printf "depth_before=%d after_5_drags=%d drag_x=%.1f undo_restored=%b diff_seat_depth=%d\n"
    depth_before
    depth_after_5_drags
    pos_after_drag.x
    (Position.equal orig_pos1 pos_after_undo)
    depth_diff_seat;
  printf "multi_depth=%d multi_restored_both=%b\n"
    depth_after_multi
    (Position.equal orig_pos1 o1_restored && Position.equal orig_pos2 o2_restored);
  [%expect
    {|
    depth_before=1 after_5_drags=2 drag_x=6.0 undo_restored=true diff_seat_depth=3
    multi_depth=2 multi_restored_both=true
    |}]
;;

let%expect_test "Phase 2 board geometry, z_index, hand_index, Reorder_hand, Set_stack_count, Declare_attackers" =
  let s = State.create ~seed:22 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
  let land_card = make_card ~type_line:"Basic Land — Forest" "Forest" in
  let bear = make_card ~type_line:"Creature — Bear" "Grizzly Bears" in
  let angel =
    Card_ref.simple
      ~type_line:"Creature — Angel"
      ~oracle_text:"Flying, vigilance"
      ~power:"4"
      ~toughness:"4"
      "Serra Angel"
  in
  let bolt = make_card ~type_line:"Instant" "Lightning Bolt" in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = []
         ; mainboard = [ land_card; bear; angel; bolt ]
         ; shuffle_and_draw_opening = false
         })
  in
  let s, _ = apply_exn s ~actor:0 (Command.Draw { seat = 0; count = 4 }) in
  let hand0 = State.objects_in_zone s (Zone.Hand 0) in
  let init_hand_indices =
    List.map hand0 ~f:(fun o -> o.card.name, Option.value o.hand_index ~default:(-1))
  in
  (* Reorder hand: reverse order *)
  let rev_ids = List.rev_map hand0 ~f:(fun o -> o.id) in
  let s, _ = apply_exn s ~actor:0 (Command.Reorder_hand { order = rev_ids }) in
  let hand_reordered =
    State.objects_in_zone s (Zone.Hand 0)
    |> List.map ~f:(fun o -> o.card.name, Option.value o.hand_index ~default:(-1))
  in
  (* Foreign hand ID rejected *)
  let foreign_reorder_err =
    Result.is_error (State.apply s ~actor:1 (Command.Reorder_hand { order = rev_ids }))
  in
  (* Put Forest, Grizzly Bears, Serra Angel onto battlefield via auto-placement *)
  let find_hand name st =
    State.objects_in_zone st (Zone.Hand 0)
    |> List.find_exn ~f:(fun o -> String.equal o.card.name name)
  in
  let move_to_bf name st =
    let o = find_hand name st in
    fst
      (apply_exn
         st
         ~actor:0
         (Command.Move_object
            { object_id = o.id
            ; destination = Zone_destination.Battlefield { seat = 0; position = None }
            ; face_down = None
            }))
  in
  let s = s |> move_to_bf "Forest" |> move_to_bf "Grizzly Bears" |> move_to_bf "Serra Angel" in
  let bf = State.objects_in_zone s (Zone.Battlefield 0) in
  let find_bf name = List.find_exn bf ~f:(fun o -> String.equal o.card.name name) in
  let forest_o = find_bf "Forest" in
  let bear_o = find_bf "Grizzly Bears" in
  let angel_o = find_bf "Serra Angel" in
  let land_in_lane =
    Float.(forest_o.position.y >= 2.15 && forest_o.position.y <= 3.15)
  in
  let creatures_in_lane =
    Float.(bear_o.position.y >= 0.25 && bear_o.position.y <= 1.65)
    && Float.(angel_o.position.y >= 0.25 && angel_o.position.y <= 1.65)
  in
  let z_monotonic = forest_o.z_index < bear_o.z_index && bear_o.z_index < angel_o.z_index in
  (* Bring_to_front on Forest puts it above Serra Angel *)
  let s, _ = apply_exn s ~actor:0 (Command.Bring_to_front { object_id = forest_o.id }) in
  let forest_z_after = (State.find_object s forest_o.id |> Option.value_exn).z_index in
  let angel_z_after = (State.find_object s angel_o.id |> Option.value_exn).z_index in
  (* Move_position clamps to [0.0..11.2] x [0.0..3.4] *)
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_position { object_id = bear_o.id; position = { x = 99.0; y = -5.0 } })
  in
  let clamped_pos = (State.find_object s bear_o.id |> Option.value_exn).position in
  (* Create Treasure token and set stack_count = 5 *)
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Create_token { card = Card_ref.token ~name:"Treasure" (); count = 1; position = None })
  in
  let treasure =
    State.objects_in_zone s (Zone.Battlefield 0)
    |> List.find_exn ~f:(fun o -> String.equal o.card.name "Treasure")
  in
  let s, _ =
    apply_exn s ~actor:0 (Command.Set_stack_count { object_id = treasure.id; count = 5 })
  in
  let treasure_count = (State.find_object s treasure.id |> Option.value_exn).stack_count in
  let bad_stack_err =
    Result.is_error (State.apply s ~actor:0 (Command.Set_stack_count { object_id = treasure.id; count = 0 }))
  in
  (* Declare_attackers with Bear (no vigilance -> taps) and Serra Angel (vigilance -> stays untapped!) *)
  let s, atk_logs, atk_events =
    State.apply_with_events
      s
      ~actor:0
      (Command.Declare_attackers { attacker_ids = [ bear_o.id; angel_o.id ]; target_seat = 1 })
    |> Or_error.ok_exn
  in
  let bear_tapped = (State.find_object s bear_o.id |> Option.value_exn).tapped in
  let angel_tapped = (State.find_object s angel_o.id |> Option.value_exn).tapped in
  let atk_event_kinds =
    List.map atk_events ~f:(function
      | Table_event.Tapped { object_id; tapped; _ } -> sprintf "Tapped(%d,%b)" object_id tapped
      | Table_event.Arrow_added _ -> "Arrow_added"
      | Table_event.Attackers_declared { seat; attacker_ids; target_seat } ->
        sprintf "Attackers_declared(s=%d,n=%d,tgt=%d)" seat (List.length attacker_ids) target_seat
      | _ -> "Other")
  in
  printf "init_hand=%s\n"
    (List.map init_hand_indices ~f:(fun (n, i) -> sprintf "%s:%d" n i) |> String.concat ~sep:",");
  printf "reordered_hand=%s foreign_err=%b\n"
    (List.map hand_reordered ~f:(fun (n, i) -> sprintf "%s:%d" n i) |> String.concat ~sep:",")
    foreign_reorder_err;
  printf "lanes: land=%b creatures=%b z_mono=%b brought_front=%b\n"
    land_in_lane
    creatures_in_lane
    z_monotonic
    (forest_z_after > angel_z_after);
  printf "clamped=(%.1f,%.1f) stack_count=%d bad_stack_err=%b\n"
    clamped_pos.x
    clamped_pos.y
    treasure_count
    bad_stack_err;
  printf "attack: bear_tapped=%b angel_tapped=%b arrows=%d log=%s\n"
    bear_tapped
    angel_tapped
    (List.length s.arrows)
    (List.hd_exn atk_logs).public_text;
  printf "attack_events=%s\n" (String.concat ~sep:"," atk_event_kinds);
  [%expect
    {|
    init_hand=Forest:0,Grizzly Bears:1,Serra Angel:2,Lightning Bolt:3
    reordered_hand=Lightning Bolt:0,Serra Angel:1,Grizzly Bears:2,Forest:3 foreign_err=true
    lanes: land=true creatures=true z_mono=true brought_front=true
    clamped=(11.2,0.0) stack_count=5 bad_stack_err=true
    attack: bear_tapped=true angel_tapped=false arrows=2 log=Alice declares attackers at Bob: Grizzly Bears, Serra Angel.
    attack_events=Tapped(6,true),Arrow_added,Arrow_added,Attackers_declared(s=0,n=2,tgt=1)
    |}]
;;

let%expect_test "regression H1: non-controller Move_object on opponent face-down permanent blocks all theft/exposure vectors and leaks zero private logs" =
  let s = State.create ~seed:77 ~player_names:[ "Alice"; "Bob"; "Cara" ] |> Or_error.ok_exn in
  let secret = make_card ~type_line:"Creature — Shapeshifter" "Secret Morph" in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = []
         ; mainboard = [ secret; make_card "Extra Card" ]
         ; shuffle_and_draw_opening = false
         })
  in
  let s, _ = apply_exn s ~actor:0 (Command.Draw { seat = 0; count = 1 }) in
  let hand_id = (State.objects_in_zone s (Zone.Hand 0) |> List.hd_exn).id in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_object
         { object_id = hand_id
         ; destination = Zone_destination.Battlefield { seat = 0; position = Some { x = 1.0; y = 1.0 } }
         ; face_down = Some true
         })
  in
  let morph = State.objects_in_zone s (Zone.Battlefield 0) |> List.hd_exn in
  (* Blocked attack vectors by non-controller/non-owner Bob (actor=1): *)
  let try_bob dest face_down =
    Result.is_error
      (State.apply
         s
         ~actor:1
         (Command.Move_object { object_id = morph.id; destination = dest; face_down }))
  in
  let err_steal_hand = try_bob (Zone_destination.Hand 1) None in
  let err_steal_lib = try_bob (Zone_destination.Library_top 1) None in
  let err_steal_bf_fd =
    try_bob (Zone_destination.Battlefield { seat = 1; position = None }) (Some true)
  in
  let err_flip_owner_bf =
    try_bob (Zone_destination.Battlefield { seat = 0; position = None }) (Some false)
  in
  let err_gy_fd = try_bob (Zone_destination.Graveyard 0) (Some true) in
  let err_exile_fd = try_bob (Zone_destination.Exile 0) (Some true) in
  let err_cmd_fd = try_bob (Zone_destination.Command 0) (Some true) in
  let err_stack_fd = try_bob Zone_destination.Stack (Some true) in
  printf
    "blocked: hand=%b lib=%b bf_steal=%b bf_flip=%b gy=%b exile=%b cmd=%b stack=%b\n"
    err_steal_hand
    err_steal_lib
    err_steal_bf_fd
    err_flip_owner_bf
    err_gy_fd
    err_exile_fd
    err_cmd_fd
    err_stack_fd;
  (* Allowed safe move 1: reposition on controller's battlefield staying face-down *)
  let s_reposed, repos_logs =
    apply_exn
      s
      ~actor:1
      (Command.Move_object
         { object_id = morph.id
         ; destination =
             Zone_destination.Battlefield { seat = 0; position = Some { x = 3.0; y = 1.0 } }
         ; face_down = Some true
         })
  in
  let morph_reposed = State.find_object s_reposed morph.id |> Option.value_exn in
  let bob_repos_log = (Log_entry.for_viewer (List.hd_exn repos_logs) (Viewer.Seat 1)).text in
  let alice_repos_log = (Log_entry.for_viewer (List.hd_exn repos_logs) (Viewer.Seat 0)).text in
  printf
    "reposed: still_fd=%b bob_leaked=%b alice_sees=%b\n"
    morph_reposed.face_down
    (String.is_substring bob_repos_log ~substring:"Secret Morph")
    (String.is_substring alice_repos_log ~substring:"Secret Morph");
  (* Allowed safe move 2: bounce to owner's hand -> Bob must NOT get card name in private log! *)
  let s_bounced, bounce_logs =
    apply_exn
      s_reposed
      ~actor:1
      (Command.Move_object
         { object_id = morph.id
         ; destination = Zone_destination.Hand 0
         ; face_down = None
         })
  in
  let bounce_entry = List.hd_exn bounce_logs in
  let alice_bounce = (Log_entry.for_viewer bounce_entry (Viewer.Seat 0)).text in
  let bob_bounce = (Log_entry.for_viewer bounce_entry (Viewer.Seat 1)).text in
  let cara_bounce = (Log_entry.for_viewer bounce_entry (Viewer.Seat 2)).text in
  let spec_bounce = (Log_entry.for_viewer bounce_entry Viewer.Spectator).text in
  printf
    "bounced: alice_hand=%d alice_sees=%b bob_leaked=%b cara_leaked=%b spec_leaked=%b\n"
    (List.length (State.objects_in_zone s_bounced (Zone.Hand 0)))
    (String.is_substring alice_bounce ~substring:"Secret Morph")
    (String.is_substring bob_bounce ~substring:"Secret Morph")
    (String.is_substring cara_bounce ~substring:"Secret Morph")
    (String.is_substring spec_bounce ~substring:"Secret Morph");
  (* Allowed safe move 3: tuck to owner's library top -> zero leak to Bob *)
  let s_lib_setup = s in
  let s_tucked, tuck_logs =
    apply_exn
      s_lib_setup
      ~actor:1
      (Command.Move_object
         { object_id = morph.id
         ; destination = Zone_destination.Library_top 0
         ; face_down = None
         })
  in
  let bob_tuck = (Log_entry.for_viewer (List.hd_exn tuck_logs) (Viewer.Seat 1)).text in
  printf
    "tucked: alice_lib=%d bob_leaked=%b\n"
    (List.length (State.objects_in_zone s_tucked (Zone.Library 0)))
    (String.is_substring bob_tuck ~substring:"Secret Morph");
  [%expect
    {|
    blocked: hand=true lib=true bf_steal=true bf_flip=true gy=true exile=true cmd=true stack=true
    reposed: still_fd=true bob_leaked=false alice_sees=true
    bounced: alice_hand=1 alice_sees=true bob_leaked=false cara_leaked=false spec_leaked=false
    tucked: alice_lib=2 bob_leaked=false
    |}]
;;

let%expect_test "regression H4: History.add_player and rename_player survive Undo across undo_stack frames" =
  let h = History.create (State.create_empty ~seed:33) in
  let h, s0 = History.add_player h ~name:"Alice" |> Or_error.ok_exn in
  let h, _ = hist_apply_exn h ~actor:s0 (Command.Adjust_life { seat = s0; delta = -5 }) in
  let h, s1 = History.add_player h ~name:"Bob" |> Or_error.ok_exn in
  let h = History.rename_player h ~seat:s1 ~name:"Bobby" |> Or_error.ok_exn in
  let h, _ = hist_apply_exn h ~actor:s0 Command.Undo in
  let st = History.state h in
  let alice = State.find_player st 0 |> Option.value_exn in
  let bob = State.find_player st 1 |> Option.value_exn in
  let h, _ = hist_apply_exn h ~actor:s1 (Command.Adjust_life { seat = s1; delta = -2 }) in
  let h, s2 = History.add_player h ~name:"Carol" |> Or_error.ok_exn in
  let bob_after = State.find_player (History.state h) 1 |> Option.value_exn in
  printf
    "after_undo: players=%d alice_life=%d bob_name=%s bob_life_after_cmd=%d carol_seat=%d\n"
    (State.player_count st)
    alice.life
    bob.name
    bob_after.life
    s2;
  [%expect {| after_undo: players=2 alice_life=40 bob_name=Bobby bob_life_after_cmd=38 carol_seat=2 |}]
;;

let%expect_test "regression M9: Move_from_library to Stack creates a real Stack_item and resolves cleanly" =
  let s = State.create ~seed:88 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
  let bolt = make_card ~type_line:"Instant" ~mana_cost:"{R}" "Lightning Bolt" in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = []; mainboard = [ bolt ]; shuffle_and_draw_opening = false })
  in
  let s, _logs, events =
    State.apply_with_events
      s
      ~actor:0
      (Command.Move_from_library
         { seat = 0; index = 0; destination = Zone_destination.Stack; face_down = None })
    |> Or_error.ok_exn
  in
  let has_spell_cast =
    List.exists events ~f:(function
      | Table_event.Spell_cast { label = "Lightning Bolt"; _ } -> true
      | _ -> false)
  in
  let stack_item_matches =
    match s.stack with
    | [ { kind = Stack_item_kind.Card oid; controller = 0; _ } ] ->
      (match State.find_object s oid with
       | Some o -> Zone.equal o.zone Zone.Stack && String.equal o.card.name "Lightning Bolt"
       | None -> false)
    | _ -> false
  in
  let s_res, _ = apply_exn s ~actor:0 Command.Resolve_top_of_stack in
  let gy_names =
    State.objects_in_zone s_res (Zone.Graveyard 0) |> List.map ~f:(fun o -> o.card.name)
  in
  printf
    "lib_to_stack: stack_len=%d item_matches=%b spell_cast_ev=%b after_resolve_stack=%d gy=%s\n"
    (List.length s.stack)
    stack_item_matches
    has_spell_cast
    (List.length s_res.stack)
    (String.concat ~sep:"," gy_names);
  [%expect
    {| lib_to_stack: stack_len=1 item_matches=true spell_cast_ev=true after_resolve_stack=0 gy=Lightning Bolt |}]
;;

let%expect_test "regression R1-M4: Resolve_top_of_stack on face-down non-permanent spell stays face-down on battlefield with zero name/type leak" =
  let s = State.create ~seed:91 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
  let instant = make_card ~type_line:"Instant" ~mana_cost:"{U}" "Secret Counterspell" in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = []; mainboard = [ instant ]; shuffle_and_draw_opening = false })
  in
  let s, _ = apply_exn s ~actor:0 (Command.Draw { seat = 0; count = 1 }) in
  let hand_id = (State.objects_in_zone s (Zone.Hand 0) |> List.hd_exn).id in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_object
         { object_id = hand_id
         ; destination = Zone_destination.Stack
         ; face_down = Some true
         })
  in
  let s_res, res_logs, res_events =
    State.apply_with_events s ~actor:0 Command.Resolve_top_of_stack |> Or_error.ok_exn
  in
  let bf = State.objects_in_zone s_res (Zone.Battlefield 0) in
  let gy = State.objects_in_zone s_res (Zone.Graveyard 0) in
  let resolved_obj = List.hd_exn bf in
  let log_text = (List.hd_exn res_logs).public_text in
  let bob_view_json = View.for_viewer s_res (Viewer.Seat 1) |> View.yojson_of_t |> Yojson.Safe.to_string in
  let events_json =
    `List
      (List.map res_events ~f:(fun ev ->
         Table_event.for_viewer ev (Viewer.Seat 1) |> Table_event.yojson_of_t))
    |> Yojson.Safe.to_string
  in
  printf
    "fd_resolve: bf=%d gy=%d face_down=%b log=%s bob_leaked=%b ev_leaked=%b\n"
    (List.length bf)
    (List.length gy)
    resolved_obj.face_down
    log_text
    (String.is_substring bob_view_json ~substring:"Secret Counterspell")
    (String.is_substring events_json ~substring:"Secret Counterspell");
  [%expect
    {| fd_resolve: bf=1 gy=0 face_down=true log=Stack: a face-down spell resolves to Alice's battlefield. bob_leaked=false ev_leaked=false |}]
;;

let%expect_test "regression R1-L1: Remove_token rejects opponent face-down token and non-token identically (no is_token oracle) and hides face-down name in log" =
  let s = State.create ~seed:92 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
  let real_card = make_card ~type_line:"Creature — Wizard" "Secret Real Card" in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = []; mainboard = [ real_card ]; shuffle_and_draw_opening = false })
  in
  let s, _ = apply_exn s ~actor:0 (Command.Draw { seat = 0; count = 1 }) in
  let real_hand_id = (State.objects_in_zone s (Zone.Hand 0) |> List.hd_exn).id in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_object
         { object_id = real_hand_id
         ; destination = Zone_destination.Battlefield { seat = 0; position = None }
         ; face_down = Some true
         })
  in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Create_token
         { card = Card_ref.token ~name:"Secret Token" (); count = 1; position = None })
  in
  let bf = State.objects_in_zone s (Zone.Battlefield 0) in
  let real_bf = List.find_exn bf ~f:(fun o -> not o.card.is_token) in
  let tok_bf = List.find_exn bf ~f:(fun o -> o.card.is_token) in
  let s, _ =
    apply_exn s ~actor:0 (Command.Set_face_down { object_id = tok_bf.id; face_down = true })
  in
  (* Bob tries Remove_token on both -> MUST get identical error (no is_token oracle) *)
  let err_real =
    State.apply s ~actor:1 (Command.Remove_token { object_id = real_bf.id })
    |> Result.error
    |> Option.value_map ~default:"OK" ~f:Error.to_string_hum
  in
  let err_tok =
    State.apply s ~actor:1 (Command.Remove_token { object_id = tok_bf.id })
    |> Result.error
    |> Option.value_map ~default:"OK" ~f:Error.to_string_hum
  in
  (* Alice removes her own face-down token -> public log must NOT leak "Secret Token" *)
  let _s_after, rem_logs =
    apply_exn s ~actor:0 (Command.Remove_token { object_id = tok_bf.id })
  in
  let rem_log = (List.hd_exn rem_logs).public_text in
  printf
    "remove_fd: same_err=%b err=%s owner_log=%s leaked=%b\n"
    (String.equal err_real err_tok)
    err_tok
    rem_log
    (String.is_substring rem_log ~substring:"Secret Token");
  [%expect
    {| remove_fd: same_err=true err=Cannot remove another player's face-down object without their action owner_log=Alice removes token a face-down card. leaked=false |}]
;;

let%expect_test "regression R2-M1: Counter_stack_item rejects non-owner/non-controller on opponent face-down spell and allows owner" =
  let s = State.create ~seed:93 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
  let secret = make_card ~type_line:"Instant" ~mana_cost:"{U}{U}" "Secret Mana Drain" in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = []; mainboard = [ secret ]; shuffle_and_draw_opening = false })
  in
  let s, _ = apply_exn s ~actor:0 (Command.Draw { seat = 0; count = 1 }) in
  let hand_id = (State.objects_in_zone s (Zone.Hand 0) |> List.hd_exn).id in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_object
         { object_id = hand_id
         ; destination = Zone_destination.Stack
         ; face_down = Some true
         })
  in
  let stack_item_id = (List.hd_exn s.stack).id in
  (* Bob tries to counter Alice's face-down spell -> MUST be rejected, spell stays hidden on stack *)
  let bob_err =
    State.apply s ~actor:1 (Command.Counter_stack_item { stack_item_id })
    |> Result.error
    |> Option.value_map ~default:"OK" ~f:Error.to_string_hum
  in
  let bob_view_json =
    View.for_viewer s (Viewer.Seat 1) |> View.yojson_of_t |> Yojson.Safe.to_string
  in
  (* Alice (owner/controller) CAN counter her own face-down spell to graveyard face-up *)
  let s_countered, _ =
    apply_exn s ~actor:0 (Command.Counter_stack_item { stack_item_id })
  in
  printf
    "counter_fd: bob_err=%s bob_leaked=%b stack_before=%d stack_after_owner=%d gy_after_owner=%d\n"
    bob_err
    (String.is_substring bob_view_json ~substring:"Secret Mana Drain")
    (List.length s.stack)
    (List.length s_countered.stack)
    (List.length (State.objects_in_zone s_countered (Zone.Graveyard 0)));
  [%expect
    {| counter_fd: bob_err=Cannot counter another player's face-down spell without their action bob_leaked=false stack_before=1 stack_after_owner=0 gy_after_owner=1 |}]
;;

let%expect_test "regression R2-M2: default_battlefield_position treats face-down cards as non-lands (zero is_land oracle)" =
  let make_state_with_fd card =
    let s = State.create ~seed:94 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
    let s, _ =
      apply_exn
        s
        ~actor:0
        (Command.Load_deck
           { commanders = []
           ; mainboard = [ card; make_card ~type_line:"Basic Land — Forest" "Forest" ]
           ; shuffle_and_draw_opening = false
           })
    in
    let s, _ = apply_exn s ~actor:0 (Command.Draw { seat = 0; count = 2 }) in
    let hand = State.objects_in_zone s (Zone.Hand 0) in
    let target = List.hd_exn hand in
    let forest = List.nth_exn hand 1 in
    (* Move target onto Stack face-down and resolve -> enters battlefield face-down with default position *)
    let s, _ =
      apply_exn
        s
        ~actor:0
        (Command.Move_object
           { object_id = target.id
           ; destination = Zone_destination.Stack
           ; face_down = Some true
           })
    in
    let s, _ = apply_exn s ~actor:0 Command.Resolve_top_of_stack in
    let fd_obj = State.objects_in_zone s (Zone.Battlefield 0) |> List.hd_exn in
    (* Now place a face-up land with position=None: its x must NOT shift based on whether fd_obj was a land! *)
    let s, _ =
      apply_exn
        s
        ~actor:0
        (Command.Move_object
           { object_id = forest.id
           ; destination = Zone_destination.Battlefield { seat = 0; position = None }
           ; face_down = Some false
           })
    in
    let forest_obj =
      State.objects_in_zone s (Zone.Battlefield 0)
      |> List.find_exn ~f:(fun o -> not o.face_down)
    in
    fd_obj.position, forest_obj.position
  in
  let fd_land_pos, land_after_fd_land =
    make_state_with_fd (make_card ~type_line:"Basic Land — Island" "Hidden Island")
  in
  let fd_spell_pos, land_after_fd_spell =
    make_state_with_fd (make_card ~type_line:"Creature — Bear" "Hidden Bear")
  in
  printf
    "fd_land=(%.2f,%.2f) fd_spell=(%.2f,%.2f) next_land_eq=%b next_land_x=%.2f\n"
    fd_land_pos.x
    fd_land_pos.y
    fd_spell_pos.x
    fd_spell_pos.y
    (Position.equal land_after_fd_land land_after_fd_spell)
    land_after_fd_land.x;
  [%expect {| fd_land=(0.25,0.25) fd_spell=(0.25,0.25) next_land_eq=true next_land_x=0.25 |}]
;;

let%expect_test "State.invariant holds across deck load, mulligan, tokens, stack, attachments, face-down moves, arrows, and turn steps" =
  let empty = State.create_empty ~seed:1 in
  State.invariant empty;
  let transitions = ref 0 in
  let step st ~actor cmd =
    let st', _logs = apply_exn st ~actor cmd in
    State.invariant st';
    incr transitions;
    st'
  in
  let s =
    State.create ~seed:4242 ~player_names:[ "Alice"; "Bob"; "Cara"; "Dan" ]
    |> Or_error.ok_exn
  in
  State.invariant s;
  let make_deck prefix =
    List.init 10 ~f:(fun i ->
      let type_line =
        match i mod 4 with
        | 0 -> "Basic Land — Forest"
        | 1 -> "Creature — Elf"
        | 2 -> "Instant"
        | _ -> "Artifact — Equipment"
      in
      make_card ~type_line (sprintf "%s_Card_%d" prefix i))
  in
  (* 1-4: Load decks for all 4 players *)
  let s =
    step
      s
      ~actor:0
      (Command.Load_deck
         { commanders = [ make_card ~type_line:"Legendary Creature" "Alice_Cmdr" ]
         ; mainboard = make_deck "A"
         ; shuffle_and_draw_opening = true
         })
  in
  let s =
    step
      s
      ~actor:1
      (Command.Load_deck
         { commanders = [ make_card ~type_line:"Legendary Creature" "Bob_Cmdr" ]
         ; mainboard = make_deck "B"
         ; shuffle_and_draw_opening = true
         })
  in
  let s =
    step
      s
      ~actor:2
      (Command.Load_deck
         { commanders = [ make_card ~type_line:"Legendary Creature" "Cara_Cmdr" ]
         ; mainboard = make_deck "C"
         ; shuffle_and_draw_opening = false
         })
  in
  let s =
    step
      s
      ~actor:3
      (Command.Load_deck
         { commanders = [ make_card ~type_line:"Legendary Creature" "Dan_Cmdr" ]
         ; mainboard = make_deck "D"
         ; shuffle_and_draw_opening = false
         })
  in
  (* 5-10: Mulligan, draw, library views, reorder top, move from library *)
  let s = step s ~actor:0 (Command.Mulligan { free = true }) in
  let s = step s ~actor:2 (Command.Draw { seat = 2; count = 3 }) in
  let s = step s ~actor:2 (Command.Look_top_library { count = 3 }) in
  let s = step s ~actor:2 (Command.Reorder_library_top { seat = 2; new_order = [ 2; 0; 1 ] }) in
  let s = step s ~actor:3 Command.Search_library in
  let s =
    step
      s
      ~actor:3
      (Command.Move_from_library
         { seat = 3
         ; index = 0
         ; destination = Zone_destination.Battlefield { seat = 3; position = None }
         ; face_down = None
         })
  in
  let s = step s ~actor:2 Command.Close_library_view in
  let dan_perm_id = (State.objects_in_zone s (Zone.Battlefield 3) |> List.hd_exn).id in
  (* 11-13: Tokens, stack count, copy object *)
  let s =
    step
      s
      ~actor:0
      (Command.Create_token
         { card = Card_ref.token ~name:"Soldier" (); count = 2; position = None })
  in
  let alice_tokens = State.objects_in_zone s (Zone.Battlefield 0) in
  let tok1_id = (List.nth_exn alice_tokens 0).id in
  let tok2_id = (List.nth_exn alice_tokens 1).id in
  let s = step s ~actor:0 (Command.Set_stack_count { object_id = tok1_id; count = 4 }) in
  let s = step s ~actor:1 (Command.Copy_object { object_id = tok1_id; position = None }) in
  let bob_copy_id = (State.objects_in_zone s (Zone.Battlefield 1) |> List.hd_exn).id in
  (* 14-16: Face-down moves to battlefield and stack, plus stack->stack idempotence *)
  let alice_hand0 = (State.objects_in_zone s (Zone.Hand 0) |> List.hd_exn).id in
  let s =
    step
      s
      ~actor:0
      (Command.Move_object
         { object_id = alice_hand0
         ; destination =
             Zone_destination.Battlefield { seat = 0; position = Some { x = 2.0; y = 1.0 } }
         ; face_down = Some true
         })
  in
  let bob_hand0 = (State.objects_in_zone s (Zone.Hand 1) |> List.hd_exn).id in
  let s =
    step
      s
      ~actor:1
      (Command.Move_object
         { object_id = bob_hand0
         ; destination = Zone_destination.Stack
         ; face_down = Some true
         })
  in
  let bob_fd_stack_obj_id = (State.objects_in_zone s Zone.Stack |> List.hd_exn).id in
  let s =
    step
      s
      ~actor:1
      (Command.Move_object
         { object_id = bob_fd_stack_obj_id
         ; destination = Zone_destination.Stack
         ; face_down = Some true
         })
  in
  let cast_already_on_stack_err =
    Result.is_error
      (State.apply s ~actor:1 (Command.Cast { object_id = bob_fd_stack_obj_id; targets = [] }))
  in
  (* 17-22: Cast commander, add placeholder referencing a token, add arrow, remove token before placeholder resolves *)
  let alice_cmdr_id = (State.objects_in_zone s (Zone.Command 0) |> List.hd_exn).id in
  let s =
    step
      s
      ~actor:0
      (Command.Cast { object_id = alice_cmdr_id; targets = [ Target.Player 1 ] })
  in
  let cmdr_stack_item_id = (List.hd_exn s.stack).id in
  let s =
    step
      s
      ~actor:2
      (Command.Add_stack_placeholder
         { label = "Token trigger"
         ; source_object_id = Some bob_copy_id
         ; targets = [ Target.Stack_item cmdr_stack_item_id ]
         })
  in
  let s =
    step
      s
      ~actor:3
      (Command.Add_target_arrow
         { source = Arrow_source.Object dan_perm_id; target = Target.Object tok1_id })
  in
  (* Remove token while placeholder referencing it is still on the stack *)
  let s = step s ~actor:1 (Command.Remove_token { object_id = bob_copy_id }) in
  (* Resolve placeholder, counter commander, resolve face-down spell *)
  let s = step s ~actor:2 Command.Resolve_top_of_stack in
  let s =
    step s ~actor:2 (Command.Counter_stack_item { stack_item_id = cmdr_stack_item_id })
  in
  let s = step s ~actor:1 Command.Resolve_top_of_stack in
  let bob_fd_bf_id = (State.objects_in_zone s (Zone.Battlefield 1) |> List.hd_exn).id in
  let s =
    step s ~actor:1 (Command.Set_face_down { object_id = bob_fd_bf_id; face_down = false })
  in
  (* 23-28: Move commander from graveyard to battlefield, attach, change controller, declare attackers, exile *)
  let s =
    step
      s
      ~actor:0
      (Command.Move_object
         { object_id = alice_cmdr_id
         ; destination = Zone_destination.Battlefield { seat = 0; position = None }
         ; face_down = None
         })
  in
  let s =
    step
      s
      ~actor:0
      (Command.Attach { object_id = tok1_id; target_object_id = alice_cmdr_id })
  in
  let s =
    step
      s
      ~actor:0
      (Command.Change_controller { object_id = alice_cmdr_id; new_controller = 2 })
  in
  let s =
    step
      s
      ~actor:0
      (Command.Declare_attackers { attacker_ids = [ tok2_id ]; target_seat = 2 })
  in
  let s =
    step
      s
      ~actor:0
      (Command.Move_object
         { object_id = alice_cmdr_id
         ; destination = Zone_destination.Exile 0
         ; face_down = None
         })
  in
  let tok1_detached =
    Option.is_none (State.find_object s tok1_id |> Option.value_exn).attached_to
  in
  (* Verify invariant guards reject invalid attach / dangling arrows *)
  let attach_exile_err =
    Result.is_error
      (State.apply
         s
         ~actor:0
         (Command.Attach { object_id = tok1_id; target_object_id = alice_cmdr_id }))
  in
  let dangling_arrow_err =
    Result.is_error
      (State.apply
         s
         ~actor:0
         (Command.Add_target_arrow
            { source = Arrow_source.Object tok1_id; target = Target.Object 999999 }))
  in
  let bad_seat_arrow_err =
    Result.is_error
      (State.apply
         s
         ~actor:0
         (Command.Add_target_arrow
            { source = Arrow_source.Object tok1_id; target = Target.Player 9 }))
  in
  (* 29-36: Priority passes, reopen priority, step advances, end turn, draw step *)
  let s = step s ~actor:0 Command.Pass_priority in
  let s = step s ~actor:1 Command.Pass_priority in
  let s = step s ~actor:2 Command.Pass_priority in
  let s = step s ~actor:3 Command.Pass_priority in
  let s = step s ~actor:1 Command.Reopen_priority in
  let s = step s ~actor:0 (Command.Set_step { step = Step.Second_main }) in
  let s = step s ~actor:0 Command.End_turn in
  let s = step s ~actor:1 Command.Next_step in
  (* Verify State.invariant actually rejects broken states *)
  let catches_bad_active =
    Exn.does_raise (fun () -> State.invariant { s with active_player = 99 })
  in
  let catches_dangling_arrow =
    Exn.does_raise (fun () ->
      State.invariant
        { s with
          arrows =
            [ { Arrow.source = Arrow_source.Object 999999; target = Target.Player 0 } ]
        })
  in
  printf
    "transitions=%d turn=%d active=%d step=%s stack=%d arrows=%d tok1_detached=%b guards=%b,%b,%b,%b catches=%b,%b\n"
    !transitions
    s.turn_number
    s.active_player
    (Step.to_string s.step)
    (List.length s.stack)
    (List.length s.arrows)
    tok1_detached
    cast_already_on_stack_err
    attach_exile_err
    dangling_arrow_err
    bad_seat_arrow_err
    catches_bad_active
    catches_dangling_arrow;
  [%expect
    {| transitions=38 turn=2 active=1 step=Draw stack=0 arrows=0 tok1_detached=true guards=true,true,true,true catches=true,true |}]
;;

let%expect_test "regression M3 & L2: attachment cycles, reveal seat validation, invariant completeness, and Remove_token on stack" =
  let s =
    State.create ~seed:9090 ~player_names:[ "Alice"; "Bob"; "Cara" ] |> Or_error.ok_exn
  in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Load_deck
         { commanders = []
         ; mainboard =
             List.init 5 ~f:(fun i -> make_card ~type_line:"Creature" (sprintf "Card_%d" i))
         ; shuffle_and_draw_opening = true
         })
  in
  (* Create 3 battlefield tokens A, B, C *)
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Create_token
         { card = Card_ref.token ~name:"Relic" (); count = 3; position = None })
  in
  let bf = State.objects_in_zone s (Zone.Battlefield 0) in
  let a = (List.nth_exn bf 0).id in
  let b = (List.nth_exn bf 1).id in
  let c = (List.nth_exn bf 2).id in
  (* 2-node attachment cycle: A -> B succeeds, then B -> A rejected *)
  let s, _ =
    apply_exn s ~actor:0 (Command.Attach { object_id = a; target_object_id = b })
  in
  State.invariant s;
  let cycle2_err =
    match State.apply s ~actor:0 (Command.Attach { object_id = b; target_object_id = a }) with
    | Error e -> Error.to_string_hum e
    | Ok _ -> "unexpected-ok"
  in
  (* 3-node attachment cycle: B -> C succeeds (chain A -> B -> C), then C -> A rejected *)
  let s, _ =
    apply_exn s ~actor:0 (Command.Attach { object_id = b; target_object_id = c })
  in
  State.invariant s;
  let cycle3_err =
    match State.apply s ~actor:0 (Command.Attach { object_id = c; target_object_id = a }) with
    | Error e -> Error.to_string_hum e
    | Ok _ -> "unexpected-ok"
  in
  (* State.invariant rejects corrupted 2-node and 3-node attachment cycles *)
  let set_attached st oid tid =
    { st with
      State.objects =
        List.map st.State.objects ~f:(fun o ->
          if o.id = oid then { o with attached_to = Some tid } else o)
    }
  in
  let inv_rejects_cycle2 =
    let s2 = set_attached (set_attached s a b) b a in
    Exn.does_raise (fun () -> State.invariant s2)
  in
  let inv_rejects_cycle3 =
    let s3 = set_attached s c a in
    Exn.does_raise (fun () -> State.invariant s3)
  in
  (* Reveal_objects & Reveal_hand reject empty/out-of-range seats and dedup valid seats *)
  let hand_card_id = (State.objects_in_zone s (Zone.Hand 0) |> List.hd_exn).id in
  let rev_obj_empty_seats =
    Result.is_error
      (State.apply
         s
         ~actor:0
         (Command.Reveal_objects
            { object_ids = [ hand_card_id ]; audience = Reveal_audience.Seats [] }))
  in
  let rev_hand_empty_seats =
    Result.is_error
      (State.apply
         s
         ~actor:0
         (Command.Reveal_hand { audience = Reveal_audience.Seats [] }))
  in
  let rev_obj_bad_seat =
    Result.is_error
      (State.apply
         s
         ~actor:0
         (Command.Reveal_objects
            { object_ids = [ hand_card_id ]; audience = Reveal_audience.Seats [ 1; 99 ] }))
  in
  let rev_obj_neg_seat =
    Result.is_error
      (State.apply
         s
         ~actor:0
         (Command.Reveal_objects
            { object_ids = [ hand_card_id ]; audience = Reveal_audience.Seats [ -1 ] }))
  in
  let rev_hand_bad_seat =
    Result.is_error
      (State.apply
         s
         ~actor:0
         (Command.Reveal_hand { audience = Reveal_audience.Seats [ 0; 3 ] }))
  in
  let rev_empty_hand_bad_seat =
    Result.is_error
      (State.apply
         s
         ~actor:1
         (Command.Reveal_hand { audience = Reveal_audience.Seats [ 42 ] }))
  in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Reveal_objects
         { object_ids = [ hand_card_id ]; audience = Reveal_audience.Seats [ 2; 1; 2 ] })
  in
  State.invariant s;
  let revealed_seats =
    (State.find_object s hand_card_id |> Option.value_exn).revealed_to_seats
  in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Reveal_hand { audience = Reveal_audience.Seats [ 1; 1 ] })
  in
  State.invariant s;
  (* State.invariant rejects invalid/dup revealed_to_seats, bad reopen_snapshot, dup library_views, and non-empty n=0 lobby *)
  let inv_rejects_bad_reveal_seat =
    let bad =
      { s with
        objects =
          List.map s.objects ~f:(fun o ->
            if o.id = hand_card_id then { o with revealed_to_seats = [ 1; 99 ] } else o)
      }
    in
    Exn.does_raise (fun () -> State.invariant bad)
  in
  let inv_rejects_dup_reveal_seat =
    let bad =
      { s with
        objects =
          List.map s.objects ~f:(fun o ->
            if o.id = hand_card_id then { o with revealed_to_seats = [ 1; 1 ] } else o)
      }
    in
    Exn.does_raise (fun () -> State.invariant bad)
  in
  let inv_rejects_bad_reopen_turn =
    Exn.does_raise (fun () ->
      State.invariant
        { s with
          reopen_snapshot =
            Some { turn_number = 0; active_player = 0; step = Step.First_main }
        })
  in
  let inv_rejects_bad_reopen_seat =
    Exn.does_raise (fun () ->
      State.invariant
        { s with
          reopen_snapshot =
            Some { turn_number = 1; active_player = 9; step = Step.First_main }
        })
  in
  let inv_rejects_dup_lib_views =
    Exn.does_raise (fun () ->
      State.invariant
        { s with
          library_views =
            [ { Types.Library_view_spec.seat = 0; count = Some 3 }
            ; { Types.Library_view_spec.seat = 0; count = None }
            ]
        })
  in
  let empty = State.create_empty ~seed:7 in
  State.invariant empty;
  let inv_rejects_empty_active =
    Exn.does_raise (fun () -> State.invariant { empty with active_player = 1 })
  in
  let inv_rejects_empty_priority =
    Exn.does_raise (fun () -> State.invariant { empty with priority = Some 0 })
  in
  let inv_rejects_empty_passed =
    Exn.does_raise (fun () -> State.invariant { empty with passed_seats = [ 0 ] })
  in
  let inv_rejects_empty_reopen =
    Exn.does_raise (fun () ->
      State.invariant
        { empty with
          reopen_snapshot =
            Some { turn_number = 1; active_player = 0; step = Step.First_main }
        })
  in
  let inv_rejects_empty_objects =
    Exn.does_raise (fun () ->
      State.invariant { empty with objects = [ List.hd_exn s.objects ] })
  in
  let inv_rejects_empty_arrows =
    Exn.does_raise (fun () ->
      State.invariant
        { empty with
          arrows = [ { Arrow.source = Arrow_source.Object 1; target = Target.Player 0 } ]
        })
  in
  let inv_rejects_empty_lib_views =
    Exn.does_raise (fun () ->
      State.invariant
        { empty with
          library_views = [ { Types.Library_view_spec.seat = 0; count = None } ]
        })
  in
  (* L2: Remove_token succeeds cleanly on a token moved onto Zone.Stack (and cleans up stack item & arrows) *)
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Move_object
         { object_id = c; destination = Zone_destination.Stack; face_down = None })
  in
  State.invariant s;
  let inv_rejects_empty_stack =
    Exn.does_raise (fun () ->
      State.invariant { empty with stack = [ List.hd_exn s.stack ] })
  in
  let stack_item_id = (List.hd_exn s.stack).id in
  let s, _ =
    apply_exn
      s
      ~actor:0
      (Command.Add_target_arrow
         { source = Arrow_source.Object a; target = Target.Stack_item stack_item_id })
  in
  State.invariant s;
  let s, _ = apply_exn s ~actor:0 (Command.Remove_token { object_id = c }) in
  State.invariant s;
  let token_removed = Option.is_none (State.find_object s c) in
  let stack_cleared = List.is_empty s.stack in
  let arrows_cleared = List.is_empty s.arrows in
  printf
    "cycle2=%s\ncycle3=%s\ninv_cycles=%b,%b\nreveal_errs=%b,%b,%b,%b,%b,%b seats=%s\ninv_checks=%b,%b,%b,%b,%b\nempty_checks=%b,%b,%b,%b,%b,%b,%b,%b\nstack_token_removed=%b,%b,%b\n"
    cycle2_err
    cycle3_err
    inv_rejects_cycle2
    inv_rejects_cycle3
    rev_obj_empty_seats
    rev_hand_empty_seats
    rev_obj_bad_seat
    rev_obj_neg_seat
    rev_hand_bad_seat
    rev_empty_hand_bad_seat
    (List.map revealed_seats ~f:Int.to_string |> String.concat ~sep:",")
    inv_rejects_bad_reveal_seat
    inv_rejects_dup_reveal_seat
    inv_rejects_bad_reopen_turn
    inv_rejects_bad_reopen_seat
    inv_rejects_dup_lib_views
    inv_rejects_empty_active
    inv_rejects_empty_priority
    inv_rejects_empty_passed
    inv_rejects_empty_reopen
    inv_rejects_empty_objects
    inv_rejects_empty_stack
    inv_rejects_empty_arrows
    inv_rejects_empty_lib_views
    token_removed
    stack_cleared
    arrows_cleared;
  [%expect
    {|
    cycle2=Cannot create circular attachment
    cycle3=Cannot create circular attachment
    inv_cycles=true,true
    reveal_errs=true,true,true,true,true,true seats=1,2
    inv_checks=true,true,true,true,true
    empty_checks=true,true,true,true,true,true,true,true
    stack_token_removed=true,true,true
    |}]
;;
