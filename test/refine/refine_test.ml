open! Core
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Decklist = Quadrille_core.Decklist
module Match_runner = Quadrille_pod.Match_runner
module Refine = Quadrille_refine

let load_catalog () =
  Catalog.load_sexp_file "../../catalogs/edh_staples.sexp" |> Or_error.ok_exn
;;

let load_prosper () =
  Decklist.of_file "../../decks/prosper_rakdos_treasure.txt" |> Or_error.ok_exn
;;

let load_aesi () =
  Decklist.of_file "../../decks/aesi_simic_ramp.txt" |> Or_error.ok_exn
;;

let%test_unit "local and hybrid pilot diagnostics distinguish simultaneous elimination from a cap" =
  let open Quadrille_protocol in
  let open Quadrille_pod in
  let capped =
    Async.Thread_safe.block_on_async_exn (fun () ->
      Match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 1)
        ~seed:42
        ~max_turns:1
        ~enable_talk:false
        ~decks:Quadrille_rules.Sample_decks.default_pod
        ~agents:(List.map Seat.all ~f:(fun seat ->
          seat, Heuristic_agent.create ~persona:Ramp_value ()))
        ())
    |> Result.ok_or_failwith
  in
  let draw =
    { capped with outcome = Draw_turn_limit { max_turns = 1; surviving_seats = [] } }
  in
  let loop = { capped with outcome = Draw_loop_detected { state_hash = 7 } } in
  let win = { capped with outcome = Winner Seat_0 } in
  let dead : Refine.Types.Card_play_telemetry.t =
    { card_name = "Stranded"; times_drawn = 1; times_cast = 0; times_stranded = 1 }
  in
  let assess ?(dead_cards = []) ?(failed_games = 0) matches =
    Refine.Evaluator.pilot_diagnostics ~matches ~failed_games ~max_turns:1 ~dead_cards
  in
  let note = "No players survived in game 1 (seed 42)" in
  let open Refine.Types.Stage_status in
  [%test_eq: t * string list] (assess [ draw ]) (Passed, [ note ]);
  [%test_eq: t * string list] (assess [ draw; win ]) (Passed, [ note ]);
  [%test_eq: t * string list] (assess [ win ]) (Passed, []);
  [%test_eq: t] (fst (assess [ capped ])) Warning;
  [%test_eq: t] (fst (assess [ capped; draw ])) Warning;
  [%test_eq: t] (fst (assess [ loop; draw ])) Warning;
  [%test_eq: t] (fst (assess ~failed_games:1 [ draw ])) Warning;
  [%test_eq: t] (fst (assess ~dead_cards:[ dead ] [ draw ])) Warning;
  [%test_eq: t] (fst (assess ~dead_cards:(List.init 5 ~f:(Fn.const dead)) [ draw ])) Needs_refinement
;;

let%expect_test "Wilson 95% CI sanity" =
  let lo0, hi0 = Refine.Evaluator.wilson_ci95 ~wins:0 ~games:0 in
  let lo1, hi1 = Refine.Evaluator.wilson_ci95 ~wins:10 ~games:40 in
  let lo2, hi2 = Refine.Evaluator.wilson_ci95 ~wins:100 ~games:400 in
  printf "0/0:   [%.3f, %.3f]\n" lo0 hi0;
  printf "10/40: [%.3f, %.3f]\n" lo1 hi1;
  printf "100/400: [%.3f, %.3f]\n" lo2 hi2;
  [%expect
    {|
    0/0:   [0.000, 0.000]
    10/40: [0.142, 0.402]
    100/400: [0.210, 0.295]
    |}]
;;

let%expect_test "Deck_patch: locked cards, commander protection, singleton, off-color, and bracket caps" =
  let catalog = load_catalog () in
  let prosper = load_prosper () in
  let check ~target_bracket ~locked ~cut ~add =
    match
      Refine.Deck_patch.validate_swap
        ~catalog
        ~target_bracket
        ~locked_cards:locked
        ~decklist:prosper
        ~cut
        ~add
    with
    | Ok () -> printf "OK (-%s / +%s)\n" cut add
    | Error e -> printf "ERR (-%s / +%s): %s\n" cut add e
  in
  (* Cutting commander is rejected *)
  check
    ~target_bracket:Bracket_2
    ~locked:[]
    ~cut:"Prosper, Tome-Bound"
    ~add:"Sign in Blood";
  (* Cutting locked card is rejected *)
  check
    ~target_bracket:Bracket_2
    ~locked:[ "Demonic Tutor" ]
    ~cut:"Demonic Tutor"
    ~add:"Sign in Blood";
  (* Adding duplicate non-basic is rejected *)
  check
    ~target_bracket:Bracket_2
    ~locked:[]
    ~cut:"Demonic Tutor"
    ~add:"Sol Ring";
  (* Adding off-color card (Blue in Rakdos) is rejected *)
  check
    ~target_bracket:Bracket_2
    ~locked:[]
    ~cut:"Demonic Tutor"
    ~add:"Counterspell";
  (* Adding Game Changer in Bracket 2 is rejected *)
  check
    ~target_bracket:Bracket_2
    ~locked:[]
    ~cut:"Demonic Tutor"
    ~add:"The One Ring";
  (* Valid on-color non-GC swap succeeds *)
  check
    ~target_bracket:Bracket_2
    ~locked:[ "Jeska's Will" ]
    ~cut:"Demonic Tutor"
    ~add:"Glimpse the Impossible";
  (* Preserves exact 100-card deck size after render + reparse *)
  let patched =
    Refine.Deck_patch.apply_swaps
      ~locked_cards:[ "Jeska's Will" ]
      prosper
      [ "Demonic Tutor", "Glimpse the Impossible" ]
    |> Result.ok_or_failwith
  in
  let rendered = Refine.Deck_patch.render_decklist patched in
  let reparsed = Decklist.of_string ~name:patched.name rendered |> Or_error.ok_exn in
  printf
    "size_before=%d size_after=%d reparsed=%d\n"
    (Decklist.total_cards prosper)
    (Decklist.total_cards patched)
    (Decklist.total_cards reparsed);
  [%expect
    {|
    ERR (-Prosper, Tome-Bound / +Sign in Blood): Cannot cut commander "Prosper, Tome-Bound"
    ERR (-Demonic Tutor / +Sign in Blood): Card "Demonic Tutor" is locked and cannot be cut
    ERR (-Demonic Tutor / +Sol Ring): Cannot add duplicate non-basic card "Sol Ring"
    ERR (-Demonic Tutor / +Counterspell): Card "Counterspell" has off-color identity (U)
    ERR (-Demonic Tutor / +The One Ring): Adding Game Changer "The One Ring" exceeds B2 cap
    OK (-Demonic Tutor / +Glimpse the Impossible)
    size_before=100 size_after=100 reparsed=100
    |}]
;;

let%expect_test "Stage 0 + Stage 1 + Programmatic Proposer respects locked cards and drops bracket" =
  let catalog = load_catalog () in
  let prosper = load_prosper () in
  let s0 =
    Refine.Evaluator.run_stage_0 ~catalog ~target_bracket:Bracket_2 prosper
  in
  assert (List.exists s0.diagnostics ~f:(fun line ->
    String.is_prefix line ~prefix:"Approximate rules fallback for "
    && String.is_substring line ~substring:"Prosper, Tome-Bound"
    && not (String.is_substring line ~substring:"Abrade")));
  let s1 =
    Refine.Evaluator.run_stage_1
      ~catalog
      ~target_bracket:Bracket_2
      ~num_games:100
      ~domains:1
      ~base_seed:42
      prosper
    |> Or_error.ok_exn
  in
  let locked = [ "Jeska's Will" ] in
  let props =
    Refine.Proposer.propose_programmatic
      ~catalog
      ~target_bracket:Bracket_2
      ~locked_cards:locked
      ~stage_0:s0
      ~stage_1:s1
      ~max_swaps:4
      ~evaluate_deltas:true
      ~delta_games:50
      ~base_seed:42
      prosper
  in
  let cuts_locked =
    List.exists props ~f:(fun p ->
      String.Caseless.equal p.cut "Jeska's Will")
  in
  let all_have_deltas = List.for_all props ~f:(fun p -> Option.is_some p.delta) in
  let unique_cuts =
    List.map props ~f:(fun p -> String.lowercase p.cut)
    |> List.contains_dup ~compare:String.compare
    |> not
  in
  let unique_adds =
    List.map props ~f:(fun p -> String.lowercase p.add)
    |> List.contains_dup ~compare:String.compare
    |> not
  in
  printf
    "s0_status=%s s0_est=%s s0_floor=%s dsl_unique=%d\n"
    (Refine.Types.Stage_status.to_string s0.status)
    (Bracket.Tier.short_label s0.bracket.estimated_bracket)
    (Bracket.Tier.short_label s0.bracket.minimum_bracket)
    s0.dsl_coverage.unique_cards;
  printf
    "s1_status=%s keep7_ok=%b cmdr_ok=%b\n"
    (Refine.Types.Stage_status.to_string s1.status)
    Float.(s1.keep_opening_seven_rate > 0.5)
    Float.(s1.commander_cast_rate > 0.5);
  printf
    "proposals=%d cuts_locked=%b all_deltas=%b unique_cuts=%b unique_adds=%b\n"
    (List.length props)
    cuts_locked
    all_have_deltas
    unique_cuts
    unique_adds;
  [%expect
    {|
    s0_status=needs_refinement s0_est=B4 s0_floor=B4 dsl_unique=81
    s1_status=needs_refinement keep7_ok=true cmdr_ok=true
    proposals=4 cuts_locked=false all_deltas=true unique_cuts=true unique_adds=true
    |}]
;;

let%expect_test "Slice 1 + Stage 2 & Stage 3 on Cr_engine with injected deck + telemetry" =
  let catalog = load_catalog () in
  let aesi = load_aesi () in
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%bind s2 =
      Refine.Evaluator.run_stage_2
        ~catalog
        ~target_bracket:Bracket_3
        ~engine:Match_runner.Engine_kind.Cr_engine
        ~benchmark_pod_path:"../../data/playgroup_pod.json"
        ~num_games:4
        ~max_turns:8
        ~base_seed:77
        ~concurrency:2
        ~verify_replays:true
        aesi
      >>| Or_error.ok_exn
    in
    let%map s3 =
      Refine.Evaluator.run_stage_3
        ~catalog
        ~target_bracket:Bracket_3
        ~engine:Match_runner.Engine_kind.Cr_engine
        ~benchmark_pod_path:"../../data/playgroup_pod.json"
        ~num_games:2
        ~max_turns:8
        ~base_seed:88
        ~concurrency:2
        ~verify_replays:true
        aesi
      >>| Or_error.ok_exn
    in
    (* The default CLI output must surface warnings saved with either stage. *)
    let warning = "Loop detector stopped game 2 (seed 78)" in
    let revision : Refine.Types.Revision.t =
      { version = 0; created_at_iso = ""; deck_name = aesi.name; deck_text = ""
      ; applied_swaps = []; note = ""; stage_0 = None; stage_1 = None
      ; stage_2 = Some { s2 with diagnostics = [ warning ] }
      ; stage_3 = Some { s3 with diagnostics = [ "Pilot diagnostic" ] }
      ; llm_critique = None; proposals = []
      }
    in
    let summary =
      Refine.Types.Session.format_summary
        { id = "test"; deck_name = aesi.name; target_bracket = Bracket_3; locked_cards = []
        ; benchmark_pod_path = None; engine = Cr_engine; primer = None; card_metadata = []
        ; current_version = 0; revisions = [ revision ]
        }
    in
    assert (String.is_substring summary ~substring:warning);
    assert (String.is_substring summary ~substring:"Pilot diagnostic");
    printf
      "s2: engine=%s games=%d failed=%d ci_valid=%b dsl_total=%d\n"
      (Match_runner.Engine_kind.to_string s2.engine)
      s2.games_played
      s2.failed_games
      Float.(s2.ci95_low <= s2.decisive_win_rate && s2.decisive_win_rate <= s2.ci95_high)
      s2.dsl_coverage.total_cards;
    printf
      "s3: mode=%s games=%d failed=%d transcript_lines=%d key_cards_gt0=%b\n"
      s3.pilot_mode
      s3.games_played
      s3.failed_games
      (List.length s3.sample_transcript_lines)
      (List.length s3.key_cards > 0));
  [%expect
    {|
    s2: engine=cr games=4 failed=0 ci_valid=true dsl_total=100
    s3: mode=heuristic-dry-run games=2 failed=0 transcript_lines=40 key_cards_gt0=true
    |}]
;;

let%expect_test "Session_store persistence, immutable revisions, and ID sanitization" =
  let catalog = load_catalog () in
  let prosper = load_prosper () in
  let tmp_dir =
    Filename.concat
      (Filename.temp_dir_name)
      (sprintf "quadrille_refine_test_%d" (Core_unix.getpid () |> Pid.to_int))
  in
  Core_unix.mkdir_p tmp_dir;
  Exn.protect
    ~finally:(fun () ->
      ignore (Sys_unix.command (sprintf "rm -rf %s" (Filename.quote tmp_dir)) : int))
    ~f:(fun () ->
      (* Reject path traversal *)
      let bad = Refine.Session_store.validate_session_id "../etc/passwd" in
      printf "bad_id_rejected=%b\n" (Result.is_error bad);
      let sess =
        Refine.Session_store.create_session
          ~store_dir:tmp_dir
          ~id:"prosper_b2"
          ~decklist:prosper
          ~target_bracket:Bracket_2
          ~locked_cards:[ "Sol Ring" ]
          ()
        |> Result.ok_or_failwith
      in
      (* Direct saves must not overwrite the canonical file with a session
         whose embedded ID no longer matches it. *)
      let path = Filename.concat tmp_dir "prosper_b2.json" in
      let before = In_channel.read_all path in
      let noncanonical = { sess with id = " prosper_b2 "; deck_name = "Wrong deck" } in
      assert (Result.is_error (Refine.Session_store.save ~store_dir:tmp_dir noncanonical));
      assert (String.equal before (In_channel.read_all path));
      let prop =
        Refine.Proposer.build_validated_proposal
          ~catalog
          ~target_bracket:Bracket_2
          ~locked_cards:sess.locked_cards
          ~decklist:prosper
          ~id:"m1"
          ~cut:"Demonic Tutor"
          ~add:"Glimpse the Impossible"
          ~reason:"Cut Game Changer for Bracket 2"
          ~source:"agent"
          ~evaluate_delta:false
          ()
        |> Result.ok_or_failwith
      in
      let sess =
        Refine.Session_store.update_current_revision ~store_dir:tmp_dir sess ~f:(fun r ->
          { r with proposals = [ prop ] })
        |> Result.ok_or_failwith
      in
      let sess_v1 =
        Refine.Session_store.apply_proposals
          ~store_dir:tmp_dir
          ~proposal_ids:[ "m1" ]
          ~note:"Cut tutor"
          sess
        |> Result.ok_or_failwith
      in
      let reloaded =
        Refine.Session_store.load ~store_dir:tmp_dir ~id:"prosper_b2"
        |> Result.ok_or_failwith
      in
      let listed = Refine.Session_store.list ~store_dir:tmp_dir in
      printf
        "v=%d revisions=%d reloaded_v=%d listed=%d applied_on_v1=%d\n"
        sess_v1.current_version
        (List.length sess_v1.revisions)
        reloaded.current_version
        (List.length listed)
        (List.length (Refine.Types.Session.current_revision reloaded).applied_swaps);
      Refine.Session_store.delete ~store_dir:tmp_dir ~id:"prosper_b2"
      |> Result.ok_or_failwith;
      printf "after_delete=%d\n" (List.length (Refine.Session_store.list ~store_dir:tmp_dir)));
  [%expect
    {|
    bad_id_rejected=true
    v=1 revisions=2 reloaded_v=1 listed=1 applied_on_v1=1
    after_delete=0
    |}]
;;

let with_session_to_save ~f =
  let store_dir =
    Core_unix.mkdtemp (Filename.concat Filename.temp_dir_name "refine-save")
  in
  Exn.protect
    ~finally:(fun () ->
      List.iter (Sys_unix.ls_dir store_dir) ~f:(fun name ->
        Core_unix.remove (Filename.concat store_dir name));
      Core_unix.rmdir store_dir)
    ~f:(fun () ->
      let decklist = load_prosper () in
      let session =
        Refine.Session_store.create_session
          ~store_dir
          ~id:"prosper"
          ~decklist
          ~target_bracket:Bracket_2
          ()
        |> Result.ok_or_failwith
      in
      let path = Filename.concat store_dir (session.id ^ ".json") in
      Core_unix.unlink path;
      f ~store_dir ~path ~decklist session)
;;

let%test_unit "Session_store.save atomically compacts a pretty session without data loss" =
  let module Session = Refine.Types.Session in
  let module Store = Refine.Session_store in
  with_session_to_save ~f:(fun ~store_dir ~path ~decklist session ->
    let report =
      Refine.Evaluator.run_stage_0
        ~catalog:(Catalog.empty ())
        ~target_bracket:Bracket_2
        decklist
    in
    let report =
      { report with
        bracket = { report.bracket with power_score = Float.nan }
      ; catalog_audit = { report.catalog_audit with coverage_rate = Float.infinity }
      ; dsl_coverage = { report.dsl_coverage with coverage_ratio = Float.neg_infinity }
      }
    in
    let first = Session.current_revision session in
    let next =
      { first with version = 1; note = "A \"quote\"\n→"; stage_0 = Some report }
    in
    let json =
      Session.yojson_of_t
        { session with current_version = 1; revisions = [ first; next ] }
    in
    let pretty = Yojson.Safe.pretty_to_string json ^ "\n" in
    Out_channel.write_all path ~data:pretty;
    let mode = (Core_unix.stat path).st_perm in
    let load () = Store.load ~store_dir ~id:session.id |> Result.ok_or_failwith in
    In_channel.with_file path ~f:(fun old_reader ->
      Store.save ~store_dir (load ()) |> Result.ok_or_failwith;
      [%test_eq: string] pretty (In_channel.input_all old_reader));
    [%test_eq: int] mode (Core_unix.stat path).st_perm;
    let compact = Yojson.Safe.to_string json in
    [%test_eq: string] (compact ^ "\n") (In_channel.read_all path);
    [%test_eq: string] compact (Yojson.Safe.to_string (Session.yojson_of_t (load ()))))
;;

let%test_unit "Session_store.save cleans up its temporary file on a failed rename" =
  with_session_to_save ~f:(fun ~store_dir ~path ~decklist:_ session ->
    Core_unix.mkdir path;
    (match Refine.Session_store.save ~store_dir session with
     | Ok () -> failwith "Replaced a directory with a file"
     | Error msg ->
       assert (String.is_prefix msg ~prefix:"Failed to save session prosper: "));
    assert (Sys_unix.is_directory_exn path);
    [%test_eq: string list] [ Filename.basename path ] (Sys_unix.ls_dir store_dir))
;;

let%expect_test "H1/H4/M2/M6: Colorless commander, off-color basics, MDFC normalization, extra turns, combos, and in-place CRN" =
  let catalog = load_catalog () in
  let prosper = load_prosper () in
  (* Off-color basic land in Rakdos rejected *)
  let check_prosper ~target_bracket ~cut ~add =
    match
      Refine.Deck_patch.validate_swap
        ~catalog
        ~target_bracket
        ~locked_cards:[]
        ~decklist:prosper
        ~cut
        ~add
    with
    | Ok () -> printf "prosper OK (-%s / +%s)\n" cut add
    | Error e -> printf "prosper ERR (-%s / +%s): %s\n" cut add e
  in
  check_prosper ~target_bracket:Bracket_2 ~cut:"Swamp" ~add:"Island";
  check_prosper ~target_bracket:Bracket_2 ~cut:"Swamp" ~add:"Wastes";
  check_prosper ~target_bracket:Bracket_2 ~cut:"Swamp" ~add:"Snow-Covered Wastes";
  (* Colorless commander rejects ANY colored card including basics, accepts colorless *)
  let kozilek_text =
    "Commander:\n1 Kozilek, the Great Distortion\n\nDeck:\n1 Sol Ring\n1 Mind Stone\n97 Wastes\n"
  in
  let kozilek = Decklist.of_string ~name:"Kozilek" kozilek_text |> Or_error.ok_exn in
  let check_kozilek ~cut ~add =
    match
      Refine.Deck_patch.validate_swap
        ~catalog
        ~target_bracket:Bracket_3
        ~locked_cards:[]
        ~decklist:kozilek
        ~cut
        ~add
    with
    | Ok () -> printf "kozilek OK (-%s / +%s)\n" cut add
    | Error e -> printf "kozilek ERR (-%s / +%s): %s\n" cut add e
  in
  check_kozilek ~cut:"Wastes" ~add:"Island";
  check_kozilek ~cut:"Wastes" ~add:"Sign in Blood";
  check_kozilek ~cut:"Wastes" ~add:"Arcane Signet";
  (* MDFC front-face normalization blocks duplicates and enforces locks *)
  let mdfc_text =
    "Commander:\n1 Prosper, Tome-Bound\n\nDeck:\n1 Malakir Rebirth // Malakir Mire\n1 Sol Ring\n97 Swamp\n"
  in
  let mdfc_dl = Decklist.of_string ~name:"MDFC" mdfc_text |> Or_error.ok_exn in
  let mdfc_dup =
    Refine.Deck_patch.validate_swap
      ~catalog
      ~target_bracket:Bracket_3
      ~locked_cards:[]
      ~decklist:mdfc_dl
      ~cut:"Sol Ring"
      ~add:"Malakir Rebirth"
  in
  let mdfc_lock =
    Refine.Deck_patch.validate_swap
      ~catalog
      ~target_bracket:Bracket_3
      ~locked_cards:[ "Malakir Rebirth" ]
      ~decklist:mdfc_dl
      ~cut:"Malakir Rebirth // Malakir Mire"
      ~add:"Glimpse the Impossible"
  in
  printf
    "mdfc_dup_rejected=%b mdfc_lock_rejected=%b\n"
    (Result.is_error mdfc_dup)
    (Result.is_error mdfc_lock);
  (* M2: Extra turn in B1 and 2-card infinite combo when before_floor is already B4 *)
  let combo_base_text =
    "Commander:\n1 Prosper, Tome-Bound\n\nDeck:\n1 Demonic Tutor\n1 Vampiric Tutor\n1 Jeska's Will\n1 Bolas's Citadel\n1 Sanguine Bond\n1 Mind Stone\n93 Swamp\n"
  in
  let combo_base = Decklist.of_string ~name:"ComboBase" combo_base_text |> Or_error.ok_exn in
  let combo_add =
    Refine.Deck_patch.validate_swap
      ~catalog
      ~target_bracket:Bracket_2
      ~locked_cards:[]
      ~decklist:combo_base
      ~cut:"Mind Stone"
      ~add:"Exquisite Blood"
  in
  printf "combo_on_b4_base_rejected=%b\n" (Result.is_error combo_add);
  (* M6: In-place replacement preserves card index for CRN *)
  let idx_before =
    List.findi prosper.mainboard ~f:(fun _ e ->
      String.Caseless.equal e.name "Demonic Tutor")
    |> Option.value_exn
    |> fst
  in
  let patched =
    Refine.Deck_patch.apply_swaps
      ~locked_cards:[]
      prosper
      [ "Demonic Tutor", "Glimpse the Impossible" ]
    |> Result.ok_or_failwith
  in
  let idx_after =
    List.findi patched.mainboard ~f:(fun _ e ->
      String.Caseless.equal e.name "Glimpse the Impossible")
    |> Option.value_exn
    |> fst
  in
  printf "in_place_crn_same_index=%b\n" (idx_before = idx_after);
  [%expect
    {|
    prosper ERR (-Swamp / +Island): Card "Island" has off-color identity (U)
    prosper OK (-Swamp / +Wastes)
    prosper OK (-Swamp / +Snow-Covered Wastes)
    kozilek ERR (-Wastes / +Island): Card "Island" has off-color identity (U)
    kozilek ERR (-Wastes / +Sign in Blood): Card "Sign in Blood" has off-color identity (B)
    kozilek OK (-Wastes / +Arcane Signet)
    mdfc_dup_rejected=true mdfc_lock_rejected=true
    combo_on_b4_base_rejected=true
    in_place_crn_same_index=true
    |}]
;;

let%expect_test "H5/H6/M1: Session collision, combined B3 GC cap, unknown proposal ID, partner legality, pod metadata round-trip" =
  let catalog = load_catalog () in
  let tmp_dir =
    Filename.concat
      Filename.temp_dir_name
      (sprintf "quadrille_refine_h56_%d" (Core_unix.getpid () |> Pid.to_int))
  in
  Core_unix.mkdir_p tmp_dir;
  Exn.protect
    ~finally:(fun () ->
      ignore (Sys_unix.command (sprintf "rm -rf %s" (Filename.quote tmp_dir)) : int))
    ~f:(fun () ->
      (* Partner commander deck passes Stage 0 legality with merged WR/UB colors *)
      let partner_text =
        "Commander:\n1 Tymna the Weaver\n1 Thrasios, Triton Hero\n\nDeck:\n1 Swords to Plowshares\n1 Counterspell\n1 Demonic Tutor\n1 Rampant Growth\n94 Forest\n"
      in
      let partner_dl = Decklist.of_string ~name:"Partners" partner_text |> Or_error.ok_exn in
      let s0_partner =
        Refine.Evaluator.run_stage_0 ~catalog ~target_bracket:Bracket_3 partner_dl
      in
      printf "partner_legality_issues=%d\n" (List.length s0_partner.legality_issues);
      (* Pod JSON metadata & primer survive create_session -> load -> current_decklist *)
      let pod = Decklist.Pod.of_file "../../data/playgroup_pod.json" |> Or_error.ok_exn in
      let seat0 = List.hd_exn pod in
      let sess =
        Refine.Session_store.create_session
          ~store_dir:tmp_dir
          ~id:"pod_seat0"
          ~decklist:seat0.deck
          ~target_bracket:Bracket_3
          ()
        |> Result.ok_or_failwith
      in
      (* H5: Duplicate explicit ID is rejected *)
      let dup_sess =
        Refine.Session_store.create_session
          ~store_dir:tmp_dir
          ~id:"pod_seat0"
          ~decklist:seat0.deck
          ~target_bracket:Bracket_3
          ()
      in
      printf "duplicate_session_rejected=%b\n" (Result.is_error dup_sess);
      let reloaded =
        Refine.Session_store.load ~store_dir:tmp_dir ~id:sess.id |> Result.ok_or_failwith
      in
      let dl_reloaded =
        Refine.Session_store.current_decklist reloaded |> Result.ok_or_failwith
      in
      let cmd_has_meta =
        List.hd_exn dl_reloaded.commanders
        |> fun (c : Decklist.Entry.t) -> Option.is_some c.metadata
      in
      printf
        "primer_preserved=%b cmd_meta_preserved=%b\n"
        (Option.is_some dl_reloaded.primer)
        cmd_has_meta;
      (* H6: Combined multi-proposal apply rejects exceeding Bracket 3's 3-GC cap *)
      let b3_deck_text =
        "Commander:\n1 Prosper, Tome-Bound\n\nDeck:\n1 Demonic Tutor\n1 Vampiric Tutor\n1 Mind Stone\n1 Sign in Blood\n95 Swamp\n"
      in
      let b3_dl = Decklist.of_string ~name:"B3Cap" b3_deck_text |> Or_error.ok_exn in
      let b3_sess =
        Refine.Session_store.create_session
          ~store_dir:tmp_dir
          ~id:"b3_cap_test"
          ~decklist:b3_dl
          ~target_bracket:Bracket_3
          ()
        |> Result.ok_or_failwith
      in
      (* Individually legal (2 -> 3 GCs), but together (2 -> 4 GCs) illegal for B3! *)
      let p1 =
        Refine.Proposer.build_validated_proposal
          ~catalog
          ~target_bracket:Bracket_3
          ~locked_cards:[]
          ~decklist:b3_dl
          ~id:"p1"
          ~cut:"Mind Stone"
          ~add:"The One Ring"
          ~reason:"Add GC 3a"
          ~source:"agent"
          ~evaluate_delta:false
          ()
        |> Result.ok_or_failwith
      in
      let p2 =
        Refine.Proposer.build_validated_proposal
          ~catalog
          ~target_bracket:Bracket_3
          ~locked_cards:[]
          ~decklist:b3_dl
          ~id:"p2"
          ~cut:"Sign in Blood"
          ~add:"Jeska's Will"
          ~reason:"Add GC 3b"
          ~source:"agent"
          ~evaluate_delta:false
          ()
        |> Result.ok_or_failwith
      in
      let b3_sess =
        Refine.Session_store.update_current_revision ~store_dir:tmp_dir b3_sess ~f:(fun r ->
          { r with proposals = [ p1; p2 ] })
        |> Result.ok_or_failwith
      in
      let unknown_err =
        Refine.Session_store.apply_proposals
          ~store_dir:tmp_dir
          ~catalog
          ~proposal_ids:[ "p1"; "p99" ]
          b3_sess
      in
      let both_flags_err =
        Refine.Session_store.apply_proposals
          ~store_dir:tmp_dir
          ~catalog
          ~proposal_ids:[ "p1" ]
          ~apply_all:true
          b3_sess
      in
      let combined_gc_err =
        Refine.Session_store.apply_proposals
          ~store_dir:tmp_dir
          ~catalog
          ~apply_all:true
          b3_sess
      in
      printf
        "unknown_id_rejected=%b both_flags_rejected=%b combined_gc_cap_rejected=%b\n"
        (Result.is_error unknown_err)
        (Result.is_error both_flags_err)
        (Result.is_error combined_gc_err));
  [%expect
    {|
    partner_legality_issues=0
    duplicate_session_rejected=true
    primer_preserved=true cmd_meta_preserved=true
    unknown_id_rejected=true both_flags_rejected=true combined_gc_cap_rejected=true
    |}]
;;

let%expect_test "H2/H3/M7: Mock HTTP LLM critique — hallucination rejection, chunked body, HTTP 500" =
  let catalog = load_catalog () in
  let prosper = load_prosper () in
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let with_mock_server ~raw_http f =
      let%bind server =
        Tcp.Server.create
          ~on_handler_error:`Ignore
          Tcp.Where_to_listen.of_port_chosen_by_os
          (fun _addr reader writer ->
            let%bind _ = Reader.read_line reader in
            Writer.write writer raw_http;
            let%bind () = Writer.flushed writer in
            Writer.close writer)
      in
      let port = Tcp.Server.listening_on server in
      Monitor.protect
        ~finally:(fun () -> Tcp.Server.close server)
        (fun () -> f port)
    in
    (* 1. Chunked 200 OK with markdown fences + 1 hallucinated card + 1 valid catalog swap *)
    let inner_json =
      {|```json
{"critique":"Cut tutor for smoother Bracket 2 play.","swaps":[{"cut":"Demonic Tutor","add":"Totally Fake Hallucinated Card","reason":"hallucinated"},{"cut":"Demonic Tutor","add":"Glimpse the Impossible","reason":"legal on-color draw"}]}
```|}
    in
    let openai_body =
      `Assoc
        [ ( "choices"
          , `List
              [ `Assoc
                  [ "finish_reason", `String "stop"
                  ; ( "message"
                    , `Assoc [ "role", `String "assistant"; "content", `String inner_json ] )
                  ]
              ] )
        ]
      |> Yojson.Safe.to_string
    in
    let chunked_body =
      sprintf "%x;ext=1\r\n%s\r\n0\r\n\r\n" (String.length openai_body) openai_body
    in
    let raw_ok =
      sprintf
        "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nTransfer-Encoding: chunked\r\n\r\n%s"
        chunked_body
    in
    let%bind ok_res =
      with_mock_server ~raw_http:raw_ok (fun port ->
        Refine.Proposer.critique_with_llm
          ~catalog
          ~target_bracket:Bracket_2
          ~locked_cards:[]
          ~host:"127.0.0.1"
          ~port
          ~evaluate_deltas:false
          ~max_swaps:2
          prosper)
    in
    (match ok_res with
     | Error e -> printf "unexpected error: %s\n" e
     | Ok (crit, props) ->
       printf
         "llm_ok: critique=%S valid_count=%d first_add=%s\n"
         crit
         (List.length props)
         (List.hd props |> Option.value_map ~default:"none" ~f:(fun p -> p.add)));
    (* 2. HTTP 500 surfaces status code cleanly *)
    let raw_500 =
      "HTTP/1.1 500 Internal Server Error\r\nContent-Type: application/json\r\n\r\n{\"error\":\"overloaded\"}"
    in
    let%map err_res =
      with_mock_server ~raw_http:raw_500 (fun port ->
        Refine.Proposer.critique_with_llm
          ~catalog
          ~target_bracket:Bracket_2
          ~locked_cards:[]
          ~host:"127.0.0.1"
          ~port
          ~evaluate_deltas:false
          prosper)
    in
    match err_res with
    | Ok _ -> printf "expected 500 error\n"
    | Error e -> printf "http_500_handled=%b\n" (String.is_substring e ~substring:"HTTP 500"));
  [%expect
    {|
    llm_ok: critique="Cut tutor for smoother Bracket 2 play." valid_count=1 first_add=Glimpse the Impossible
    http_500_handled=true
    |}]
;;

let%expect_test "Slice 4: External_pilot JSON decoding, NDJSON subprocess pilot, and hybrid remote Stage 3" =
  let catalog = load_catalog () in
  let aesi = load_aesi () in
  (* 1. Decision & talk JSON decoding (including non-object, duplicates, raw action validation) *)
  let prompt_prio = Quadrille_protocol.Action.Prompt_kind.Priority [ Pass; Pass ] in
  let cid1 = Quadrille_protocol.Ids.Card_instance_id.of_int 10 in
  let cid2 = Quadrille_protocol.Ids.Card_instance_id.of_int 20 in
  let prompt_atk =
    Quadrille_protocol.Action.Prompt_kind.Declare_attackers
      { eligible_attackers = [ cid1 ]
      ; legal_defenders = [ Quadrille_protocol.Seat.Seat_1 ]
      }
  in
  let prompt_blk =
    Quadrille_protocol.Action.Prompt_kind.Declare_blockers
      { incoming_attackers = [ cid1 ]; eligible_blockers = [ cid2 ] }
  in
  let prompt_opt =
    Quadrille_protocol.Action.Prompt_kind.Choose_options
      { header = "Pick 2"; min_choices = 2; max_choices = 2; options = [ "A"; "B" ] }
  in
  let ok_idx =
    Refine.External_pilot.parse_decision_json
      ~prompt:prompt_prio
      (`Assoc [ "choice_index", `Int 1 ])
  in
  let bad_idx =
    Refine.External_pilot.parse_decision_json
      ~prompt:prompt_prio
      (`Assoc [ "choice_index", `Int 9 ])
  in
  let non_obj_dec = Refine.External_pilot.parse_decision_json ~prompt:prompt_prio (`List []) in
  let dup_atk =
    Refine.External_pilot.parse_decision_json
      ~prompt:prompt_atk
      (`Assoc
        [ ( "attackers"
          , `List
              [ `Assoc [ "attacker", `Int 10; "defender", `String "Seat_1" ]
              ; `Assoc [ "attacker", `Int 10; "defender", `String "Seat_1" ]
              ] )
        ])
  in
  let dup_blk =
    Refine.External_pilot.parse_decision_json
      ~prompt:prompt_blk
      (`Assoc
        [ ( "blockers"
          , `List
              [ `Assoc [ "blocker", `Int 20; "attacker", `Int 10 ]
              ; `Assoc [ "blocker", `Int 20; "attacker", `Int 10 ]
              ] )
        ])
  in
  let dup_opt =
    Refine.External_pilot.parse_decision_json
      ~prompt:prompt_opt
      (`Assoc [ "option_indices", `List [ `Int 0; `Int 0 ] ])
  in
  let bad_raw_action =
    Refine.External_pilot.parse_decision_json
      ~prompt:prompt_atk
      (`Assoc
        [ "action", Quadrille_protocol.Action.yojson_of_t (Pass { standing_yield = None }) ])
  in
  let talk_ok =
    Refine.External_pilot.parse_talk_json
      (`Assoc [ "speak", `Bool true; "text", `String "Truce for 1 turn?" ])
  in
  let talk_silent =
    Refine.External_pilot.parse_talk_json (`Assoc [ "speak", `Bool false ])
  in
  let talk_non_obj = Refine.External_pilot.parse_talk_json (`List []) in
  printf
    "decode: ok=%b bad_idx=%b non_obj=%b dup_atk=%b dup_blk=%b dup_opt=%b bad_raw=%b talk=%b/%b/%b\n"
    (Result.is_ok ok_idx)
    (Result.is_error bad_idx)
    (Result.is_error non_obj_dec)
    (Result.is_error dup_atk)
    (Result.is_error dup_blk)
    (Result.is_error dup_opt)
    (Result.is_error bad_raw_action)
    (match talk_ok.submission with Speak _ -> true | Silent -> false)
    (match talk_silent.submission with Silent -> true | Speak _ -> false)
    (match talk_non_obj.submission with Silent -> true | Speak _ -> false);
  (* 2. Subprocess NDJSON pilot running Seat 0 inside Stage 3 on Cr_engine *)
  let py_script =
    "import sys, json\n\
     for line in sys.stdin:\n\
     \  msg = json.loads(line)\n\
     \  k = msg.get('kind')\n\
     \  if k == 'decision_request':\n\
     \    p = msg['prompt']['kind']\n\
     \    if p == 'priority': print(json.dumps({'choice_index': 0}), flush=True)\n\
     \    elif p == 'declare_attackers': print(json.dumps({'attackers': []}), flush=True)\n\
     \    elif p == 'declare_blockers': print(json.dumps({'blockers': []}), flush=True)\n\
     \    else:\n\
     \      mn = msg['prompt'].get('min_choices', 0)\n\
     \      print(json.dumps({'option_indices': list(range(mn))}), flush=True)\n\
     \  elif k == 'talk_request':\n\
     \    print(json.dumps({'speak': False}), flush=True)\n\
     \  elif k == 'game_over':\n\
     \    break\n"
  in
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%bind s3_sub =
      Refine.Evaluator.run_stage_3
        ~catalog
        ~target_bracket:Bracket_3
        ~engine:Match_runner.Engine_kind.Cr_engine
        ~pilot_mode:"hybrid-subprocess-seat0+heuristic"
        ~make_seat_0_agent:(fun () ->
          Refine.External_pilot.create_subprocess_agent
            ~prog:"python3"
            ~args:[ "-u"; "-c"; py_script ]
            ~name:"py-test-pilot"
            ())
        ~benchmark_pod_path:"../../data/playgroup_pod.json"
        ~num_games:1
        ~max_turns:5
        ~base_seed:123
        ~concurrency:1
        aesi
      >>| Or_error.ok_exn
    in
    printf
      "subprocess_s3: mode=%s games=%d failed=%d\n"
      s3_sub.pilot_mode
      s3_sub.games_played
      s3_sub.failed_games;
    (* 3. Hybrid remote Stage 3 server enforces Seat_0 (rejecting Seat_2 hijack) *)
    let port_ivar = Ivar.create () in
    let server_d =
      Refine.External_pilot.run_hybrid_remote_stage_3
        ~catalog
        ~target_bracket:Bracket_3
        ~engine:Match_runner.Engine_kind.Cr_engine
        ~rpc_port:0
        ~json_port:0
        ~seed:124
        ~max_turns:5
        ~benchmark_pod_path:"../../data/playgroup_pod.json"
        ~on_listening:(fun ~rpc_port ~json_port:_ -> Ivar.fill_if_empty port_ivar rpc_port)
        aesi
    in
    let%bind rpc_port = Ivar.read port_ivar in
    let bad_seat_agent =
      Quadrille_pod.Heuristic_agent.create ~name:"hijacker" ~persona:Politician ()
    in
    let%bind hijack_res =
      Quadrille_pod.Rpc_server.run_async_rpc_seat_client
        ~host:"127.0.0.1"
        ~port:rpc_port
        ~preferred_seat:Quadrille_protocol.Seat.Seat_2
        ~agent:bad_seat_agent
        ()
    in
    let remote_agent =
      Quadrille_pod.Heuristic_agent.create ~name:"remote-seat0" ~persona:Politician ()
    in
    let%bind client_res =
      Quadrille_pod.Rpc_server.run_async_rpc_seat_client
        ~host:"127.0.0.1"
        ~port:rpc_port
        ~agent:remote_agent
        ()
    in
    let%map s3_remote = server_d >>| Or_error.ok_exn in
    printf
      "remote_s3: hijack_rejected=%b client_ok=%b mode=%s games=%d failed=%d\n"
      (Result.is_error hijack_res)
      (Result.is_ok client_res)
      s3_remote.pilot_mode
      s3_remote.games_played
      s3_remote.failed_games);
  [%expect
    {|
    decode: ok=true bad_idx=true non_obj=true dup_atk=true dup_blk=true dup_opt=true bad_raw=true talk=true/true/true
    subprocess_s3: mode=hybrid-subprocess-seat0+heuristic games=1 failed=0
    remote_s3: hijack_rejected=true client_ok=true mode=hybrid-remote-seat0+heuristic games=1 failed=0
    |}]
;;

let%expect_test "Engine_kind backward-compatible deserialization of legacy persisted tags" =
  let legacy_tag = String.capitalize "core_engine" in
  let legacy_json_list = Yojson.Safe.from_string (sprintf "[\"%s\"]" legacy_tag) in
  let legacy_json_str = Yojson.Safe.from_string (sprintf "\"%s\"" legacy_tag) in
  let legacy_json_short = Yojson.Safe.from_string "\"core\"" in
  let cr_json_list = Yojson.Safe.from_string "[\"Cr_engine\"]" in
  let cr_json_short = Yojson.Safe.from_string "\"cr\"" in
  let legacy_sexp = Sexp.Atom legacy_tag in
  let legacy_sexp_short = Sexp.Atom "core" in
  let cr_sexp = Sexp.Atom "Cr_engine" in
  let decoded_all_cr =
    List.for_all
      [ Match_runner.Engine_kind.t_of_yojson legacy_json_list
      ; Match_runner.Engine_kind.t_of_yojson legacy_json_str
      ; Match_runner.Engine_kind.t_of_yojson legacy_json_short
      ; Match_runner.Engine_kind.t_of_yojson cr_json_list
      ; Match_runner.Engine_kind.t_of_yojson cr_json_short
      ; Match_runner.Engine_kind.t_of_sexp legacy_sexp
      ; Match_runner.Engine_kind.t_of_sexp legacy_sexp_short
      ; Match_runner.Engine_kind.t_of_sexp cr_sexp
      ]
      ~f:(Match_runner.Engine_kind.equal Match_runner.Engine_kind.Cr_engine)
  in
  let bad_json_rejected =
    Exn.does_raise (fun () ->
      ignore
        (Match_runner.Engine_kind.t_of_yojson (Yojson.Safe.from_string "[\"bogus\"]")
          : Match_runner.Engine_kind.t))
  in
  let bad_sexp_rejected =
    Exn.does_raise (fun () ->
      ignore
        (Match_runner.Engine_kind.t_of_sexp (Sexp.Atom "bogus")
          : Match_runner.Engine_kind.t))
  in
  printf
    "decoded_all_cr=%b bad_json_rejected=%b bad_sexp_rejected=%b\n"
    decoded_all_cr
    bad_json_rejected
    bad_sexp_rejected;
  [%expect {| decoded_all_cr=true bad_json_rejected=true bad_sexp_rejected=true |}]
;;

let%expect_test "Dec 14, 2026 Brackets: PFM GC cap, B3 no 2-card combos, B4 no MLD in Proposer & Deck_patch" =
  let catalog = load_catalog () in
  (* 1. Deck with 1 PFM GC (Ancient Tomb) + late 2-card combo targeting Bracket 3 (Clash) *)
  let b3_violator_text =
    "Commander:\n1 Prosper, Tome-Bound\n\nDeck:\n\
     1 Ancient Tomb\n1 Exquisite Blood\n1 Sanguine Bond\n1 Mind Stone\n1 Sign in Blood\n\
     94 Swamp\n"
  in
  let b3_violator =
    Decklist.of_string ~name:"B3Violator" b3_violator_text |> Or_error.ok_exn
  in
  let b3_props =
    Refine.Proposer.propose_programmatic
      ~catalog
      ~target_bracket:Bracket_3
      ~locked_cards:[]
      ~max_swaps:4
      ~evaluate_deltas:false
      b3_violator
  in
  let cuts_ancient_tomb =
    List.exists b3_props ~f:(fun p -> String.Caseless.equal p.cut "Ancient Tomb")
  in
  let breaks_late_combo =
    List.exists b3_props ~f:(fun p ->
      String.Caseless.equal p.cut "Sanguine Bond"
      || String.Caseless.equal p.cut "Exquisite Blood")
  in
  (* Reject adding a PFM GC in Bracket 3 even when total GCs = 0 *)
  let clean_b3_text =
    "Commander:\n1 Prosper, Tome-Bound\n\nDeck:\n\
     1 Mind Stone\n1 Sanguine Bond\n97 Swamp\n"
  in
  let clean_b3 = Decklist.of_string ~name:"CleanB3" clean_b3_text |> Or_error.ok_exn in
  let add_pfm_in_b3 =
    Refine.Deck_patch.validate_swap
      ~catalog
      ~target_bracket:Bracket_3
      ~locked_cards:[]
      ~decklist:clean_b3
      ~cut:"Mind Stone"
      ~add:"Mox Opal"
  in
  let add_late_combo_in_b3 =
    Refine.Deck_patch.validate_swap
      ~catalog
      ~target_bracket:Bracket_3
      ~locked_cards:[]
      ~decklist:clean_b3
      ~cut:"Mind Stone"
      ~add:"Exquisite Blood"
  in
  (* 2. Deck with MLD (Blood Moon) targeting Bracket 4 (High-Power): Proposer cuts MLD and Deck_patch rejects adding MLD *)
  let b4_mld_text =
    "Commander:\n1 Prosper, Tome-Bound\n\nDeck:\n\
     1 Blood Moon\n1 Mind Stone\n97 Swamp\n"
  in
  let b4_mld = Decklist.of_string ~name:"B4Mld" b4_mld_text |> Or_error.ok_exn in
  let b4_props =
    Refine.Proposer.propose_programmatic
      ~catalog
      ~target_bracket:Bracket_4
      ~locked_cards:[]
      ~max_swaps:2
      ~evaluate_deltas:false
      b4_mld
  in
  let cuts_mld_for_b4 =
    List.exists b4_props ~f:(fun p -> String.Caseless.equal p.cut "Blood Moon")
  in
  let add_mld_in_b4 =
    Refine.Deck_patch.validate_swap
      ~catalog
      ~target_bracket:Bracket_4
      ~locked_cards:[]
      ~decklist:clean_b3
      ~cut:"Mind Stone"
      ~add:"Blood Moon"
  in
  let add_mld_in_b5 =
    Refine.Deck_patch.validate_swap
      ~catalog
      ~target_bracket:Bracket_5
      ~locked_cards:[]
      ~decklist:clean_b3
      ~cut:"Mind Stone"
      ~add:"Blood Moon"
  in
  printf
    "cuts_ancient_tomb=%b breaks_late_combo=%b add_pfm_b3_err=%b add_late_combo_b3_err=%b \
     cuts_mld_b4=%b add_mld_b4_err=%b add_mld_b5_ok=%b\n"
    cuts_ancient_tomb
    breaks_late_combo
    (Result.is_error add_pfm_in_b3)
    (Result.is_error add_late_combo_in_b3)
    cuts_mld_for_b4
    (Result.is_error add_mld_in_b4)
    (Result.is_ok add_mld_in_b5);
  [%expect
    {| cuts_ancient_tomb=true breaks_late_combo=true add_pfm_b3_err=true add_late_combo_b3_err=true cuts_mld_b4=true add_mld_b4_err=true add_mld_b5_ok=true |}]
;;




let%test_unit "Circus revisions retain both auxiliary decks and their coverage" =
  let catalog = load_catalog () in
  let deck = Decklist.of_file "../../decks/examples/circus_of_value.txt" |> Or_error.ok_exn in
  let apply add =
    Refine.Deck_patch.apply_swaps ~locked_cards:[] deck [ "Snap", add ]
  in
  assert (Result.is_error (apply "Big Score"));
  let patched = apply "Island" |> Result.ok_or_failwith in
  let restored =
    Refine.Deck_patch.render_decklist patched |> Decklist.of_string |> Or_error.ok_exn
  in
  let names entries = List.map entries ~f:(fun (e : Decklist.Entry.t) -> e.name) in
  [%test_eq: int] 100 (Decklist.total_cards restored);
  [%test_eq: string list] (names deck.attractions) (names restored.attractions);
  [%test_eq: string list] (names deck.sideboard) (names restored.sideboard);
  let stage = Refine.Evaluator.run_stage_0 ~catalog ~target_bracket:Bracket_4 restored in
  [%test_eq: string list] [] stage.legality_issues;
  let coverage = stage.dsl_coverage in
  [%test_eq: int * int * int * int]
    (145, 143, 2, 0)
    ( coverage.total_cards
    , coverage.full_cards
    , coverage.partial_cards
    , coverage.fallback_cards )
;;
