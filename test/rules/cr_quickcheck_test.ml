open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types

(* ========================================================================= *)
(* Pod Presets (playgroup JSON loaded once via lazy) *)
(* ========================================================================= *)

let playgroup_pod_lazy : (Seat.t * Deck.t) list Lazy.t =
  lazy (Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith)
;;

module Pod_preset = struct
  type t =
    | Playgroup_4p
    | Sample_4p
    | Non_contiguous_3p
    | Duel_2p
  [@@deriving sexp, compare, equal, enumerate]

  let decks = function
    | Playgroup_4p -> Lazy.force playgroup_pod_lazy
    | Sample_4p -> Sample_decks.default_pod
    | Non_contiguous_3p ->
      [ Seat.Seat_0, Sample_decks.azorius_control
      ; Seat.Seat_2, Sample_decks.golgari_attrition
      ; Seat.Seat_3, Sample_decks.gruul_stompy
      ]
    | Duel_2p ->
      [ Seat.Seat_0, Sample_decks.boros_aggro; Seat.Seat_2, Sample_decks.azorius_control ]
  ;;

  let quickcheck_generator : t Quickcheck.Generator.t =
    Quickcheck.Generator.weighted_union
      [ 3.0, Quickcheck.Generator.return Playgroup_4p
      ; 3.0, Quickcheck.Generator.return Sample_4p
      ; 2.0, Quickcheck.Generator.return Non_contiguous_3p
      ; 2.0, Quickcheck.Generator.return Duel_2p
      ]
  ;;
end

(* ========================================================================= *)
(* Trace DSL & Shrinker *)
(* ========================================================================= *)

module Standing_yield_choice = struct
  type t =
    | None_yield
    | Until_my_turn
    | Until_combat
    | Wake_on_high_leverage
  [@@deriving sexp, compare, equal, enumerate]

  let to_option = function
    | None_yield -> None
    | Until_my_turn -> Some Action.Standing_yield.Until_my_turn
    | Until_combat -> Some Action.Standing_yield.Until_combat
    | Wake_on_high_leverage -> Some Action.Standing_yield.Wake_on_high_leverage
  ;;

  let quickcheck_generator : t Quickcheck.Generator.t =
    Quickcheck.Generator.weighted_union
      [ 4.0, Quickcheck.Generator.return None_yield
      ; 1.0, Quickcheck.Generator.return Until_my_turn
      ; 1.0, Quickcheck.Generator.return Until_combat
      ; 1.0, Quickcheck.Generator.return Wake_on_high_leverage
      ]
  ;;
end

module Priority_pref = struct
  type t =
    | Prefer_land_then_spell of { pick : int }
    | Prefer_spell_then_land of { pick : int }
    | Pick_any_non_pass of { pick : int }
    | Pass_with_yield of { yield : Standing_yield_choice.t }
  [@@deriving sexp, compare, equal]

  let quickcheck_generator : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    Quickcheck.Generator.weighted_union
      [ ( 4.0
        , let%map pick = Int.gen_incl 0 31 in
          Prefer_land_then_spell { pick } )
      ; ( 3.0
        , let%map pick = Int.gen_incl 0 31 in
          Prefer_spell_then_land { pick } )
      ; ( 2.0
        , let%map pick = Int.gen_incl 0 31 in
          Pick_any_non_pass { pick } )
      ; ( 2.0
        , let%map yield = Standing_yield_choice.quickcheck_generator in
          Pass_with_yield { yield } )
      ]
  ;;
end

module Illegal_kind = struct
  type t =
    | Out_of_range_index of { negative : bool }
    | Wrong_prompt_variant
    | Out_of_turn_seat of { offset : int }
    | Invalid_option_indices of { duplicate : bool }
    | Invalid_defender_or_attacker
  [@@deriving sexp, compare, equal]

  let quickcheck_generator : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    Quickcheck.Generator.weighted_union
      [ ( 2.0
        , let%map negative = Bool.quickcheck_generator in
          Out_of_range_index { negative } )
      ; 2.0, return Wrong_prompt_variant
      ; ( 2.0
        , let%map offset = Int.gen_incl 1 3 in
          Out_of_turn_seat { offset } )
      ; ( 2.0
        , let%map duplicate = Bool.quickcheck_generator in
          Invalid_option_indices { duplicate } )
      ; 2.0, return Invalid_defender_or_attacker
      ]
  ;;
end

module Step_op = struct
  type t =
    | Legal_decision of
        { priority_pref : Priority_pref.t
        ; subset_mask : int
        ; target_pick : int
        ; speak_on_talk : bool
        }
    | Illegal_injection of { kind : Illegal_kind.t }
    | Toggle_hold_priority of
        { seat_pick : int
        ; enabled : bool
        }
    | Toggle_standing_yield of
        { seat_pick : int
        ; yield : Standing_yield_choice.t
        }
    | Reveal_hidden_card of
        { owner_pick : int
        ; viewer_pick : int
        ; from_library : bool
        ; card_pick : int
        }
  [@@deriving sexp, compare, equal]

  let gen_with_reveal_weight ~reveal_weight : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    let legal_gen =
      let%map priority_pref = Priority_pref.quickcheck_generator
      and subset_mask = Int.gen_incl 0 127
      and target_pick = Int.gen_incl 0 31
      and speak_on_talk = Bool.quickcheck_generator in
      Legal_decision { priority_pref; subset_mask; target_pick; speak_on_talk }
    in
    let illegal_gen =
      let%map kind = Illegal_kind.quickcheck_generator in
      Illegal_injection { kind }
    in
    let hold_gen =
      let%map seat_pick = Int.gen_incl 0 3
      and enabled = Bool.quickcheck_generator in
      Toggle_hold_priority { seat_pick; enabled }
    in
    let yield_gen =
      let%map seat_pick = Int.gen_incl 0 3
      and yield = Standing_yield_choice.quickcheck_generator in
      Toggle_standing_yield { seat_pick; yield }
    in
    let reveal_gen =
      let%map owner_pick = Int.gen_incl 0 3
      and viewer_pick = Int.gen_incl 0 3
      and from_library = Bool.quickcheck_generator
      and card_pick = Int.gen_incl 0 99 in
      Reveal_hidden_card { owner_pick; viewer_pick; from_library; card_pick }
    in
    let base = [ 12.0, legal_gen; 2.0, illegal_gen; 1.0, hold_gen; 1.0, yield_gen ] in
    let weighted =
      if Float.(reveal_weight > 0.0) then (reveal_weight, reveal_gen) :: base else base
    in
    Quickcheck.Generator.weighted_union weighted
  ;;
end

module Cr_trace = struct
  type t =
    { seed : int
    ; pod_preset : Pod_preset.t
    ; max_turns : int
    ; enable_talk : bool
    ; ops : Step_op.t list
    }
  [@@deriving sexp, compare, equal]

  let shrink_ops (ops : Step_op.t list) : Step_op.t list Sequence.t =
    let len = List.length ops in
    let halved =
      if len < 4
      then Sequence.empty
      else (
        let mid = len / 2 in
        let quarter = Int.max 1 (len / 4) in
        Sequence.of_list
          [ List.take ops mid
          ; List.drop ops mid
          ; List.take ops (len - quarter)
          ; List.drop ops quarter
          ])
    in
    let single_drops =
      Quickcheck.Shrinker.shrink
        (List.quickcheck_shrinker (Quickcheck.Shrinker.empty ()))
        ops
    in
    Sequence.append halved single_drops
  ;;

  let shrink_max_turns (max_turns : int) : int Sequence.t =
    if max_turns <= 1
    then Sequence.empty
    else
      List.dedup_and_sort
        ~compare:Int.compare
        [ 1; Int.max 1 (max_turns / 2); max_turns - 1 ]
      |> List.filter ~f:(fun n -> n < max_turns)
      |> Sequence.of_list
  ;;

  let shrinker : t Quickcheck.Shrinker.t =
    Quickcheck.Shrinker.create (fun t ->
      let ops_shrinks = Sequence.map (shrink_ops t.ops) ~f:(fun ops -> { t with ops }) in
      let turn_shrinks =
        Sequence.map (shrink_max_turns t.max_turns) ~f:(fun max_turns ->
          { t with max_turns })
      in
      Sequence.append ops_shrinks turn_shrinks)
  ;;

  let gen ~min_ops ~max_ops ~reveal_weight : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    let%bind seed = Int.gen_incl 1 100_000 in
    let%bind pod_preset = Pod_preset.quickcheck_generator in
    let%bind max_turns = Int.gen_incl 3 12 in
    let%bind enable_talk = Bool.quickcheck_generator in
    let%bind num_ops = Int.gen_incl min_ops max_ops in
    let%map ops =
      Quickcheck.Generator.list_with_length
        num_ops
        (Step_op.gen_with_reveal_weight ~reveal_weight)
    in
    { seed; pod_preset; max_turns; enable_talk; ops }
  ;;
end

(* ========================================================================= *)
(* Prompt-Aware Legal & Adversarial Action Synthesis *)
(* ========================================================================= *)

let pick_mod list idx =
  match list with
  | [] -> None
  | _ ->
    let len = List.length list in
    let i = ((idx mod len) + len) mod len in
    List.nth list i
;;

let synthesize_legal_priority
  (pref : Priority_pref.t)
  (choices : Action.Legal_choice.t list)
  : Action.t
  =
  let indexed = List.mapi choices ~f:(fun i c -> i, c) in
  let lands =
    List.filter indexed ~f:(fun (_, c) ->
      match c with
      | Action.Legal_choice.Play_land _ -> true
      | Pass | Cast_spell _ | Special_action _ -> false)
  in
  let spells =
    List.filter indexed ~f:(fun (_, c) ->
      match c with
      | Action.Legal_choice.Cast_spell _ -> true
      | Pass | Play_land _ | Special_action _ -> false)
  in
  let non_pass =
    List.filter indexed ~f:(fun (_, c) ->
      match c with
      | Action.Legal_choice.Pass -> false
      | Play_land _ | Cast_spell _ | Special_action _ -> true)
  in
  let choose_from ~pick pool fallback =
    match pick_mod pool pick with
    | Some (index, _) -> Action.Choose_legal_index { index; mana_constraint = None }
    | None ->
      (match pick_mod fallback pick with
       | Some (index, _) -> Action.Choose_legal_index { index; mana_constraint = None }
       | None -> Action.Pass { standing_yield = None })
  in
  match pref with
  | Prefer_land_then_spell { pick } -> choose_from ~pick lands spells
  | Prefer_spell_then_land { pick } -> choose_from ~pick spells lands
  | Pick_any_non_pass { pick } -> choose_from ~pick non_pass []
  | Pass_with_yield { yield } ->
    Action.Pass { standing_yield = Standing_yield_choice.to_option yield }
;;

let synthesize_legal_attackers
  engine
  ~eligible_attackers
  ~legal_defenders
  ~subset_mask
  ~target_pick
  : Action.t
  =
  if List.is_empty eligible_attackers || List.is_empty legal_defenders
  then Action.Declare_attackers []
  else (
    let eval = Cr_engine.Inspect.evaluated_battlefield engine in
    let assignments =
      List.filter_mapi eligible_attackers ~f:(fun idx aid ->
        let obj = Cr_engine.Inspect.find_object engine aid in
        let ev = Map.find eval aid in
        let cant_attack =
          match ev with
          | Some e -> e.cant_attack_seats
          | None -> []
        in
        let free_defs =
          List.filter legal_defenders ~f:(fun d ->
            (not (List.mem cant_attack d ~equal:Seat.equal))
            && Cr_engine.Inspect.attack_tax_against engine ~defender:d ~num_attackers:1
               = 0)
        in
        match obj with
        | Some o when not (Set.is_empty o.goaded_by) ->
          let non_goaders =
            List.filter free_defs ~f:(fun d -> not (Set.mem o.goaded_by d))
          in
          let pool = if List.is_empty non_goaders then free_defs else non_goaders in
          pick_mod pool (target_pick + idx)
          |> Option.map ~f:(fun defender ->
            { Action.Attack_assignment.attacker = aid; defender })
        | _ ->
          let bit = (subset_mask lsr (idx mod 30)) land 1 in
          if bit = 1
          then
            pick_mod free_defs (target_pick + idx)
            |> Option.map ~f:(fun defender ->
              { Action.Attack_assignment.attacker = aid; defender })
          else None)
    in
    Action.Declare_attackers assignments)
;;

let can_block_candidate
  engine
  (eval : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  ~blocker
  ~attacker
  =
  match
    ( Cr_engine.Inspect.find_object engine blocker
    , Map.find eval blocker
    , Map.find eval attacker )
  with
  | Some _, Some bev, Some aev ->
    if bev.cant_block
    then false
    else if Evaluated_characteristics.has_keyword aev Cant_be_blocked
    then false
    else if Evaluated_characteristics.has_keyword aev Flying
    then
      Evaluated_characteristics.has_keyword bev Flying
      || Evaluated_characteristics.has_keyword bev Reach
    else true
  | _ -> false
;;

let synthesize_legal_blockers
  engine
  ~incoming_attackers
  ~eligible_blockers
  ~subset_mask
  ~target_pick
  : Action.t
  =
  if List.is_empty incoming_attackers || List.is_empty eligible_blockers
  then Action.Declare_blockers []
  else (
    let eval = Cr_engine.Inspect.evaluated_battlefield engine in
    let raw_blocks =
      List.filter_mapi eligible_blockers ~f:(fun idx blocker ->
        let bit = (subset_mask lsr (idx mod 30)) land 1 in
        if bit = 0
        then None
        else (
          let legal_targets =
            List.filter incoming_attackers ~f:(fun attacker ->
              can_block_candidate engine eval ~blocker ~attacker)
          in
          pick_mod legal_targets (target_pick + idx)
          |> Option.map ~f:(fun attacker -> { Action.Block_assignment.blocker; attacker })))
    in
    (* Drop single-blocker assignments onto Menace attackers so synthesized blocks stay
       legal. *)
    let blocks =
      List.filter raw_blocks ~f:(fun { attacker; _ } ->
        match Map.find eval attacker with
        | Some aev when Evaluated_characteristics.has_keyword aev Menace ->
          let count =
            List.count raw_blocks ~f:(fun b ->
              Ids.Card_instance_id.equal b.attacker attacker)
          in
          count >= 2
        | _ -> true)
    in
    Action.Declare_blockers blocks)
;;

let synthesize_legal_choose_options
  ~min_choices
  ~max_choices
  ~options
  ~subset_mask
  ~target_pick
  : Action.t
  =
  let n = List.length options in
  if n = 0 || max_choices <= 0
  then Action.Choose_option_indices []
  else (
    let upper = Int.min n max_choices in
    let lower = Int.min upper (Int.max 0 min_choices) in
    let span = Int.max 1 (upper - lower + 1) in
    let count = lower + (subset_mask mod span) in
    let start = target_pick mod n in
    let indices = List.init count ~f:(fun offset -> (start + offset) mod n) in
    Action.Choose_option_indices indices)
;;

let synthesize_illegal
  ~(expected_seat : Seat.t)
  ~(prompt : Action.Prompt_kind.t)
  ~(kind : Illegal_kind.t)
  : Seat.t * Action.t
  =
  match kind with
  | Out_of_range_index { negative } ->
    (match prompt with
     | Priority choices ->
       let index = if negative then -1 else List.length choices + 7 in
       expected_seat, Action.Choose_legal_index { index; mana_constraint = None }
     | Choose_options { options; _ } ->
       let index = if negative then -1 else List.length options + 5 in
       expected_seat, Action.Choose_option_indices [ index ]
     | Declare_attackers _ | Declare_blockers _ ->
       expected_seat, Action.Choose_legal_index { index = -1; mana_constraint = None })
  | Wrong_prompt_variant ->
    (match prompt with
     | Priority _ -> expected_seat, Action.Declare_attackers []
     | Declare_attackers _ | Declare_blockers _ | Choose_options _ ->
       expected_seat, Action.Pass { standing_yield = None })
  | Out_of_turn_seat { offset } ->
    let delta = (((offset mod 3) + 3) mod 3) + 1 in
    let wrong_seat =
      Seat.of_int ((Seat.to_int expected_seat + delta) mod 4) |> Option.value_exn
    in
    wrong_seat, Action.Pass { standing_yield = None }
  | Invalid_option_indices { duplicate } ->
    (match prompt with
     | Choose_options { min_choices; max_choices; options; _ } ->
       let n = List.length options in
       let bad =
         if duplicate && n > 0
         then [ 0; 0 ]
         else if min_choices > 0
         then []
         else if max_choices < n
         then List.init (max_choices + 1) ~f:Fn.id
         else [ n + 3 ]
       in
       expected_seat, Action.Choose_option_indices bad
     | Priority _ | Declare_attackers _ | Declare_blockers _ ->
       expected_seat, Action.Choose_option_indices [ 0; 0 ])
  | Invalid_defender_or_attacker ->
    (match prompt with
     | Declare_attackers { eligible_attackers; legal_defenders } ->
       let invalid_defenders =
         List.filter Seat.all ~f:(fun s ->
           not (List.mem legal_defenders s ~equal:Seat.equal))
       in
       let bad_defender =
         List.find invalid_defenders ~f:(fun s -> not (Seat.equal s expected_seat))
         |> Option.value ~default:expected_seat
       in
       let attacker =
         List.hd eligible_attackers
         |> Option.value ~default:(Ids.Card_instance_id.of_int 999_999)
       in
       expected_seat, Action.Declare_attackers [ { attacker; defender = bad_defender } ]
     | Declare_blockers { incoming_attackers; _ } ->
       let attacker =
         List.hd incoming_attackers
         |> Option.value ~default:(Ids.Card_instance_id.of_int 999_998)
       in
       ( expected_seat
       , Action.Declare_blockers
           [ { blocker = Ids.Card_instance_id.of_int 999_999; attacker } ] )
     | Priority _ | Choose_options _ ->
       ( expected_seat
       , Action.Declare_attackers
           [ { attacker = Ids.Card_instance_id.of_int 999_999; defender = expected_seat }
           ] ))
;;

(* ========================================================================= *)
(* Deterministic Trace Executor *)
(* ========================================================================= *)

module Run_summary = struct
  type t =
    { legal_ok : int
    ; legal_err : int
    ; illegal_rejected : int
    ; talk_windows : int
    ; reveals : int
    ; hidden_info_checks : int
    ; max_turn_reached : int
    ; finished : bool
    ; events : Event.t list
    }
end

let run_trace ?(check_invariants = true) ?(check_hidden_info = false) (trace : Cr_trace.t)
  : Run_summary.t
  =
  let decks = Pod_preset.decks trace.pod_preset in
  let engine =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 1)
      ~seed:trace.seed
      ~max_turns:trace.max_turns
      ~enable_talk:trace.enable_talk
      ~decks
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants engine check_invariants;
  if check_invariants then Cr_engine.invariant engine;
  let legal_ok = ref 0 in
  let legal_err = ref 0 in
  let illegal_rejected = ref 0 in
  let talk_windows = ref 0 in
  let reveals = ref 0 in
  let hidden_info_checks = ref 0 in
  let finished = ref false in
  let seats = Cr_engine.Inspect.seats engine in
  let check_hidden () =
    if check_hidden_info
    then (
      Cr_engine.Inspect.check_hidden_info_invariant engine;
      incr hidden_info_checks)
  in
  let rec advance_past_talk ~step_idx ~speak_on_talk =
    match Cr_engine.advance engine with
    | Engine_intf.Step_result.Finished _ ->
      finished := true;
      None
    | Needs_talk { trigger; seats_to_ask } ->
      incr talk_windows;
      List.iteri seats_to_ask ~f:(fun seat_i seat ->
        let submission =
          if speak_on_talk
          then
            Table_talk.Submission.Speak
              { text =
                  sprintf
                    "Turn %d %s step %d #%d"
                    (Cr_engine.Inspect.turn engine)
                    (Seat.to_string seat)
                    step_idx
                    seat_i
              ; private_plan = Some (sprintf "plan-%d-%d" step_idx seat_i)
              }
          else Table_talk.Submission.Silent
        in
        Cr_engine.record_speech engine seat trigger submission);
      if check_invariants then Cr_engine.invariant engine;
      advance_past_talk ~step_idx ~speak_on_talk
    | Needs_decision { seat; prompt; tier = _ } ->
      (* Only the first run decodes the suspension. Compare its complete
         event stream with an otherwise identical uninterrupted replay. *)
      if check_invariants then Cr_engine.Inspect.round_trip_suspension engine;
      check_hidden ();
      Some (seat, prompt)
  in
  List.iteri trace.ops ~f:(fun step_idx op ->
    if not !finished
    then (
      match op with
      | Step_op.Toggle_hold_priority { seat_pick; enabled } ->
        Option.iter (pick_mod seats seat_pick) ~f:(fun seat ->
          Cr_engine.Inspect.set_hold_priority engine seat enabled;
          if check_invariants then Cr_engine.invariant engine)
      | Toggle_standing_yield { seat_pick; yield } ->
        Option.iter (pick_mod seats seat_pick) ~f:(fun seat ->
          Cr_engine.Inspect.set_standing_yield
            engine
            seat
            (Standing_yield_choice.to_option yield);
          if check_invariants then Cr_engine.invariant engine)
      | Reveal_hidden_card { owner_pick; viewer_pick; from_library; card_pick } ->
        let alive = List.filter seats ~f:(Cr_engine.Inspect.is_alive engine) in
        (match pick_mod alive owner_pick with
         | None -> ()
         | Some owner ->
           let viewer_pool =
             let opps = List.filter alive ~f:(fun s -> not (Seat.equal s owner)) in
             if from_library || List.is_empty opps then alive else opps
           in
           (match pick_mod viewer_pool viewer_pick with
            | None -> ()
            | Some viewer ->
              let cards =
                if from_library
                then Cr_engine.Inspect.library engine owner
                else Cr_engine.Inspect.hand engine owner
              in
              Option.iter (pick_mod cards card_pick) ~f:(fun obj ->
                Cr_engine.reveal_card_to_seat engine ~card_id:obj.id ~viewer;
                incr reveals;
                if check_invariants then Cr_engine.invariant engine;
                check_hidden ())))
      | Illegal_injection { kind } ->
        (match advance_past_talk ~step_idx ~speak_on_talk:false with
         | None -> ()
         | Some (expected_seat, prompt) ->
           let prompt_before = Cr_engine.Inspect.pending_prompt engine in
           let before = Cr_engine.Inspect.gameplay_snapshot engine in
           let submit_seat, bad_action =
             synthesize_illegal ~expected_seat ~prompt ~kind
           in
           (match Cr_engine.apply_action engine submit_seat bad_action with
            | Error _ ->
              incr illegal_rejected;
              if not (Sexp.equal before (Cr_engine.Inspect.gameplay_snapshot engine))
              then
                raise_s
                  [%message
                    "Illegal action changed gameplay state"
                      (step_idx : int)
                      (kind : Illegal_kind.t)
                      (submit_seat : Seat.t)
                      (bad_action : Action.t)];
              let prompt_after = Cr_engine.Inspect.pending_prompt engine in
              if not
                   ([%equal: (Seat.t * Action.Prompt_kind.t) option]
                      prompt_before
                      prompt_after)
              then
                raise_s
                  [%message
                    "Illegal action mutated pending_prompt"
                      (prompt_before : (Seat.t * Action.Prompt_kind.t) option)
                      (prompt_after : (Seat.t * Action.Prompt_kind.t) option)
                      (kind : Illegal_kind.t)
                      (submit_seat : Seat.t)
                      (bad_action : Action.t)]
            | Ok () ->
              raise_s
                [%message
                  "Adversarial illegal action unexpectedly succeeded"
                    (kind : Illegal_kind.t)
                    (expected_seat : Seat.t)
                    (submit_seat : Seat.t)
                    (prompt : Action.Prompt_kind.t)
                    (bad_action : Action.t)]))
      | Legal_decision { priority_pref; subset_mask; target_pick; speak_on_talk } ->
        (match advance_past_talk ~step_idx ~speak_on_talk with
         | None -> ()
         | Some (seat, prompt) ->
           let prompt_before = Cr_engine.Inspect.pending_prompt engine in
           let action =
             match prompt with
             | Priority choices -> synthesize_legal_priority priority_pref choices
             | Declare_attackers { eligible_attackers; legal_defenders } ->
               synthesize_legal_attackers
                 engine
                 ~eligible_attackers
                 ~legal_defenders
                 ~subset_mask
                 ~target_pick
             | Declare_blockers { incoming_attackers; eligible_blockers } ->
               synthesize_legal_blockers
                 engine
                 ~incoming_attackers
                 ~eligible_blockers
                 ~subset_mask
                 ~target_pick
             | Choose_options { header = _; min_choices; max_choices; options } ->
               synthesize_legal_choose_options
                 ~min_choices
                 ~max_choices
                 ~options
                 ~subset_mask
                 ~target_pick
           in
           (match Cr_engine.apply_action engine seat action with
            | Ok () -> incr legal_ok
            | Error _ ->
              incr legal_err;
              let prompt_after = Cr_engine.Inspect.pending_prompt engine in
              if not
                   ([%equal: (Seat.t * Action.Prompt_kind.t) option]
                      prompt_before
                      prompt_after)
              then
                raise_s
                  [%message
                    "Rejected legal-synthesized action mutated pending_prompt"
                      (prompt_before : (Seat.t * Action.Prompt_kind.t) option)
                      (prompt_after : (Seat.t * Action.Prompt_kind.t) option)
                      (seat : Seat.t)
                      (action : Action.t)]))));
  if check_invariants then Cr_engine.invariant engine;
  { Run_summary.legal_ok = !legal_ok
  ; legal_err = !legal_err
  ; illegal_rejected = !illegal_rejected
  ; talk_windows = !talk_windows
  ; reveals = !reveals
  ; hidden_info_checks = !hidden_info_checks
  ; max_turn_reached = Cr_engine.Inspect.turn engine
  ; finished = !finished
  ; events = Cr_engine.events engine
  }
;;

(* ========================================================================= *)
(* Property 1: Multi-turn Cr_engine.invariant, Error Preservation, & Replay *)
(* ========================================================================= *)

let%expect_test "property 1: multi-turn Cr_engine.invariant, error preservation, and \
                 bit-identical determinism"
  =
  let trials = 60 in
  let total_legal_ok = ref 0 in
  let total_illegal_rejected = ref 0 in
  let total_talk_windows = ref 0 in
  let max_turn_seen = ref 0 in
  let presets_seen = ref [] in
  Quickcheck.test
    ~trials
    ~shrinker:Cr_trace.shrinker
    ~sexp_of:[%sexp_of: Cr_trace.t]
    (Cr_trace.gen ~min_ops:40 ~max_ops:70 ~reveal_weight:0.0)
    ~f:(fun trace ->
      let run1 = run_trace ~check_invariants:true ~check_hidden_info:false trace in
      let run2 = run_trace ~check_invariants:false ~check_hidden_info:false trace in
      if not ([%equal: Event.t list] run1.events run2.events)
      then
        raise_s
          [%message
            "Non-deterministic Cr_engine event log across identical replays"
              (trace.seed : int)
              (trace.pod_preset : Pod_preset.t)
              (List.length run1.events : int)
              (List.length run2.events : int)];
      total_legal_ok := !total_legal_ok + run1.legal_ok;
      total_illegal_rejected := !total_illegal_rejected + run1.illegal_rejected;
      total_talk_windows := !total_talk_windows + run1.talk_windows;
      max_turn_seen := Int.max !max_turn_seen run1.max_turn_reached;
      if not (List.mem !presets_seen trace.pod_preset ~equal:Pod_preset.equal)
      then presets_seen := trace.pod_preset :: !presets_seen);
  assert (!total_legal_ok > 500);
  assert (!total_illegal_rejected > 50);
  assert (!total_talk_windows > 0);
  assert (!max_turn_seen >= 3);
  assert (List.length !presets_seen = List.length Pod_preset.all);
  printf
    "Property 1 PASSED: %d trials, presets=%d/%d, legal_ok>500=%b, \
     illegal_rejected>50=%b, talk_windows>0=%b, max_turn>=3=%b\n"
    trials
    (List.length !presets_seen)
    (List.length Pod_preset.all)
    (!total_legal_ok > 500)
    (!total_illegal_rejected > 50)
    (!total_talk_windows > 0)
    (!max_turn_seen >= 3);
  [%expect
    {| Property 1 PASSED: 60 trials, presets=4/4, legal_ok>500=true, illegal_rejected>50=true, talk_windows>0=true, max_turn>=3=true |}]
;;

(* ========================================================================= *)
(* Property 2: Hidden-Information Non-Interference Across Partial Reveals *)
(* ========================================================================= *)

let%expect_test "property 2: hidden-information non-interference across randomized pods \
                 and partial reveals"
  =
  let trials = 25 in
  let total_reveals = ref 0 in
  let total_checks = ref 0 in
  let presets_seen = ref [] in
  Quickcheck.test
    ~trials
    ~shrinker:Cr_trace.shrinker
    ~sexp_of:[%sexp_of: Cr_trace.t]
    (Cr_trace.gen ~min_ops:18 ~max_ops:28 ~reveal_weight:3.0)
    ~f:(fun trace ->
      let summary = run_trace ~check_invariants:true ~check_hidden_info:true trace in
      total_reveals := !total_reveals + summary.reveals;
      total_checks := !total_checks + summary.hidden_info_checks;
      if not (List.mem !presets_seen trace.pod_preset ~equal:Pod_preset.equal)
      then presets_seen := trace.pod_preset :: !presets_seen);
  assert (!total_reveals > 20);
  assert (!total_checks > 100);
  assert (List.length !presets_seen = List.length Pod_preset.all);
  printf
    "Property 2 PASSED: %d trials, presets=%d/%d, reveals>20=%b, hidden_checks>100=%b\n"
    trials
    (List.length !presets_seen)
    (List.length Pod_preset.all)
    (!total_reveals > 20)
    (!total_checks > 100);
  [%expect
    {| Property 2 PASSED: 25 trials, presets=4/4, reveals>20=true, hidden_checks>100=true |}]
;;

(* ========================================================================= *)
(* Property 3: Shrinker Minimization Over a 25-Op Cr_engine Trace *)
(* ========================================================================= *)

let minimize_trace ~fails (trace : Cr_trace.t) : Cr_trace.t * int =
  let rec loop current iterations =
    match
      Sequence.find (Quickcheck.Shrinker.shrink Cr_trace.shrinker current) ~f:fails
    with
    | Some smaller -> loop smaller (iterations + 1)
    | None -> current, iterations
  in
  loop trace 0
;;

let has_rejected_action_then_land_and_spell (events : Event.t list) : bool =
  let saw_reject = ref false in
  let saw_land_after_reject = ref false in
  let saw_spell_after_land = ref false in
  List.iter events ~f:(fun ev ->
    match ev.payload with
    | Event.Payload.Illegal_action_rejected _ -> saw_reject := true
    | Land_played _ -> if !saw_reject then saw_land_after_reject := true
    | Spell_cast _ -> if !saw_land_after_reject then saw_spell_after_land := true
    | _ -> ());
  !saw_spell_after_land
;;

let%expect_test "property 3: Cr_trace.shrinker deterministically minimizes 25-op \
                 Cr_engine trace"
  =
  let noise_hold seat_pick enabled =
    Step_op.Toggle_hold_priority { seat_pick; enabled }
  in
  let noise_yield seat_pick yield = Step_op.Toggle_standing_yield { seat_pick; yield } in
  let legal pref =
    Step_op.Legal_decision
      { priority_pref = pref; subset_mask = 0; target_pick = 0; speak_on_talk = false }
  in
  let initial_trace : Cr_trace.t =
    { seed = 42
    ; pod_preset = Pod_preset.Duel_2p
    ; max_turns = 12
    ; enable_talk = false
    ; ops =
        [ noise_hold 0 false
        ; noise_hold 1 false
        ; noise_yield 1 Until_combat
        ; noise_hold 0 false
        ; (* Causal 1: rejected illegal action *)
          Illegal_injection { kind = Out_of_range_index { negative = false } }
        ; noise_hold 0 false
        ; noise_yield 1 Wake_on_high_leverage
        ; noise_hold 1 false
        ; noise_yield 0 None_yield
        ; (* Causal 2+: play land and cast spell *)
          legal (Prefer_land_then_spell { pick = 0 })
        ; noise_hold 0 false
        ; noise_yield 1 None_yield
        ; legal (Prefer_spell_then_land { pick = 0 })
        ; noise_hold 1 false
        ; legal (Prefer_land_then_spell { pick = 0 })
        ; legal (Prefer_spell_then_land { pick = 0 })
        ; legal (Prefer_land_then_spell { pick = 0 })
        ; legal (Prefer_spell_then_land { pick = 0 })
        ; legal (Prefer_land_then_spell { pick = 0 })
        ; legal (Prefer_spell_then_land { pick = 0 })
        ; noise_hold 0 false
        ; noise_yield 1 Until_my_turn
        ; noise_hold 1 false
        ; noise_yield 0 Until_combat
        ; noise_hold 0 false
        ]
    }
  in
  assert (List.length initial_trace.ops = 25);
  let fails trace =
    let summary = run_trace ~check_invariants:false ~check_hidden_info:false trace in
    has_rejected_action_then_land_and_spell summary.events
  in
  assert (fails initial_trace);
  let minimized, iterations = minimize_trace ~fails initial_trace in
  let minimized_again, iterations_again = minimize_trace ~fails initial_trace in
  assert (Cr_trace.equal minimized minimized_again);
  assert (iterations = iterations_again);
  assert (fails minimized);
  assert (List.length minimized.ops < List.length initial_trace.ops);
  assert (minimized.max_turns < initial_trace.max_turns);
  printf
    "Initial ops=%d max_turns=%d -> Minimized ops=%d max_turns=%d (iterations=%d)\n"
    (List.length initial_trace.ops)
    initial_trace.max_turns
    (List.length minimized.ops)
    minimized.max_turns
    iterations;
  printf "Minimized ops:\n";
  List.iteri minimized.ops ~f:(fun i op ->
    printf "  [%d] %s\n" i (Sexp.to_string ([%sexp_of: Step_op.t] op)));
  [%expect
    {|
    Initial ops=25 max_turns=12 -> Minimized ops=7 max_turns=3 (iterations=12)
    Minimized ops:
      [0] (Illegal_injection(kind(Out_of_range_index(negative false))))
      [1] (Legal_decision(priority_pref(Prefer_spell_then_land(pick 0)))(subset_mask 0)(target_pick 0)(speak_on_talk false))
      [2] (Legal_decision(priority_pref(Prefer_land_then_spell(pick 0)))(subset_mask 0)(target_pick 0)(speak_on_talk false))
      [3] (Legal_decision(priority_pref(Prefer_spell_then_land(pick 0)))(subset_mask 0)(target_pick 0)(speak_on_talk false))
      [4] (Legal_decision(priority_pref(Prefer_land_then_spell(pick 0)))(subset_mask 0)(target_pick 0)(speak_on_talk false))
      [5] (Legal_decision(priority_pref(Prefer_spell_then_land(pick 0)))(subset_mask 0)(target_pick 0)(speak_on_talk false))
      [6] (Legal_decision(priority_pref(Prefer_land_then_spell(pick 0)))(subset_mask 0)(target_pick 0)(speak_on_talk false))
    |}]
;;
