open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module D = Cr_card_dsl
module A = Cr_rules_test.Activation_test
module G = Quickcheck.Generator
module S = Quickcheck.Shrinker
module E = Evaluated_characteristics

(* Keep the engine real and the decks small. Filler cards cannot accidentally supply mana,
   interact with a generated definition, or win the game. *)
let make ?(opening = false) ?(defs = []) ?(rename = String.Map.empty) seed =
  let decks =
    List.take (force pod) 2
    |> List.map ~f:(fun (seat, (deck : Deck.t)) ->
      let mainboard =
        List.init 16 ~f:(fun index ->
          let name = sprintf "Filler %d" index in
          let name =
            if Seat.equal seat Seat_1
            then Option.value (Map.find rename name) ~default:name
            else name
          in
          Cr_rules_test.mk_card ~types:[ Artifact ] ~generic:20 name)
      in
      seat, { deck with mainboard })
  in
  let extra_defs =
    String.Map.of_alist_exn
      (List.map defs ~f:(fun (oracle, def) ->
         let checked = Cast_plan_test.checked oracle def in
         checked.name, checked))
  in
  let t =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 734)
      ~seed
      ~enable_talk:false
      ~opening_mulligans:opening
      ~decks
      ~extra_defs
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t true;
  if not opening then I.set_phase t ~active:Seat_0 Precombat_main;
  List.iter (I.seats t) ~f:(fun seat -> I.set_hold_priority t seat true);
  t
;;

let choose t indices = act t Seat_0 (Choose_option_indices indices)
let fresh_spell name = Cr_rules_test.mk_card ~types:[ Instant ] name

let smaller n ~min =
  if n <= min
  then []
  else List.dedup_and_sort [ min; min + ((n - min) / 2) ] ~compare:Int.compare
;;

let round_trip t =
  let before = I.gameplay_snapshot t in
  I.round_trip_suspension t;
  assert (Sexp.equal before (I.gameplay_snapshot t))
;;

(* CR 734.1. Verify the audit side separately so the exception for the audit trail cannot
   hide a second event or a missing rejection. *)
let reject t seat action =
  let before = I.gameplay_snapshot t in
  let events = Cr_engine.events t in
  let rejected = (Cr_engine.stats t).illegal_actions_rejected in
  let reason =
    match Cr_engine.apply_action t seat action with
    | Error reason -> reason
    | Ok () -> raise_s [%message "Illegal action accepted" (action : Action.t)]
  in
  if not (Sexp.equal before (I.gameplay_snapshot t))
  then
    raise_s
      [%message "Rollback changed gameplay state" (seat : Seat.t) (action : Action.t)];
  [%test_eq: int] (rejected + 1) (Cr_engine.stats t).illegal_actions_rejected;
  match List.rev (Cr_engine.events t) with
  | { payload = Illegal_action_rejected { seat = actual; reason = logged }; _ } :: rest ->
    [%test_eq: Seat.t] seat actual;
    [%test_eq: string] reason logged;
    assert (List.equal Event.equal events (List.rev rest))
  | _ -> failwith "Missing rejection event"
;;

let check_prompt t ~offset ~legal =
  let seat, prompt = decision t in
  round_trip t;
  reject t (if Seat.equal seat Seat_0 then Seat_1 else Seat_0) legal;
  let invalid : Action.t list =
    match prompt with
    | Priority choices ->
      let index i = Action.Choose_legal_index { index = i; mana_constraint = None } in
      [ index (-1 - offset)
      ; index (List.length choices + offset)
      ; Choose_option_indices [ 0 ]
      ]
    | Choose_options { options; max_choices; _ } ->
      [ Choose_option_indices [ -1 - offset ]
      ; Choose_option_indices [ List.length options + offset ]
      ; Choose_option_indices [ 0; 0 ]
      ; Choose_option_indices (List.init (max_choices + 1) ~f:Fn.id)
      ; Pass { standing_yield = None }
      ]
    | Declare_attackers { eligible_attackers; legal_defenders } ->
      let attacker = List.hd_exn eligible_attackers in
      let attack : Action.Attack_assignment.t =
        { attacker; defender = List.hd_exn legal_defenders }
      in
      [ Declare_attackers [ attack; attack ]
      ; Declare_attackers [ { attack with defender = seat } ]
      ; Declare_attackers
          [ { attack with attacker = Ids.Card_instance_id.of_int (500 + offset) } ]
      ; Declare_blockers []
      ]
    | Declare_blockers { incoming_attackers; eligible_blockers } ->
      let block : Action.Block_assignment.t =
        { attacker = List.hd_exn incoming_attackers
        ; blocker = List.hd_exn eligible_blockers
        }
      in
      [ Declare_blockers [ block; block ]
      ; Declare_blockers [ { block with blocker = block.attacker } ]
      ; Declare_blockers [ { block with attacker = block.blocker } ]
      ; Declare_attackers []
      ]
  in
  List.iter invalid ~f:(reject t seat);
  [%test_eq: Seat.t * Action.Prompt_kind.t] (seat, prompt) (decision t);
  act t seat legal
;;

module Rejection = struct
  type t =
    { seed : int
    ; offset : int
    ; look : int
    ; amount : int
    ; prefix : D.Core_effect.t list
    ; tithe : bool
    }
  [@@deriving sexp]

  (* Only untargeted instructions without choices may precede the scry. Shrinking the
     prefix preserves the prompt sequence under test. *)
  let instruction =
    let open G.Let_syntax in
    let%bind n = Int.gen_incl 1 3 in
    G.of_list
      ([ Randomize (`Die (n + 1))
       ; Counters (On_player (Controller, `Experience), Const n)
       ; Create_token { who = Controller; tokens = `Batch [ D.Token_spec.bird_2_2 ]; count = Const n }
       ; Apply_continuous
           { target = Matching (And [ Token; Controlled_by You ])
           ; mods = [ Modify_pt (Const n, Const n) ]
           ; duration = Until_end_of_turn
           }
       ; Schedule_delayed_trigger
           { event = Step End_step
           ; whose = Any
           ; controller = Controller
           ; source_zone = None
           ; label = "Delayed life"
           ; body = Gain_life (Controller, Const n)
           }
       ; Exile_impulse { count = Const 1; duration = Some Until_end_of_turn; free_cast = false }
       ]
       : D.Core_effect.t list)
  ;;

  let generator =
    let open G.Let_syntax in
    let%bind length = Int.gen_incl 1 4 in
    let%map seed = Int.gen_incl 0 10000
    and offset = Int.gen_incl 0 100
    and look = Int.gen_incl 2 4
    and amount = Int.gen_incl 1 5
    and prefix = G.list_with_length length instruction
    and tithe = Bool.quickcheck_generator in
    { seed; offset; look; amount; prefix; tithe }
  ;;

  let shrinker =
    S.create (fun t ->
      Sequence.append
        (S.shrink (List.quickcheck_shrinker (S.empty ())) t.prefix
         |> Sequence.map ~f:(fun prefix -> { t with prefix }))
        (Sequence.of_list
           (List.map (smaller t.look ~min:2) ~f:(fun look -> { t with look })
            @ List.map (smaller t.amount ~min:1) ~f:(fun amount -> { t with amount })
            @ List.map (smaller t.offset ~min:0) ~f:(fun offset -> { t with offset })
            @ List.map (smaller t.seed ~min:0) ~f:(fun seed -> { t with seed }))))
  ;;

  let opening { seed; offset; _ } =
    let t = make ~opening:true seed in
    check_prompt t ~offset ~legal:(Choose_option_indices [ 1 ]);
    act t Seat_1 (Choose_option_indices [ 0 ]);
    let pos = offset mod 7 in
    let hand =
      match I.opening_prompt t Seat_0 with
      | Some (Bottom { hand_card_ids; bottom_count = 1; _ }) -> hand_card_ids
      | _ -> failwith "Expected the first duel mulligan to require bottoming"
    in
    check_prompt t ~offset ~legal:(Choose_option_indices [ pos ]);
    [%test_eq: Ids.Card_instance_id.t]
      (List.nth_exn hand pos)
      (List.last_exn (I.library t Seat_0)).id;
    check_prompt t ~offset ~legal:(Choose_option_indices [ 0 ]);
    assert (List.is_empty (I.mulligan_status t))
  ;;

  let combat { seed; offset; amount; _ } =
    let t = make seed in
    let creature owner name =
      I.put_on_battlefield
        t
        ~owner
        ~summoning_sick:false
        (Cr_rules_test.mk_card ~power:amount ~toughness:(amount + 1) name)
    in
    let attacker = creature Seat_0 "Law attacker" in
    let blocker = creature Seat_1 "Law blocker" in
    I.set_phase t ~active:Seat_0 Declare_attackers;
    check_prompt
      t
      ~offset
      ~legal:(Declare_attackers [ { attacker = attacker.id; defender = Seat_1 } ]);
    ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
    check_prompt
      t
      ~offset
      ~legal:(Declare_blockers [ { blocker = blocker.id; attacker = attacker.id } ]);
    ignore
      (until t (fun () -> Phase.equal (I.phase t) Combat_damage)
       : Seat.t * Action.Prompt_kind.t);
    [%test_eq: int * int] (amount, amount) (attacker.damage_marked, blocker.damage_marked)
  ;;

  let payment { offset; tithe; _ } =
    let t, _, lands, _ = Trigger_payment_test.start ~tithe ~life:3 in
    (* Fail after the prompt has been consumed, inside the real payment solver. No such
       change of resources is possible via priority during payment. *)
    I.set_life t Seat_0 1;
    let pay = if tithe then 1 else 0 in
    reject t Seat_0 (Choose_option_indices [ pay ]);
    check_prompt t ~offset ~legal:(Choose_option_indices [ 1 - pay ]);
    settle t;
    assert (List.for_all lands ~f:(fun shock -> not shock.tapped));
    [%test_eq: int] 1 (I.life t Seat_0)
  ;;

  let resolution { seed; offset; look; amount; prefix; _ } =
    let spell = fresh_spell "Inspect a suspended sequence" in
    let body =
      D.Core_effect.Sequence
        (prefix
         @ [ Look_at (Scry look)
           ; May (Gain_life (Controller, Const amount))
           ; Gain_life (Controller, Const 1)
           ])
    in
    let t = make seed ~defs:[ spell, Ability_target_test.spell spell.name (Core body) ] in
    let card = I.put_in_hand t ~owner:Seat_0 spell in
    let index = Option.value_exn (cast_index (priority t Seat_0) card) in
    check_prompt t ~offset ~legal:(Choose_legal_index { index; mana_constraint = None });
    ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
    check_prompt t ~offset ~legal:(Choose_option_indices []);
    [%test_eq: Zone.t] Stack card.zone;
    let order = List.rev (List.init look ~f:Fn.id) in
    check_prompt t ~offset ~legal:(Choose_option_indices order);
    check_prompt t ~offset ~legal:(Choose_option_indices [ 0 ]);
    settle t;
    [%test_eq: Zone.t] Graveyard card.zone;
    [%test_eq: int] (41 + amount) (I.life t Seat_0)
  ;;

  let temporary_reveal { seed; offset; _ } =
    let t = make seed in
    let snarl = Deck_card_test.land_in_hand t "Frostboil Snarl" in
    let shown =
      Deck_card_test.land_in_hand t (if offset mod 2 = 0 then "Island" else "Mountain")
    in
    let private_visibility = shown.visibility in
    Deck_card_test.play_land t snarl;
    check_prompt t ~offset ~legal:(Choose_option_indices [ 0 ]);
    [%test_eq: Card.Visibility.t] Public shown.visibility;
    let seen () = (Cr_engine.project_for_seat t Seat_1).privately_revealed_to_me in
    let before = seen () in
    assert (not (List.is_empty before));
    (* The boundary clears the reveal before dispatch. A rejected action must restore both
       the visibility on the original object and the expiry record. *)
    reject t Seat_1 (Pass { standing_yield = None });
    [%test_eq: Card.Visibility.t] Public shown.visibility;
    [%test_eq: (Seat.t * View.Hand_card_view.t) list] before (seen ());
    check_prompt t ~offset ~legal:(Pass { standing_yield = None });
    [%test_eq: Card.Visibility.t] private_visibility shown.visibility;
    assert (List.is_empty (seen ()))
  ;;

  let replacement { seed; offset; amount; _ } =
    let spell = fresh_spell "Search through an entry replacement" in
    let body =
      D.Core_effect.Sequence
        [ Search_library
            { who = Controller
            ; filter = Has_type Land
            ; to_zone = Battlefield
            ; to_top = false
            ; tapped = false
            ; count = 1
            ; reveal = true
            ; optional = false; shuffle = true; by_controller = false
            }
        ; Gain_life (Controller, Const amount)
        ]
    in
    let t = make seed ~defs:[ spell, Ability_target_test.spell spell.name (Core body) ] in
    let shock = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Watery Grave") in
    let card = I.put_in_hand t ~owner:Seat_0 spell in
    cast t Seat_0 card;
    ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
    check_prompt t ~offset ~legal:(Choose_option_indices [ 0 ]);
    [%test_eq: Zone.t] Library shock.zone;
    [%test_eq: Zone.t] Stack card.zone;
    check_prompt t ~offset ~legal:(Choose_option_indices [ 1 ]);
    settle t;
    [%test_eq: Zone.t] Battlefield shock.zone;
    assert (not shock.tapped);
    [%test_eq: Zone.t] Graveyard card.zone;
    [%test_eq: int] (38 + amount) (I.life t Seat_0)
  ;;
end

let%test_unit "Law 1. CR 734.1 restores the complete state at each decision boundary" =
  Quickcheck.test
    ~seed:(`Deterministic "734.1 transactional prompts")
    ~trials:32
    ~shrinker:Rejection.shrinker
    ~sexp_of:Rejection.sexp_of_t
    Rejection.generator
    ~f:(fun example ->
      Rejection.opening example;
      Rejection.combat example;
      Rejection.payment example;
      Rejection.resolution example;
      Rejection.temporary_reveal example;
      Rejection.replacement example)
;;

module Casting = struct
  module Plan = D.Cast_plan

  (* Generate the face and each legal method together. Shrinking rebuilds the plans with
     smart constructors so every candidate still binds X. *)
  type t =
    { printed : Cr_mana_cost.t
    ; overload : Cr_mana_cost.t
    ; flashback : Cr_mana_cost.t
    ; x : int
    ; extra_life : int
    ; discard : bool
    ; multiplier : int
    }
  [@@deriving sexp]

  let cost =
    let open G.Let_syntax in
    let%map generic = Int.gen_incl 0 3
    and x_count = Int.gen_incl 1 3 in
    Cr_mana_cost.make ~generic ~x_count []
  ;;

  let generator =
    let open G.Let_syntax in
    let%map printed = cost
    and overload = cost
    and flashback = cost
    and x = Int.gen_incl 0 4
    and extra_life = Int.gen_incl 1 4
    and discard = Bool.quickcheck_generator
    and multiplier = Int.gen_incl 1 3 in
    { printed; overload; flashback; x; extra_life; discard; multiplier }
  ;;

  let shrink_cost (cost : Cr_mana_cost.t) =
    List.map (smaller cost.generic ~min:0) ~f:(fun generic -> { cost with generic })
    @ List.map (smaller cost.x_count ~min:1) ~f:(fun x_count -> { cost with x_count })
  ;;

  let shrinker =
    S.create (fun t ->
      Sequence.of_list
        (List.map (shrink_cost t.printed) ~f:(fun printed -> { t with printed })
         @ List.map (shrink_cost t.overload) ~f:(fun overload -> { t with overload })
         @ List.map (shrink_cost t.flashback) ~f:(fun flashback -> { t with flashback })
         @ List.map (smaller t.x ~min:0) ~f:(fun x -> { t with x })
         @ List.map (smaller t.extra_life ~min:1) ~f:(fun extra_life ->
           { t with extra_life })
         @ List.map (smaller t.multiplier ~min:1) ~f:(fun multiplier ->
           { t with multiplier })
         @ if t.discard then [ { t with discard = false } ] else []))
  ;;

  let definition spec =
    let spell = fresh_spell "One variable for all costs" in
    let loss n = D.Effect.Core (Lose_life (Each Opponent, Scale (n, X))) in
    let body =
      D.Untargeted_effect.create (loss (spec.multiplier + 1)) |> Result.ok_or_failwith
    in
    let def =
      { (Ability_target_test.spell spell.name (loss spec.multiplier)) with
        mana_cost_override = Some spec.printed
      ; alt_costs =
          [ Overload { cost = spec.overload; body }
          ; Free_if_commander
          ; Flashback spec.flashback
          ]
      ; additional_costs = [ Pay_x_life; Pay_life_or_discard { life = spec.extra_life } ]
      }
    in
    spell, def
  ;;

  let pay_for_commander t =
    List.iter [ Card.Color.W; U; R ] ~f:(fun color -> I.add_mana t Seat_0 (Color color) 1);
    I.add_mana t Seat_0 Colorless 1;
    cast t Seat_0 (List.hd_exn (I.command_zone t Seat_0));
    settle t;
    [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0))
  ;;

  let check spec route =
    let spell, def = definition spec in
    let x, tag, label, from_zone, alternative, paid, scale =
      match route with
      | `Printed -> spec.x, "", [], Zone.Hand, None, spec.printed, spec.multiplier
      | `Free ->
        ( 0
        , " [Free]"
        , [ "Without paying its mana cost" ]
        , Hand
        , Some D.Alt_cost.Free_if_commander
        , Cr_mana_cost.zero
        , spec.multiplier )
      | `Flashback ->
        ( spec.x
        , " [Flashback]"
        , [ "Flashback" ]
        , Graveyard
        , Some (D.Alt_cost.Flashback spec.flashback)
        , spec.flashback
        , spec.multiplier )
      | `Overload ->
        ( spec.x
        , " [Overload]"
        , [ "Overload" ]
        , Hand
        , List.hd def.alt_costs
        , spec.overload
        , spec.multiplier + 1 )
    in
    (* These formulas are independent of the engine's cost solver. A matching cast trigger
       observes the actual stack mana value. *)
    let value = spec.printed.generic + (spec.printed.x_count * x) in
    let spent = paid.generic + (paid.x_count * x) in
    let watcher = Cr_rules_test.mk_card ~types:[ Enchantment ] "Observe mana value" in
    let observe =
      Ability_target_test.trigger
        watcher.name
        (D.Trigger_event.cast
           ~caster:You
           (And [ Has_type Instant; Mana_value (Eq, Const value) ]))
        (Core (Counters (On_player (Controller, `Experience), Const 1)))
    in
    let t = make 118 ~defs:[ spell, def; watcher, observe ] in
    pay_for_commander t;
    ignore (A.put t watcher : Cr_object.t);
    let card =
      if Zone.equal from_zone Hand
      then I.put_in_hand t ~owner:Seat_0 spell
      else I.put_in_graveyard t ~owner:Seat_0 spell
    in
    let face, _ = List.hd_exn (D.Card_def.cast_faces def spell) in
    let plan =
      Plan.create
        ~obj_id:card.id
        ~from_zone
        ~face
        ~alt_cost:alternative
        ~additional_costs:def.additional_costs
        ~target:None
    in
    let expected = Plan.choose_x plan x in
    assert (Result.is_error (Result.try_with (fun () -> Plan.choose_x expected (x + 1))));
    [%test_eq: int] value (Plan.mana_value expected);
    let available = 16 in
    I.add_mana t Seat_0 Colorless available;
    I.set_phase t ~active:Seat_0 Precombat_main;
    let offers =
      priority t Seat_0
      |> List.filter_mapi ~f:(fun i -> function
        | Cast_spell { card_id; card_name; _ }
          when Ids.Card_instance_id.equal card.id card_id -> Some (card_name, i)
        | _ -> None)
    in
    let expected_tags =
      if Zone.equal from_zone Hand
      then [ ""; " [Free]"; " [Overload]" ]
      else [ " [Flashback]" ]
    in
    let sorted = List.sort ~compare:String.compare in
    [%test_eq: string list]
      (sorted (List.map expected_tags ~f:(fun tag -> spell.name ^ tag)))
      (sorted (List.map offers ~f:fst));
    let index = List.Assoc.find_exn offers (spell.name ^ tag) ~equal:String.equal in
    act t Seat_0 (Choose_legal_index { index; mana_constraint = None });
    if not (Poly.equal route `Free)
    then (
      let options = Payment_range_test.choices t Seat_0 in
      [%test_eq: string list]
        (Payment_range_test.x_range ((available - paid.generic) / paid.x_count))
        options;
      let index =
        List.findi_exn options ~f:(fun _ s -> String.equal s (sprintf "X = %d" x)) |> fst
      in
      round_trip t;
      choose t [ index ]);
    (* Decoding reconstructs the selected face at a different address. It must not turn an
       ordinary primary face into a copy or an alternate. *)
    assert (Option.is_none card.copy_of);
    let extra = Payment_range_test.choices t Seat_0 in
    let life_label = sprintf "Pay %d life" spec.extra_life in
    let life_index =
      List.findi_exn extra ~f:(fun _ s -> String.equal s life_label) |> fst
    in
    let hand = List.length (I.hand t Seat_0) in
    [%test_eq: int] available (Mana_pool.total (I.mana_pool t Seat_0));
    [%test_eq: int] 40 (I.life t Seat_0);
    round_trip t;
    choose t [ (if spec.discard then 0 else life_index) ];
    [%test_eq: int] (hand - Bool.to_int spec.discard) (List.length (I.hand t Seat_0));
    [%test_eq: int]
      (40 - x - if spec.discard then 0 else spec.extra_life)
      (I.life t Seat_0);
    [%test_eq: int] spent card.mana_spent_total;
    [%test_eq: int] (available - spent) (Mana_pool.total (I.mana_pool t Seat_0));
    [%test_eq: Zone.t] Stack card.zone;
    let entry = List.last_exn (I.stack_entries t) in
    let actual = Option.value_exn (I.stack_cast_plan t entry.stack_id) in
    [%test_eq: D.Alt_cost.t option] expected.alt_cost actual.alt_cost;
    [%test_eq: D.Additional_cost.t list] expected.additional_costs actual.additional_costs;
    [%test_eq: D.Spell.t] expected.spell actual.spell;
    [%test_eq: int option] (Some x) actual.chosen_x;
    [%test_eq: int] value (Plan.mana_value actual);
    let payment = if spec.discard then "Discard a card" else life_label in
    [%test_eq: string list]
      ([ sprintf "X = %d" x ] @ label @ [ payment ])
      entry.announcements;
    settle t;
    [%test_eq: int] 1 (I.experience_counters t Seat_0);
    [%test_eq: int] (40 - (scale * x)) (I.life t Seat_1);
    [%test_eq: Zone.t] (if Zone.equal from_zone Hand then Graveyard else Exile) card.zone
  ;;
end

let%test_unit "Law 2. CR 118.8–9 composes each alternative with additional costs and one \
               X"
  =
  Quickcheck.test
    ~seed:(`Deterministic "118.8 one variable per cast")
    ~trials:48
    ~shrinker:Casting.shrinker
    ~sexp_of:Casting.sexp_of_t
    Casting.generator
    ~f:(fun spec ->
      List.iter [ `Printed; `Overload; `Free; `Flashback ] ~f:(Casting.check spec))
;;

let%test_unit "Suspensions validate private cast plans on decode, including modes and \
               targets"
  =
  let module P = D.Cast_plan in
  let spell = fresh_spell "Modal suspension" in
  let chosen : string * D.Core_effect.t =
    "Burn", Deal_damage (Target (`Player Any), Const 1)
  in
  let def =
    Ability_target_test.spell
      spell.name
      (Core
         (Modal
            { header = "Choose"
            ; presentation = `Printed
            ; min_choices = 1
            ; max_choices = 1
            ; modes = [ chosen; "Skip", Nop ]
            }))
  in
  let face, alt_cost = List.hd_exn (D.Card_def.cast_faces def spell) in
  let plan =
    P.create
      ~obj_id:(Ids.Card_instance_id.of_int 2)
      ~from_zone:Hand
      ~face
      ~alt_cost
      ~additional_costs:[]
      ~target:None
  in
  let announced =
    P.announce ~modes:[ chosen ] plan ~target:(Some (Player Seat_1)) ~additional:None
  in
  let encoded = P.sexp_of_t announced in
  assert (Sexp.equal encoded (P.sexp_of_t (P.t_of_sexp encoded)));
  let replace (record : Sexp.t) name value =
    match record with
    | Atom _ -> failwith "Expected a record"
    | List fields ->
      Sexp.List
        (List.map fields ~f:(function
          | Sexp.List [ Atom key; _ ] when String.equal key name ->
            Sexp.List [ Atom key; value ]
          | field -> field))
  in
  let reject_field name value =
    assert (
      Result.is_error
        (Result.try_with (fun () -> P.t_of_sexp (replace encoded name value))))
  in
  reject_field "chosen_x" [%sexp (Some 3 : int option)];
  reject_field "spell" (D.Spell.sexp_of_t (Resolve (Core Nop)));
  reject_field "targets" (D.Bound_targets.sexp_of_t plan.targets);
  let targets = D.Bound_targets.sexp_of_t announced.targets in
  reject_field "targets" (replace targets "rule" (Target_spec.sexp_of_t (`Permanent Any)))
;;

(* Exercise the same rollback routine past mutations that no single rejected action should
   reach. The mulligan consumes RNG and mutates the opening arrays. A real commander
   attack updates both combat and the defender's damage array. *)
let%test_unit "CR 734.1. A checkpoint restores an entire mulligan, cast and combat" =
  let t = make ~opening:true 734 in
  let commander = List.hd_exn (I.command_zone t Seat_0) in
  let pool = I.mana_pool t Seat_0 in
  let before = I.gameplay_snapshot t in
  let play t =
    choose t [ 1 ];
    act t Seat_1 (Choose_option_indices [ 0 ]);
    choose t [ 0 ];
    choose t [ 0 ];
    I.set_phase t ~active:Seat_0 Precombat_main;
    Casting.pay_for_commander t;
    commander.summoning_sick <- false;
    I.set_phase t ~active:Seat_0 Declare_attackers;
    ignore (decision t : Seat.t * Action.Prompt_kind.t);
    act t Seat_0 (Declare_attackers [ { attacker = commander.id; defender = Seat_1 } ]);
    ignore
      (until t (fun () -> Phase.equal (I.phase t) Combat_damage)
       : Seat.t * Action.Prompt_kind.t);
    [%test_eq: int] 2 (I.commander_damage t ~defender:Seat_1 ~from_commander_owner:Seat_0);
    Cr_object.add_counters commander Charge 3;
    I.add_mana t Seat_0 (Color R) 4;
    let extra = A.put t (from_catalog "Grizzly Bears") in
    Cr_engine.invariant t;
    extra.id, I.gameplay_snapshot t
  in
  let extra, expected = I.with_saved_state t ~f:play in
  assert (Sexp.equal before (I.gameplay_snapshot t));
  assert (phys_equal pool (I.mana_pool t Seat_0));
  assert (phys_equal commander (List.hd_exn (I.command_zone t Seat_0)));
  assert (Option.is_none (I.find_object t extra));
  let _, actual = play t in
  assert (Sexp.equal expected actual)
;;

module Layers = struct
  type t =
    { grant : Continuous_grant.t
    ; base : int
    ; gain : int
    ; color : Card.Color.t
    }
  [@@deriving sexp]

  (* All generated predicates actually hold before ability loss. This makes the
     unsuppressed run an independent positive control for every definition. *)
  let generator =
    let open G.Let_syntax in
    let%bind count = Int.gen_incl 0 4 in
    let%map terms =
      G.list_with_length
        count
        (G.of_list
           ([ Has_type Creature
            ; Controlled_by You
            ; Not Token
            ; Or [ Has_type Land; Colorless ]
            ; Mana_value (Le, Const 2)
            ]
            : Object_filter.t list))
    and cond =
      G.of_list
        [ Static_condition.Always
        ; Your_turn
        ; Untapped
        ; Compare (Controller_life, Ge, Const 1)
        ]
    and keyword =
      G.of_list [ Cr_keyword.Flying; Trample; Vigilance; Haste; First_strike; Lifelink ]
    and bonus = Int.gen_incl 1 5
    and base = Int.gen_incl 2 6
    and gain = Int.gen_incl 1 7
    and color = G.of_list Card.Color.all in
    let filter = Object_filter.And (Self :: terms) in
    let mods =
      [ Static_mod.Add_keyword keyword
      ; Grant_ability Switch_power_toughness
      ; Modify_pt (Const bonus, Const bonus)
      ]
    in
    { grant = { filter; cond; mods }; base; gain; color }
  ;;

  let shrinker =
    S.create (fun t ->
      let with_grant grant = { t with grant } in
      let grant = t.grant in
      let simpler =
        (if Object_filter.equal grant.filter Self
         then []
         else [ with_grant { grant with filter = Self } ])
        @ (if Static_condition.equal grant.cond Always
           then []
           else [ with_grant { grant with cond = Always } ])
        @ List.map (smaller t.base ~min:2) ~f:(fun base -> { t with base })
        @ List.map (smaller t.gain ~min:1) ~f:(fun gain -> { t with gain })
      in
      Sequence.append
        (Sequence.of_list simpler)
        (S.shrink (List.quickcheck_shrinker (S.empty ())) grant.mods
         |> Sequence.filter_map ~f:(function
           | [] -> None
           | mods -> Some (with_grant { grant with mods }))))
  ;;

  let creature { grant; base; gain; color } suppressor =
    let oracle =
      Cr_rules_test.mk_card
        ~power:base
        ~toughness:base
        ~keywords:[ Reach ]
        "Generated creature"
    in
    let activation : D.Activated_ability_def.t =
      { label = "Generated activation"
      ; resolution_text = None
      ; cost = { D.Activation_cost.empty with tap_self = true }
      ; timing = Instant_speed
      ; once_per_turn = false
      ; from_zone = Battlefield
      ; body = Core (Gain_life (Controller, Const gain))
      }
    in
    let trigger =
      Ability_target_test.trigger
        oracle.name
        (D.Trigger_event.cast ~caster:You (Has_type Instant))
        (Core (Counters (On_player (Controller, `Experience), Const gain)))
    in
    let def =
      { trigger with
        activated = [ activation ]
      ; mana_abilities = [ Simple_colors [ color ] ]
      ; statics = [ Continuous_grant grant ]
      }
    in
    let spell = fresh_spell "Probe cast" in
    let colored =
      Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ color ] "Colored payment"
    in
    let generic = Cr_rules_test.mk_card ~types:[ Instant ] ~generic:1 "Generic payment" in
    let probes =
      List.map [ spell; colored; generic ] ~f:(fun probe ->
        probe, Ability_target_test.spell probe.name (Core Nop))
    in
    let t = make ~defs:((oracle, def) :: probes) 613 in
    let obj = A.put t oracle in
    let card = I.put_in_hand t ~owner:Seat_0 spell in
    let pay_color = I.put_in_hand t ~owner:Seat_0 colored in
    let pay_generic = I.put_in_hand t ~owner:Seat_0 generic in
    let blanked = Option.is_some suppressor in
    let moon = Option.equal String.equal suppressor (Some "Imprisoned in the Moon") in
    Option.iter suppressor ~f:(fun name ->
      let source = A.put t (from_catalog name) in
      if moon then I.attach_to t ~attachment_id:source.id ~target_id:obj.id);
    let ev = A.eval t obj in
    let rules = I.evaluated_rules t obj.id |> Option.value_exn in
    [%test_eq: bool] blanked ev.abilities_removed;
    List.iter
      [ List.is_empty rules.activated
      ; List.is_empty rules.mana_abilities
      ; List.is_empty rules.triggers
      ; List.is_empty rules.statics
      ]
      ~f:([%test_eq: bool] blanked);
    let has_keyword keyword =
      I.matches_filter t ~controller:Seat_0 (Has_keyword keyword) obj.id
    in
    [%test_eq: bool] (not blanked) (has_keyword Reach);
    [%test_eq: bool] (not blanked) (Option.is_some (A.find t obj activation.label));
    let switched =
      List.mem grant.mods (Grant_ability Switch_power_toughness) ~equal:Static_mod.equal
    in
    [%test_eq: bool]
      (switched && not blanked)
      (Option.is_some (A.find t obj "Switch power"));
    let bonus =
      List.sum (module Int) grant.mods ~f:(function
        | Add_keyword keyword ->
          [%test_eq: bool] (not blanked) (has_keyword keyword);
          0
        | Modify_pt (Const n, _) -> n
        | _ -> 0)
    in
    [%test_eq: bool] moon (E.has_grant ev (Tap_for_mana Colorless));
    [%test_eq: int] (Bool.to_int (moon || not blanked)) (I.open_mana_sources t Seat_0);
    let offers = priority t Seat_0 in
    [%test_eq: bool] (not blanked) (Option.is_some (cast_index offers pay_color));
    [%test_eq: bool]
      (moon || not blanked)
      (Option.is_some (cast_index offers pay_generic));
    (match suppressor with
     | Some "Imprisoned in the Moon" ->
       [%test_eq: Card.Card_type.t list] [ Land ] ev.types
     | Some "Humility" -> [%test_eq: int] 1 (A.power t obj)
     | Some _ -> [%test_eq: int] base (A.power t obj)
     | None -> [%test_eq: int] (base + bonus) (A.power t obj));
    cast t Seat_0 card;
    settle t;
    [%test_eq: int] (if blanked then 0 else gain) (I.experience_counters t Seat_0);
    if not blanked
    then (
      A.activate t obj activation.label;
      settle t;
      [%test_eq: int] (40 + gain) (I.life t Seat_0))
  ;;

  (* The same attack and damage spell distinguish the type replacement from removal of the
     printed abilities alone. *)
  let walker { base; gain; _ } ~moon =
    let t = make 614 in
    let w =
      I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Nahiri, the Lithomancer")
    in
    let loyalty = base + gain + 1 in
    Cr_object.add_counters w Loyalty loyalty;
    let attacker = A.creature t "Generated attacker" base in
    if moon
    then (
      let source = A.put t (from_catalog "Imprisoned in the Moon") in
      I.attach_to t ~attachment_id:source.id ~target_id:w.id);
    I.add_mana t Seat_0 (Color R) 2;
    let bolt = I.put_in_hand t ~owner:Seat_0 (from_catalog "Lightning Bolt") in
    let burn = I.put_in_hand t ~owner:Seat_0 (from_catalog "End the Festivities") in
    [%test_eq: bool] (not moon) (A.eval t w).is_planeswalker;
    [%test_eq: bool]
      (not moon)
      (Option.is_some (cast_index ~target:(Permanent w.id) (priority t Seat_0) bolt));
    cast t Seat_0 burn;
    settle t;
    [%test_eq: int]
      (if moon then loyalty else loyalty - 1)
      (Cr_object.counter_count w Loyalty);
    I.set_phase t ~active:Seat_0 Declare_attackers;
    (match decision t with
     | Seat_0, Declare_attackers _ -> ()
     | _ -> failwith "Expected attack declaration");
    act t Seat_0 (Declare_attackers [ { attacker = attacker.id; defender = Seat_1 } ]);
    if not moon then A.choose t [ "Nahiri" ];
    (match until t (fun () -> Phase.equal (I.phase t) Combat_damage) with
     | Seat_0, Priority _ -> ()
     | _ -> failwith "Unexpected combat decision");
    [%test_eq: int] (if moon then loyalty else gain) (Cr_object.counter_count w Loyalty);
    [%test_eq: int] (if moon then 39 - base else 39) (I.life t Seat_1)
  ;;
end

let%test_unit "Law 3. CR 613 removes abilities and types across rules, triggers, mana \
               and combat"
  =
  Quickcheck.test
    ~seed:(`Deterministic "613 evaluated abilities")
    ~trials:32
    ~shrinker:Layers.shrinker
    ~sexp_of:Layers.sexp_of_t
    Layers.generator
    ~f:(fun spec ->
      List.iter
        [ None; Some "Dress Down"; Some "Humility"; Some "Imprisoned in the Moon" ]
        ~f:(Layers.creature spec);
      List.iter [ false; true ] ~f:(fun moon -> Layers.walker spec ~moon))
;;

let%test_unit "Law 3b. CR 613.8 layer 7 agrees with probing every predicate" =
  let module M = Cr_layers.Modification in
  let generator =
    let open G.Let_syntax in
    let%bind modifications =
      G.of_list
        [ [ M.Set_cda_pt (1, 4); Set_cda_pt (3, 2) ]
        ; [ Set_base_pt (4, 1); Set_base_stat (`Power, 1); Set_base_stat (`Toughness, 5) ]
        ; [ Modify_pt (1, 2); Modify_pt (-1, 0); Modify_pt (3, -1) ]
        ; [ Switch_pt ]
        ]
    in
    let%bind count = Int.gen_incl 2 8 in
    G.list_with_length
      count
      (let%map id = Int.gen_incl 1 6
       and timestamp = Int.gen_incl 1 3
       and modification = G.of_list modifications
       and filter =
         G.of_list
           [ Object_filter.Self
           ; Has_type Creature
           ; And [ Has_type Creature; Controlled_by You ]
           ; Or [ Not (Owned_by You); Tapped ]
           ; Not (Or [ Token; Controlled_by Opponent ])
           ; Power (Ge, Const 3)
           ; Toughness (Lt, Const 3)
           ; Mana_value (Le, Sum_power (Controlled_by Opponent))
           ; Mana_value (Eq, Count_objects (Power (Ge, Const 3)))
           ]
       in
       id, timestamp, filter, modification)
  in
  (* A tautology containing a P/T read forces the general dependency
     check without changing membership or adding a test hook to the engine. *)
  let force_probe filter = Object_filter.And [ filter; Or [ Power (Eq, Const 0); Any ] ] in
  let run effects ~wrap =
    let t = make 6138 in
    let put owner power toughness =
      I.put_on_battlefield t ~owner (Cr_rules_test.mk_card ~power ~toughness ~generic:2 "Body")
    in
    let source = put Seat_0 2 3 in
    let _other = put Seat_1 3 1 in
    List.iter effects ~f:(fun (id, timestamp, filter, modification) ->
      Layer_dependency_test.add_static t source ~id ~timestamp (wrap filter) modification);
    Cr_engine.invariant t;
    Map.to_alist (I.evaluated_battlefield t)
  in
  Quickcheck.test
    ~seed:(`Deterministic "613.8 layer dependencies")
    ~trials:200
    ~shrinker:(List.quickcheck_shrinker (S.empty ()))
    ~sexp_of:[%sexp_of: (int * int * Object_filter.t * M.t) list]
    generator
    ~f:(fun effects ->
      [%test_eq: (Ids.Card_instance_id.t * E.t) list]
        (run effects ~wrap:force_probe)
        (run effects ~wrap:Fn.id))
;;

module Hidden = struct
  type t =
    { seed : int
    ; hand : int
    ; library : int
    }
  [@@deriving sexp]

  let generator =
    let open G.Let_syntax in
    let%map seed = Int.gen_incl 0 10000
    and hand = Int.gen_incl 1 6
    and library = Int.gen_incl 1 8 in
    { seed; hand; library }
  ;;

  let shrinker =
    S.create (fun t ->
      Sequence.of_list
        (List.map (smaller t.seed ~min:0) ~f:(fun seed -> { t with seed })
         @ List.map (smaller t.hand ~min:1) ~f:(fun hand -> { t with hand })
         @ List.map (smaller t.library ~min:1) ~f:(fun library -> { t with library })))
  ;;

  let names t zone = List.map (zone t Seat.Seat_1) ~f:Cr_object.physical_name

  let rotate names shift =
    let #(left, right) = List.split_n names shift in
    List.zip_exn names (right @ left)
  ;;

  (* Permute the definitions assigned to the original slots before creating the second
     engine, without touching either engine's RNG, zone order or public IDs. The second
     player draws during the trace. All private actions have identical availability, so
     even the complete priority prompts must agree. *)
  let check { seed; hand; library } ~hold =
    let control = make seed in
    let swap_hand = rotate (names control I.hand) hand in
    let swap_library = rotate (names control I.library) library in
    let trials =
      List.map
        [ swap_hand; swap_library; swap_hand @ swap_library ]
        ~f:(fun swaps ->
          let changed = make ~rename:(String.Map.of_alist_exn swaps) seed in
          List.iter [ I.hand; I.library ] ~f:(fun zone ->
            let before = names control zone in
            let after = names changed zone in
            [%test_eq: string list]
              (List.sort before ~compare:String.compare)
              (List.sort after ~compare:String.compare);
            [%test_eq: bool]
              (List.Assoc.mem swaps (List.hd_exn before) ~equal:String.equal)
              (not (List.equal String.equal before after)));
          changed)
    in
    let engines = control :: trials in
    List.iter engines ~f:(fun t ->
      I.set_hold_priority t Seat_1 hold;
      I.set_phase t ~active:Seat_1 Upkeep);
    let public t = { (Cr_engine.project_for_seat t Seat_1) with my_hand = [] } in
    (* With automatic passes the same six rounds need only six actions. Stop before
       cleanup would make a private discard public. *)
    for _ = 1 to if hold then 12 else 6 do
      let next = Cr_engine.advance control in
      List.iter trials ~f:(fun t ->
        [%test_eq: Engine_intf.Step_result.t] next (Cr_engine.advance t);
        [%test_eq: Engine_intf.Engine_stats.t]
          (Cr_engine.stats control)
          (Cr_engine.stats t);
        [%test_eq: View.Seat_view.t]
          (Cr_engine.project_for_seat control Seat_0)
          (Cr_engine.project_for_seat t Seat_0);
        [%test_eq: View.Seat_view.t] (public control) (public t));
      List.iter engines ~f:I.check_hidden_info_invariant;
      let seat, action =
        match next with
        | Needs_decision { seat; prompt = Priority _; _ } ->
          seat, Action.Pass { standing_yield = None }
        | Needs_decision { seat; prompt = Declare_attackers _; _ } ->
          seat, Declare_attackers []
        | _ ->
          raise_s
            [%message "Unexpected private choice" (next : Engine_intf.Step_result.t)]
      in
      List.iter engines ~f:(fun t -> act t seat action)
    done;
    List.iter engines ~f:(fun t ->
      [%test_eq: int] 8 (List.length (I.hand t Seat_1));
      [%test_eq: bool] (not hold) ((Cr_engine.stats t).auto_passes_compressed > 0))
  ;;
end

let%test_unit "Law 4. Hidden hand and library permutations preserve public views and \
               decision timing"
  =
  Quickcheck.test
    ~seed:(`Deterministic "private information")
    ~trials:32
    ~shrinker:Hidden.shrinker
    ~sexp_of:Hidden.sexp_of_t
    Hidden.generator
    ~f:(fun spec ->
      Hidden.check spec ~hold:true;
      Hidden.check spec ~hold:false)
;;

(* CR 702.85. Every cascade consumes one prefix, with the uncast cards
   returning hidden on the bottom. Vary both hit positions and decisions,
   including the entire library missing twice. *)
module Cascade = struct
  type t =
    { seed : int
    ; before_first : int
    ; between : int
    ; decisions : int
    }
  [@@deriving sexp]

  let generator =
    let open G.Let_syntax in
    let%map seed = Int.gen_incl 0 10000
    and before_first = Int.gen_incl 0 6
    and between = Int.gen_incl 0 6
    and decisions = Int.gen_incl 0 4 in
    { seed; before_first; between; decisions }
  ;;

  let shrinker =
    S.create (fun t ->
      Sequence.of_list
        (List.map (smaller t.seed ~min:0) ~f:(fun seed -> { t with seed })
         @ List.map (smaller t.before_first ~min:0) ~f:(fun before_first ->
           { t with before_first })
         @ List.map (smaller t.between ~min:0) ~f:(fun between -> { t with between })
         @ List.map (smaller t.decisions ~min:0) ~f:(fun decisions -> { t with decisions })))
  ;;

  let ids cards = List.map cards ~f:(fun (card : Cr_object.t) -> card.id)
  let sorted = List.sort ~compare:Ids.Card_instance_id.compare

  let check { seed; before_first; between; decisions } =
    let t = make seed in
    let named name = from_catalog name in
    ignore (I.put_on_battlefield t ~owner:Seat_0 (named "Zhulodok, Void Gorger") : Cr_object.t);
    let untouched = ids (I.library t Seat_0) in
    let top name = I.put_on_top_of_library t ~owner:Seat_0 (named name) in
    let skip n =
      for i = 1 to n do
        ignore (top (if i mod 2 = 0 then "Wastes" else "Sire of Seven Deaths") : Cr_object.t)
      done
    in
    let hits =
      if decisions = 4 then []
      else (
        let last = top "Mind Stone" in
        skip between;
        let first = top "Sol Ring" in
        [ first; last ])
    in
    skip before_first;
    let initial = ids (I.library t Seat_0) in
    let spell = I.put_in_hand t ~owner:Seat_0 (named "Sire of Seven Deaths") in
    I.add_mana t Seat_0 Colorless 7;
    cast t Seat_0 spell;
    Cr_rules_test.order_triggers t Seat_0 2;
    let accepted =
      List.filter_mapi hits ~f:(fun i card ->
        let seat, prompt = until t (Fn.const false) in
        [%test_eq: Seat.t] Seat_0 seat;
        [%test_eq: Zone.t] Exile card.zone;
        [%test_eq: Card.Visibility.t] Public card.visibility;
        let choice = decisions lsr i land 1 in
        (match prompt with
         | Choose_options { options = [ "Decline"; option ]; _ } ->
           assert (String.is_substring option ~substring:(Cr_object.physical_name card))
         | _ -> raise_s [%message "Expected cascade" (prompt : Action.Prompt_kind.t)]);
        round_trip t;
        reject t Seat_0 (Choose_option_indices [ 2 ]);
        choose t [ choice ];
        Option.some_if (choice = 1) card.id)
    in
    settle t;
    [%test_eq: Zone.t] Battlefield spell.zone;
    [%test_eq: int] 0 (List.length (I.exile t Seat_0));
    let remaining = I.library t Seat_0 in
    List.iter remaining ~f:(fun card ->
      [%test_eq: Card.Visibility.t] Hidden_from_all card.visibility);
    let library = ids remaining in
    [%test_eq: Ids.Card_instance_id.t list] (sorted initial) (sorted (accepted @ library));
    if not (List.is_empty hits)
    then [%test_eq: Ids.Card_instance_id.t list] untouched (List.take library (List.length untouched));
    library
  ;;
end

let%test_unit "Law 5. Cascade preserves card identity, hidden remainders and deterministic bottom order" =
  Quickcheck.test
    ~seed:(`Deterministic "cascade across replay and rollback")
    ~trials:32
    ~shrinker:Cascade.shrinker
    ~sexp_of:Cascade.sexp_of_t
    Cascade.generator
    ~f:(fun spec ->
      [%test_eq: Ids.Card_instance_id.t list] (Cascade.check spec) (Cascade.check spec))
;;
