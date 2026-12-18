open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Card_mechanic_test
open Control_change_test

(* The DSL has no source-bound control card. Model those grants explicitly and use real
   spells for the events that end them. [setup] enables the runtime invariants, including
   after every player decision. *)

let grant
  t
  ?source
  ?(from_static_ability = false)
  ?(caster = Seat.Seat_0)
  ?(duration = Duration.Permanent_indefinite)
  ?(id = 10000)
  (target : Cr_object.t)
  recipient
  =
  I.add_continuous_effect
    t
    { id
    ; source_id = Option.map source ~f:(fun (o : Cr_object.t) -> o.id)
    ; source_controller = caster
    ; timestamp = id
    ; duration
    ; filter = Specific target.id
    ; modification = Set_controller recipient
    ; from_static_ability
    }
;;

let grant_group t (source : Cr_object.t) ~from_static_ability =
  I.add_continuous_effect
    t
    { id = 20000
    ; source_id = Some source.id
    ; source_controller = Seat_0
    ; timestamp = 20000
    ; duration = While_source_on_battlefield
    ; filter = And [ Has_type Creature; Controlled_by (Seat Seat_1) ]
    ; modification = Set_controller Seat_0
    ; from_static_ability
    }
;;

let kharn t ~owner ?controller () =
  I.put_on_battlefield
    t
    ~owner
    ?controller
    (mk_card ~power:5 ~toughness:1 "Khârn the Betrayer")
;;

let exile_with_grasp t =
  let host =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:2 ~toughness:2 "Host")
  in
  let grasp = hand t ~types:[ Enchantment ] "Grasp of Fate" in
  play t grasp "Grasp of Fate";
  choose t [ "Host" ];
  I.resolve_all_stack t;
  [%test_eq: Zone.t] host.zone Exile;
  host
;;

let exile_aura t ~exile_host =
  let owner = if exile_host then Seat.Seat_2 else Seat_0 in
  let host = I.put_on_battlefield t ~owner (mk_card ~power:2 ~toughness:2 "Host") in
  let aura =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Enchantment ] "Curiosity")
  in
  I.attach_to t ~attachment_id:aura.id ~target_id:host.id;
  let grasp = hand t ~types:[ Enchantment ] "Grasp of Fate" in
  play t grasp "Grasp of Fate";
  choose t [ "Curiosity" ];
  if exile_host then choose t [ "Host" ];
  I.resolve_all_stack t;
  [%test_eq: Zone.t] aura.zone Exile;
  host, aura
;;

let borrowed t name =
  I.put_on_battlefield
    t
    ~owner:Seat_3
    ~controller:Seat_1
    (mk_card ~power:3 ~toughness:3 name)
;;

let bounce t (source : Cr_object.t) =
  let spell = hand t ~types:[ Instant ] "Boomerang" in
  play t ~target:(Permanent source.id) spell "Boomerang";
  [%test_eq: Zone.t] source.zone Hand
;;

let check_controller t (o : Cr_object.t) expected =
  [%test_eq: Seat.t] o.controller expected;
  [%test_eq: Seat.t] (eval t o).controller expected
;;

let hold_all t = List.iter Seat.all ~f:(fun seat -> I.set_hold_priority t seat true)

let expect_priority t seat phase =
  match Cr_engine.advance t with
  | Needs_decision { seat = actual; prompt = Priority _; _ } ->
    [%test_eq: Seat.t] actual seat;
    [%test_eq: Seat.t] (I.priority_seat t) seat;
    [%test_eq: Phase.t] (I.phase t) phase
  | _ -> failwith "Expected priority"
;;

let pass t seat =
  Cr_engine.apply_action t seat (Pass { standing_yield = None }) |> Result.ok_or_failwith
;;

let lose_together t a b =
  I.set_life t a 0;
  I.set_life t b 0;
  I.run_sbas_and_flush_triggers t;
  I.resolve_all_stack t;
  assert (not (I.is_alive t a || I.is_alive t b));
  Cr_engine.invariant t
;;

(* Control history and controllerless exile *)

let%test_unit "800.4c — losing a source exiles a loan with no surviving controller" =
  List.iter [ false; true ] ~f:(fun from_static_ability ->
    let t = setup () in
    let source = artifact t "Source" in
    let loan = borrowed t "Loan" in
    grant t ~source ~from_static_ability ~duration:While_source_on_battlefield loan Seat_0;
    eliminate t Seat_1;
    check_controller t loan Seat_0;
    bounce t source;
    [%test_eq: Zone.t] loan.zone Exile;
    assert (Option.is_none loan.control_origin);
    Cr_engine.invariant t)
;;

let%test_unit "800.4c — a visible earlier grant wins when the later static source leaves" =
  let t = setup () in
  let source = artifact t "Source" in
  let loan = borrowed t "Loan" in
  grant t loan Seat_2;
  grant
    t
    ~id:10001
    ~source
    ~from_static_ability:true
    ~duration:While_source_on_battlefield
    loan
    Seat_0;
  eliminate t Seat_1;
  check_controller t loan Seat_0;
  bounce t source;
  check_controller t loan Seat_2;
  [%test_eq: Seat.t] (Cr_object.base_controller loan) Seat_1;
  eliminate t Seat_2;
  [%test_eq: Zone.t] loan.zone Exile
;;

let%test_unit "800.4c — losing a source drops the attacker, detaches Equipment and \
               buries the Aura"
  =
  let t = setup () in
  let loan = borrowed t "Loan" in
  let source = artifact t "Source" in
  let aura = put t (mk_card ~types:[ Enchantment ] "Curiosity") in
  let gear = artifact t "Grafted Wargear" in
  List.iter [ aura; gear ] ~f:(fun a ->
    I.attach_to t ~attachment_id:a.id ~target_id:loan.id);
  grant t ~source ~duration:While_source_on_battlefield loan Seat_0;
  eliminate t Seat_1;
  loan.summoning_sick <- false;
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action t (Declare_attackers [ { attacker = loan.id; defender = Seat_2 } ]);
  bounce t source;
  assert (List.is_empty (I.combat_attackers t));
  [%test_eq: Zone.t] loan.zone Exile;
  [%test_eq: Zone.t] aura.zone Graveyard;
  assert (Zone.equal gear.zone Battlefield && Option.is_none gear.attached_to);
  Cr_engine.invariant t
;;

let%test_unit "800.4a,c — exile cascades independently of battlefield order until a \
               surviving grant"
  =
  let gen =
    let open Quickcheck.Generator.Let_syntax in
    let%bind n = Int.gen_incl 1 7 in
    Quickcheck.Generator.list_with_length
      n
      (let%map reverse = Bool.quickcheck_generator
       and static = Bool.quickcheck_generator
       and fallback = Bool.quickcheck_generator in
       reverse, static, fallback)
  in
  Quickcheck.test
    gen
    ~trials:90
    ~seed:(`Deterministic "source-bound exile chains")
    ~sexp_of:[%sexp_of: (bool * bool * bool) list]
    ~shrinker:(List.quickcheck_shrinker [%quickcheck.shrinker: bool * bool * bool])
    ~f:(fun links ->
      let t = setup () in
      let rec make_chain i = function
        | [] -> [ borrowed t "Last" ]
        | (reverse, _, _) :: rest ->
          let make () = borrowed t (sprintf "Link %d" i) in
          if reverse
          then (
            let tail = make_chain (i + 1) rest in
            make () :: tail)
          else (
            let head = make () in
            head :: make_chain (i + 1) rest)
      in
      let chain = make_chain 0 links in
      List.iteri links ~f:(fun i (_, from_static_ability, fallback) ->
        let source = List.nth_exn chain i in
        let target = List.nth_exn chain (i + 1) in
        let id = 10000 + (2 * i) in
        if fallback then grant t ~id target Seat_2;
        grant
          t
          ~id:(id + 1)
          ~source
          ~from_static_ability
          ~duration:While_source_on_battlefield
          target
          Seat_0);
      eliminate t Seat_1;
      let rec check survives = function
        | [], [] -> ()
        | (_, _, fallback) :: rest, (o : Cr_object.t) :: tail ->
          if survives
          then check_controller t o Seat_0
          else if fallback
          then check_controller t o Seat_2
          else [%test_eq: Zone.t] o.zone Exile;
          check (survives || fallback) (rest, tail)
        | _ -> assert false
      in
      [%test_eq: Zone.t] (List.hd_exn chain).zone Exile;
      check false (links, List.tl_exn chain);
      Cr_engine.invariant t)
;;

let%test_unit "800.4c — ending a temporary grant can exile a whole chain in reverse order"
  =
  let t = setup () in
  let a = borrowed t "Root" in
  let b = borrowed t "Middle" in
  let c = borrowed t "Last" in
  grant t ~duration:Until_end_of_turn a Seat_0;
  grant t ~id:10001 ~duration:While_source_on_battlefield ~source:a b Seat_0;
  grant t ~id:10002 ~duration:While_source_on_battlefield ~source:b c Seat_0;
  eliminate t Seat_1;
  advance_to t Upkeep;
  List.iter [ a; b; c ] ~f:(fun obj -> [%test_eq: Zone.t] obj.zone Exile);
  [%test_eq: int] (List.length (I.exile t Seat_3)) 3
;;

let%test_unit "800.4b and 702.26e — a new grant cannot choose a departed player or \
               absent object"
  =
  let t = setup () in
  let loan = borrowed t "Loan" in
  let hidden = creature t "Hidden" 3 in
  conceal t [ "Hidden" ];
  eliminate t Seat_2;
  grant t ~id:10001 hidden Seat_1;
  grant t loan Seat_2;
  check_controller t loan Seat_1;
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  check_controller t hidden Seat_0
;;

let%test_unit "603.6c — controllerless exile uses the previous live controller for leave \
               triggers"
  =
  let t = setup () in
  let source = artifact t "Source" in
  let relic =
    I.put_on_battlefield
      t
      ~owner:Seat_3
      ~controller:Seat_1
      (mk_card ~types:[ Artifact ] "Cryogen Relic")
  in
  grant t ~source ~duration:While_source_on_battlefield relic Seat_0;
  eliminate t Seat_1;
  let before = List.length (I.library t Seat_0) in
  bounce t source;
  [%test_eq: int] (List.length (I.library t Seat_0)) (before - 1);
  [%test_eq: Zone.t] relic.zone Exile
;;

(* Source phasing and direct and indirect returns *)

let%test_unit "702.26f,n — source removal still exiles a phased-out loan" =
  let t = setup () in
  let source = artifact t "Source" in
  let loan = borrowed t "Loan" in
  grant t ~source ~duration:While_source_on_battlefield loan Seat_0;
  conceal t [ "Loan" ];
  eliminate t Seat_1;
  assert loan.phased_out;
  bounce t source;
  [%test_eq: Zone.t] loan.zone Exile;
  assert (not loan.phased_out);
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  [%test_eq: Zone.t] loan.zone Exile
;;

let%test_unit "702.26b,f — phasing a source suspends a static grant but ends a tracked \
               duration"
  =
  List.iter [ false; true ] ~f:(fun from_static_ability ->
    let t = setup () in
    let source = artifact t "Source" in
    let loan = borrowed t "Loan" in
    grant t ~source ~from_static_ability ~duration:While_source_on_battlefield loan Seat_0;
    loan.summoning_sick <- false;
    conceal t [ "Source" ];
    check_controller t loan Seat_1;
    assert loan.summoning_sick;
    I.set_phase t ~active:Seat_0 Untap;
    advance_to t Upkeep;
    check_controller t loan (if from_static_ability then Seat_0 else Seat_1);
    [%test_eq: Seat.t] (Cr_object.base_controller loan) Seat_1)
;;

let%test_unit "702.26f and 800.4c — phasing out just the control source can cause exile" =
  let t = setup () in
  let source = artifact t "Source" in
  let loan = borrowed t "Loan" in
  grant t ~source ~duration:While_source_on_battlefield loan Seat_0;
  eliminate t Seat_1;
  conceal t [ "Source" ];
  [%test_eq: Zone.t] loan.zone Exile;
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  [%test_eq: Zone.t] loan.zone Exile
;;

let%test_unit "702.26d — phasing just the recipient does not end a static control grant" =
  let t = setup () in
  let source = artifact t "Source" in
  let loan = borrowed t "Loan" in
  grant
    t
    ~source
    ~from_static_ability:true
    ~duration:While_source_on_battlefield
    loan
    Seat_0;
  eliminate t Seat_1;
  conceal t [ "Loan" ];
  assert loan.phased_out;
  [%test_eq: Seat.t] loan.controller Seat_0;
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  check_controller t loan Seat_0
;;

let%test_unit "702.26g,h — indirectly phased attachments cannot return without the host" =
  let t = setup () in
  let host = creature t "Host" 3 in
  let boots =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "Swiftfoot Boots")
  in
  let aura =
    I.put_on_battlefield t ~owner:Seat_2 (mk_card ~types:[ Enchantment ] "Curiosity")
  in
  List.iter [ boots; aura ] ~f:(fun a ->
    I.attach_to t ~attachment_id:a.id ~target_id:host.id);
  protect t;
  eliminate t Seat_0;
  I.set_hold_priority t Seat_1 true;
  I.set_phase t ~active:Seat_3 End_step;
  advance_to t Upkeep;
  List.iter [ boots; aura ] ~f:(fun o ->
    assert (Zone.equal o.zone Battlefield && o.phased_out && Option.is_none o.attached_to));
  Cr_engine.invariant t
;;

let%test_unit "702.26i — directly phased Equipment returns unattached after its host \
               leaves"
  =
  let t = setup () in
  let host =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:3 ~toughness:3 "Host")
  in
  let boots = artifact t "Swiftfoot Boots" in
  I.attach_to t ~attachment_id:boots.id ~target_id:host.id;
  protect t;
  assert (boots.phased_out && not host.phased_out);
  eliminate t Seat_1;
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  assert ((not boots.phased_out) && Option.is_none boots.attached_to)
;;

let%test_unit "702.26h — a targeted attachment also phased out with its host has no \
               independent return"
  =
  let t = setup () in
  let host = borrowed t "Loan" in
  let gear = artifact t "Grafted Wargear" in
  I.attach_to t ~attachment_id:gear.id ~target_id:host.id;
  grant t ~duration:Until_end_of_turn host Seat_0;
  conceal t [ "Loan"; "Grafted Wargear" ];
  eliminate t Seat_1;
  advance_to t Upkeep;
  [%test_eq: Zone.t] host.zone Exile;
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  assert (gear.phased_out && Option.is_none gear.attached_to)
;;

let%test_unit "702.26d,k — no loss of control trigger when a phased Khârn's owner leaves" =
  let t = setup () in
  let kharn = kharn t ~owner:Seat_1 ~controller:Seat_0 () in
  let n = List.length (I.library t Seat_0) in
  protect t;
  eliminate t Seat_1;
  [%test_eq: Zone.t] kharn.zone Outside_game;
  assert (List.is_empty (I.stack_labels t));
  [%test_eq: int] (List.length (I.library t Seat_0)) n
;;

let%test_unit "702.26b — a new static grant first affects an absent object when it \
               phases in"
  =
  let t = setup () in
  let source = artifact t "Source" in
  let hidden = creature t "Hidden" 3 in
  conceal t [ "Hidden" ];
  grant
    t
    ~source
    ~from_static_ability:true
    ~duration:While_source_on_battlefield
    hidden
    Seat_2;
  [%test_eq: Seat.t] hidden.controller Seat_0;
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  check_controller t hidden Seat_2;
  assert hidden.summoning_sick
;;

let%test_unit "702.26i — a directly phased Aura with a departed host goes to the \
               graveyard on return"
  =
  let t = setup () in
  let host = borrowed t "Host" in
  let aura = put t (mk_card ~types:[ Enchantment ] "Curiosity") in
  I.attach_to t ~attachment_id:aura.id ~target_id:host.id;
  protect t;
  eliminate t Seat_3;
  assert (aura.phased_out && Option.is_none aura.attached_to);
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  [%test_eq: Zone.t] aura.zone Graveyard
;;

(* Affected objects and effect duration *)

let%test_unit "611.2a — Reins of Power's haste lasts through its caster's elimination" =
  let t = setup () in
  let loan =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:3 ~toughness:3 "Loan")
  in
  let haste () = Evaluated_characteristics.has_keyword (eval t loan) Haste in
  reins t;
  assert (haste ());
  eliminate t Seat_0;
  check_controller t loan Seat_1;
  assert (haste ());
  I.set_hold_priority t Seat_1 true;
  advance_to t Upkeep;
  assert (not (haste ()))
;;

let%test_unit "611.2c — Dawn's Truce stays on donated permanents and does not protect \
               later acquisitions"
  =
  let t = setup () in
  let ours = creature t "Ours" 2 in
  let theirs = borrowed t "Theirs" in
  let spell = hand t ~types:[ Instant ] "Dawn's Truce" in
  activate t spell "Dawn's Truce";
  choose t [ Seat.to_string Seat_1 ];
  I.resolve_all_stack t;
  grant t ours Seat_2;
  grant t ~id:10001 theirs Seat_0;
  List.iter [ Cr_keyword.Hexproof; Indestructible ] ~f:(fun kw ->
    assert (Evaluated_characteristics.has_keyword (eval t ours) kw);
    assert (not (Evaluated_characteristics.has_keyword (eval t theirs) kw)))
;;

let%test_unit "611.2c — Toxic Deluge does not shrink a creature that arrives after \
               resolution"
  =
  let t = setup () in
  let first = creature t "Early" 3 in
  let spell = hand t ~types:[ Sorcery ] "Toxic Deluge" in
  activate t spell "Toxic Deluge";
  choose t [ "X=1)" ];
  I.resolve_all_stack t;
  let late = creature t "Late" 3 in
  [%test_eq: int] (power t first) 2;
  [%test_eq: int] (power t late) 3
;;

let%test_unit "400.7, 611.2c — an object returning under its old ID is outside an \
               earlier group effect"
  =
  let t = setup () in
  let obj = creature t "Early" 3 in
  let spell = hand t ~types:[ Sorcery ] "Toxic Deluge" in
  activate t spell "Toxic Deluge";
  choose t [ "X=1)" ];
  I.resolve_all_stack t;
  [%test_eq: int] (power t obj) 2;
  bounce t obj;
  play t obj "Early";
  [%test_eq: int] (power t obj) 3;
  assert (Option.is_none obj.control_origin)
;;

let%test_unit "611.2c — a resolved group grant survives phasing and excludes newcomers" =
  let t = setup () in
  let loan = borrowed t "Loan" in
  let source = artifact t "Source" in
  grant_group t source ~from_static_ability:false;
  check_controller t loan Seat_0;
  let late = borrowed t "Late" in
  check_controller t late Seat_1;
  grant t ~id:20001 late Seat_2;
  eliminate t Seat_1;
  conceal t [ "Loan" ];
  assert (loan.phased_out && Seat.equal loan.controller Seat_0);
  bounce t source;
  [%test_eq: Zone.t] loan.zone Exile;
  check_controller t late Seat_2
;;

let%test_unit "611.3a — a static group grant includes a newcomer whose entry controller \
               is preserved"
  =
  let t = setup () in
  let source = artifact t "Source" in
  grant_group t source ~from_static_ability:true;
  let late = borrowed t "Late" in
  check_controller t late Seat_0;
  [%test_eq: Seat.t] (Cr_object.base_controller late) Seat_1;
  bounce t source;
  check_controller t late Seat_1
;;

let%test_unit "702.26d — a static group grant already affecting a phased-out creature \
               can expire while absent"
  =
  let t = setup () in
  let source = artifact t "Source" in
  let loan = borrowed t "Loan" in
  grant_group t source ~from_static_ability:true;
  eliminate t Seat_1;
  conceal t [ "Loan" ];
  assert (loan.phased_out && Seat.equal loan.controller Seat_0);
  bounce t source;
  [%test_eq: Zone.t] loan.zone Exile
;;

(* Departures and last known information *)

let%test_unit "603.10d — Khârn's last controller draws when it leaves by bounce or owner \
               departure"
  =
  List.iter [ false; true ] ~f:(fun owner_leaves ->
    let t = setup () in
    let kharn = kharn t ~owner:Seat_1 ~controller:Seat_0 () in
    let n = List.length (I.hand t Seat_0) in
    if owner_leaves then eliminate t Seat_1 else bounce t kharn;
    I.resolve_all_stack t;
    [%test_eq: int] (List.length (I.hand t Seat_0)) (n + 2);
    Cr_engine.invariant t)
;;

let%test_unit "610.3 — Grasp of Fate returns survivors' cards when its owner leaves" =
  let t = setup () in
  let host = exile_with_grasp t in
  eliminate t Seat_0;
  [%test_eq: Zone.t] host.zone Battlefield;
  assert (Option.is_none host.exiled_by && host.summoning_sick);
  check_controller t host Seat_1;
  Cr_engine.invariant t
;;

let%test_unit "800.4d — a departing Yes Man still triggers for the survivor but creates \
               no tokens for its absent owner"
  =
  let t = setup () in
  let yes =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      ~controller:Seat_0
      (mk_card ~power:2 ~toughness:1 "Yes Man, Personal Securitron")
  in
  Cr_object.add_counters yes Quest 2;
  eliminate t Seat_1;
  [%test_eq: string list] (I.stack_labels t) [ "Yes Man Soldiers" ];
  I.resolve_all_stack t;
  assert (List.is_empty (I.battlefield t));
  Cr_engine.invariant t
;;

let%test_unit "603.10 — departing borrowed Grafted Wargear makes its controller \
               sacrifice the wearer"
  =
  let t = setup () in
  let host = creature t "Wearer" 3 in
  let gear =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      ~controller:Seat_0
      (mk_card ~types:[ Artifact ] "Grafted Wargear")
  in
  I.attach_to t ~attachment_id:gear.id ~target_id:host.id;
  eliminate t Seat_1;
  I.resolve_all_stack t;
  [%test_eq: Zone.t] host.zone Graveyard
;;

let%test_unit "704.3, 800.4a — Grasp cannot return a card whose owner leaves in the same \
               event"
  =
  let t = setup () in
  let host = exile_with_grasp t in
  ignore
    (I.put_on_battlefield t ~owner:Seat_2 (mk_card ~power:1 ~toughness:1 "Soul Warden")
     : Cr_object.t);
  let life = I.life t Seat_2 in
  lose_together t Seat_0 Seat_1;
  [%test_eq: Zone.t] host.zone Outside_game;
  [%test_eq: int] (I.life t Seat_2) life
;;

let%test_unit "704.3, 800.4a — simultaneous losses do not create a temporary controller \
               of Khârn"
  =
  let t = setup () in
  let kharn = kharn t ~owner:Seat_3 () in
  let source =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "Source")
  in
  grant t ~source ~duration:While_source_on_battlefield kharn Seat_2;
  grant t ~id:10001 kharn Seat_0;
  I.run_sbas_and_flush_triggers t;
  I.resolve_all_stack t;
  let hand = List.length (I.hand t Seat_2) in
  lose_together t Seat_0 Seat_1;
  check_controller t kharn Seat_3;
  [%test_eq: int] (List.length (I.hand t Seat_2)) hand
;;

let%test_unit "303.4f — a returning Aura's owner chooses what to enchant without \
               targeting when Grasp leaves"
  =
  let t = setup () in
  let _, aura = exile_aura t ~exile_host:false in
  let hexproof =
    I.put_on_battlefield t ~owner:Seat_2 (mk_card ~power:2 ~toughness:3 "Hexproof host")
  in
  let boots =
    I.put_on_battlefield t ~owner:Seat_2 (mk_card ~types:[ Artifact ] "Swiftfoot Boots")
  in
  I.attach_to t ~attachment_id:boots.id ~target_id:hexproof.id;
  assert (Evaluated_characteristics.has_keyword (eval t hexproof) Hexproof);
  ignore
    (I.put_on_battlefield t ~owner:Seat_3 (mk_card ~power:2 ~toughness:3 "Alternative")
     : Cr_object.t);
  I.set_hold_priority t Seat_2 true;
  I.set_phase t ~active:Seat_2 Precombat_main;
  expect_priority t Seat_2 Precombat_main;
  eliminate t Seat_0;
  (match Cr_engine.advance t with
   | Needs_decision
       { seat = Seat_1
       ; prompt = Choose_options { options; min_choices = 1; max_choices = 1; _ }
       ; _
       } ->
     [%test_eq: int] (List.length options) 2;
     let index =
       List.findi_exn options ~f:(fun _ name ->
         String.is_prefix name ~prefix:"Hexproof host")
       |> fst
     in
     Cr_engine.apply_action t Seat_1 (Choose_option_indices [ index ])
     |> Result.ok_or_failwith
   | _ -> failwith "Expected the returning Aura's owner to choose");
  expect_priority t Seat_2 Precombat_main;
  check_controller t aura Seat_1;
  assert (Option.equal Ids.Card_instance_id.equal aura.attached_to (Some hexproof.id));
  Cr_engine.invariant t
;;

let%test_unit "303.4g — a returning Aura cannot enchant a creature returning in the same \
               Grasp event"
  =
  let t = setup () in
  let host, aura = exile_aura t ~exile_host:true in
  [%test_eq: Zone.t] host.zone Exile;
  eliminate t Seat_0;
  [%test_eq: Zone.t] host.zone Battlefield;
  [%test_eq: Zone.t] aura.zone Exile;
  assert (Option.is_none aura.exiled_by);
  Cr_engine.invariant t
;;

(* Priority and combat after elimination *)

let%test_unit "800.4a,j — the departed active player's turn continues with the next live \
               seat"
  =
  let t = setup () in
  hold_all t;
  expect_priority t Seat_0 Precombat_main;
  eliminate t Seat_0;
  [%test_eq: Seat.t] (I.priority_seat t) Seat_1;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
    expect_priority t seat Precombat_main;
    pass t seat);
  expect_priority t Seat_1 Begin_combat;
  [%test_eq: Seat.t] (I.active_seat t) Seat_0;
  advance_to t Upkeep;
  [%test_eq: Seat.t] (I.active_seat t) Seat_1
;;

let%test_unit "117.4 — a player who already passed leaves without consuming another \
               player's priority"
  =
  let t = setup () in
  hold_all t;
  expect_priority t Seat_0 Precombat_main;
  pass t Seat_0;
  expect_priority t Seat_1 Precombat_main;
  eliminate t Seat_0;
  expect_priority t Seat_1 Precombat_main;
  pass t Seat_1;
  expect_priority t Seat_2 Precombat_main;
  pass t Seat_2;
  expect_priority t Seat_3 Precombat_main;
  pass t Seat_3;
  expect_priority t Seat_1 Begin_combat
;;

let%test_unit "117.4 — the last player yet to pass leaves and the stack resolves" =
  let t = setup () in
  hold_all t;
  let obj = artifact t "Rock" in
  let spell = hand t ~types:[ Instant ] "Boomerang" in
  activate t ~target:(Permanent obj.id) spell "Boomerang";
  List.iter [ Seat.Seat_0; Seat_1; Seat_2 ] ~f:(fun seat ->
    expect_priority t seat Precombat_main;
    pass t seat);
  expect_priority t Seat_3 Precombat_main;
  eliminate t Seat_3;
  expect_priority t Seat_0 Precombat_main;
  [%test_eq: Zone.t] obj.zone Hand
;;

let%test_unit "117.4 — a loss trigger added after the last unpassed player leaves gets a \
               fresh priority round"
  =
  let t = setup () in
  hold_all t;
  ignore (kharn t ~owner:Seat_3 ~controller:Seat_0 () : Cr_object.t);
  List.iter [ Seat.Seat_0; Seat_1; Seat_2 ] ~f:(fun seat ->
    expect_priority t seat Precombat_main;
    pass t seat);
  expect_priority t Seat_3 Precombat_main;
  let before = List.length (I.hand t Seat_0) in
  eliminate t Seat_3;
  expect_priority t Seat_0 Precombat_main;
  [%test_eq: string list] (I.stack_labels t) [ "Khârn Sigil of Corruption" ];
  [%test_eq: int] (List.length (I.hand t Seat_0)) before
;;

let%test_unit "800.4e — a departed defender takes no damage while other attacks continue" =
  let t = setup () in
  let a = put t (mk_card ~power:4 ~toughness:3 ~keywords:[ Lifelink ] "No damage") in
  let b = creature t "Other" 3 in
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action
    t
    (Declare_attackers
       [ { attacker = a.id; defender = Seat_1 }; { attacker = b.id; defender = Seat_2 } ]);
  eliminate t Seat_1;
  advance_to t Combat_damage;
  [%test_eq: int] (I.life t Seat_0) 40;
  [%test_eq: int] (I.life t Seat_2) 37
;;

let%test_unit "506.4c — a planeswalker changing control and back stays out of combat" =
  let t = setup () in
  let walker =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      (mk_card ~types:[ Artifact ] "Tezzeret, Master of the Bridge")
  in
  Cr_object.add_counters walker Loyalty 5;
  let attacker = creature t "Attacker" 3 in
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action t (Declare_attackers [ { attacker = attacker.id; defender = Seat_1 } ]);
  choose t [ "Tezzeret" ];
  grant t walker Seat_2;
  eliminate t Seat_2;
  check_controller t walker Seat_1;
  assert (List.length (I.combat_attackers t) = 1);
  advance_to t End_combat;
  [%test_eq: int] (I.life t Seat_1) 40;
  [%test_eq: int] (Cr_object.counter_count walker Loyalty) 5
;;

let%test_unit "506.4, 800.4j — the active borrower leaves after blocks and neither \
               creature deals damage"
  =
  let t = setup () in
  hold_all t;
  let attacker = borrowed t "Attacker" in
  let blocker =
    I.put_on_battlefield t ~owner:Seat_2 (mk_card ~power:2 ~toughness:4 "Blocker")
  in
  grant t attacker Seat_0;
  attacker.summoning_sick <- false;
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action t (Declare_attackers [ { attacker = attacker.id; defender = Seat_2 } ]);
  ignore
    (pass_until_phase_or_prompt t ~stop_on:(fun seat -> function
       | Declare_blockers _ -> Seat.equal seat Seat_2
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    t
    Seat_2
    (Declare_blockers [ { blocker = blocker.id; attacker = attacker.id } ])
  |> Result.ok_or_failwith;
  expect_priority t Seat_0 Declare_blockers;
  eliminate t Seat_0;
  expect_priority t Seat_1 Declare_blockers;
  check_controller t attacker Seat_1;
  assert (List.is_empty (I.combat_attackers t) && List.is_empty (I.combat_blockers t));
  advance_to t End_combat;
  assert (attacker.damage_marked = 0 && blocker.damage_marked = 0)
;;

let%test_unit "800.4j — a draw step without an active player is not a player's draw step \
               for Howling Mine"
  =
  let t = setup () in
  hold_all t;
  ignore
    (I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "Howling Mine")
     : Cr_object.t);
  I.set_phase t ~active:Seat_0 Upkeep;
  eliminate t Seat_0;
  advance_to t Draw;
  expect_priority t Seat_1 Draw;
  [%test_eq: string list] (I.stack_labels t) []
;;

let%test_unit "800.4j — an end step without a player triggers Wound Reflection but skips \
               Fevered Visions"
  =
  let t = setup () in
  hold_all t;
  List.iter [ "Fevered Visions"; "Wound Reflection" ] ~f:(fun name ->
    ignore
      (I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Enchantment ] name)
       : Cr_object.t));
  I.set_phase t ~active:Seat_0 Postcombat_main;
  eliminate t Seat_0;
  advance_to t End_step;
  expect_priority t Seat_1 End_step;
  [%test_eq: string list] (I.stack_labels t) [ "Wound Reflection" ]
;;

(* Cleanup and the turn a departed player would have taken *)

let%test_unit "514.3a — Khârn lost to expiring Reins gives priority during cleanup \
               before the next untap"
  =
  let t = setup () in
  hold_all t;
  let kharn = kharn t ~owner:Seat_1 () in
  reins t;
  check_controller t kharn Seat_0;
  I.set_phase t ~active:Seat_0 Cleanup;
  expect_priority t Seat_0 Cleanup;
  check_controller t kharn Seat_1;
  [%test_eq: string list] (I.stack_labels t) [ "Khârn Sigil of Corruption" ];
  let options = Cleanup_discard_test.cleanup_options t ~count:2 in
  [%test_eq: int] 9 (List.length options);
  action t (Choose_option_indices [ 0; 1 ]);
  advance_to t Upkeep;
  [%test_eq: Seat.t] (I.active_seat t) Seat_1;
  [%test_eq: int] (List.length (I.hand t Seat_0)) 7
;;

let%test_unit "701.15a, 800.4m — Nelly's goad lasts until the absent player's next turn" =
  let t = setup () in
  hold_all t;
  let nelly = creature t "Nelly Borca, Impulsive Accuser" 2 in
  let loan = borrowed t "Loan" in
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action t (Declare_attackers [ { attacker = nelly.id; defender = Seat_2 } ]);
  choose t [ "Loan" ];
  I.resolve_all_stack t;
  [%test_eq: Seat.Set.t] loan.goaded_by (Seat.Set.singleton Seat_0);
  eliminate t Seat_0;
  advance_to t Upkeep;
  advance_to t Declare_attackers;
  [%test_eq: Seat.t] (I.active_seat t) Seat_1;
  assert (Result.is_error (Cr_engine.apply_action t Seat_1 (Declare_attackers [])));
  I.set_phase t ~active:Seat_3 End_step;
  advance_to t Upkeep;
  [%test_eq: Seat.Set.t] loan.goaded_by Seat.Set.empty;
  assert loan.suspected
;;

let%test_unit "800.4m — until next turn expires at a departed seat's place, not at an \
               earlier extra turn"
  =
  let t = setup () in
  hold_all t;
  let source =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "Source")
  in
  let o = creature t "Loan" 2 in
  grant t ~source ~caster:Seat_1 ~duration:Until_controllers_next_turn o Seat_2;
  eliminate t Seat_1;
  check_controller t o Seat_2;
  I.grant_extra_turn t Seat_3;
  I.set_phase t ~active:Seat_0 End_step;
  advance_to t Upkeep;
  [%test_eq: Seat.t] (I.active_seat t) Seat_3;
  check_controller t o Seat_2;
  I.set_phase t ~active:Seat_3 End_step;
  advance_to t Upkeep;
  [%test_eq: Seat.t] (I.active_seat t) Seat_2;
  check_controller t o Seat_0
;;

let%test_unit "702.26n, 800.4k,m — a departed player's queued turn marks their next turn" =
  let t = setup () in
  hold_all t;
  let loan = borrowed t "Loan" in
  grant t loan Seat_0;
  conceal t [ "Loan" ];
  let o = borrowed t "Other" in
  grant t ~id:10001 ~caster:Seat_0 ~duration:Until_controllers_next_turn o Seat_2;
  I.grant_extra_turn t Seat_2;
  I.grant_extra_turn t Seat_0;
  eliminate t Seat_0;
  assert loan.phased_out;
  check_controller t o Seat_2;
  advance_to t Upkeep;
  [%test_eq: Seat.t] (I.active_seat t) Seat_2;
  assert (not loan.phased_out);
  check_controller t loan Seat_1;
  check_controller t o Seat_1
;;

let%test_unit "500.7 — extra turns do not advance the round or change where play resumes \
               after elimination"
  =
  let t = setup () in
  hold_all t;
  I.set_phase t ~active:Seat_2 End_step;
  I.grant_extra_turn t Seat_1;
  I.grant_extra_turn t Seat_0;
  eliminate t Seat_0;
  advance_to t Upkeep;
  [%test_eq: Seat.t] (I.active_seat t) Seat_1;
  [%test_eq: int] (I.turn t) 1;
  eliminate t Seat_1;
  I.set_phase t ~active:Seat_1 End_step;
  advance_to t Upkeep;
  [%test_eq: Seat.t] (I.active_seat t) Seat_3;
  [%test_eq: int] (I.turn t) 1;
  I.set_phase t ~active:Seat_3 End_step;
  advance_to t Upkeep;
  [%test_eq: Seat.t] (I.active_seat t) Seat_2;
  [%test_eq: int] (I.turn t) 2
;;

let%test_unit "800.4m — a skipped seat's effect expires before checking the following \
               extra turn"
  =
  let t = setup () in
  hold_all t;
  let trouble = put t (mk_card ~types:[ Enchantment ] "Trouble in Pairs") in
  grant t ~caster:Seat_1 ~duration:Until_controllers_next_turn trouble Seat_2;
  I.grant_extra_turn t Seat_0;
  I.grant_extra_turn t Seat_1;
  eliminate t Seat_1;
  I.set_phase t ~active:Seat_0 End_step;
  advance_to t Upkeep;
  check_controller t trouble Seat_0;
  [%test_eq: Seat.t] (I.active_seat t) Seat_0
;;

let%test_unit "103.8a — a two-player starting seat draws in an extra turn during round \
               one"
  =
  let t = make_test_engine ~seed:730 ~decks:(List.take Sample_decks.default_pod 2) () in
  Cr_engine.set_check_invariants t true;
  I.set_hold_priority t Seat_0 true;
  I.set_phase t ~active:Seat_0 End_step;
  let size = List.length (I.library t Seat_0) in
  I.grant_extra_turn t Seat_0;
  advance_to t Draw;
  [%test_eq: Seat.t] (I.active_seat t) Seat_0;
  [%test_eq: int] (I.turn t) 1;
  [%test_eq: int] (List.length (I.library t Seat_0)) (size - 1)
;;
