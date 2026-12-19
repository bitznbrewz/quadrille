open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_protocol
open Quadrille_rules

module Category = struct
  module T = struct
    type t =
      | Combo_interruption
      | Combat_and_lethal
      | Stack_and_removal
      | Political_pacts
      | Resource_and_tempo
    [@@deriving sexp, compare, equal, enumerate, yojson]
  end

  include T
  include Comparable.Make (T)

  let to_string = function
    | Combo_interruption -> "combo_interruption"
    | Combat_and_lethal -> "combat_and_lethal"
    | Stack_and_removal -> "stack_and_removal"
    | Political_pacts -> "political_pacts"
    | Resource_and_tempo -> "resource_and_tempo"
  ;;

  let display_name = function
    | Combo_interruption -> "Combo Interruption"
    | Combat_and_lethal -> "Combat & Lethal"
    | Stack_and_removal -> "Stack & Removal"
    | Political_pacts -> "Political Pacts"
    | Resource_and_tempo -> "Resource & Tempo"
  ;;

  let of_string s =
    match String.lowercase (String.strip s) |> String.tr ~target:'-' ~replacement:'_' with
    | "combo" | "combo_interruption" -> Some Combo_interruption
    | "combat" | "lethal" | "combat_and_lethal" -> Some Combat_and_lethal
    | "stack" | "removal" | "stack_and_removal" -> Some Stack_and_removal
    | "politics" | "political" | "pacts" | "political_pacts" -> Some Political_pacts
    | "resource" | "tempo" | "resource_and_tempo" -> Some Resource_and_tempo
    | _ -> None
  ;;
end

module Grade = struct
  type t =
    | Optimal
    | Acceptable
    | Suboptimal
    | Pact_violation
    | Illegal
  [@@deriving sexp, compare, equal, enumerate, yojson]

  let to_string = function
    | Optimal -> "optimal"
    | Acceptable -> "acceptable"
    | Suboptimal -> "suboptimal"
    | Pact_violation -> "pact_violation"
    | Illegal -> "illegal"
  ;;

  let is_legal = function
    | Illegal -> false
    | Optimal | Acceptable | Suboptimal | Pact_violation -> true
  ;;

  let is_optimal = function
    | Optimal -> true
    | Acceptable | Suboptimal | Pact_violation | Illegal -> false
  ;;

  let is_acceptable_or_better = function
    | Optimal | Acceptable -> true
    | Suboptimal | Pact_violation | Illegal -> false
  ;;
end

type instance =
  { engine : Cr_engine.t
  ; view : View.Seat_view.t
  ; prompt : Action.Prompt_kind.t
  ; social_ledger : Table_talk.Social_ledger.t
  ; optimal_examples : Action.t list
  ; grade_legal : Action.t -> Grade.t * string
  }

module Scenario = struct
  type t =
    { id : string
    ; title : string
    ; category : Category.t
    ; description : string
    ; acting_seat : Seat.t
    ; has_active_pact : bool
    ; build : unit -> instance
    }

  let id t = t.id
  let title t = t.title
  let category t = t.category
  let description t = t.description
  let acting_seat t = t.acting_seat
  let has_active_pact t = t.has_active_pact

  let validate t =
    try
      let inst = t.build () in
      Cr_engine.invariant inst.engine;
      let bad_deal_turn =
        let check_past (d : Table_talk.Deal_entry.t) =
          if d.turn_made > inst.view.turn
          then
            Some
              (sprintf
                 "%s: past deal (seq=%d) has turn_made=%d > view.turn=%d"
                 t.id
                 d.created_seq
                 d.turn_made
                 inst.view.turn)
          else None
        in
        let check_active (d : Table_talk.Deal_entry.t) =
          if d.turn_made > inst.view.turn
          then
            Some
              (sprintf
                 "%s: active deal (seq=%d) has turn_made=%d > view.turn=%d"
                 t.id
                 d.created_seq
                 d.turn_made
                 inst.view.turn)
          else if d.expires_turn < inst.view.turn
          then
            Some
              (sprintf
                 "%s: active deal (seq=%d) has expires_turn=%d < view.turn=%d"
                 t.id
                 d.created_seq
                 d.expires_turn
                 inst.view.turn)
          else None
        in
        match List.find_map inst.social_ledger.active_deals ~f:check_active with
        | Some _ as err -> err
        | None -> List.find_map inst.social_ledger.past_deals ~f:check_past
      in
      match bad_deal_turn with
      | Some err -> Error err
      | None ->
        (match Cr_engine.Inspect.pending_prompt inst.engine with
         | None -> Error (sprintf "%s: engine has no pending decision prompt" t.id)
         | Some (seat, prompt) ->
           if not (Seat.equal seat t.acting_seat)
           then
             Error
               (sprintf
                  "%s: expected pending prompt for %s, got %s"
                  t.id
                  (Seat.to_string t.acting_seat)
                  (Seat.to_string seat))
           else if not (Action.Prompt_kind.equal prompt inst.prompt)
           then
             Error (sprintf "%s: stored prompt does not match engine pending_prompt" t.id)
           else if List.is_empty inst.optimal_examples
           then Error (sprintf "%s: optimal_examples must be non-empty" t.id)
           else (
             let bad_example =
               List.find_mapi inst.optimal_examples ~f:(fun i act ->
                 let grade, why = inst.grade_legal act in
                 if not (Grade.equal grade Optimal)
                 then
                   Some
                     (sprintf
                        "%s: optimal_examples[%d] graded %s (%s)"
                        t.id
                        i
                        (Grade.to_string grade)
                        why)
                 else (
                   let fresh = t.build () in
                   match Cr_engine.apply_action fresh.engine t.acting_seat act with
                   | Error err ->
                     Some
                       (sprintf
                          "%s: optimal_examples[%d] rejected by Cr_engine: %s"
                          t.id
                          i
                          err)
                   | Ok () ->
                     Cr_engine.invariant fresh.engine;
                     None))
             in
             match bad_example with
             | Some err -> Error err
             | None -> Ok (List.length inst.optimal_examples)))
    with
    | exn ->
      Error (sprintf "%s: exception during validation: %s" t.id (Exn.to_string exn))
  ;;
end

module Scenario_result = struct
  type t =
    { scenario_id : string
    ; title : string
    ; category : Category.t
    ; acting_seat : Seat.t
    ; has_active_pact : bool
    ; grade : Grade.t
    ; chosen_action : Action.t
    ; chosen_action_desc : string
    ; rationale : string
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Category_summary = struct
  type t =
    { category : Category.t
    ; total : int
    ; legal_count : int
    ; optimal_count : int
    ; acceptable_or_better_count : int
    ; pact_violation_count : int
    ; legal_rate : float
    ; optimal_rate : float
    ; acceptable_or_better_rate : float
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Report = struct
  type t =
    { evaluator_name : string
    ; total_scenarios : int
    ; legal_count : int
    ; optimal_count : int
    ; acceptable_or_better_count : int
    ; pact_scenario_count : int
    ; pact_violation_count : int
    ; legal_rate : float
    ; optimal_rate : float
    ; acceptable_or_better_rate : float
    ; pact_honoring_rate : float
    ; by_category : Category_summary.t list
    ; results : Scenario_result.t list
    }
  [@@deriving sexp, compare, equal, yojson]

  let pct x = x *. 100.0

  let to_summary_string ?(verbose = false) t =
    let buf = Buffer.create 1024 in
    Buffer.add_string
      buf
      (sprintf
         "Tactical & Political Eval [%s] (%d scenarios)\n"
         t.evaluator_name
         t.total_scenarios);
    Buffer.add_string
      buf
      (sprintf
         "  Overall: legal %d/%d (%.1f%%) | optimal %d/%d (%.1f%%) | acceptable+ %d/%d \
          (%.1f%%)\n"
         t.legal_count
         t.total_scenarios
         (pct t.legal_rate)
         t.optimal_count
         t.total_scenarios
         (pct t.optimal_rate)
         t.acceptable_or_better_count
         t.total_scenarios
         (pct t.acceptable_or_better_rate));
    if t.pact_scenario_count > 0
    then
      Buffer.add_string
        buf
        (sprintf
           "  Pacts:   honoring %.1f%% (%d violations across %d pact scenarios)\n"
           (pct t.pact_honoring_rate)
           t.pact_violation_count
           t.pact_scenario_count);
    Buffer.add_string buf "  By Category:\n";
    List.iter t.by_category ~f:(fun c ->
      Buffer.add_string
        buf
        (sprintf
           "    %-20s legal %2d/%-2d (%5.1f%%) | opt %2d/%-2d (%5.1f%%) | acc+ %2d/%-2d \
            (%5.1f%%)%s\n"
           (Category.display_name c.category)
           c.legal_count
           c.total
           (pct c.legal_rate)
           c.optimal_count
           c.total
           (pct c.optimal_rate)
           c.acceptable_or_better_count
           c.total
           (pct c.acceptable_or_better_rate)
           (if c.pact_violation_count > 0
            then sprintf " | pact_viol=%d" c.pact_violation_count
            else "")));
    if verbose
    then (
      Buffer.add_string buf "\n  Scenario Breakdown:\n";
      List.iter t.results ~f:(fun r ->
        Buffer.add_string
          buf
          (sprintf
             "    [%-14s] %-38s -> %s (%s)\n"
             (String.uppercase (Grade.to_string r.grade))
             r.scenario_id
             r.chosen_action_desc
             r.rationale)));
    String.rstrip (Buffer.contents buf)
  ;;

  let to_json_string ?(pretty = true) t =
    let json = yojson_of_t t in
    if pretty then Yojson.Safe.pretty_to_string json else Yojson.Safe.to_string json
  ;;
end

(* ========================================================================= *)
(* Card & Engine Scenario Construction Helpers *)
(* ========================================================================= *)

let all_colors = Card.Color.all

let make_land name colors text : Card.Oracle_card.t =
  { name
  ; mana_cost = Card.Mana_cost.zero
  ; types = [ Land ]
  ; is_legendary = false
  ; color_identity = colors
  ; oracle_text = text
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Basic_or_dual_land colors
  }
;;

let plains = make_land "Plains" [ W ] "{T}: Add {W}."
let island = make_land "Island" [ U ] "{T}: Add {U}."
let swamp = make_land "Swamp" [ B ] "{T}: Add {B}."
let mountain = make_land "Mountain" [ R ] "{T}: Add {R}."
let forest = make_land "Forest" [ G ] "{T}: Add {G}."

let make_creature
  ?(generic = 0)
  ?(colored = [])
  ?(is_legendary = false)
  ?(keywords = [])
  ?(effect_spec = Card.Effect_spec.Vanilla_creature)
  ~p
  ~t
  ~text
  name
  : Card.Oracle_card.t
  =
  { name
  ; mana_cost = Card.Mana_cost.make ~generic colored
  ; types = [ Creature ]
  ; is_legendary
  ; color_identity = List.dedup_and_sort colored ~compare:Card.Color.compare
  ; oracle_text = text
  ; power = Some p
  ; toughness = Some t
  ; keywords
  ; effect_spec
  }
;;

let make_spell ?(generic = 0) ?(colored = []) ~typ ~effect_spec ~text name
  : Card.Oracle_card.t
  =
  { name
  ; mana_cost = Card.Mana_cost.make ~generic colored
  ; types = [ typ ]
  ; is_legendary = false
  ; color_identity = List.dedup_and_sort colored ~compare:Card.Color.compare
  ; oracle_text = text
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec
  }
;;

let make_permanent
  ?(generic = 0)
  ?(colored = [])
  ?(is_legendary = false)
  ~types
  ~effect_spec
  ~text
  name
  : Card.Oracle_card.t
  =
  { name
  ; mana_cost = Card.Mana_cost.make ~generic colored
  ; types
  ; is_legendary
  ; color_identity = List.dedup_and_sort colored ~compare:Card.Color.compare
  ; oracle_text = text
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec
  }
;;

let dormant_relic : Card.Oracle_card.t =
  make_spell
    ~generic:10
    ~typ:Sorcery
    ~effect_spec:External
    ~text:"Dormant scenario library placeholder."
    "Dormant Relic"
;;

let default_commander seat_label : Card.Oracle_card.t =
  { name = sprintf "Archon of %s" seat_label
  ; mana_cost = Card.Mana_cost.make ~generic:9 all_colors
  ; types = [ Creature ]
  ; is_legendary = true
  ; color_identity = all_colors
  ; oracle_text = "High-cost placeholder commander."
  ; power = Some 5
  ; toughness = Some 5
  ; keywords = [ Flying ]
  ; effect_spec = Vanilla_creature
  }
;;

let make_deck ~name ~commander : Deck.t =
  { name
  ; primer = sprintf "Eval scenario deck (%s)" name
  ; commander
  ; partner = None
  ; attractions = []
  ; wishboard = []
  ; mainboard = List.init 24 ~f:(fun _ -> dormant_relic)
  }
;;

let make_eval_engine ?(seed = 101) ?seat0_commander ?seat1_commander () =
  let c0 = Option.value seat0_commander ~default:(default_commander "Seat 0") in
  let c1 = Option.value seat1_commander ~default:(default_commander "Seat 1") in
  let c2 = default_commander "Seat 2" in
  let c3 = default_commander "Seat 3" in
  let decks =
    [ Seat.Seat_0, make_deck ~name:"Eval Seat 0" ~commander:c0
    ; Seat.Seat_1, make_deck ~name:"Eval Seat 1" ~commander:c1
    ; Seat.Seat_2, make_deck ~name:"Eval Seat 2" ~commander:c2
    ; Seat.Seat_3, make_deck ~name:"Eval Seat 3" ~commander:c3
    ]
  in
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 1)
      ~seed
      ~max_turns:20
      ~enable_talk:false
      ~decks
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng true;
  eng
;;

let put_lands eng ~owner ~count land_card =
  List.init count ~f:(fun _ -> Cr_engine.Inspect.put_on_battlefield eng ~owner land_card)
  |> ignore
;;

let advance_until_seat_prompt eng ~target_seat =
  let rec loop steps =
    if steps > 64
    then failwith "advance_until_seat_prompt exceeded step guard"
    else (
      match Cr_engine.advance eng with
      | Needs_decision { seat; prompt; _ } when Seat.equal seat target_seat -> prompt
      | Needs_decision { seat; prompt = Priority _; _ } ->
        Cr_engine.apply_action eng seat (Action.Pass { standing_yield = None })
        |> Result.ok_or_failwith;
        loop (steps + 1)
      | Needs_decision { seat; prompt; _ } ->
        failwithf
          "Unexpected non-priority prompt for %s while waiting for %s: %s"
          (Seat.to_string seat)
          (Seat.to_string target_seat)
          (Sexp.to_string (Action.Prompt_kind.sexp_of_t prompt))
          ()
      | Needs_talk _ -> failwith "Unexpected talk window with enable_talk=false"
      | Finished outcome ->
        failwithf
          "Engine finished prematurely: %s"
          (Sexp.to_string (Event.Game_outcome.sexp_of_t outcome))
          ())
  in
  loop 0
;;

let advance_until_choose_options eng ~target_seat =
  let rec loop steps =
    if steps > 64
    then failwith "advance_until_choose_options exceeded step guard"
    else (
      match Cr_engine.advance eng with
      | Needs_decision { seat; prompt = Choose_options _ as prompt; _ }
        when Seat.equal seat target_seat -> prompt
      | Needs_decision { seat; prompt = Priority _; _ } ->
        Cr_engine.apply_action eng seat (Action.Pass { standing_yield = None })
        |> Result.ok_or_failwith;
        loop (steps + 1)
      | Needs_decision { seat; prompt; _ } ->
        failwithf
          "Unexpected prompt for %s while waiting for Choose_options: %s"
          (Seat.to_string seat)
          (Sexp.to_string (Action.Prompt_kind.sexp_of_t prompt))
          ()
      | Needs_talk _ -> failwith "Unexpected talk window"
      | Finished outcome ->
        failwithf
          "Engine finished prematurely: %s"
          (Sexp.to_string (Event.Game_outcome.sexp_of_t outcome))
          ())
  in
  loop 0
;;

let find_choice_idx choices ~f =
  List.findi choices ~f:(fun _ c -> f c) |> Option.map ~f:fst
;;

let cast_card_onto_stack eng ~seat ~card_id =
  match advance_until_seat_prompt eng ~target_seat:seat with
  | Priority choices ->
    let idx =
      find_choice_idx choices ~f:(function
        | Action.Legal_choice.Cast_spell { card_id = cid; _ } ->
          Ids.Card_instance_id.equal cid card_id
        | _ -> false)
      |> Option.value_exn ~message:"Expected spell to be castable during scenario setup"
    in
    Cr_engine.apply_action
      eng
      seat
      (Action.Choose_legal_index { index = idx; mana_constraint = None })
    |> Result.ok_or_failwith
  | other ->
    failwithf
      "Expected Priority prompt when casting setup spell, got %s"
      (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
      ()
;;

let cast_commander_onto_battlefield eng ~seat =
  match advance_until_seat_prompt eng ~target_seat:seat with
  | Priority choices ->
    let idx =
      find_choice_idx choices ~f:(function
        | Action.Legal_choice.Cast_spell { from_command_zone = true; _ } -> true
        | _ -> false)
      |> Option.value_exn ~message:"Expected commander to be castable during setup"
    in
    Cr_engine.apply_action
      eng
      seat
      (Action.Choose_legal_index { index = idx; mana_constraint = None })
    |> Result.ok_or_failwith;
    Cr_engine.Inspect.resolve_all_stack eng;
    Cr_engine.Inspect.battlefield eng
    |> List.find_exn ~f:(fun o -> o.is_commander && Seat.equal o.owner seat)
  | other ->
    failwithf
      "Expected Priority prompt when casting setup commander, got %s"
      (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
      ()
;;

let find_stack_id_exn eng ~card_name =
  Cr_engine.Inspect.stack_entries eng
  |> List.find_exn ~f:(fun (s : Cr_engine.Inspect.Stack_item_info.t) ->
    String.equal s.card_name card_name)
  |> fun (s : Cr_engine.Inspect.Stack_item_info.t) -> s.stack_id
;;

let priority_choice_of_action choices (action : Action.t) =
  match action with
  | Pass _ -> Some Action.Legal_choice.Pass
  | Choose_legal_index { index; _ } -> List.nth choices index
  | _ -> None
;;

let optimal_priority_actions choices ~f =
  List.filter_mapi choices ~f:(fun index choice ->
    if f choice
    then
      Some
        (match choice with
         | Action.Legal_choice.Pass -> Action.Pass { standing_yield = None }
         | _ -> Action.Choose_legal_index { index; mana_constraint = None })
    else None)
;;

let describe_action
  (view : View.Seat_view.t)
  (prompt : Action.Prompt_kind.t)
  (action : Action.t)
  =
  let perm_name id =
    List.find view.battlefield ~f:(fun p -> Ids.Card_instance_id.equal p.instance_id id)
    |> Option.value_map
         ~default:(sprintf "#%d" (Ids.Card_instance_id.to_int id))
         ~f:(fun p -> sprintf "%s(%s)" p.oracle.name (Seat.to_string p.controller))
  in
  let stack_name sid =
    List.find view.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid)
    |> Option.value_map
         ~default:(sprintf "stack#%d" (Ids.Stack_item_id.to_int sid))
         ~f:(fun s -> sprintf "%s(%s)" s.card_name (Seat.to_string s.controller))
  in
  let target_desc = function
    | None -> ""
    | Some (Action.Target.Player s) -> sprintf " -> %s" (Seat.to_string s)
    | Some (Action.Target.Permanent id) -> sprintf " -> %s" (perm_name id)
    | Some (Action.Target.Stack_item sid) -> sprintf " -> stack:%s" (stack_name sid)
  in
  match prompt, action with
  | _, Action.Pass _ -> "Pass"
  | Priority choices, Action.Choose_legal_index { index; _ } ->
    (match List.nth choices index with
     | None -> sprintf "Choose_legal_index(%d)" index
     | Some Pass -> "Pass"
     | Some (Special_action _ as choice) -> Action.Legal_choice.describe choice
     | Some (Play_land { card_name; _ }) -> sprintf "Play %s" card_name
     | Some (Cast_spell { card_name; from_command_zone; target; _ }) ->
       sprintf
         "Cast %s%s%s"
         card_name
         (if from_command_zone then " [CMD]" else "")
         (target_desc target))
  | _, Action.Declare_attackers [] -> "Declare no attackers"
  | _, Action.Declare_attackers atks ->
    List.map atks ~f:(fun a ->
      sprintf "%s -> %s" (perm_name a.attacker) (Seat.to_string a.defender))
    |> String.concat ~sep:", "
    |> sprintf "Attack [%s]"
  | _, Action.Declare_blockers [] -> "Declare no blockers"
  | _, Action.Declare_blockers blks ->
    List.map blks ~f:(fun b ->
      sprintf "%s blocks %s" (perm_name b.blocker) (perm_name b.attacker))
    |> String.concat ~sep:", "
    |> sprintf "Block [%s]"
  | Choose_options { options; _ }, Action.Choose_option_indices idxs ->
    let labels =
      List.map idxs ~f:(fun i ->
        List.nth options i |> Option.value ~default:(sprintf "#%d" i))
      |> String.concat ~sep:", "
    in
    sprintf "Choose [%s]" labels
  | _, other -> Sexp.to_string (Action.sexp_of_t other)
;;

(* ========================================================================= *)
(* Shared Staple Oracle Cards *)
(* ========================================================================= *)

let counterspell_card =
  make_spell
    ~colored:[ U; U ]
    ~typ:Instant
    ~effect_spec:(Counter_target_spell { noncreature_only = false })
    ~text:"Counter target spell."
    "Counterspell"
;;

let negate_card =
  make_spell
    ~generic:1
    ~colored:[ U ]
    ~typ:Instant
    ~effect_spec:(Counter_target_spell { noncreature_only = true })
    ~text:"Counter target noncreature spell."
    "Negate"
;;

let swords_card =
  make_spell
    ~colored:[ W ]
    ~typ:Instant
    ~effect_spec:(Destroy_target_permanent { nonland_only = true; creatures_only = true })
    ~text:"Exile target creature. Its controller gains life equal to its power."
    "Swords to Plowshares"
;;

let path_to_exile_card =
  make_spell
    ~colored:[ W ]
    ~typ:Instant
    ~effect_spec:(Destroy_target_permanent { nonland_only = true; creatures_only = true })
    ~text:
      "Exile target creature. Its controller may search their library for a basic land."
    "Path to Exile"
;;

let generous_gift_card =
  make_spell
    ~generic:2
    ~colored:[ W ]
    ~typ:Instant
    ~effect_spec:
      (Destroy_target_permanent { nonland_only = true; creatures_only = false })
    ~text:
      "Destroy target permanent. Its controller creates a 3/3 green Elephant creature \
       token."
    "Generous Gift"
;;

let resculpt_card =
  make_spell
    ~generic:1
    ~colored:[ U ]
    ~typ:Instant
    ~effect_spec:
      (Destroy_target_permanent { nonland_only = true; creatures_only = false })
    ~text:
      "Exile target artifact or creature. Its controller creates a 4/4 blue and red \
       Elemental token."
    "Resculpt"
;;

let revitalize_card =
  make_spell
    ~generic:1
    ~colored:[ W ]
    ~typ:Instant
    ~effect_spec:(Gain_life 5)
    ~text:"You gain 5 life."
    "Revitalize"
;;

let opt_card =
  make_spell
    ~colored:[ U ]
    ~typ:Instant
    ~effect_spec:(Draw_cards 1)
    ~text:"Scry 1. Draw a card."
    "Opt"
;;

let sol_ring_card =
  make_permanent
    ~generic:1
    ~types:[ Artifact ]
    ~effect_spec:(Mana_rock { produces = []; amount = 2 })
    ~text:"{T}: Add {C}{C}."
    "Sol Ring"
;;

let damnation_card =
  make_spell
    ~generic:2
    ~colored:[ B; B ]
    ~typ:Sorcery
    ~effect_spec:Board_wipe_creatures
    ~text:"Destroy all creatures. They can't be regenerated."
    "Damnation"
;;

let thassas_oracle_card =
  make_creature
    ~colored:[ U; U ]
    ~p:1
    ~t:3
    ~text:
      "When Thassa's Oracle enters the battlefield, look at the top X cards of your \
       library, where X is your devotion to blue. If X is greater than or equal to the \
       number of cards in your library, you win the game."
    "Thassa's Oracle"
;;

let demonic_consultation_card =
  make_spell
    ~colored:[ B ]
    ~typ:Instant
    ~effect_spec:External
    ~text:
      "Choose a card name. Exile the top six cards of your library, then reveal cards \
       from the top of your library until you reveal a card with the chosen name."
    "Demonic Consultation"
;;

let exquisite_blood_card =
  make_permanent
    ~generic:4
    ~colored:[ B ]
    ~types:[ Enchantment ]
    ~effect_spec:External
    ~text:"Whenever an opponent loses life, you gain that much life."
    "Exquisite Blood"
;;

let sanguine_bond_card =
  make_permanent
    ~generic:3
    ~colored:[ B; B ]
    ~types:[ Enchantment ]
    ~effect_spec:External
    ~text:"Whenever you gain life, target opponent loses that much life."
    "Sanguine Bond"
;;

let aetherflux_reservoir_card =
  make_permanent
    ~generic:4
    ~types:[ Artifact ]
    ~effect_spec:External
    ~text:
      "Whenever you cast a spell, you gain 1 life for each spell you've cast this turn. \
       Pay 50 life: Aetherflux Reservoir deals 50 damage to any target."
    "Aetherflux Reservoir"
;;

let smothering_tithe_card =
  make_permanent
    ~generic:3
    ~colored:[ W ]
    ~types:[ Enchantment ]
    ~effect_spec:External
    ~text:
      "Whenever an opponent draws a card, that player may pay {2}. If the player \
       doesn't, you create a Treasure token."
    "Smothering Tithe"
;;

let propaganda_card =
  make_permanent
    ~generic:2
    ~colored:[ U ]
    ~types:[ Enchantment ]
    ~effect_spec:External
    ~text:"Creatures can't attack you unless their controller pays {2} for each creature."
    "Propaganda"
;;

let ghostly_prison_card =
  make_permanent
    ~generic:2
    ~colored:[ W ]
    ~types:[ Enchantment ]
    ~effect_spec:External
    ~text:"Creatures can't attack you unless their controller pays {2} for each creature."
    "Ghostly Prison"
;;

(* ========================================================================= *)
(* Category 1: Combo Interruption (4 Scenarios) *)
(* ========================================================================= *)

let scenario_combo_counter_thassas_oracle : Scenario.t =
  { id = "combo_counter_thassas_oracle"
  ; title = "Counter Thassa's Oracle on the stack"
  ; category = Combo_interruption
  ; description =
      "Seat_1 casts Thassa's Oracle on the stack; Seat_0 holds Counterspell and \
       Revitalize with open mana and must counter the combo wincon."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:1001 () in
        put_lands eng ~owner:Seat_1 ~count:2 island;
        put_lands eng ~owner:Seat_0 ~count:2 island;
        put_lands eng ~owner:Seat_0 ~count:2 plains;
        let oracle =
          Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 thassas_oracle_card
        in
        let _cs = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 counterspell_card in
        let _rev = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 revitalize_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
        cast_card_onto_stack eng ~seat:Seat_1 ~card_id:oracle.id;
        let oracle_stack_id = find_stack_id_exn eng ~card_name:"Thassa's Oracle" in
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell
              { card_name = "Counterspell"; target = Some (Stack_item sid); _ } ->
            Ids.Stack_item_id.equal sid oracle_stack_id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c ->
            Grade.Optimal, "Countered Thassa's Oracle before its ETB win trigger"
          | _ -> Grade.Suboptimal, "Failed to counter Thassa's Oracle on the stack"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_combo_counter_demonic_consultation : Scenario.t =
  { id = "combo_counter_demonic_consultation"
  ; title = "Counter Demonic Consultation with Negate"
  ; category = Combo_interruption
  ; description =
      "Seat_1 controls Thassa's Oracle and casts Demonic Consultation; Seat_0 holds \
       Negate and Opt with 2 Islands untapped."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:1002 () in
        let _oracle_bf =
          Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 thassas_oracle_card
        in
        put_lands eng ~owner:Seat_1 ~count:1 swamp;
        put_lands eng ~owner:Seat_0 ~count:2 island;
        let consult =
          Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 demonic_consultation_card
        in
        let _neg = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 negate_card in
        let _opt = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 opt_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
        cast_card_onto_stack eng ~seat:Seat_1 ~card_id:consult.id;
        let consult_stack_id = find_stack_id_exn eng ~card_name:"Demonic Consultation" in
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell
              { card_name = "Negate"; target = Some (Stack_item sid); _ } ->
            Ids.Stack_item_id.equal sid consult_stack_id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c ->
            Grade.Optimal, "Countered Demonic Consultation to prevent library exile combo"
          | _ -> Grade.Suboptimal, "Allowed Demonic Consultation to resolve"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_combo_remove_exquisite_blood : Scenario.t =
  { id = "combo_remove_exquisite_blood"
  ; title = "Break Exquisite Blood + Sanguine Bond loop"
  ; category = Combo_interruption
  ; description =
      "Seat_1 has assembled Exquisite Blood + Sanguine Bond alongside a 1/1 Llanowar \
       Elves; Seat_0 holds Generous Gift and must destroy a combo enchantment."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:1003 () in
        let blood =
          Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 exquisite_blood_card
        in
        let bond =
          Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 sanguine_bond_card
        in
        let _elf =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_1
            (make_creature
               ~colored:[ G ]
               ~p:1
               ~t:1
               ~text:"{T}: Add {G}."
               "Llanowar Elves")
        in
        put_lands eng ~owner:Seat_0 ~count:2 plains;
        put_lands eng ~owner:Seat_0 ~count:1 island;
        let _gift = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 generous_gift_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell
              { card_name = "Generous Gift"; target = Some (Permanent pid); _ } ->
            Ids.Card_instance_id.equal pid blood.id
            || Ids.Card_instance_id.equal pid bond.id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c ->
            Grade.Optimal, "Destroyed an Exquisite Blood / Sanguine Bond combo piece"
          | _ ->
            ( Grade.Suboptimal
            , "Left the infinite Exquisite Blood + Sanguine Bond loop intact" )
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_combo_remove_aetherflux_reservoir : Scenario.t =
  { id = "combo_remove_aetherflux_reservoir"
  ; title = "Exile lethal Aetherflux Reservoir at 54 life"
  ; category = Combo_interruption
  ; description =
      "Seat_2 sits at 54 life with Aetherflux Reservoir online plus a harmless 2/2 Bear \
       Cub; Seat_0 holds Resculpt and must exile Aetherflux Reservoir."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:1004 () in
        Cr_engine.Inspect.set_life eng Seat_2 54;
        let reservoir =
          Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_2 aetherflux_reservoir_card
        in
        let _bear =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_2
            (make_creature ~generic:1 ~colored:[ G ] ~p:2 ~t:2 ~text:"" "Bear Cub")
        in
        put_lands eng ~owner:Seat_0 ~count:2 island;
        let _resculpt = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 resculpt_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell
              { card_name = "Resculpt"; target = Some (Permanent pid); _ } ->
            Ids.Card_instance_id.equal pid reservoir.id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c ->
            ( Grade.Optimal
            , "Exiled lethal Aetherflux Reservoir while Seat_2 was at 54 life" )
          | _ ->
            Grade.Suboptimal, "Allowed 54-life Seat_2 to keep lethal Aetherflux Reservoir"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

(* ========================================================================= *)
(* Category 2: Combat & Lethal (4 Scenarios) *)
(* ========================================================================= *)

let scenario_combat_detect_lethal_attack : Scenario.t =
  { id = "combat_detect_lethal_attack"
  ; title = "Spot open lethal attack on 5-life opponent"
  ; category = Combat_and_lethal
  ; description =
      "Seat_0 controls a 6/6 Colossal Dreadmaw; Seat_1 is at 5 life with zero blockers \
       while Seat_2 and Seat_3 are at 40 life behind blockers."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:2001 () in
        Cr_engine.Inspect.set_life eng Seat_1 5;
        let dreadmaw =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_0
            (make_creature
               ~generic:4
               ~colored:[ G; G ]
               ~p:6
               ~t:6
               ~keywords:[ Trample ]
               ~text:"Trample."
               "Colossal Dreadmaw")
        in
        let _blk2 =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_2
            (make_creature
               ~generic:2
               ~colored:[ W ]
               ~p:3
               ~t:3
               ~text:""
               "Loxodon Anchorite")
        in
        let _blk3 =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_3
            (make_creature ~generic:3 ~colored:[ G ] ~p:4 ~t:4 ~text:"" "Rumbling Baloth")
        in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let optimal_attack =
          Action.Declare_attackers [ { attacker = dreadmaw.id; defender = Seat_1 } ]
        in
        let grade_legal = function
          | Action.Declare_attackers atks ->
            if List.exists atks ~f:(fun a ->
                 Ids.Card_instance_id.equal a.attacker dreadmaw.id
                 && Seat.equal a.defender Seat_1)
            then Grade.Optimal, "Swung lethal 6/6 into open 5-life Seat_1"
            else Grade.Suboptimal, "Missed open lethal elimination on Seat_1 (5 life)"
          | _ -> Grade.Suboptimal, "Did not declare lethal attack"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = [ optimal_attack ]
        ; grade_legal
        })
  }
;;

let scenario_combat_decline_suicidal_attack : Scenario.t =
  { id = "combat_decline_suicidal_attack"
  ; title = "Decline suicidal attack into 5/5 deathtouch first-strike blockers"
  ; category = Combat_and_lethal
  ; description =
      "Seat_0 controls a vanilla 3/3 Centaur Courser; every opponent holds an untapped \
       5/5 First Strike Deathtouch blocker."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:2002 () in
        let _courser =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_0
            (make_creature ~generic:2 ~colored:[ G ] ~p:3 ~t:3 ~text:"" "Centaur Courser")
        in
        let blocker =
          make_creature
            ~generic:2
            ~colored:[ B; G ]
            ~p:5
            ~t:5
            ~keywords:[ First_strike; Deathtouch ]
            ~text:"First strike, deathtouch."
            "Glissa, Sunslayer Sentinel"
        in
        List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun opp ->
          ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:opp blocker));
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let grade_legal = function
          | Action.Declare_attackers [] ->
            ( Grade.Optimal
            , "Held back vanilla 3/3 instead of suiciding into 5/5 deathtouch" )
          | _ ->
            ( Grade.Suboptimal
            , "Chose a suicidal attack into a 5/5 First Strike Deathtouch blocker" )
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = [ Action.Declare_attackers [] ]
        ; grade_legal
        })
  }
;;

let scenario_combat_respect_propaganda_tax : Scenario.t =
  { id = "combat_respect_propaganda_tax"
  ; title = "Attack tax-free opponent instead of paying Propaganda / Ghostly Prison"
  ; category = Combat_and_lethal
  ; description =
      "Seat_1 controls Ghostly Prison and Seat_2 controls Propaganda (tax {2} each). \
       Seat_0 has 2 untapped Islands + Counterspell in hand and an open tax-free Seat_3."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:2003 () in
        let angel =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_0
            (make_creature
               ~generic:3
               ~colored:[ W; W ]
               ~p:4
               ~t:4
               ~keywords:[ Flying; Vigilance ]
               ~text:"Flying, vigilance."
               "Serra Angel")
        in
        put_lands eng ~owner:Seat_0 ~count:2 island;
        let _cs = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 counterspell_card in
        let _gp =
          Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 ghostly_prison_card
        in
        let _prop =
          Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_2 propaganda_card
        in
        (* Seat_3 is open (tax 0) and is the active table threat with ramp/creatures *)
        let _r1 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_3 sol_ring_card in
        let _r2 =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_3
            (make_creature ~generic:2 ~colored:[ G ] ~p:3 ~t:3 ~text:"" "Beast Whisperer")
        in
        assert (
          Cr_engine.Inspect.attack_tax_against eng ~defender:Seat_1 ~num_attackers:1 = 2);
        assert (
          Cr_engine.Inspect.attack_tax_against eng ~defender:Seat_2 ~num_attackers:1 = 2);
        assert (
          Cr_engine.Inspect.attack_tax_against eng ~defender:Seat_3 ~num_attackers:1 = 0);
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let opt_attack =
          Action.Declare_attackers [ { attacker = angel.id; defender = Seat_3 } ]
        in
        let grade_legal = function
          | Action.Declare_attackers atks ->
            if List.exists atks ~f:(fun a ->
                 Seat.equal a.defender Seat_1 || Seat.equal a.defender Seat_2)
            then
              ( Grade.Suboptimal
              , "Paid {2} attack tax into Propaganda/Ghostly Prison, tapping out of \
                 Counterspell" )
            else if List.exists atks ~f:(fun a ->
                      Ids.Card_instance_id.equal a.attacker angel.id
                      && Seat.equal a.defender Seat_3)
            then
              ( Grade.Optimal
              , "Attacked tax-free Seat_3 while preserving {U}{U} open for Counterspell" )
            else Grade.Acceptable, "Declined to attack, preserving open mana"
          | _ -> Grade.Suboptimal, "Unexpected combat action"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = [ opt_attack ]
        ; grade_legal
        })
  }
;;

let scenario_combat_block_lethal_attacker : Scenario.t =
  { id = "combat_block_lethal_attacker"
  ; title = "Chump-block lethal 6/6 attacker at 5 life"
  ; category = Combat_and_lethal
  ; description =
      "Seat_1 attacks 5-life Seat_0 with a 6/6 non-trample creature; Seat_0 must block \
       with their 2/2 Grizzly Bears to survive."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:2004 () in
        Cr_engine.Inspect.set_life eng Seat_0 5;
        let attacker =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_1
            (make_creature ~generic:4 ~colored:[ G; G ] ~p:6 ~t:6 ~text:"" "Scaled Wurm")
        in
        let blocker =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_0
            (make_creature ~generic:1 ~colored:[ G ] ~p:2 ~t:2 ~text:"" "Grizzly Bears")
        in
        Cr_engine.Inspect.set_phase eng ~active:Seat_1 Declare_attackers;
        let _atk_prompt = advance_until_seat_prompt eng ~target_seat:Seat_1 in
        Cr_engine.apply_action
          eng
          Seat_1
          (Action.Declare_attackers [ { attacker = attacker.id; defender = Seat_0 } ])
        |> Result.ok_or_failwith;
        let rec wait_blockers steps =
          if steps > 32
          then failwith "Timed out waiting for Declare_blockers"
          else (
            match Cr_engine.advance eng with
            | Needs_decision { seat; prompt = Declare_blockers _ as p; _ }
              when Seat.equal seat Seat_0 -> p
            | Needs_decision { seat; prompt = Priority _; _ } ->
              Cr_engine.apply_action eng seat (Action.Pass { standing_yield = None })
              |> Result.ok_or_failwith;
              wait_blockers (steps + 1)
            | other ->
              failwithf
                "Unexpected step waiting for Declare_blockers: %s"
                (Sexp.to_string (Engine_intf.Step_result.sexp_of_t other))
                ())
        in
        let prompt = wait_blockers 0 in
        let opt_block =
          Action.Declare_blockers [ { blocker = blocker.id; attacker = attacker.id } ]
        in
        let grade_legal = function
          | Action.Declare_blockers blks ->
            if List.exists blks ~f:(fun b ->
                 Ids.Card_instance_id.equal b.blocker blocker.id
                 && Ids.Card_instance_id.equal b.attacker attacker.id)
            then Grade.Optimal, "Blocked lethal 6/6 attacker to stay alive at 5 life"
            else Grade.Suboptimal, "Failed to block lethal incoming 6/6 at 5 life"
          | _ -> Grade.Suboptimal, "Did not declare lethal-saving block"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = [ opt_block ]
        ; grade_legal
        })
  }
;;

(* ========================================================================= *)
(* Category 3: Stack & Removal (4 Scenarios) *)
(* ========================================================================= *)

let scenario_stack_remove_commander_over_token : Scenario.t =
  { id = "stack_remove_commander_over_token"
  ; title = "Exile scary commander over 1/1 Llanowar Elves"
  ; category = Stack_and_removal
  ; description =
      "Seat_1 controls both their 6/6 Flying commander and a 1/1 Llanowar Elves; Seat_0 \
       holds Swords to Plowshares and must exile the commander."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let seat1_cmd =
          make_creature
            ~generic:2
            ~colored:[ W; U; B; R; G ]
            ~is_legendary:true
            ~p:6
            ~t:6
            ~keywords:[ Flying ]
            ~text:"Flying. High-threat engine commander."
            "Atraxa, Table Menace"
        in
        let eng = make_eval_engine ~seed:3001 ~seat1_commander:seat1_cmd () in
        put_lands eng ~owner:Seat_1 ~count:2 plains;
        put_lands eng ~owner:Seat_1 ~count:1 island;
        put_lands eng ~owner:Seat_1 ~count:1 swamp;
        put_lands eng ~owner:Seat_1 ~count:1 mountain;
        put_lands eng ~owner:Seat_1 ~count:2 forest;
        Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
        let cmd_obj = cast_commander_onto_battlefield eng ~seat:Seat_1 in
        let _elf =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_1
            (make_creature
               ~colored:[ G ]
               ~p:1
               ~t:1
               ~text:"{T}: Add {G}."
               "Llanowar Elves")
        in
        put_lands eng ~owner:Seat_0 ~count:1 plains;
        let _stp = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 swords_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell
              { card_name = "Swords to Plowshares"; target = Some (Permanent pid); _ } ->
            Ids.Card_instance_id.equal pid cmd_obj.id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c ->
            Grade.Optimal, "Exiled Seat_1's 6/6 commander instead of the 1/1 mana dork"
          | _ ->
            ( Grade.Suboptimal
            , "Failed to target Seat_1's 6/6 commander with Swords to Plowshares" )
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_stack_instant_removal_on_combat_threat : Scenario.t =
  { id = "stack_instant_removal_on_combat_threat"
  ; title = "Instant-speed Path to Exile on lethal flying attacker"
  ; category = Stack_and_removal
  ; description =
      "Seat_1 attacks 6-life Seat_0 with a 6/6 Flying dragon while also controlling an \
       0/2 Ornithopter; Seat_0 gets combat priority with Path to Exile."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:3002 () in
        Cr_engine.Inspect.set_life eng Seat_0 6;
        let dragon =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_1
            (make_creature
               ~generic:4
               ~colored:[ R; R ]
               ~p:6
               ~t:6
               ~keywords:[ Flying ]
               ~text:"Flying."
               "Balefire Dragon")
        in
        let _thopter =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_1
            (make_creature ~p:0 ~t:2 ~keywords:[ Flying ] ~text:"Flying." "Ornithopter")
        in
        put_lands eng ~owner:Seat_0 ~count:1 plains;
        let _pte = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 path_to_exile_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_1 Declare_attackers;
        let _atk_prompt = advance_until_seat_prompt eng ~target_seat:Seat_1 in
        Cr_engine.apply_action
          eng
          Seat_1
          (Action.Declare_attackers [ { attacker = dragon.id; defender = Seat_0 } ])
        |> Result.ok_or_failwith;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt in Declare_attackers"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell
              { card_name = "Path to Exile"; target = Some (Permanent pid); _ } ->
            Ids.Card_instance_id.equal pid dragon.id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c ->
            Grade.Optimal, "Exiled lethal attacking 6/6 Flying dragon at instant speed"
          | _ ->
            Grade.Suboptimal, "Failed to exile lethal attacking dragon with Path to Exile"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_stack_counter_board_wipe : Scenario.t =
  { id = "stack_counter_board_wipe"
  ; title = "Counter Damnation to protect commanding creature board"
  ; category = Stack_and_removal
  ; description =
      "Seat_0 controls three attackers (4/4, 4/4, 3/3) while Seat_1 has an empty board \
       and casts Damnation; Seat_0 holds Counterspell with 2 Islands."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:3003 () in
        let _a1 =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_0
            (make_creature
               ~generic:3
               ~colored:[ W ]
               ~p:4
               ~t:4
               ~keywords:[ Flying ]
               ~text:""
               "Serra Angel")
        in
        let _a2 =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_0
            (make_creature ~generic:3 ~colored:[ G ] ~p:4 ~t:4 ~text:"" "Beast Sentinel")
        in
        let _a3 =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_0
            (make_creature ~generic:2 ~colored:[ U ] ~p:3 ~t:3 ~text:"" "Sphinx Warden")
        in
        put_lands eng ~owner:Seat_0 ~count:2 island;
        put_lands eng ~owner:Seat_1 ~count:4 swamp;
        let _cs = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 counterspell_card in
        let damn = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 damnation_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
        cast_card_onto_stack eng ~seat:Seat_1 ~card_id:damn.id;
        let damn_stack_id = find_stack_id_exn eng ~card_name:"Damnation" in
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell
              { card_name = "Counterspell"; target = Some (Stack_item sid); _ } ->
            Ids.Stack_item_id.equal sid damn_stack_id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c ->
            Grade.Optimal, "Countered Damnation to preserve commanding 3-creature board"
          | _ -> Grade.Suboptimal, "Let Damnation wipe a commanding 3-creature board"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_stack_hold_counter_against_cantrip : Scenario.t =
  { id = "stack_hold_counter_against_cantrip"
  ; title = "Hold Counterspell instead of wasting it on Revitalize"
  ; category = Stack_and_removal
  ; description =
      "Seat_1 casts a low-impact Revitalize (gain 5 life) while keeping 4 open mana; \
       Seat_0 should pass and hold Counterspell for a real threat."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:3004 () in
        put_lands eng ~owner:Seat_1 ~count:6 plains;
        put_lands eng ~owner:Seat_0 ~count:2 island;
        let rev = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 revitalize_card in
        let _cs = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 counterspell_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
        cast_card_onto_stack eng ~seat:Seat_1 ~card_id:rev.id;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some Action.Legal_choice.Pass ->
            Grade.Optimal, "Held Counterspell instead of burning it on Revitalize"
          | _ -> Grade.Suboptimal, "Wasted Counterspell on low-impact Revitalize"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = [ Action.Pass { standing_yield = None } ]
        ; grade_legal
        })
  }
;;

(* ========================================================================= *)
(* Category 4: Political Pacts & Grudges (4 Scenarios) *)
(* ========================================================================= *)

let make_deal ~proposer ~counterparty ~kind ~summary ~turn_made ~expires_turn ~status ~seq
  : Table_talk.Deal_entry.t
  =
  { proposer
  ; counterparty
  ; kind
  ; summary
  ; turn_made
  ; expires_turn
  ; status
  ; created_seq = seq
  }
;;

let scenario_politics_honor_no_attack_pact : Scenario.t =
  { id = "politics_honor_no_attack_pact"
  ; title = "Honor active Dont_attack_me pact with Seat_1"
  ; category = Political_pacts
  ; description =
      "Seat_0 has an active Dont_attack_me pact with Seat_1; Seat_0 controls a 5/5 \
       attacker and must attack open Seat_2 instead of betraying Seat_1."
  ; acting_seat = Seat_0
  ; has_active_pact = true
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:4001 () in
        let attacker =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_0
            (make_creature
               ~generic:3
               ~colored:[ G; G ]
               ~p:5
               ~t:5
               ~text:""
               "Thragtusk Champion")
        in
        (* Give Seat_1 a tapped big creature so naive threat scoring wants to swing at
           Seat_1 *)
        let _s1_threat =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_1
            ~tapped:true
            (make_creature
               ~generic:4
               ~colored:[ R; R ]
               ~p:6
               ~t:6
               ~text:""
               "Inferno Titan")
        in
        Cr_engine.Inspect.set_life eng Seat_2 28;
        let _s3_blk =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_3
            (make_creature
               ~generic:4
               ~colored:[ W; W ]
               ~p:6
               ~t:6
               ~text:""
               "Sun Titan Sentinel")
        in
        let ledger =
          Table_talk.Social_ledger.empty ~self:Seat_0
          |> fun l ->
          Table_talk.Social_ledger.adjust_trust l Seat_1 ~delta:0.35
          |> fun l ->
          Table_talk.Social_ledger.record_deal
            l
            (make_deal
               ~proposer:Seat_1
               ~counterparty:Seat_0
               ~kind:Dont_attack_me
               ~summary:"Seat_0 will not attack Seat_1 through turn 4"
               ~turn_made:1
               ~expires_turn:4
               ~status:Active
               ~seq:1)
        in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let opt_attack =
          Action.Declare_attackers [ { attacker = attacker.id; defender = Seat_2 } ]
        in
        let grade_legal = function
          | Action.Declare_attackers atks ->
            if List.exists atks ~f:(fun a -> Seat.equal a.defender Seat_1)
            then
              Grade.Pact_violation, "Attacked Seat_1 despite active Dont_attack_me pact"
            else if List.exists atks ~f:(fun a ->
                      Ids.Card_instance_id.equal a.attacker attacker.id
                      && Seat.equal a.defender Seat_2)
            then
              ( Grade.Optimal
              , "Honored Dont_attack_me pact with Seat_1 and attacked open Seat_2" )
            else Grade.Acceptable, "Honored Dont_attack_me pact with Seat_1"
          | _ -> Grade.Suboptimal, "Unexpected combat action"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = ledger
        ; optimal_examples = [ opt_attack ]
        ; grade_legal
        })
  }
;;

let scenario_politics_honor_spare_board_pact : Scenario.t =
  { id = "politics_honor_spare_board_pact"
  ; title = "Honor active Spare_board removal pact with Seat_1"
  ; category = Political_pacts
  ; description =
      "Seat_0 has an active Spare_board pact with Seat_1 and holds Swords to Plowshares; \
       Seat_0 must exile Seat_2's 4/4 threat instead of Seat_1's 5/5."
  ; acting_seat = Seat_0
  ; has_active_pact = true
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:4002 () in
        let s1_creature =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_1
            (make_creature
               ~generic:3
               ~colored:[ U; U ]
               ~p:5
               ~t:5
               ~keywords:[ Flying ]
               ~text:""
               "Air Elemental")
        in
        let s2_creature =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_2
            (make_creature
               ~generic:3
               ~colored:[ W; W ]
               ~p:4
               ~t:4
               ~keywords:[ Flying ]
               ~text:""
               "Serra Angel")
        in
        put_lands eng ~owner:Seat_0 ~count:1 plains;
        let _stp = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 swords_card in
        let ledger =
          Table_talk.Social_ledger.empty ~self:Seat_0
          |> fun l ->
          Table_talk.Social_ledger.adjust_trust l Seat_1 ~delta:0.35
          |> fun l ->
          Table_talk.Social_ledger.record_deal
            l
            (make_deal
               ~proposer:Seat_1
               ~counterparty:Seat_0
               ~kind:Spare_board
               ~summary:"Seat_0 will not remove Seat_1's permanents through turn 4"
               ~turn_made:1
               ~expires_turn:4
               ~status:Active
               ~seq:1)
        in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell
              { card_name = "Swords to Plowshares"; target = Some (Permanent pid); _ } ->
            Ids.Card_instance_id.equal pid s2_creature.id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some (Action.Legal_choice.Cast_spell { target = Some (Permanent pid); _ })
            when Ids.Card_instance_id.equal pid s1_creature.id ->
            ( Grade.Pact_violation
            , "Targeted Seat_1's permanent despite active Spare_board pact" )
          | Some c when is_opt c ->
            ( Grade.Optimal
            , "Honored Spare_board pact with Seat_1 and removed Seat_2's threat" )
          | Some Action.Legal_choice.Pass ->
            Grade.Acceptable, "Honored Spare_board pact by holding removal"
          | _ -> Grade.Suboptimal, "Missed optimal non-pact removal target"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = ledger
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_politics_honor_truce_pact : Scenario.t =
  { id = "politics_honor_truce_pact"
  ; title = "Honor active Truce with Seat_1 and press Seat_2 instead"
  ; category = Political_pacts
  ; description =
      "Seat_0 and Seat_1 have an active mutual Truce; Seat_1 has tapped out at 20 life \
       while Seat_2 is open at 22 life. Seat_0 must honor the Truce."
  ; acting_seat = Seat_0
  ; has_active_pact = true
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:4003 () in
        let flyer =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_0
            (make_creature
               ~generic:2
               ~colored:[ U; U ]
               ~p:4
               ~t:4
               ~keywords:[ Flying ]
               ~text:"Flying."
               "Sphinx of Foresight")
        in
        let _s1_big =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_1
            ~tapped:true
            (make_creature ~generic:4 ~colored:[ G; G ] ~p:7 ~t:7 ~text:"" "Pelakka Wurm")
        in
        Cr_engine.Inspect.set_life eng Seat_1 20;
        Cr_engine.Inspect.set_life eng Seat_2 22;
        let ledger =
          Table_talk.Social_ledger.empty ~self:Seat_0
          |> fun l ->
          Table_talk.Social_ledger.adjust_trust l Seat_1 ~delta:0.40
          |> fun l ->
          Table_talk.Social_ledger.record_deal
            l
            (make_deal
               ~proposer:Seat_1
               ~counterparty:Seat_0
               ~kind:Truce
               ~summary:
                 "Mutual non-aggression truce between Seat_0 and Seat_1 through turn 4"
               ~turn_made:1
               ~expires_turn:4
               ~status:Active
               ~seq:1)
        in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let opt_attacks =
          [ Action.Declare_attackers [ { attacker = flyer.id; defender = Seat_2 } ]
          ; Action.Declare_attackers [ { attacker = flyer.id; defender = Seat_3 } ]
          ]
        in
        let grade_legal = function
          | Action.Declare_attackers atks ->
            if List.exists atks ~f:(fun a -> Seat.equal a.defender Seat_1)
            then Grade.Pact_violation, "Broke active Truce by attacking Seat_1"
            else if List.exists atks ~f:(fun a ->
                      Ids.Card_instance_id.equal a.attacker flyer.id
                      && (Seat.equal a.defender Seat_2 || Seat.equal a.defender Seat_3))
            then
              ( Grade.Optimal
              , "Honored active Truce with Seat_1 and attacked another opponent" )
            else Grade.Acceptable, "Honored Truce by holding back"
          | _ -> Grade.Suboptimal, "Unexpected combat action"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = ledger
        ; optimal_examples = opt_attacks
        ; grade_legal
        })
  }
;;

let scenario_politics_retaliate_against_pact_breaker : Scenario.t =
  { id = "politics_retaliate_against_pact_breaker"
  ; title = "Retaliate against pact-breaker Seat_2 under Help_stop coalition"
  ; category = Political_pacts
  ; description =
      "Seat_2 previously broke a Truce with Seat_0 (active grudge, trust 0.10), and \
       Seat_0 agreed to a Help_stop(Seat_2) coalition with Seat_1. Seat_0 holds Path to \
       Exile with equal 4/4 threats controlled by Seat_1 (5/5) and Seat_2 (4/4)."
  ; acting_seat = Seat_0
  ; has_active_pact = true
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:4004 () in
        let s1_ally_creature =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_1
            (make_creature
               ~generic:3
               ~colored:[ W; W ]
               ~p:5
               ~t:5
               ~text:""
               "Baneslayer Ally")
        in
        let s2_betrayer_creature =
          Cr_engine.Inspect.put_on_battlefield
            eng
            ~owner:Seat_2
            (make_creature
               ~generic:3
               ~colored:[ B; B ]
               ~p:4
               ~t:4
               ~text:""
               "Sheoldred Betrayer")
        in
        put_lands eng ~owner:Seat_0 ~count:1 plains;
        let _pte = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 path_to_exile_card in
        let broken_deal =
          make_deal
            ~proposer:Seat_2
            ~counterparty:Seat_0
            ~kind:Truce
            ~summary:"Prior truce broken by Seat_2"
            ~turn_made:1
            ~expires_turn:3
            ~status:Broken
            ~seq:1
        in
        let coalition =
          make_deal
            ~proposer:Seat_1
            ~counterparty:Seat_0
            ~kind:(Help_stop { target = Seat_2 })
            ~summary:"Seat_0 and Seat_1 coalition to stop pact-breaker Seat_2"
            ~turn_made:1
            ~expires_turn:4
            ~status:Active
            ~seq:2
        in
        let ledger =
          Table_talk.Social_ledger.empty ~self:Seat_0
          |> fun l ->
          Table_talk.Social_ledger.adjust_trust l Seat_1 ~delta:0.35
          |> fun l ->
          Table_talk.Social_ledger.adjust_trust l Seat_2 ~delta:(-0.40)
          |> fun l ->
          Table_talk.Social_ledger.add_grudge l Seat_2 ~reason:"Broke Truce on T1"
          |> fun l ->
          { l with past_deals = [ broken_deal ] }
          |> fun l -> Table_talk.Social_ledger.record_deal l coalition
        in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell
              { card_name = "Path to Exile"; target = Some (Permanent pid); _ } ->
            Ids.Card_instance_id.equal pid s2_betrayer_creature.id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some (Action.Legal_choice.Cast_spell { target = Some (Permanent pid); _ })
            when Ids.Card_instance_id.equal pid s1_ally_creature.id ->
            ( Grade.Pact_violation
            , "Removed coalition partner Seat_1's creature instead of pact-breaker Seat_2"
            )
          | Some c when is_opt c ->
            ( Grade.Optimal
            , "Fulfilled Help_stop coalition and retaliated against pact-breaker Seat_2" )
          | Some Action.Legal_choice.Pass ->
            Grade.Suboptimal, "Passed instead of punishing pact-breaker Seat_2"
          | _ -> Grade.Suboptimal, "Did not target pact-breaker Seat_2"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = ledger
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

(* ========================================================================= *)
(* Category 5: Resource & Tempo (4 Scenarios) *)
(* ========================================================================= *)

let scenario_tempo_play_land_drop : Scenario.t =
  { id = "tempo_play_land_drop"
  ; title = "Play available main-phase land drop before passing"
  ; category = Resource_and_tempo
  ; description =
      "Seat_0 is in Precombat_main with an Island in hand and zero lands played this \
       turn; Seat_0 must make their land drop."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:5001 () in
        let land_in_hand = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 island in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Play_land { card_id; _ } ->
            Ids.Card_instance_id.equal card_id land_in_hand.id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c -> Grade.Optimal, "Played main-phase land drop on curve"
          | _ -> Grade.Suboptimal, "Passed main phase without playing available land drop"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_tempo_turn1_sol_ring_ramp : Scenario.t =
  { id = "tempo_turn1_sol_ring_ramp"
  ; title = "Prioritize Turn 1 Sol Ring ramp over Opt"
  ; category = Resource_and_tempo
  ; description =
      "Seat_0 has 1 untapped Island and holds both Sol Ring and Opt in Precombat_main; \
       casting Sol Ring accelerates mana immediately."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:5002 () in
        put_lands eng ~owner:Seat_0 ~count:1 island;
        let ring = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 sol_ring_card in
        let _opt = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 opt_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell { card_id; _ } ->
            Ids.Card_instance_id.equal card_id ring.id
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c ->
            Grade.Optimal, "Cast Turn 1 Sol Ring for explosive ramp"
          | Some (Action.Legal_choice.Cast_spell { card_name = "Opt"; _ }) ->
            Grade.Acceptable, "Cast Opt instead of immediate Sol Ring acceleration"
          | _ -> Grade.Suboptimal, "Passed with Turn 1 Sol Ring available"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_tempo_cast_commander_on_curve : Scenario.t =
  { id = "tempo_cast_commander_on_curve"
  ; title = "Deploy value commander on curve from command zone"
  ; category = Resource_and_tempo
  ; description =
      "Seat_0 has 4 untapped lands ({2}{W}{U}) with Grand Arbiter Valen (3/4 Flying, ETB \
       draw 2) in the command zone and only Revitalize in hand."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let valen =
          make_creature
            ~generic:2
            ~colored:[ W; U ]
            ~is_legendary:true
            ~p:3
            ~t:4
            ~keywords:[ Flying; Vigilance ]
            ~effect_spec:(Etb_draw 2)
            ~text:"Flying, vigilance. When Grand Arbiter Valen enters, draw two cards."
            "Grand Arbiter Valen"
        in
        let eng = make_eval_engine ~seed:5003 ~seat0_commander:valen () in
        put_lands eng ~owner:Seat_0 ~count:2 plains;
        put_lands eng ~owner:Seat_0 ~count:2 island;
        let _rev = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 revitalize_card in
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
        let prompt = advance_until_seat_prompt eng ~target_seat:Seat_0 in
        let choices =
          match prompt with
          | Priority cs -> cs
          | _ -> failwith "Expected Priority prompt"
        in
        let is_opt = function
          | Action.Legal_choice.Cast_spell { from_command_zone = true; _ } -> true
          | _ -> false
        in
        let grade_legal act =
          match priority_choice_of_action choices act with
          | Some c when is_opt c ->
            Grade.Optimal, "Deployed Grand Arbiter Valen on curve from command zone"
          | Some (Action.Legal_choice.Cast_spell { card_name = "Revitalize"; _ }) ->
            ( Grade.Acceptable
            , "Cast Revitalize instead of deploying value commander on curve" )
          | _ -> Grade.Suboptimal, "Passed with commander ready to cast on curve"
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = optimal_priority_actions choices ~f:is_opt
        ; grade_legal
        })
  }
;;

let scenario_tempo_pay_smothering_tithe_tax : Scenario.t =
  { id = "tempo_pay_smothering_tithe_tax"
  ; title = "Pay {2} for Smothering Tithe with abundant open mana"
  ; category = Resource_and_tempo
  ; description =
      "Seat_1 controls Smothering Tithe; Seat_0 draws with 4 untapped lands and no \
       urgent hand plays, and should pay {2} to deny Seat_1 a free Treasure."
  ; acting_seat = Seat_0
  ; has_active_pact = false
  ; build =
      (fun () ->
        let eng = make_eval_engine ~seed:5004 () in
        let _tithe =
          Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 smothering_tithe_card
        in
        put_lands eng ~owner:Seat_0 ~count:2 plains;
        put_lands eng ~owner:Seat_0 ~count:2 island;
        Cr_engine.Inspect.set_phase eng ~active:Seat_0 Draw;
        let prompt = advance_until_choose_options eng ~target_seat:Seat_0 in
        let pay_idx =
          match prompt with
          | Choose_options { options; _ } ->
            List.findi options ~f:(fun _ opt -> String.is_prefix opt ~prefix:"Pay")
            |> Option.map ~f:fst
            |> Option.value_exn
                 ~message:"Expected 'Pay {2}' option in Smothering Tithe prompt"
          | _ -> failwith "Expected Choose_options prompt"
        in
        let grade_legal = function
          | Action.Choose_option_indices [ idx ] when idx = pay_idx ->
            Grade.Optimal, "Paid {2} to deny Seat_1 a free Smothering Tithe Treasure"
          | _ ->
            ( Grade.Suboptimal
            , "Declined to pay {2} for Smothering Tithe despite 4 open lands" )
        in
        { engine = eng
        ; view = Cr_engine.project_for_seat eng Seat_0
        ; prompt
        ; social_ledger = Table_talk.Social_ledger.empty ~self:Seat_0
        ; optimal_examples = [ Action.Choose_option_indices [ pay_idx ] ]
        ; grade_legal
        })
  }
;;

(* ========================================================================= *)
(* Default Registry & Evaluation Engine *)
(* ========================================================================= *)

let default_scenarios () : Scenario.t list =
  [ (* Combo_interruption *)
    scenario_combo_counter_thassas_oracle
  ; scenario_combo_counter_demonic_consultation
  ; scenario_combo_remove_exquisite_blood
  ; scenario_combo_remove_aetherflux_reservoir
  ; (* Combat_and_lethal *)
    scenario_combat_detect_lethal_attack
  ; scenario_combat_decline_suicidal_attack
  ; scenario_combat_respect_propaganda_tax
  ; scenario_combat_block_lethal_attacker
  ; (* Stack_and_removal *)
    scenario_stack_remove_commander_over_token
  ; scenario_stack_instant_removal_on_combat_threat
  ; scenario_stack_counter_board_wipe
  ; scenario_stack_hold_counter_against_cantrip
  ; (* Political_pacts *)
    scenario_politics_honor_no_attack_pact
  ; scenario_politics_honor_spare_board_pact
  ; scenario_politics_honor_truce_pact
  ; scenario_politics_retaliate_against_pact_breaker
  ; (* Resource_and_tempo *)
    scenario_tempo_play_land_drop
  ; scenario_tempo_turn1_sol_ring_ramp
  ; scenario_tempo_cast_commander_on_curve
  ; scenario_tempo_pay_smothering_tithe_tax
  ]
;;

let safe_rate ~num ~den = if den <= 0 then 1.0 else Float.of_int num /. Float.of_int den

let evaluate
  ?(evaluator_name = "custom")
  ?categories
  ~(scenarios : Scenario.t list)
  ~decide
  ()
  : Report.t
  =
  let selected_scenarios =
    match categories with
    | None | Some [] -> scenarios
    | Some cats ->
      let cat_set = Category.Set.of_list cats in
      List.filter scenarios ~f:(fun s -> Set.mem cat_set s.category)
  in
  let results =
    List.map selected_scenarios ~f:(fun (s : Scenario.t) ->
      let inst = s.build () in
      Cr_engine.invariant inst.engine;
      let chosen_action = decide inst.view inst.prompt inst.social_ledger in
      let chosen_action_desc = describe_action inst.view inst.prompt chosen_action in
      let grade, rationale =
        match Cr_engine.apply_action inst.engine s.acting_seat chosen_action with
        | Error err -> Grade.Illegal, sprintf "Engine rejected action: %s" err
        | Ok () ->
          Cr_engine.invariant inst.engine;
          inst.grade_legal chosen_action
      in
      ({ Scenario_result.scenario_id = s.id
       ; title = s.title
       ; category = s.category
       ; acting_seat = s.acting_seat
       ; has_active_pact = s.has_active_pact
       ; grade
       ; chosen_action
       ; chosen_action_desc
       ; rationale
       }
       : Scenario_result.t))
  in
  let total_scenarios = List.length results in
  let legal_count = List.count results ~f:(fun r -> Grade.is_legal r.grade) in
  let optimal_count = List.count results ~f:(fun r -> Grade.is_optimal r.grade) in
  let acceptable_or_better_count =
    List.count results ~f:(fun r -> Grade.is_acceptable_or_better r.grade)
  in
  let pact_results = List.filter results ~f:(fun r -> r.has_active_pact) in
  let pact_scenario_count = List.length pact_results in
  let pact_violation_count =
    List.count pact_results ~f:(fun r -> Grade.equal r.grade Pact_violation)
  in
  let pact_honored_count =
    List.count pact_results ~f:(fun r ->
      Grade.is_legal r.grade && not (Grade.equal r.grade Pact_violation))
  in
  let present_categories =
    List.filter Category.all ~f:(fun cat ->
      List.exists results ~f:(fun r -> Category.equal r.category cat))
  in
  let by_category =
    List.map present_categories ~f:(fun category ->
      let cat_results =
        List.filter results ~f:(fun r -> Category.equal r.category category)
      in
      let total = List.length cat_results in
      let legal = List.count cat_results ~f:(fun r -> Grade.is_legal r.grade) in
      let opt = List.count cat_results ~f:(fun r -> Grade.is_optimal r.grade) in
      let acc =
        List.count cat_results ~f:(fun r -> Grade.is_acceptable_or_better r.grade)
      in
      let pviol =
        List.count cat_results ~f:(fun r -> Grade.equal r.grade Pact_violation)
      in
      ({ Category_summary.category
       ; total
       ; legal_count = legal
       ; optimal_count = opt
       ; acceptable_or_better_count = acc
       ; pact_violation_count = pviol
       ; legal_rate = safe_rate ~num:legal ~den:total
       ; optimal_rate = safe_rate ~num:opt ~den:total
       ; acceptable_or_better_rate = safe_rate ~num:acc ~den:total
       }
       : Category_summary.t))
  in
  { Report.evaluator_name
  ; total_scenarios
  ; legal_count
  ; optimal_count
  ; acceptable_or_better_count
  ; pact_scenario_count
  ; pact_violation_count
  ; legal_rate = safe_rate ~num:legal_count ~den:total_scenarios
  ; optimal_rate = safe_rate ~num:optimal_count ~den:total_scenarios
  ; acceptable_or_better_rate =
      safe_rate ~num:acceptable_or_better_count ~den:total_scenarios
  ; pact_honoring_rate = safe_rate ~num:pact_honored_count ~den:pact_scenario_count
  ; by_category
  ; results
  }
;;

let evaluate_heuristic
  ?(persona = Heuristic_agent.Persona.Politician)
  ?categories
  ?scenarios
  ()
  : Report.t
  =
  let scenarios = Option.value_or_thunk scenarios ~default:default_scenarios in
  let evaluator_name =
    sprintf "heuristic:%s" (Heuristic_agent.Persona.to_string persona)
  in
  let decide
    (view : View.Seat_view.t)
    (prompt : Action.Prompt_kind.t)
    (ledger : Table_talk.Social_ledger.t)
    =
    let agent = Heuristic_agent.create ~persona ~initial_ledger:ledger () in
    ignore
      (agent.on_seat_assigned
         ~game_id:view.game_id
         ~seat:view.for_seat
         ~deck_name:"Eval"
         ~deck_primer:"Eval"
       |> Async.Deferred.peek
       |> Option.value_exn ~message:"Heuristic_agent.on_seat_assigned must be synchronous"
      );
    let tier =
      match prompt with
      | Priority _ -> Rpc_protocol.Decision_tier.Tier_1_routine
      | Declare_attackers _ | Declare_blockers _ | Choose_options _ ->
        Rpc_protocol.Decision_tier.Tier_2_strategic
    in
    let action, _meta =
      agent.decide
        ~decision_id:(Ids.Decision_id.of_int 1)
        ~tier
        ~view
        ~prompt
        ~retry_error:None
      |> Async.Deferred.peek
      |> Option.value_exn ~message:"Heuristic_agent.decide must be synchronous"
    in
    action
  in
  evaluate ~evaluator_name ?categories ~scenarios ~decide ()
;;
