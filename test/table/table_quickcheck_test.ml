open! Core
open Quadrille_table

(* ============================================================================ Fixtures:
   realistic cards (lands, mana rocks, creatures, DFC, flip, auras, equipment, instants,
   commanders, and tokens) for property-based testing.
   ============================================================================ *)

module Fixtures = struct
  let commander_atraxa =
    Card_ref.simple
      ~type_line:"Legendary Creature — Phyrexian Angel"
      ~mana_cost:"{G}{W}{U}{B}"
      ~power:"4"
      ~toughness:"4"
      ~cmc:4
      ~is_permanent:true
      "Atraxa, Praetors' Voice"
  ;;

  let commander_krenko =
    Card_ref.simple
      ~type_line:"Legendary Creature — Goblin"
      ~mana_cost:"{2}{R}{R}"
      ~power:"3"
      ~toughness:"3"
      ~cmc:4
      ~is_permanent:true
      "Krenko, Mob Boss"
  ;;

  let forest =
    Card_ref.simple
      ~type_line:"Basic Land — Forest"
      ~oracle_text:"{T}: Add {G}."
      ~is_land:true
      ~is_permanent:true
      "Forest"
  ;;

  let island =
    Card_ref.simple
      ~type_line:"Basic Land — Island"
      ~oracle_text:"{T}: Add {U}."
      ~is_land:true
      ~is_permanent:true
      "Island"
  ;;

  let command_tower =
    Card_ref.simple
      ~type_line:"Land"
      ~oracle_text:"{T}: Add one mana of any color in your commander's color identity."
      ~is_land:true
      ~is_permanent:true
      "Command Tower"
  ;;

  let sol_ring =
    Card_ref.simple
      ~type_line:"Artifact"
      ~mana_cost:"{1}"
      ~oracle_text:"{T}: Add {C}{C}."
      ~cmc:1
      ~is_permanent:true
      "Sol Ring"
  ;;

  let bear =
    Card_ref.simple
      ~type_line:"Creature — Bear"
      ~mana_cost:"{1}{G}"
      ~power:"2"
      ~toughness:"2"
      ~cmc:2
      ~is_permanent:true
      "Grizzly Bears"
  ;;

  let elves =
    Card_ref.simple
      ~type_line:"Creature — Elf Druid"
      ~mana_cost:"{G}"
      ~oracle_text:"{T}: Add {G}."
      ~power:"1"
      ~toughness:"1"
      ~cmc:1
      ~is_permanent:true
      "Llanowar Elves"
  ;;

  let delver : Card_ref.t =
    let front : Card_face.t =
      { name = "Delver of Secrets"
      ; image_uri = None
      ; image_uri_small = None
      ; image_uri_large = None
      ; art_crop_uri = None
      ; type_line = "Creature — Human Wizard"
      ; mana_cost = "{U}"
      ; oracle_text = "At the beginning of your upkeep, look at the top card."
      ; power = Some "1"
      ; toughness = Some "1"
      ; loyalty = None
      }
    in
    let back : Card_face.t =
      { name = "Insectile Aberration"
      ; image_uri = None
      ; image_uri_small = None
      ; image_uri_large = None
      ; art_crop_uri = None
      ; type_line = "Creature — Human Insect"
      ; mana_cost = ""
      ; oracle_text = "Flying"
      ; power = Some "3"
      ; toughness = Some "2"
      ; loyalty = None
      }
    in
    { name = "Delver of Secrets // Insectile Aberration"
    ; scryfall_id = None
    ; faces = [ front; back ]
    ; type_line = "Creature — Human Wizard"
    ; mana_cost = "{U}"
    ; oracle_text = front.oracle_text
    ; power = Some "1"
    ; toughness = Some "1"
    ; loyalty = None
    ; cmc = 1
    ; is_land = false
    ; is_permanent = true
    ; is_token = false
    ; layout = "transform"
    }
  ;;

  let flip_rat =
    Card_ref.simple
      ~type_line:"Creature — Rat Rogue"
      ~mana_cost:"{1}{B}"
      ~power:"2"
      ~toughness:"1"
      ~cmc:2
      ~is_permanent:true
      ~layout:"flip"
      "Nezumi Graverobber"
  ;;

  let rancor =
    Card_ref.simple
      ~type_line:"Enchantment — Aura"
      ~mana_cost:"{G}"
      ~cmc:1
      ~is_permanent:true
      "Rancor"
  ;;

  let greaves =
    Card_ref.simple
      ~type_line:"Artifact — Equipment"
      ~mana_cost:"{2}"
      ~cmc:2
      ~is_permanent:true
      "Lightning Greaves"
  ;;

  let bolt =
    Card_ref.simple
      ~type_line:"Instant"
      ~mana_cost:"{R}"
      ~cmc:1
      ~is_permanent:false
      "Lightning Bolt"
  ;;

  let counterspell =
    Card_ref.simple
      ~type_line:"Instant"
      ~mana_cost:"{U}{U}"
      ~cmc:2
      ~is_permanent:false
      "Counterspell"
  ;;

  let brainstorm =
    Card_ref.simple
      ~type_line:"Instant"
      ~mana_cost:"{U}"
      ~cmc:1
      ~is_permanent:false
      "Brainstorm"
  ;;

  let deck_for_variant variant =
    match variant mod 3 with
    | 0 ->
      ( [ commander_atraxa ]
      , [ forest
        ; island
        ; command_tower
        ; sol_ring
        ; bear
        ; elves
        ; delver
        ; rancor
        ; bolt
        ; counterspell
        ; brainstorm
        ] )
    | 1 ->
      ( [ commander_krenko ]
      , [ forest
        ; command_tower
        ; sol_ring
        ; bear
        ; flip_rat
        ; greaves
        ; rancor
        ; bolt
        ; brainstorm
        ; delver
        ] )
    | _ ->
      ( []
      , [ forest
        ; island
        ; sol_ring
        ; bear
        ; elves
        ; delver
        ; flip_rat
        ; greaves
        ; bolt
        ; counterspell
        ] )
  ;;

  let token_for_kind kind =
    match kind mod 3 with
    | 0 ->
      Card_ref.token
        ~name:"Goblin"
        ~type_line:"Token Creature — Goblin"
        ~power:"1"
        ~toughness:"1"
        ()
    | 1 ->
      Card_ref.token
        ~name:"Treasure"
        ~type_line:"Token Artifact — Treasure"
        ~oracle_text:"{T}, Sacrifice this artifact: Add one mana of any color."
        ()
    | _ ->
      Card_ref.token
        ~name:"Spirit"
        ~type_line:"Token Creature — Spirit"
        ~power:"1"
        ~toughness:"1"
        ()
  ;;

  let placeholder_label pick =
    match pick mod 4 with
    | 0 -> "Rhystic Study trigger"
    | 1 -> "ETB trigger"
    | 2 -> "Activated ability"
    | _ -> "Upkeep trigger"
  ;;
end

(* ============================================================================ Compact
   state-aware Action_spec, Step_choice, and shrinkable Trace.
   ============================================================================ *)

module Zone_pick = struct
  type t =
    | Library_top
    | Library_bottom
    | Library_index of int
    | Hand
    | Battlefield
    | Graveyard
    | Exile
    | Command
    | Stack
  [@@deriving sexp_of, compare, equal]

  let to_destination t ~seat : Zone_destination.t =
    match t with
    | Library_top -> Library_top seat
    | Library_bottom -> Library_bottom seat
    | Library_index index -> Library_index { seat; index }
    | Hand -> Hand seat
    | Battlefield -> Battlefield { seat; position = Some { Position.x = 2.0; y = 1.5 } }
    | Graveyard -> Graveyard seat
    | Exile -> Exile seat
    | Command -> Command seat
    | Stack -> Stack
  ;;

  let quickcheck_generator : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    Quickcheck.Generator.weighted_union
      [ 3.0, return Battlefield
      ; 2.0, return Hand
      ; 2.0, return Graveyard
      ; 2.0, return Exile
      ; 1.5, return Library_top
      ; 1.0, return Library_bottom
      ; (1.0, Int.gen_incl 0 5 >>| fun i -> Library_index i)
      ; 1.0, return Command
      ; 1.0, return Stack
      ]
  ;;
end

module Audience_pick = struct
  type t =
    | Everyone
    | Single_seat of int
    | Two_seats of int * int
    | Empty_seats
  [@@deriving sexp_of, compare, equal]

  let to_audience t ~num_players : Reveal_audience.t =
    match t with
    | Everyone -> Everyone
    | Single_seat a -> Seats [ a mod num_players ]
    | Two_seats (a, b) -> Seats [ a mod num_players; b mod num_players ]
    | Empty_seats -> Seats []
  ;;

  let quickcheck_generator : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    Quickcheck.Generator.weighted_union
      [ 2.0, return Everyone
      ; (3.0, Int.gen_incl 0 5 >>| fun a -> Single_seat a)
      ; ( 2.0
        , let%map a = Int.gen_incl 0 5
          and b = Int.gen_incl 0 5 in
          Two_seats (a, b) )
      ; 0.5, return Empty_seats
      ]
  ;;
end

module Action_spec = struct
  type t =
    | Load_deck of
        { shuffle_and_draw_opening : bool
        ; variant : int
        }
    | Mulligan of { free : bool }
    | Draw of
        { target_seat_pick : int
        ; count : int
        }
    | Shuffle of { target_seat_pick : int }
    | Mill of
        { target_seat_pick : int
        ; count : int
        }
    | Look_top_library of { count : int }
    | Search_library
    | Close_library_view
    | Reorder_library_top of
        { k : int
        ; reverse : bool
        ; invalid_perm : bool
        }
    | Move_from_library of
        { own_library : bool
        ; target_seat_pick : int
        ; index_pick : int
        ; dest_zone : Zone_pick.t
        ; dest_seat_pick : int
        ; face_down : bool option
        }
    | Move_object of
        { source_bucket : int
        ; obj_pick : int
        ; dest_zone : Zone_pick.t
        ; dest_seat_pick : int
        ; face_down : bool option
        }
    | Create_token of
        { token_kind : int
        ; count : int
        }
    | Copy_object of { obj_pick : int }
    | Remove_token of
        { obj_pick : int
        ; prefer_token : bool
        }
    | Set_stack_count of
        { obj_pick : int
        ; count : int
        }
    | Cast of
        { obj_pick : int
        ; target_pick : int option
        }
    | Add_stack_placeholder of
        { label_pick : int
        ; source_pick : int option
        ; target_pick : int option
        }
    | Counter_stack_item of { stack_pick : int }
    | Resolve_top_of_stack
    | Attach of
        { obj_pick : int
        ; target_pick : int
        ; self_or_cycle : bool
        }
    | Detach of { obj_pick : int }
    | Set_face_down of
        { obj_pick : int
        ; face_down : bool
        ; prefer_public : bool
        }
    | Transform of { obj_pick : int }
    | Flip of { obj_pick : int }
    | Change_controller of
        { obj_pick : int
        ; new_controller_pick : int
        }
    | Reveal_objects of
        { obj_pick : int
        ; count : int
        ; audience : Audience_pick.t
        }
    | Reveal_hand of { audience : Audience_pick.t }
    | Hide_reveal of { obj_pick : int }
    | Add_target_arrow of
        { from_stack : bool
        ; source_pick : int
        ; target_kind : int
        ; target_pick : int
        }
    | Remove_target_arrow of { arrow_pick : int }
    | Clear_arrows
    | Pass_priority
    | Reopen_priority
    | Set_auto_pass of { mode : Auto_pass.t }
    | Next_step
    | Set_step of { step : Step.t }
    | End_turn
    | Tap_or_untap of
        { obj_pick : int
        ; tap : bool
        }
    | Adjust_counter of
        { obj_pick : int
        ; delta : int
        }
    | Adjust_life of
        { seat_pick : int
        ; delta : int
        }
    | Undo_direct
    | Undo_command
    | Adversarial_edge of
        { kind : int
        ; seat_pick : int
        ; obj_pick : int
        }
  [@@deriving sexp_of, compare, equal]

  let short_name = function
    | Load_deck _ -> "Load_deck"
    | Mulligan _ -> "Mulligan"
    | Draw _ -> "Draw"
    | Shuffle _ -> "Shuffle"
    | Mill _ -> "Mill"
    | Look_top_library _ -> "Look_top_library"
    | Search_library -> "Search_library"
    | Close_library_view -> "Close_library_view"
    | Reorder_library_top _ -> "Reorder_library_top"
    | Move_from_library _ -> "Move_from_library"
    | Move_object _ -> "Move_object"
    | Create_token _ -> "Create_token"
    | Copy_object _ -> "Copy_object"
    | Remove_token _ -> "Remove_token"
    | Set_stack_count _ -> "Set_stack_count"
    | Cast _ -> "Cast"
    | Add_stack_placeholder _ -> "Add_stack_placeholder"
    | Counter_stack_item _ -> "Counter_stack_item"
    | Resolve_top_of_stack -> "Resolve_top_of_stack"
    | Attach _ -> "Attach"
    | Detach _ -> "Detach"
    | Set_face_down _ -> "Set_face_down"
    | Transform _ -> "Transform"
    | Flip _ -> "Flip"
    | Change_controller _ -> "Change_controller"
    | Reveal_objects _ -> "Reveal_objects"
    | Reveal_hand _ -> "Reveal_hand"
    | Hide_reveal _ -> "Hide_reveal"
    | Add_target_arrow _ -> "Add_target_arrow"
    | Remove_target_arrow _ -> "Remove_target_arrow"
    | Clear_arrows -> "Clear_arrows"
    | Pass_priority -> "Pass_priority"
    | Reopen_priority -> "Reopen_priority"
    | Set_auto_pass _ -> "Set_auto_pass"
    | Next_step -> "Next_step"
    | Set_step _ -> "Set_step"
    | End_turn -> "End_turn"
    | Tap_or_untap _ -> "Tap_or_untap"
    | Adjust_counter _ -> "Adjust_counter"
    | Adjust_life _ -> "Adjust_life"
    | Undo_direct -> "Undo_direct"
    | Undo_command -> "Undo_command"
    | Adversarial_edge _ -> "Adversarial_edge"
  ;;

  let auto_pass_gen : Auto_pass.t Quickcheck.Generator.t =
    Quickcheck.Generator.of_list
      [ Auto_pass.Off
      ; Auto_pass.Until_stack_changes
      ; Auto_pass.Until_end_of_turn
      ; Auto_pass.Until_my_next_turn
      ]
  ;;

  let step_gen : Step.t Quickcheck.Generator.t = Quickcheck.Generator.of_list Step.all

  let face_down_opt_gen : bool option Quickcheck.Generator.t =
    Quickcheck.Generator.weighted_union
      [ 3.0, Quickcheck.Generator.return None
      ; 2.0, Quickcheck.Generator.return (Some true)
      ; 1.0, Quickcheck.Generator.return (Some false)
      ]
  ;;

  let quickcheck_generator : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    let idx_gen = Int.gen_incl 0 11 in
    let seat_gen = Int.gen_incl 0 5 in
    Quickcheck.Generator.weighted_union
      [ ( 1.5
        , let%map shuffle_and_draw_opening = Bool.quickcheck_generator
          and variant = Int.gen_incl 0 2 in
          Load_deck { shuffle_and_draw_opening; variant } )
      ; ( 1.0
        , let%map free = Bool.quickcheck_generator in
          Mulligan { free } )
      ; ( 2.5
        , let%map target_seat_pick = seat_gen
          and count = Int.gen_incl 0 3 in
          Draw { target_seat_pick; count } )
      ; ( 1.0
        , let%map target_seat_pick = seat_gen in
          Shuffle { target_seat_pick } )
      ; ( 1.5
        , let%map target_seat_pick = seat_gen
          and count = Int.gen_incl 1 3 in
          Mill { target_seat_pick; count } )
      ; ( 1.5
        , let%map count = Int.gen_incl 1 4 in
          Look_top_library { count } )
      ; 1.0, return Search_library
      ; 1.0, return Close_library_view
      ; ( 1.5
        , let%map k = Int.gen_incl 1 4
          and reverse = Bool.quickcheck_generator
          and invalid_perm =
            Quickcheck.Generator.weighted_union [ 4.0, return false; 1.0, return true ]
          in
          Reorder_library_top { k; reverse; invalid_perm } )
      ; ( 2.0
        , let%map own_library =
            Quickcheck.Generator.weighted_union [ 4.0, return true; 1.0, return false ]
          and target_seat_pick = seat_gen
          and index_pick = Int.gen_incl 0 6
          and dest_zone = Zone_pick.quickcheck_generator
          and dest_seat_pick = seat_gen
          and face_down = face_down_opt_gen in
          Move_from_library
            { own_library
            ; target_seat_pick
            ; index_pick
            ; dest_zone
            ; dest_seat_pick
            ; face_down
            } )
      ; ( 3.5
        , let%map source_bucket = Int.gen_incl 0 4
          and obj_pick = idx_gen
          and dest_zone = Zone_pick.quickcheck_generator
          and dest_seat_pick = seat_gen
          and face_down = face_down_opt_gen in
          Move_object { source_bucket; obj_pick; dest_zone; dest_seat_pick; face_down } )
      ; ( 2.5
        , let%map token_kind = Int.gen_incl 0 2
          and count = Int.gen_incl 1 2 in
          Create_token { token_kind; count } )
      ; ( 1.5
        , let%map obj_pick = idx_gen in
          Copy_object { obj_pick } )
      ; ( 1.5
        , let%map obj_pick = idx_gen
          and prefer_token =
            Quickcheck.Generator.weighted_union [ 3.0, return true; 1.0, return false ]
          in
          Remove_token { obj_pick; prefer_token } )
      ; ( 1.5
        , let%map obj_pick = idx_gen
          and count = Int.gen_incl 0 4 in
          Set_stack_count { obj_pick; count } )
      ; ( 2.5
        , let%map obj_pick = idx_gen
          and target_pick = Option.quickcheck_generator idx_gen in
          Cast { obj_pick; target_pick } )
      ; ( 1.5
        , let%map label_pick = Int.gen_incl 0 3
          and source_pick = Option.quickcheck_generator idx_gen
          and target_pick = Option.quickcheck_generator idx_gen in
          Add_stack_placeholder { label_pick; source_pick; target_pick } )
      ; ( 1.5
        , let%map stack_pick = idx_gen in
          Counter_stack_item { stack_pick } )
      ; 2.0, return Resolve_top_of_stack
      ; ( 2.5
        , let%map obj_pick = idx_gen
          and target_pick = idx_gen
          and self_or_cycle =
            Quickcheck.Generator.weighted_union [ 4.0, return false; 1.0, return true ]
          in
          Attach { obj_pick; target_pick; self_or_cycle } )
      ; ( 1.5
        , let%map obj_pick = idx_gen in
          Detach { obj_pick } )
      ; ( 2.5
        , let%map obj_pick = idx_gen
          and face_down = Bool.quickcheck_generator
          and prefer_public =
            Quickcheck.Generator.weighted_union [ 4.0, return true; 1.0, return false ]
          in
          Set_face_down { obj_pick; face_down; prefer_public } )
      ; ( 1.5
        , let%map obj_pick = idx_gen in
          Transform { obj_pick } )
      ; ( 1.5
        , let%map obj_pick = idx_gen in
          Flip { obj_pick } )
      ; ( 2.5
        , let%map obj_pick = idx_gen
          and new_controller_pick = seat_gen in
          Change_controller { obj_pick; new_controller_pick } )
      ; ( 2.0
        , let%map obj_pick = idx_gen
          and count = Int.gen_incl 1 2
          and audience = Audience_pick.quickcheck_generator in
          Reveal_objects { obj_pick; count; audience } )
      ; ( 1.5
        , let%map audience = Audience_pick.quickcheck_generator in
          Reveal_hand { audience } )
      ; ( 1.5
        , let%map obj_pick = idx_gen in
          Hide_reveal { obj_pick } )
      ; ( 2.0
        , let%map from_stack = Bool.quickcheck_generator
          and source_pick = idx_gen
          and target_kind = Int.gen_incl 0 2
          and target_pick = idx_gen in
          Add_target_arrow { from_stack; source_pick; target_kind; target_pick } )
      ; ( 1.0
        , let%map arrow_pick = idx_gen in
          Remove_target_arrow { arrow_pick } )
      ; 1.0, return Clear_arrows
      ; 2.0, return Pass_priority
      ; 1.0, return Reopen_priority
      ; ( 1.0
        , let%map mode = auto_pass_gen in
          Set_auto_pass { mode } )
      ; 1.5, return Next_step
      ; ( 1.0
        , let%map step = step_gen in
          Set_step { step } )
      ; 1.5, return End_turn
      ; ( 1.0
        , let%map obj_pick = idx_gen
          and tap = Bool.quickcheck_generator in
          Tap_or_untap { obj_pick; tap } )
      ; ( 1.0
        , let%map obj_pick = idx_gen
          and delta = Int.gen_incl (-2) 3 in
          Adjust_counter { obj_pick; delta } )
      ; ( 1.0
        , let%map seat_pick = seat_gen
          and delta = Int.gen_incl (-5) 5 in
          Adjust_life { seat_pick; delta } )
      ; 2.0, return Undo_direct
      ; 1.0, return Undo_command
      ; ( 2.5
        , let%map kind = Int.gen_incl 0 11
          and seat_pick = seat_gen
          and obj_pick = idx_gen in
          Adversarial_edge { kind; seat_pick; obj_pick } )
      ]
  ;;
end

module Step_choice = struct
  type t =
    { actor_pick : int
    ; action : Action_spec.t
    }
  [@@deriving sexp_of, compare, equal]

  let quickcheck_generator : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    let%map actor_pick = Int.gen_incl 0 5
    and action = Action_spec.quickcheck_generator in
    { actor_pick; action }
  ;;
end

module Trace = struct
  type t =
    { seed : int
    ; num_players : int
    ; steps : Step_choice.t list
    }
  [@@deriving sexp_of, compare, equal]

  let shrink_steps (steps : Step_choice.t list) : Step_choice.t list Sequence.t =
    let len = List.length steps in
    let halved =
      if len < 4
      then Sequence.empty
      else (
        let mid = len / 2 in
        let quarter = Int.max 1 (len / 4) in
        Sequence.of_list
          [ List.take steps mid
          ; List.drop steps mid
          ; List.take steps (len - quarter)
          ; List.drop steps quarter
          ])
    in
    let single_drops =
      Quickcheck.Shrinker.shrink
        (List.quickcheck_shrinker (Quickcheck.Shrinker.empty ()))
        steps
    in
    Sequence.append halved single_drops
  ;;

  let shrinker : t Quickcheck.Shrinker.t =
    Quickcheck.Shrinker.create (fun t ->
      Sequence.map (shrink_steps t.steps) ~f:(fun steps -> { t with steps }))
  ;;

  let quickcheck_generator : t Quickcheck.Generator.t =
    let open Quickcheck.Generator.Let_syntax in
    let%bind seed = Int.gen_incl 1 100_000 in
    let%bind num_players = Int.gen_incl Seat.min_seats Seat.max_seats in
    let%bind total_steps = Int.gen_incl 25 40 in
    let%bind initial_deck_loads =
      List.init num_players ~f:(fun seat ->
        let%map shuffle_and_draw_opening = Bool.quickcheck_generator
        and variant = Int.gen_incl 0 2 in
        { Step_choice.actor_pick = seat
        ; action = Load_deck { shuffle_and_draw_opening; variant }
        })
      |> Quickcheck.Generator.all
    in
    let remaining = Int.max 0 (total_steps - List.length initial_deck_loads) in
    let%map rest =
      Quickcheck.Generator.list_with_length remaining Step_choice.quickcheck_generator
    in
    { seed; num_players; steps = initial_deck_loads @ rest }
  ;;
end

(* ============================================================================
   State-aware command synthesis & replay engine.
   ============================================================================ *)

type resolved_step =
  | Apply_cmd of
      { actor : Seat.t
      ; cmd : Command.t
      }
  | Undo_direct of { actor : Seat.t }

let pick_opt list idx =
  match list with
  | [] -> None
  | _ ->
    let n = List.length list in
    let i = ((idx mod n) + n) mod n in
    List.nth list i
;;

let is_battlefield (o : Table_object.t) =
  match o.zone with
  | Zone.Battlefield _ -> true
  | _ -> false
;;

let is_public_zone (o : Table_object.t) = not (Zone.is_hidden o.zone)

let synthesize_target (state : State.t) ~target_kind ~target_pick : Target.t =
  let n = State.player_count state in
  match target_kind mod 3 with
  | 0 ->
    let public_objs = List.filter state.objects ~f:is_public_zone in
    (match pick_opt public_objs target_pick with
     | Some o -> Target.Object o.id
     | None -> Target.Player (target_pick mod n))
  | 1 ->
    (match pick_opt state.stack target_pick with
     | Some item -> Target.Stack_item item.id
     | None -> Target.Player (target_pick mod n))
  | _ -> Target.Player (target_pick mod n)
;;

let synthesize_step (state : State.t) (step : Step_choice.t) : resolved_step =
  let n = State.player_count state in
  let actor = ((step.actor_pick mod n) + n) mod n in
  let all_objs = state.objects in
  let public_objs = List.filter all_objs ~f:is_public_zone in
  let bf_objs = List.filter all_objs ~f:is_battlefield in
  let own_hand = State.objects_in_zone state (Zone.Hand actor) in
  let own_command = State.objects_in_zone state (Zone.Command actor) in
  let own_accessible =
    List.filter all_objs ~f:(fun o ->
      match o.zone with
      | Zone.Library _ -> false
      | Zone.Hand s -> s = actor
      | _ -> true)
  in
  let own_controlled_or_owned =
    List.filter all_objs ~f:(fun o ->
      (o.owner = actor || o.controller = actor)
      &&
      match o.zone with
      | Zone.Library _ -> false
      | Zone.Hand s -> s = actor
      | _ -> true)
  in
  let pick_id_or_fallback
    (primary : Table_object.t list)
    (fallback : Table_object.t list)
    idx
    =
    match pick_opt primary idx with
    | Some o -> o.id
    | None ->
      (match pick_opt fallback idx with
       | Some o -> o.id
       | None -> 9999)
  in
  let apply cmd = Apply_cmd { actor; cmd } in
  match step.action with
  | Load_deck { shuffle_and_draw_opening; variant } ->
    let commanders, mainboard = Fixtures.deck_for_variant variant in
    apply (Command.Load_deck { commanders; mainboard; shuffle_and_draw_opening })
  | Mulligan { free } -> apply (Command.Mulligan { free })
  | Draw { target_seat_pick; count } ->
    apply (Command.Draw { seat = target_seat_pick mod n; count })
  | Shuffle { target_seat_pick } ->
    apply (Command.Shuffle { seat = target_seat_pick mod n })
  | Mill { target_seat_pick; count } ->
    apply (Command.Mill { seat = target_seat_pick mod n; count })
  | Look_top_library { count } -> apply (Command.Look_top_library { count })
  | Search_library -> apply Command.Search_library
  | Close_library_view -> apply Command.Close_library_view
  | Reorder_library_top { k; reverse; invalid_perm } ->
    let lib = State.objects_in_zone state (Zone.Library actor) in
    let actual_k = Int.min k (List.length lib) in
    let new_order =
      if invalid_perm
      then [ 0; 0; 99 ]
      else if actual_k = 0
      then []
      else if reverse
      then List.init actual_k ~f:(fun i -> actual_k - 1 - i)
      else List.init actual_k ~f:(fun i -> (i + 1) mod actual_k)
    in
    apply (Command.Reorder_library_top { seat = actor; new_order })
  | Move_from_library
      { own_library; target_seat_pick; index_pick; dest_zone; dest_seat_pick; face_down }
    ->
    let seat = if own_library then actor else target_seat_pick mod n in
    let lib = State.objects_in_zone state (Zone.Library seat) in
    let index =
      if List.is_empty lib then index_pick else index_pick mod List.length lib
    in
    let destination = Zone_pick.to_destination dest_zone ~seat:(dest_seat_pick mod n) in
    apply (Command.Move_from_library { seat; index; destination; face_down })
  | Move_object { source_bucket; obj_pick; dest_zone; dest_seat_pick; face_down } ->
    let candidates =
      match source_bucket mod 5 with
      | 0 -> own_hand
      | 1 -> bf_objs
      | 2 -> own_command @ own_hand
      | 3 -> public_objs
      | _ -> own_accessible
    in
    let object_id = pick_id_or_fallback candidates all_objs obj_pick in
    let destination = Zone_pick.to_destination dest_zone ~seat:(dest_seat_pick mod n) in
    apply (Command.Move_object { object_id; destination; face_down })
  | Create_token { token_kind; count } ->
    let card = Fixtures.token_for_kind token_kind in
    apply
      (Command.Create_token { card; count; position = Some { Position.x = 3.0; y = 2.0 } })
  | Copy_object { obj_pick } ->
    let object_id = pick_id_or_fallback bf_objs public_objs obj_pick in
    apply
      (Command.Copy_object { object_id; position = Some { Position.x = 4.0; y = 2.0 } })
  | Remove_token { obj_pick; prefer_token } ->
    let tokens = List.filter all_objs ~f:(fun o -> o.card.is_token) in
    let object_id =
      if prefer_token
      then pick_id_or_fallback tokens bf_objs obj_pick
      else pick_id_or_fallback all_objs [] obj_pick
    in
    apply (Command.Remove_token { object_id })
  | Set_stack_count { obj_pick; count } ->
    let object_id = pick_id_or_fallback bf_objs public_objs obj_pick in
    apply (Command.Set_stack_count { object_id; count })
  | Cast { obj_pick; target_pick } ->
    let castable_pool =
      List.filter own_accessible ~f:(fun o -> not (Zone.equal o.zone Zone.Stack))
    in
    let object_id = pick_id_or_fallback (own_hand @ own_command) castable_pool obj_pick in
    let targets =
      match target_pick with
      | None -> []
      | Some tp -> [ synthesize_target state ~target_kind:tp ~target_pick:tp ]
    in
    apply (Command.Cast { object_id; targets })
  | Add_stack_placeholder { label_pick; source_pick; target_pick } ->
    let source_object_id =
      Option.bind source_pick ~f:(fun sp ->
        pick_opt public_objs sp |> Option.map ~f:(fun o -> o.id))
    in
    let targets =
      match target_pick with
      | None -> []
      | Some tp -> [ synthesize_target state ~target_kind:tp ~target_pick:tp ]
    in
    apply
      (Command.Add_stack_placeholder
         { label = Fixtures.placeholder_label label_pick; source_object_id; targets })
  | Counter_stack_item { stack_pick } ->
    let stack_item_id =
      match pick_opt state.stack stack_pick with
      | Some item -> item.id
      | None -> 9999
    in
    apply (Command.Counter_stack_item { stack_item_id })
  | Resolve_top_of_stack -> apply Command.Resolve_top_of_stack
  | Attach { obj_pick; target_pick; self_or_cycle } ->
    if self_or_cycle
    then (
      let attached = List.filter bf_objs ~f:(fun o -> Option.is_some o.attached_to) in
      match pick_opt attached obj_pick with
      | Some child ->
        (* Deliberately attempt to create a 2-cycle: parent -> child *)
        let parent_id = Option.value_exn child.attached_to in
        apply (Command.Attach { object_id = parent_id; target_object_id = child.id })
      | None ->
        (* Deliberately attempt self-attachment *)
        let oid = pick_id_or_fallback bf_objs all_objs obj_pick in
        apply (Command.Attach { object_id = oid; target_object_id = oid }))
    else (
      match pick_opt bf_objs obj_pick with
      | Some src ->
        let others = List.filter bf_objs ~f:(fun o -> o.id <> src.id) in
        let target_object_id =
          match pick_opt others target_pick with
          | Some dst -> dst.id
          | None -> src.id
        in
        apply (Command.Attach { object_id = src.id; target_object_id })
      | None -> apply (Command.Attach { object_id = 1; target_object_id = 2 }))
  | Detach { obj_pick } ->
    let attached = List.filter bf_objs ~f:(fun o -> Option.is_some o.attached_to) in
    let object_id = pick_id_or_fallback attached bf_objs obj_pick in
    apply (Command.Detach { object_id })
  | Set_face_down { obj_pick; face_down; prefer_public } ->
    let pool = if prefer_public then public_objs else all_objs in
    let object_id = pick_id_or_fallback pool all_objs obj_pick in
    apply (Command.Set_face_down { object_id; face_down })
  | Transform { obj_pick } ->
    let dfcs = List.filter public_objs ~f:(fun o -> List.length o.card.faces >= 2) in
    let object_id = pick_id_or_fallback dfcs public_objs obj_pick in
    apply (Command.Transform { object_id })
  | Flip { obj_pick } ->
    let object_id = pick_id_or_fallback bf_objs public_objs obj_pick in
    apply (Command.Flip { object_id })
  | Change_controller { obj_pick; new_controller_pick } ->
    let object_id = pick_id_or_fallback bf_objs public_objs obj_pick in
    let new_controller = new_controller_pick mod n in
    apply (Command.Change_controller { object_id; new_controller })
  | Reveal_objects { obj_pick; count; audience } ->
    let reveal_pool =
      List.filter own_controlled_or_owned ~f:(fun o ->
        match o.zone with
        | Zone.Hand _ -> true
        | _ -> o.face_down)
    in
    let pool =
      if List.is_empty reveal_pool then own_controlled_or_owned else reveal_pool
    in
    let object_ids =
      match pool with
      | [] -> []
      | _ ->
        List.init
          (Int.min count (List.length pool))
          ~f:(fun i -> (Option.value_exn (pick_opt pool (obj_pick + i))).id)
        |> List.dedup_and_sort ~compare:Int.compare
    in
    let audience = Audience_pick.to_audience audience ~num_players:n in
    apply (Command.Reveal_objects { object_ids; audience })
  | Reveal_hand { audience } ->
    let audience = Audience_pick.to_audience audience ~num_players:n in
    apply (Command.Reveal_hand { audience })
  | Hide_reveal { obj_pick } ->
    let revealed =
      List.filter own_controlled_or_owned ~f:(fun o ->
        o.revealed_to_all || not (List.is_empty o.revealed_to_seats))
    in
    let object_id = pick_id_or_fallback revealed own_controlled_or_owned obj_pick in
    apply (Command.Hide_reveal { object_id })
  | Add_target_arrow { from_stack; source_pick; target_kind; target_pick } ->
    let source =
      if from_stack
      then (
        match pick_opt state.stack source_pick with
        | Some item -> Arrow_source.Stack_item item.id
        | None ->
          Arrow_source.Object (pick_id_or_fallback public_objs all_objs source_pick))
      else Arrow_source.Object (pick_id_or_fallback public_objs all_objs source_pick)
    in
    let target = synthesize_target state ~target_kind ~target_pick in
    apply (Command.Add_target_arrow { source; target })
  | Remove_target_arrow { arrow_pick } ->
    (match pick_opt state.arrows arrow_pick with
     | Some { source; target } -> apply (Command.Remove_target_arrow { source; target })
     | None ->
       apply
         (Command.Remove_target_arrow
            { source = Arrow_source.Object 9999; target = Target.Player 0 }))
  | Clear_arrows -> apply Command.Clear_arrows
  | Pass_priority -> apply Command.Pass_priority
  | Reopen_priority -> apply Command.Reopen_priority
  | Set_auto_pass { mode } -> apply (Command.Set_auto_pass { mode })
  | Next_step -> apply Command.Next_step
  | Set_step { step } -> apply (Command.Set_step { step })
  | End_turn -> apply Command.End_turn
  | Tap_or_untap { obj_pick; tap } ->
    let object_id = pick_id_or_fallback bf_objs public_objs obj_pick in
    apply (if tap then Command.Tap { object_id } else Command.Untap { object_id })
  | Adjust_counter { obj_pick; delta } ->
    let object_id = pick_id_or_fallback bf_objs public_objs obj_pick in
    apply (Command.Adjust_object_counter { object_id; counter = "+1/+1"; delta })
  | Adjust_life { seat_pick; delta } ->
    apply (Command.Adjust_life { seat = seat_pick mod n; delta })
  | Undo_direct -> Undo_direct { actor }
  | Undo_command -> apply Command.Undo
  | Adversarial_edge { kind; seat_pick; obj_pick } ->
    let bad_seat = if seat_pick mod 2 = 0 then -1 else n + 1 in
    let other_seat = (actor + 1) mod n in
    (match kind mod 12 with
     | 0 -> apply (Command.Draw { seat = bad_seat; count = 2 })
     | 1 ->
       apply
         (Command.Move_object { object_id = 99999; destination = Stack; face_down = None })
     | 2 ->
       apply
         (Command.Move_from_library
            { seat = other_seat; index = 0; destination = Hand actor; face_down = None })
     | 3 ->
       let oid = pick_id_or_fallback bf_objs all_objs obj_pick in
       apply (Command.Attach { object_id = oid; target_object_id = oid })
     | 4 ->
       let oid = pick_id_or_fallback bf_objs all_objs obj_pick in
       apply (Command.Set_stack_count { object_id = oid; count = 0 })
     | 5 -> apply (Command.Reorder_library_top { seat = actor; new_order = [ 1; 1; 2 ] })
     | 6 ->
       let hidden_objs = List.filter all_objs ~f:(fun o -> Zone.is_hidden o.zone) in
       let oid = pick_id_or_fallback hidden_objs all_objs obj_pick in
       apply
         (Command.Add_target_arrow
            { source = Arrow_source.Object oid; target = Target.Player actor })
     | 7 ->
       let opp_face_down =
         List.filter all_objs ~f:(fun o ->
           o.face_down && o.controller <> actor && o.owner <> actor)
       in
       let oid = pick_id_or_fallback opp_face_down all_objs obj_pick in
       apply (Command.Set_face_down { object_id = oid; face_down = false })
     | 8 ->
       let opp_face_down =
         List.filter all_objs ~f:(fun o ->
           o.face_down && o.controller <> actor && o.owner <> actor)
       in
       let oid = pick_id_or_fallback opp_face_down all_objs obj_pick in
       apply (Command.Change_controller { object_id = oid; new_controller = actor })
     | 9 ->
       apply
         (Command.Add_stack_placeholder
            { label = "   "; source_object_id = None; targets = [] })
     | 10 -> apply (Command.Reveal_objects { object_ids = []; audience = Everyone })
     | _ -> apply (Command.Counter_stack_item { stack_item_id = -7 }))
;;

let initial_history (trace : Trace.t) : History.t =
  let player_names = List.init trace.num_players ~f:(fun i -> sprintf "Player_%d" i) in
  State.create ~seed:trace.seed ~player_names |> Or_error.ok_exn |> History.create
;;

let execute_resolved (hist : History.t) (resolved : resolved_step)
  : (History.t * Log_entry.t list, Error.t) Result.t
  =
  match resolved with
  | Apply_cmd { actor; cmd } -> History.apply hist ~actor cmd
  | Undo_direct { actor } -> History.undo hist ~actor
;;

(* ============================================================================ Property
   1: Multi-step State.invariant, History.undo, & Yojson round-trip across 150 generated
   2..6-player traces (25-40 commands each).
   ============================================================================ *)

let%expect_test "property 1: multi-step State.invariant, History.undo, and Yojson \
                 round-trip"
  =
  let total_ok = ref 0 in
  let total_err = ref 0 in
  let total_undo_ok = ref 0 in
  let total_yojson_checks = ref 0 in
  Quickcheck.test
    ~trials:150
    ~shrinker:Trace.shrinker
    ~sexp_of:[%sexp_of: Trace.t]
    Trace.quickcheck_generator
    ~f:(fun trace ->
      let hist = ref (initial_history trace) in
      State.invariant (History.state !hist);
      let num_steps = List.length trace.steps in
      List.iteri trace.steps ~f:(fun idx step ->
        let resolved = synthesize_step (History.state !hist) step in
        (match execute_resolved !hist resolved with
         | Ok (hist', _logs) ->
           (match resolved with
            | Undo_direct _ | Apply_cmd { cmd = Command.Undo; _ } ->
              assert (History.undo_depth hist' = History.undo_depth !hist - 1);
              incr total_undo_ok
            | Apply_cmd _ -> ());
           hist := hist';
           incr total_ok
         | Error _ -> incr total_err);
        (* Invariant must hold after BOTH Ok transitions and Error rejections (and Undo). *)
        let s = History.state !hist in
        State.invariant s;
        if (idx + 1) mod 10 = 0 || idx = num_steps - 1
        then (
          incr total_yojson_checks;
          let roundtripped = s |> State.yojson_of_t |> State.t_of_yojson in
          if not (State.equal s roundtripped)
          then
            raise_s
              [%message
                "State Yojson round-trip mismatch"
                  (idx : int)
                  (s : State.t)
                  (roundtripped : State.t)])));
  assert (!total_ok > 1500);
  assert (!total_err > 100);
  assert (!total_undo_ok > 50);
  assert (!total_yojson_checks >= 450);
  print_endline "property 1 passed: 150 traces (invariant + undo + yojson round-trip)";
  [%expect {| property 1 passed: 150 traces (invariant + undo + yojson round-trip) |}]
;;

(* ============================================================================ Property
   2: Hidden-information non-interference firewall (View.for_viewer &
   View.for_viewer_interned).
   ============================================================================ *)

let secret_sentinel_name = "__SECRET_SENTINEL__"

let secret_sentinel_card : Card_ref.t =
  Card_ref.simple
    ~type_line:"Secret — Sentinel"
    ~mana_cost:"{9}{W}{U}{B}{R}{G}"
    ~oracle_text:"Secret sentinel card that must never leak to unauthorized viewers."
    ~power:"99"
    ~toughness:"99"
    ~cmc:14
    secret_sentinel_name
;;

type hidden_counts =
  { library : int
  ; hand : int
  ; face_down : int
  }

let mutate_hidden_objects (state : State.t) ~(viewer : Viewer.t) : State.t * hidden_counts
  =
  let visible_library_slice : (Seat.t * int option) option =
    match viewer with
    | Viewer.Spectator -> None
    | Viewer.Seat s ->
      List.find state.library_views ~f:(fun lv -> lv.seat = s)
      |> Option.map ~f:(fun lv -> s, lv.count)
  in
  let lib_indices = Int.Table.create () in
  let lib_mutated = ref 0 in
  let hand_mutated = ref 0 in
  let face_down_mutated = ref 0 in
  let objects =
    List.map state.objects ~f:(fun obj ->
      match obj.zone with
      | Zone.Library seat ->
        let idx = Hashtbl.find lib_indices seat |> Option.value ~default:0 in
        Hashtbl.set lib_indices ~key:seat ~data:(idx + 1);
        let is_exposed =
          match visible_library_slice with
          | Some (vs, None) when vs = seat -> true
          | Some (vs, Some n) when vs = seat -> idx < n
          | _ -> false
        in
        if is_exposed
        then obj
        else (
          incr lib_mutated;
          { obj with card = secret_sentinel_card })
      | Zone.Hand seat ->
        let is_own_hand =
          match viewer with
          | Viewer.Seat s -> s = seat
          | Viewer.Spectator -> false
        in
        if is_own_hand || Table_object.is_revealed_to obj viewer
        then obj
        else (
          incr hand_mutated;
          { obj with card = secret_sentinel_card })
      | Zone.Battlefield _ | Zone.Graveyard _ | Zone.Exile _ | Zone.Command _ | Zone.Stack
        ->
        let is_controller =
          match viewer with
          | Viewer.Seat s -> s = obj.controller
          | Viewer.Spectator -> false
        in
        if obj.face_down
           && (not is_controller)
           && not (Table_object.is_revealed_to obj viewer)
        then (
          incr face_down_mutated;
          { obj with card = secret_sentinel_card })
        else obj)
  in
  ( { state with objects }
  , { library = !lib_mutated; hand = !hand_mutated; face_down = !face_down_mutated } )
;;

let hidden_info_trace_generator : Trace.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind seed = Int.gen_incl 1 100_000 in
  let%bind num_players = Int.gen_incl 2 5 in
  let%bind deck_steps =
    List.init num_players ~f:(fun seat ->
      let%map variant = Int.gen_incl 0 2 in
      { Step_choice.actor_pick = seat
      ; action = Load_deck { shuffle_and_draw_opening = true; variant }
      })
    |> Quickcheck.Generator.all
  in
  let hidden_step_gen : Step_choice.t Quickcheck.Generator.t =
    let idx_gen = Int.gen_incl 0 8 in
    let seat_gen = Int.gen_incl 0 (num_players - 1) in
    let%bind actor_pick = seat_gen in
    let%map action =
      Quickcheck.Generator.weighted_union
        [ ( 3.0
          , let%map obj_pick = idx_gen
            and dest_zone =
              Quickcheck.Generator.of_list [ Zone_pick.Battlefield; Zone_pick.Exile ]
            in
            Action_spec.Move_object
              { source_bucket = 0
              ; obj_pick
              ; dest_zone
              ; dest_seat_pick = actor_pick
              ; face_down = Some true
              } )
        ; ( 2.5
          , let%map obj_pick = idx_gen
            and dest_zone =
              Quickcheck.Generator.of_list
                [ Zone_pick.Battlefield; Zone_pick.Graveyard; Zone_pick.Exile ]
            in
            Action_spec.Move_object
              { source_bucket = 0
              ; obj_pick
              ; dest_zone
              ; dest_seat_pick = actor_pick
              ; face_down = Some false
              } )
        ; ( 2.5
          , let%map obj_pick = idx_gen
            and face_down = Bool.quickcheck_generator in
            Action_spec.Set_face_down { obj_pick; face_down; prefer_public = true } )
        ; ( 2.5
          , let%map obj_pick = idx_gen
            and count = Int.gen_incl 1 2
            and audience = Audience_pick.quickcheck_generator in
            Action_spec.Reveal_objects { obj_pick; count; audience } )
        ; ( 1.5
          , let%map audience = Audience_pick.quickcheck_generator in
            Action_spec.Reveal_hand { audience } )
        ; ( 1.5
          , let%map obj_pick = idx_gen in
            Action_spec.Hide_reveal { obj_pick } )
        ; ( 2.0
          , let%map count = Int.gen_incl 1 3 in
            Action_spec.Look_top_library { count } )
        ; 1.0, return Action_spec.Search_library
        ; 1.0, return Action_spec.Close_library_view
        ; ( 1.5
          , let%map count = Int.gen_incl 1 2 in
            Action_spec.Draw { target_seat_pick = actor_pick; count } )
        ; ( 1.5
          , let%map obj_pick = idx_gen
            and target_pick = Option.quickcheck_generator idx_gen in
            Action_spec.Cast { obj_pick; target_pick } )
        ; ( 1.5
          , let%map obj_pick = idx_gen
            and new_controller_pick = seat_gen in
            Action_spec.Change_controller { obj_pick; new_controller_pick } )
        ]
    in
    { Step_choice.actor_pick; action }
  in
  let%map mid_steps = Quickcheck.Generator.list_with_length 20 hidden_step_gen in
  { Trace.seed; num_players; steps = deck_steps @ mid_steps }
;;

let replay_final_state (trace : Trace.t) : State.t =
  let hist =
    List.fold trace.steps ~init:(initial_history trace) ~f:(fun h step ->
      let resolved = synthesize_step (History.state h) step in
      match execute_resolved h resolved with
      | Ok (h', _logs) -> h'
      | Error _ -> h)
  in
  History.state hist
;;

let%expect_test "property 2: hidden-information non-interference firewall \
                 (View.for_viewer & View.for_viewer_interned)"
  =
  let total_lib_mutated = ref 0 in
  let total_hand_mutated = ref 0 in
  let total_face_down_mutated = ref 0 in
  Quickcheck.test
    ~trials:100
    ~shrinker:Trace.shrinker
    ~sexp_of:[%sexp_of: Trace.t]
    hidden_info_trace_generator
    ~f:(fun trace ->
      let state = replay_final_state trace in
      State.invariant state;
      List.iter [ Viewer.Spectator; Viewer.Seat 0 ] ~f:(fun viewer ->
        let mutated_state, counts = mutate_hidden_objects state ~viewer in
        total_lib_mutated := !total_lib_mutated + counts.library;
        total_hand_mutated := !total_hand_mutated + counts.hand;
        total_face_down_mutated := !total_face_down_mutated + counts.face_down;
        (* 1. Hydrated View.for_viewer must be byte-for-byte / structurally identical. *)
        let view_orig = View.for_viewer state viewer in
        let view_mut = View.for_viewer mutated_state viewer in
        if not (View.equal view_orig view_mut)
        then
          raise_s
            [%message
              "View.for_viewer leaked hidden card identity!"
                (viewer : Viewer.t)
                (view_orig : View.t)
                (view_mut : View.t)];
        (* 2. Interned View.for_viewer_interned must be identical AND never leak sentinel
           into Card_catalog_entry.t list. *)
        let catalog_orig = View.Card_catalog.create () in
        let catalog_mut = View.Card_catalog.create () in
        let view_i_orig, entries_orig =
          View.for_viewer_interned ~catalog:catalog_orig state viewer
        in
        let view_i_mut, entries_mut =
          View.for_viewer_interned ~catalog:catalog_mut mutated_state viewer
        in
        if not (View.equal view_i_orig view_i_mut)
        then
          raise_s
            [%message
              "View.for_viewer_interned view leaked hidden card identity!"
                (viewer : Viewer.t)
                (view_i_orig : View.t)
                (view_i_mut : View.t)];
        if not (List.equal Card_catalog_entry.equal entries_orig entries_mut)
        then
          raise_s
            [%message
              "View.for_viewer_interned catalog entries differed under hidden mutation!"
                (viewer : Viewer.t)
                (entries_orig : Card_catalog_entry.t list)
                (entries_mut : Card_catalog_entry.t list)];
        if List.exists entries_mut ~f:(fun (e : Card_catalog_entry.t) ->
             String.equal e.card.name secret_sentinel_name)
        then
          raise_s
            [%message
              "Secret sentinel leaked into interned Card_catalog_entry list!"
                (viewer : Viewer.t)
                (entries_mut : Card_catalog_entry.t list)];
        let serialized_view = View.yojson_of_t view_mut |> Yojson.Safe.to_string in
        if String.is_substring serialized_view ~substring:secret_sentinel_name
        then
          raise_s
            [%message
              "Secret sentinel leaked into serialized View JSON!"
                (viewer : Viewer.t)
                (view_mut : View.t)]));
  assert (!total_lib_mutated > 1000);
  assert (!total_hand_mutated > 500);
  assert (!total_face_down_mutated > 100);
  print_endline
    "property 2 passed: 100 mid-game states, zero hidden-info leaks (library + hand + \
     face-down)";
  [%expect
    {| property 2 passed: 100 mid-game states, zero hidden-info leaks (library + hand + face-down) |}]
;;

(* ============================================================================ Property
   3: Shrinker verification test — deterministically minimizes a 20-step trace triggering
   a synthetic multi-step causal predicate down to the minimal 3-4 causal steps.
   ============================================================================ *)

let is_creature_on_battlefield (o : Table_object.t) =
  is_battlefield o && String.is_substring o.card.type_line ~substring:"Creature"
;;

(** Synthetic failing predicate: "a creature on the battlefield becomes attached to
    another permanent and then changes controller". *)
let triggers_attached_creature_controller_change (trace : Trace.t) : bool =
  let hist = ref (initial_history trace) in
  let attached_creature_controller = Int.Table.create () in
  let triggered = ref false in
  List.iter trace.steps ~f:(fun step ->
    if not !triggered
    then (
      let resolved = synthesize_step (History.state !hist) step in
      (match execute_resolved !hist resolved with
       | Ok (h', _logs) -> hist := h'
       | Error _ -> ());
      let s = History.state !hist in
      List.iter s.objects ~f:(fun obj ->
        if is_creature_on_battlefield obj && Option.is_some obj.attached_to
        then (
          match Hashtbl.find attached_creature_controller obj.id with
          | None ->
            Hashtbl.set attached_creature_controller ~key:obj.id ~data:obj.controller
          | Some prev_controller ->
            if obj.controller <> prev_controller then triggered := true))));
  !triggered
;;

let minimize_trace ~fails (trace : Trace.t) : Trace.t * int =
  let rec loop current iterations =
    match Sequence.find (Quickcheck.Shrinker.shrink Trace.shrinker current) ~f:fails with
    | Some smaller -> loop smaller (iterations + 1)
    | None -> current, iterations
  in
  loop trace 0
;;

let%expect_test "property 3: Trace.shrinker deterministically minimizes 20-step failing \
                 traces"
  =
  let noise_step actor_pick action = { Step_choice.actor_pick; action } in
  let causal_4_trace : Trace.t =
    { seed = 42
    ; num_players = 3
    ; steps =
        [ noise_step 0 Pass_priority
        ; noise_step 1 (Adjust_life { seat_pick = 1; delta = -2 })
        ; noise_step 2 (Set_auto_pass { mode = Auto_pass.Until_end_of_turn })
        ; (* Causal 1: create creature A on battlefield *)
          noise_step 0 (Create_token { token_kind = 0; count = 1 })
        ; noise_step 1 Next_step
        ; noise_step 2 (Look_top_library { count = 2 })
        ; noise_step 2 Close_library_view
        ; noise_step 1 (Draw { target_seat_pick = 1; count = 1 })
        ; (* Causal 2: create creature B on battlefield *)
          noise_step 0 (Create_token { token_kind = 2; count = 1 })
        ; noise_step 1 (Shuffle { target_seat_pick = 1 })
        ; noise_step 2 (Set_step { step = Step.Second_main })
        ; noise_step 0 Clear_arrows
        ; (* Causal 3: attach creature A (idx 0) to creature B (idx 1) *)
          noise_step 0 (Attach { obj_pick = 0; target_pick = 0; self_or_cycle = false })
        ; noise_step 1 Reopen_priority
        ; noise_step 2 (Adjust_life { seat_pick = 2; delta = 3 })
        ; noise_step 0 (Tap_or_untap { obj_pick = 0; tap = true })
        ; (* Causal 4: change controller of attached creature A to seat 1 *)
          noise_step 0 (Change_controller { obj_pick = 0; new_controller_pick = 1 })
        ; noise_step 1 End_turn
        ; noise_step 2 (Adversarial_edge { kind = 0; seat_pick = 0; obj_pick = 0 })
        ; noise_step 0 (Reveal_hand { audience = Everyone })
        ]
    }
  in
  assert (List.length causal_4_trace.steps = 20);
  assert (triggers_attached_creature_controller_change causal_4_trace);
  let shrunk_4, iters_4 =
    minimize_trace ~fails:triggers_attached_creature_controller_change causal_4_trace
  in
  assert (triggers_attached_creature_controller_change shrunk_4);
  assert (List.length shrunk_4.steps = 4);
  printf
    "case_4: initial=%d -> shrunk=%d (iterations=%d) actions=[%s]\n"
    (List.length causal_4_trace.steps)
    (List.length shrunk_4.steps)
    iters_4
    (List.map shrunk_4.steps ~f:(fun s -> Action_spec.short_name s.action)
     |> String.concat ~sep:"; ");
  (* Second 20-step trace where a single count=2 token creation yields a 3-step minimum. *)
  let causal_3_trace : Trace.t =
    { seed = 99
    ; num_players = 2
    ; steps =
        [ noise_step 0 Pass_priority
        ; noise_step 1 (Adjust_life { seat_pick = 0; delta = -1 })
        ; noise_step 0 Next_step
        ; noise_step 1 (Shuffle { target_seat_pick = 1 })
        ; (* Causal 1: create 2 Goblin creatures on battlefield *)
          noise_step 0 (Create_token { token_kind = 0; count = 2 })
        ; noise_step 1 (Look_top_library { count = 3 })
        ; noise_step 1 Close_library_view
        ; noise_step 0 Clear_arrows
        ; noise_step 1 (Set_auto_pass { mode = Auto_pass.Until_stack_changes })
        ; noise_step 0 (Set_step { step = Step.First_main })
        ; (* Causal 2: attach first Goblin to second Goblin *)
          noise_step 0 (Attach { obj_pick = 0; target_pick = 0; self_or_cycle = false })
        ; noise_step 1 Reopen_priority
        ; noise_step 0 (Adjust_counter { obj_pick = 0; delta = 1 })
        ; noise_step 1 (Adversarial_edge { kind = 3; seat_pick = 1; obj_pick = 0 })
        ; noise_step 0 (Tap_or_untap { obj_pick = 1; tap = true })
        ; (* Causal 3: change controller of attached Goblin to seat 1 *)
          noise_step 0 (Change_controller { obj_pick = 0; new_controller_pick = 1 })
        ; noise_step 1 End_turn
        ; noise_step 0 (Reveal_hand { audience = Everyone })
        ; noise_step 1 Pass_priority
        ; noise_step 0 (Adjust_life { seat_pick = 1; delta = 4 })
        ]
    }
  in
  assert (List.length causal_3_trace.steps = 20);
  assert (triggers_attached_creature_controller_change causal_3_trace);
  let shrunk_3, iters_3 =
    minimize_trace ~fails:triggers_attached_creature_controller_change causal_3_trace
  in
  assert (triggers_attached_creature_controller_change shrunk_3);
  assert (List.length shrunk_3.steps = 3);
  printf
    "case_3: initial=%d -> shrunk=%d (iterations=%d) actions=[%s]\n"
    (List.length causal_3_trace.steps)
    (List.length shrunk_3.steps)
    iters_3
    (List.map shrunk_3.steps ~f:(fun s -> Action_spec.short_name s.action)
     |> String.concat ~sep:"; ");
  (* Verify our random Trace.quickcheck_generator can naturally generate traces with
     attached permanents on the battlefield. *)
  Quickcheck.test_can_generate ~trials:200 Trace.quickcheck_generator ~f:(fun trace ->
    let final_state = replay_final_state trace in
    List.exists final_state.objects ~f:(fun o ->
      is_battlefield o && Option.is_some o.attached_to));
  print_endline "generator_can_produce_attachments: ok";
  [%expect
    {|
    case_4: initial=20 -> shrunk=4 (iterations=14) actions=[Create_token; Create_token; Attach; Change_controller]
    case_3: initial=20 -> shrunk=3 (iterations=12) actions=[Create_token; Attach; Change_controller]
    generator_can_produce_attachments: ok
    |}]
;;

let%test_unit "manual Chat advances only the log counter and leaves every projection \
               unchanged"
  =
  Quickcheck.test
    ~trials:100
    ~shrinker:Trace.shrinker
    ~sexp_of:[%sexp_of: Trace.t]
    Trace.quickcheck_generator
    ~f:(fun trace ->
      let before = replay_final_state trace in
      let after, _, _ =
        State.apply_with_events before ~actor:0 (Chat { message = "Passing priority" })
        |> Or_error.ok_exn
      in
      assert (State.equal after { before with next_log_id = before.next_log_id + 1 });
      let viewers =
        Viewer.Spectator :: List.map before.players ~f:(fun p -> Viewer.Seat p.seat)
      in
      List.iter viewers ~f:(fun viewer ->
        let catalog = View.Card_catalog.create () in
        let project state = View.for_viewer_interned ~catalog state viewer in
        let view, cards = project before in
        let next_view, next_cards = project after in
        assert (View.equal view next_view);
        assert (List.equal Card_catalog_entry.equal cards next_cards)))
;;
