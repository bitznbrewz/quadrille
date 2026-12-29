open! Core
open Quadrille_protocol
open Cr_types
include Cr_dsl_types

let all_card_defs : Card_def.t list =
  List.concat
    [ Cr_cards_permanents.defs
    ; Cr_cards_creatures.defs
    ; Cr_cards_spells.defs
    ; Cr_cards_guilds.defs
    ; Cr_cards_investigation.defs
    ; Cr_cards_spellcraft.defs
    ; Cr_cards_circus.defs
    ; Cr_cards_clash.defs
    ]
;;

let curly_apostrophe_pattern = String.Search_pattern.create "\xe2\x80\x99"
let double_slash_pattern = String.Search_pattern.create "//"

let normalize_name (name : string) : string =
  let name =
    if String.contains name '\xe2'
    then String.Search_pattern.replace_all curly_apostrophe_pattern ~in_:name ~with_:"'"
    else name
  in
  let stripped = String.strip name in
  String.lowercase stripped
;;

let front_face_name (name : string) : string =
  if not (String.contains name '/')
  then String.strip name
  else (
    match String.Search_pattern.index double_slash_pattern ~in_:name with
    | Some idx -> String.prefix name idx |> String.strip
    | None -> String.strip name)
;;

let normalize_extra_defs (defs : Card_def.t String.Map.t) : Card_def.t String.Map.t =
  let entries = Map.to_alist ~key_order:`Increasing defs in
  (* Insert front-face aliases first, then exact normalized keys so exact matches win *)
  let with_front =
    List.fold entries ~init:String.Map.empty ~f:(fun acc (k, def) ->
      let fk = normalize_name (front_face_name k) in
      let fd = normalize_name (front_face_name def.Card_def.name) in
      let acc = if String.is_empty fk then acc else Map.set acc ~key:fk ~data:def in
      if String.is_empty fd then acc else Map.set acc ~key:fd ~data:def)
  in
  List.fold entries ~init:with_front ~f:(fun acc (k, def) ->
    let nk = normalize_name k in
    let nd = normalize_name def.Card_def.name in
    let acc = if String.is_empty nk then acc else Map.set acc ~key:nk ~data:def in
    if String.is_empty nd then acc else Map.set acc ~key:nd ~data:def)
;;

let exact_registry, lookup_exact_registry, normalized_registry, front_face_registry, modal_land_registry, registered_names =
  let n = List.length all_card_defs in
  let exact = String.Table.create ~size:(n * 2) () in
  let lookup_exact = String.Table.create ~size:(n * 2) () in
  let norm = String.Table.create ~size:(n * 2) () in
  let front = String.Table.create ~size:(n * 2) () in
  let modal_lands = String.Table.create ~size:64 () in
  List.iter all_card_defs ~f:(fun d ->
    Hashtbl.add_exn exact ~key:d.name ~data:d;
    Hashtbl.add_exn lookup_exact ~key:d.name ~data:(Card_def.with_spell_subtypes d);
    Hashtbl.add_exn norm ~key:(normalize_name d.name) ~data:d;
    let ff = normalize_name (front_face_name d.name) in
    if not (Hashtbl.mem front ff) then Hashtbl.set front ~key:ff ~data:d;
    match d.faces with
    | Face_def.Modal_land lf ->
      Hashtbl.set modal_lands ~key:(normalize_name lf.name) ~data:lf
    | Single | Transforming _ | Split _ | Modal_spell _ | Adventure _ | Prepare _
    | Disguisable _ -> ());
  let names =
    List.map all_card_defs ~f:(fun d -> d.name) |> List.sort ~compare:String.compare
  in
  exact, lookup_exact, norm, front, modal_lands, names
;;

let lookup_builtin_by_name (name : string) : Card_def.t option =
  match Hashtbl.find exact_registry name with
  | Some _ as hit -> hit
  | None ->
    let norm = normalize_name name in
    (match Hashtbl.find normalized_registry norm with
     | Some _ as hit -> hit
     | None ->
       if String.contains name '/'
       then (
         let norm_front = normalize_name (front_face_name name) in
         match Hashtbl.find normalized_registry norm_front with
         | Some _ as hit -> hit
         | None -> Hashtbl.find front_face_registry norm_front)
       else Hashtbl.find front_face_registry norm)
;;

let lookup_in_extra (extra_defs : Card_def.t String.Map.t) (name : string)
  : Card_def.t option
  =
  if Map.is_empty extra_defs
  then None
  else (
    let norm = normalize_name name in
    match Map.find extra_defs norm with
    | Some _ as hit -> hit
    | None ->
      (match Map.find extra_defs name with
       | Some _ as hit -> hit
       | None ->
         if not (String.contains name '/')
         then (
           let stripped = String.strip name in
           if String.equal stripped name then None else Map.find extra_defs stripped)
         else (
           let front = front_face_name name in
           let norm_front = normalize_name front in
           match Map.find extra_defs norm_front with
           | Some _ as hit -> hit
           | None -> Map.find extra_defs front)))
;;

let legacy_pre_track_b_map : Card_def.t String.Map.t Lazy.t =
  lazy
    (let patch name ~f acc =
       match lookup_builtin_by_name name with
       | None -> acc
       | Some def -> Map.set acc ~key:(normalize_name name) ~data:(f def)
     in
     String.Map.empty
     |> patch "Exemplar of Light" ~f:(fun def ->
          { def with
            triggers =
              List.map def.triggers ~f:(fun tr ->
                match tr.event with
                | Trigger_event.Counter_added (Self, Some Plus_one) ->
                  { tr with event = Trigger_event.Counter_added (Self, None) }
                | _ -> tr)
          })
     |> patch "Kambal, Consul of Allocation" ~f:(fun def ->
          { def with
            triggers =
              List.map def.triggers ~f:(fun tr ->
                match tr.body with
                | Effect.Core
                    (Core_effect.Sequence
                       [ Core_effect.Lose_life (Each Affected_player, Const 2)
                       ; Core_effect.Gain_life (Controller, Const 2)
                       ]) ->
                  { tr with
                    body =
                      Effect.Core
                        (Core_effect.Sequence
                           [ Core_effect.Lose_life (Each Affected_player, Const 2)
                           ; Core_effect.Gain_life (Controller, Previous_count)
                           ])
                  }
                | _ -> tr)
          })
     |> patch "The Council of Four" ~f:(fun def ->
          { def with
            triggers =
              List.map def.triggers ~f:(fun tr ->
                match tr.event with
                | Trigger_event.Cast_spell
                    ({ caster = Active_player; nth_this_turn = Some 2; _ } as cs) ->
                  { tr with event = Trigger_event.Cast_spell { cs with caster = Any } }
                | _ -> tr)
          })
     |> patch "Sink into Stupor" ~f:(fun def ->
          { def with
            spell =
              (match def.spell with
               | Spell.Resolve
                   (Effect.Core
                      (Core_effect.Move_object
                         (Bounce
                            (`Spell_or_permanent (Controlled_by Opponent, perm_filter)))))
                 ->
                 Spell.Resolve
                   (Effect.Core
                      (Core_effect.Move_object
                         (Bounce (`Spell_or_permanent (Any, perm_filter)))))
               | other -> other)
          }))
;;

let lookup_by_name ?(legacy_pre_track_b = false) ?extra_defs (name : string)
  : Card_def.t option
  =
  let legacy_hit =
    if legacy_pre_track_b
    then lookup_in_extra (Lazy.force legacy_pre_track_b_map) name
    else None
  in
  match legacy_hit with
  | Some _ as hit -> hit
  | None ->
    (match lookup_builtin_by_name name with
     | Some _ as hit -> hit
     | None ->
       (match extra_defs with
        | None -> None
        | Some extra -> lookup_in_extra extra name))
;;

let lookup_modal_land_face (name : string) : Face_def.land_face option =
  Hashtbl.find modal_land_registry (normalize_name name)
;;

let uses_wishboard name =
  let rec uses (body : Core_effect.t) =
    match body with
    | Choose_cards { from_zone = `Wishboard; _ } -> true
    | Sequence bodies -> List.exists bodies ~f:uses
    | May body -> uses body
    | Choose_in_turn { choices = modes; _ } | Modal { modes; _ } ->
      List.exists modes ~f:(fun (_, body) -> uses body)
    | If { then_; else_; _ } -> uses then_ || uses else_
    | _ -> false
  in
  match lookup_by_name name with
  | Some { spell = Resolve (Core body); _ } -> uses body
  | _ -> false
;;

let has_builtin (name : string) : bool = Option.is_some (lookup_builtin_by_name name)

let has_compiled ?extra_defs (name : string) : bool =
  match lookup_by_name ?extra_defs name with
  | Some def -> not (Coverage_tier.is_fallback def.coverage)
  | None -> false
;;

let registered_card_names () = registered_names

let inferred_def (oracle : Card.Oracle_card.t) : Card_def.t =
  match oracle.effect_spec with
  | Basic_or_dual_land cols ->
    let mana_abilities =
      if List.is_empty cols
      then [ Mana_ability_spec.Colorless { amount = 1; self_damage = 0 } ]
      else [ Simple_colors cols ]
    in
    base_def ~coverage:Fallback oracle.name ~mana_abilities
  | Mana_rock { produces; amount } ->
    let mana_abilities =
      if List.is_empty produces
      then [ Mana_ability_spec.Colorless { amount; self_damage = 0 } ]
      else if amount = 1
      then [ Simple_colors produces ]
      else [ Colorless { amount; self_damage = 0 } ]
    in
    base_def ~coverage:Fallback oracle.name ~mana_abilities
  | Vanilla_creature -> base_def ~coverage:Fallback oracle.name
  | Etb_draw n ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:
        [ trig
            ~label:(oracle.name ^ " ETB draw")
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const n)))
        ]
  | Etb_damage_each_opponent dmg ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:
        [ trig
            ~label:(oracle.name ^ " ETB damage")
            (Trigger_event.enters Self)
            (Core (damage_each ~players:(Each Opponent) (Const dmg)))
        ]
  | Etb_destroy_target_creature ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:
        [ trig
            ~label:(oracle.name ^ " ETB destroy")
            (Trigger_event.enters Self)
            (Core (destroy (`Creature (Object_filter.Controlled_by Opponent))))
        ]
  | Draw_cards n -> base_def ~coverage:Fallback oracle.name ~spell:(resolves (Draw (Controller, Const n)))
  | Direct_damage { amount; can_target_player } ->
    let target =
      if can_target_player
      then `Damageable (Player_rel.Any, Object_filter.Any)
      else `Creature (Object_filter.Controlled_by Opponent)
    in
    base_def ~coverage:Fallback oracle.name ~spell:(resolves (Deal_damage (Target target, Const amount)))
  | Destroy_target_permanent { nonland_only; creatures_only } ->
    let target =
      if creatures_only
      then `Creature (Object_filter.Controlled_by Opponent)
      else if nonland_only
      then `Permanent (Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ])
      else `Permanent Object_filter.Any
    in
    base_def ~coverage:Fallback oracle.name ~spell:(resolves (destroy target))
  | Board_wipe_creatures ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:(resolves (move_matching (Has_type Creature) (Destroy { cant_regenerate = false })))
  | Counter_target_spell { noncreature_only } ->
    let target =
      if noncreature_only
      then `Spell (Object_filter.Not (Has_type Creature))
      else `Spell Object_filter.Any
    in
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:(resolves (Counter_spell { target; unless_pay = None }))
  | Gain_life n ->
    base_def ~coverage:Fallback oracle.name ~spell:(resolves (Gain_life (Controller, Const n)))
  | Pump_all_own_creatures { power; toughness } ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:
        (resolves
           (this_turn
              (Matching (And [ Has_type Creature; Controlled_by You ]))
              [ Modify_pt (Const power, Const toughness) ]))
  | External -> base_def ~coverage:Fallback oracle.name
;;

let fallback_def oracle =
  let def = inferred_def oracle in
  match Partner_abilities.partner_with oracle with
  | None -> def
  | Some name -> { def with triggers = partner_with name :: def.triggers }
;;

(* Alternate faces and generated objects are not independent deck cards. *)
let other_spell_definition (def : Card_def.t) =
  Option.map (Face_def.back_spell def.faces) ~f:(fun side ->
    base_def ~coverage:def.coverage ~mana_cost_override:side.mana_cost
      ~subtypes:side.subtypes ~extra_keywords:side.extra_keywords
      ~spell:side.spell ~activated:side.activated ~additional_costs:side.additional_costs side.name
    |> Card_def.with_spell_subtypes)
;;

let companion_faces_table =
  let other (def : Card_def.t) =
    match def.faces with
    | Transforming back -> Some (Card_def.transformed_side ~coverage:def.coverage back)
    | _ -> other_spell_definition def
  in
  let faces =
    base_def ~coverage:Full Face_def.face_down.oracle.name ~extra_keywords:[ Ward 2 ]
    :: List.filter_map all_card_defs ~f:other
  in
  let tbl = String.Table.create ~size:(List.length faces * 2) () in
  List.iter faces ~f:(fun def ->
    if not (Hashtbl.mem tbl def.name) then Hashtbl.set tbl ~key:def.name ~data:def);
  tbl
;;

module Resolution = struct
  type t =
    | Builtin of Card_def.t
    | Compiled of Card_def.t
    | Fallback of Card_def.t
end

let resolve ?extra_defs (oracle : Card.Oracle_card.t) : Resolution.t =
  match lookup_builtin_by_name oracle.name with
  | Some def -> Builtin def
  | None ->
    (match Option.bind extra_defs ~f:(fun defs -> lookup_in_extra defs oracle.name) with
     | Some def when not (Coverage_tier.is_fallback def.coverage) -> Compiled def
     | Some def -> Fallback def
     | None -> Fallback (fallback_def oracle))
;;

(* Domain-local two-generation memoization for non-exact-builtin lookups with empty
   [extra_defs] and standard rules. [lookup] is a pure function of
   [(name, oracle_text, effect_spec)]; these tables are domain-local and never iterated,
   so generational rotation preserves thread safety and strict determinism without
   whole-cache thrashing. *)
type fallback_cache_entry =
  { cached_text : string
  ; cached_spec : Card.Effect_spec.t
  ; cached_def : Card_def.t
  }

type fallback_cache =
  { mutable curr : fallback_cache_entry String.Table.t
  ; mutable prev : fallback_cache_entry String.Table.t
  }

let default_lookup_cache_gen_limit = 2048

let make_fallback_cache () =
  { curr = String.Table.create ~size:256 ()
  ; prev = String.Table.create ~size:16 ()
  }
;;

(* Each domain constructs its own fresh, unshared [fallback_cache] (no [split_from_parent]),
   so accesses via [DLS.get] are strictly domain-local and race-free. *)
let default_lookup_cache_key : fallback_cache Stdlib.Domain.DLS.key =
  (Stdlib.Domain.DLS.new_key [@alert "-unsafe_multidomain"]) make_fallback_cache
;;

let entry_matches (oracle : Card.Oracle_card.t) (entry : fallback_cache_entry) =
  (phys_equal oracle.oracle_text entry.cached_text
   || String.equal oracle.oracle_text entry.cached_text)
  && (phys_equal oracle.effect_spec entry.cached_spec
      || Card.Effect_spec.equal oracle.effect_spec entry.cached_spec)
;;

let lookup_default_uncached (oracle : Card.Oracle_card.t) =
  match lookup_builtin_by_name oracle.name with
  | Some def -> Card_def.with_spell_subtypes def
  | None ->
    (match Hashtbl.find companion_faces_table oracle.name with
     | Some def -> def
     | None -> fallback_def oracle)
;;

let lookup_default (oracle : Card.Oracle_card.t) =
  match Hashtbl.find lookup_exact_registry oracle.name with
  | Some def -> def
  | None ->
    let cache =
      (Stdlib.Domain.DLS.get [@alert "-unsafe_multidomain"]) default_lookup_cache_key
    in
    (match Hashtbl.find cache.curr oracle.name with
     | Some entry when entry_matches oracle entry -> entry.cached_def
     | _ ->
       (match Hashtbl.find cache.prev oracle.name with
        | Some entry when entry_matches oracle entry ->
          if (not (Hashtbl.mem cache.curr oracle.name))
             && Hashtbl.length cache.curr >= default_lookup_cache_gen_limit
          then (
            cache.prev <- cache.curr;
            cache.curr <- String.Table.create ~size:256 ());
          Hashtbl.set cache.curr ~key:oracle.name ~data:entry;
          entry.cached_def
        | _ ->
          let def = lookup_default_uncached oracle in
          if (not (Hashtbl.mem cache.curr oracle.name))
             && Hashtbl.length cache.curr >= default_lookup_cache_gen_limit
          then (
            cache.prev <- cache.curr;
            cache.curr <- String.Table.create ~size:256 ());
          Hashtbl.set
            cache.curr
            ~key:oracle.name
            ~data:
              { cached_text = oracle.oracle_text
              ; cached_spec = oracle.effect_spec
              ; cached_def = def
              };
          def))
;;

(* Gameplay also looks up generated objects and alternate faces. These are
   deliberately not registered as independent cards for deck admission. *)
let lookup ?(legacy_pre_track_b = false) ?extra_defs (oracle : Card.Oracle_card.t) =
  if (not legacy_pre_track_b)
     && (match extra_defs with None -> true | Some defs -> Map.is_empty defs)
  then lookup_default oracle
  else (
    let hit =
      if legacy_pre_track_b
      then lookup_in_extra (Lazy.force legacy_pre_track_b_map) oracle.name
      else None
    in
    match hit with
    | Some def -> Card_def.with_spell_subtypes def
    | None ->
      (match lookup_builtin_by_name oracle.name with
       | Some def -> Card_def.with_spell_subtypes def
       | None ->
         (match extra_defs with
          | Some defs when not (Map.is_empty defs) ->
            (match lookup_in_extra defs oracle.name with
             | Some def -> Card_def.with_spell_subtypes def
             | None ->
               (match Hashtbl.find companion_faces_table oracle.name with
                | Some def -> def
                | None ->
                  let compiled_face =
                    List.find_map (Map.data defs) ~f:(fun def ->
                      match Face_def.back_spell def.Card_def.faces with
                      | Some side when String.equal side.name oracle.name ->
                        other_spell_definition def
                      | None | Some _ -> None)
                  in
                  Option.value_or_thunk compiled_face ~default:(fun () -> fallback_def oracle)))
          | None | Some _ ->
            (match Hashtbl.find companion_faces_table oracle.name with
             | Some def -> def
             | None -> fallback_def oracle))))
;;

let rules_for_face ?(legacy_pre_track_b = false) ~extra_defs face =
  let module Printed = Printed_characteristics.For_layers_and_view in
  match Printed.reverse_of face, Printed.token_text face with
  | Some front, _ ->
    (match lookup_by_name ~legacy_pre_track_b ~extra_defs front with
     | Some { faces = Transforming back; coverage; _ } -> Card_def.transformed_side ~coverage back
     | _ -> invalid_arg "Missing rules for the front of a transformed card")
  | None, None -> lookup ~legacy_pre_track_b ~extra_defs (Printed.to_oracle face)
  | None, Some (keywords, abilities) ->
    let def =
      base_def
        ~coverage:Full
        (Printed_characteristics.name face)
        ~extra_keywords:keywords
        ~subtypes:(Option.value (Printed.subtypes face) ~default:[])
    in
    List.fold_right abilities ~init:def ~f:(fun ability (def : Card_def.t) ->
      match ability with
      | Token_ability.Sacrifice_for_mana symbol ->
        let pip = match symbol with Colorless -> "C" | Color c -> Card.Color.to_symbol c in
        let ability =
          act
            ~label:(sprintf "Sacrifice: Add {%s}" pip)
            ~cost:{ Activation_cost.empty with sacrifice_self = true }
            (Core (Add_mana { mana = Fixed symbol; amount = Const 1; retention = Until_step_end }))
        in
        { def with activated = ability :: def.activated }
      | Token_ability.Treasure_mana -> { def with mana_abilities = Treasure_sac :: def.mana_abilities }
      | Continuous_grant grant -> { def with statics = Continuous_grant grant :: def.statics }
      | Clue_draw | Blood_filter ->
        let ability = sacrifice_draw ~blood:(Token_ability.equal ability Blood_filter) in
        { def with activated = ability :: def.activated }
      | Triggered (event, instruction) ->
        let event = match event with
          | `Dies -> Trigger_event.Dies Self
          | `Attacks -> Trigger_event.attacks ~attacker:Self ()
          | `Cast filter -> Trigger_event.cast filter
        in
        let label, body = match instruction with
          | `Gain_life n -> "Gain life", Core_effect.Gain_life (Controller, Const n)
          | `Damage_opponents n -> "Damage each opponent", damage_each ~players:(Each Opponent) (Const n)
        in
        { def with triggers = trig ~label event (Core body) :: def.triggers }
      | Search_land { mana; filter; tapped } ->
        let cost = { Activation_cost.empty with mana; tap_self = true; sacrifice_self = true } in
        let search = search_and_reveal ~tapped ~to_zone:Battlefield (And [ Has_type Land; filter ]) in
        { def with activated = act ~cost ~label:"Search for a land" (Core search) :: def.activated }
      | Dies_create token ->
        let spec = Token_spec.predefined token in
        let ability =
          trig ~label:("Create " ^ spec.name) (Dies Self) (Core (create_token spec))
        in
        { def with triggers = ability :: def.triggers }
      | Food_life ->
        let ability =
          act
            ~label:"Sacrifice Food to gain 3 life"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (Gain_life (Controller, Const 3)))
        in
        { def with activated = ability :: def.activated })
;;

module Coverage_report = struct
  type t =
    { total_cards : int
    ; unique_cards : int
    ; full_cards : int
    ; partial_cards : int
    ; fallback_cards : int
    ; unique_full : int
    ; unique_partial : int
    ; unique_fallback : int
    ; partial_entries : (string * string) list
    ; fallback_names : string list
    }
  [@@deriving sexp]

  let compute ?extra_defs (decks : (Seat.t * Deck.t) list) =
    let extra_defs = Option.map extra_defs ~f:normalize_extra_defs in
    let all_cards =
      List.concat_map decks ~f:(fun (_, deck) -> Deck.cards deck)
    in
    let total_cards = List.length all_cards in
    let full_cards = ref 0 in
    let partial_cards = ref 0 in
    let fallback_cards = ref 0 in
    let unique_tbl = String.Table.create () in
    List.iter all_cards ~f:(fun oracle ->
      let def =
        match resolve ?extra_defs oracle with
        | Builtin d | Compiled d | Fallback d -> d
      in
      (match def.coverage with
       | Full -> incr full_cards
       | Partial _ -> incr partial_cards
       | Fallback -> incr fallback_cards);
      ignore (Hashtbl.add unique_tbl ~key:oracle.name ~data:def.coverage : [ `Duplicate | `Ok ]));
    let unique_full = ref 0 in
    let unique_partial = ref 0 in
    let unique_fallback = ref 0 in
    let partial_entries = ref [] in
    let fallback_names = ref [] in
    (* @deterministic-order-ok: accumulates counts and sorts partial_entries/fallback_names below *)
    Hashtbl.iteri unique_tbl ~f:(fun ~key:name ~data:tier ->
      match tier with
      | Full -> incr unique_full
      | Partial note ->
        incr unique_partial;
        partial_entries := (name, note) :: !partial_entries
      | Fallback ->
        incr unique_fallback;
        fallback_names := name :: !fallback_names);
    { total_cards
    ; unique_cards = Hashtbl.length unique_tbl
    ; full_cards = !full_cards
    ; partial_cards = !partial_cards
    ; fallback_cards = !fallback_cards
    ; unique_full = !unique_full
    ; unique_partial = !unique_partial
    ; unique_fallback = !unique_fallback
    ; partial_entries =
        List.sort !partial_entries ~compare:(fun (a, _) (b, _) -> String.compare a b)
    ; fallback_names = List.sort !fallback_names ~compare:String.compare
    }
  ;;

  let to_string t =
    let pct num denom =
      if denom = 0 then 0.0 else Float.of_int num /. Float.of_int denom *. 100.0
    in
    sprintf
      "Total cards: %d (Full: %d [%.1f%%], Partial: %d [%.1f%%], Fallback: %d) | Unique: %d (Full: %d [%.1f%%], Partial: %d [%.1f%%], Fallback: %d)"
      t.total_cards
      t.full_cards
      (pct t.full_cards t.total_cards)
      t.partial_cards
      (pct t.partial_cards t.total_cards)
      t.fallback_cards
      t.unique_cards
      t.unique_full
      (pct t.unique_full t.unique_cards)
      t.unique_partial
      (pct t.unique_partial t.unique_cards)
      t.unique_fallback
  ;;
end
