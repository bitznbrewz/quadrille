open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Types

module Reopen_snapshot = struct
  type t =
    { turn_number : int
    ; active_player : Seat.t
    ; step : Step.t
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

type t =
  { rng : Rng.t
  ; players : Player.t list
  ; objects : Table_object.t list
  ; stack : Stack_item.t list
  ; arrows : Arrow.t list
  ; turn_number : int
  ; active_player : Seat.t
  ; step : Step.t
  ; priority : Seat.t option
  ; passed_seats : Seat.t list
  ; reopen_snapshot : Reopen_snapshot.t option
  ; library_views : Library_view_spec.t list
  ; next_object_id : int
  ; next_stack_item_id : int
  ; next_log_id : int
  ; next_z_index : int [@yojson.default 1]
  }
[@@deriving sexp_of, compare, equal, yojson]

let sanitize_player_name ~seat raw =
  let cleaned =
    String.filter raw ~f:(fun c ->
      let code = Char.to_int c in
      code >= 32 && code <> 127)
    |> String.strip
  in
  if String.is_empty cleaned
  then Seat.to_string seat
  else String.prefix cleaned 32
;;

let create_empty ~seed =
  { rng = Rng.create ~seed
  ; players = []
  ; objects = []
  ; stack = []
  ; arrows = []
  ; turn_number = 1
  ; active_player = 0
  ; step = Step.First_main
  ; priority = None
  ; passed_seats = []
  ; reopen_snapshot = None
  ; library_views = []
  ; next_object_id = 1
  ; next_stack_item_id = 1
  ; next_log_id = 1
  ; next_z_index = 1
  }
;;

let add_player t ~name =
  let count = List.length t.players in
  if count >= Seat.max_seats
  then Or_error.errorf "Table is full (maximum %d seats)" Seat.max_seats
  else (
    let seat = count in
    let clean_name = sanitize_player_name ~seat name in
    let player = Player.create ~seat ~name:clean_name in
    let priority = if count = 0 then Some 0 else t.priority in
    Ok ({ t with players = t.players @ [ player ]; priority }, seat))
;;

let create ~seed ~player_names =
  let n = List.length player_names in
  if n < Seat.min_seats || n > Seat.max_seats
  then
    Or_error.errorf
      "Table requires between %d and %d players, got %d"
      Seat.min_seats
      Seat.max_seats
      n
  else
    List.fold_result
      player_names
      ~init:(create_empty ~seed)
      ~f:(fun acc name ->
        let open Result.Let_syntax in
        let%map acc', _seat = add_player acc ~name in
        acc')
;;

let rename_player t ~seat ~name =
  if seat < 0 || seat >= List.length t.players
  then Or_error.errorf "Invalid seat %d" seat
  else (
    let clean_name = sanitize_player_name ~seat name in
    let players =
      List.map t.players ~f:(fun p ->
        if p.seat = seat then { p with name = clean_name } else p)
    in
    Ok { t with players })
;;

let player_count t = List.length t.players
let valid_seat t seat = seat >= 0 && seat < player_count t
let find_player t seat = List.find t.players ~f:(fun p -> p.seat = seat)

let player_name t seat =
  match find_player t seat with
  | Some p -> p.name
  | None -> Seat.to_string seat
;;

let update_player t seat ~f =
  { t with
    players = List.map t.players ~f:(fun p -> if p.seat = seat then f p else p)
  }
;;

let update_all_players t ~f = { t with players = List.map t.players ~f }
let find_object t id = List.find t.objects ~f:(fun o -> o.id = id)

let objects_in_zone t zone =
  List.filter t.objects ~f:(fun o -> Zone.equal o.zone zone)
;;

let alloc_object_id t = t.next_object_id, { t with next_object_id = t.next_object_id + 1 }

let alloc_stack_item_id t =
  t.next_stack_item_id, { t with next_stack_item_id = t.next_stack_item_id + 1 }
;;

let alloc_z_index t = t.next_z_index, { t with next_z_index = t.next_z_index + 1 }

let add_log
  t
  ?actor
  ~kind
  ?(private_texts = [])
  ?(revealed_hidden_info_to = [])
  public_text
  =
  let entry =
    Log_entry.make
      ~id:t.next_log_id
      ?actor
      ~kind
      ~private_texts
      ~revealed_hidden_info_to
      public_text
  in
  { t with next_log_id = t.next_log_id + 1 }, entry
;;

let default_battlefield_position t ~seat ~(card : Card_ref.t) ~face_down =
  let existing = objects_in_zone t (Zone.Battlefield seat) in
  let is_land = (not face_down) && card.is_land in
  let same_row =
    List.filter existing ~f:(fun o ->
      let o_is_land = (not o.face_down) && o.card.is_land in
      Bool.equal o_is_land is_land)
  in
  let idx = List.length same_row in
  let cols = 9 in
  let col = idx mod cols in
  let row_offset = idx / cols in
  let x = Float.min Position.max_x (0.25 +. (Float.of_int col *. 1.25)) in
  let y =
    if is_land
    then Float.min 3.15 (2.15 +. (Float.of_int row_offset *. 0.50))
    else Float.min 1.65 (0.25 +. (Float.of_int row_offset *. 0.70))
  in
  { Position.x; y }
;;

let close_library_view_for t seat =
  { t with
    library_views = List.filter t.library_views ~f:(fun lv -> lv.seat <> seat)
  }
;;

let remove_arrows_for_object t obj_id =
  { t with
    arrows =
      List.filter t.arrows ~f:(fun a ->
        (not (Arrow_source.equal a.source (Arrow_source.Object obj_id)))
        && not (Target.equal a.target (Target.Object obj_id)))
  }
;;

let remove_arrows_for_stack_item t stack_item_id =
  { t with
    arrows =
      List.filter t.arrows ~f:(fun a ->
        (not (Arrow_source.equal a.source (Arrow_source.Stack_item stack_item_id)))
        && not (Target.equal a.target (Target.Stack_item stack_item_id)))
  }
;;

let detach_dependents t obj_id =
  { t with
    objects =
      List.map t.objects ~f:(fun o ->
        match o.attached_to with
        | Some tid when tid = obj_id -> { o with attached_to = None }
        | _ -> o)
  }
;;

let would_create_attachment_cycle t ~source_id ~target_id =
  let max_steps = List.length t.objects + 1 in
  let rec loop current steps visited =
    if current = source_id
    then true
    else if steps >= max_steps || Set.mem visited current
    then true
    else (
      let visited = Set.add visited current in
      match find_object t current with
      | None -> false
      | Some obj ->
        (match obj.attached_to with
         | None -> false
         | Some next_id -> loop next_id (steps + 1) visited))
  in
  loop target_id 0 Int.Set.empty
;;

let remove_stack_item_for_card t obj_id =
  let matching, rest =
    List.partition_tf t.stack ~f:(fun item ->
      match item.kind with
      | Stack_item_kind.Card cid -> cid = obj_id
      | Placeholder _ -> false)
  in
  let t = { t with stack = rest } in
  List.fold matching ~init:t ~f:(fun acc item -> remove_arrows_for_stack_item acc item.id)
;;

let replace_zone_objects t zone new_zone_objs =
  let others = List.filter t.objects ~f:(fun o -> not (Zone.equal o.zone zone)) in
  { t with objects = others @ new_zone_objs }
;;

let reindex_hand t seat =
  let hand = objects_in_zone t (Zone.Hand seat) in
  let indexed =
    List.mapi hand ~f:(fun idx (o : Table_object.t) -> { o with hand_index = Some idx })
  in
  replace_zone_objects t (Zone.Hand seat) indexed
;;

let insert_at list ~index item =
  let idx = Int.clamp_exn index ~min:0 ~max:(List.length list) in
  let #(before, after) = List.split_n list idx in
  before @ (item :: after)
;;

let owner_prefix t ~actor ~subject_seat =
  if actor = subject_seat
  then ""
  else sprintf " (%s's)" (player_name t subject_seat)
;;

let public_object_label (obj : Table_object.t) =
  if obj.face_down || Zone.is_hidden obj.zone
  then "a face-down card"
  else Table_object.active_face_name obj
;;

let clear_reopen t = { t with reopen_snapshot = None }

let next_seat_in_order t seat =
  let n = player_count t in
  if n = 0 then 0 else (seat + 1) mod n
;;

let turn_order_from t start_seat =
  let n = player_count t in
  List.init n ~f:(fun i -> (start_seat + i) mod n)
;;

let stop_opponent_autopass t ~actor =
  update_all_players t ~f:(fun p ->
    if p.seat <> actor
    then { p with auto_pass = Auto_pass.Off }
    else if Auto_pass.equal p.auto_pass Auto_pass.Until_stack_changes
    then { p with auto_pass = Auto_pass.Off }
    else p)
;;

let record_commander_cast t ~seat ~commander_name ~delta =
  update_player t seat ~f:(fun p ->
    let found = ref false in
    let updated =
      List.filter_map p.commander_casts ~f:(fun entry ->
        if String.equal entry.commander_name commander_name
        then (
          found := true;
          let count = Int.max 0 (entry.count + delta) in
          if count = 0 then None else Some { entry with count })
        else Some entry)
    in
    let commander_casts =
      if !found
      then updated
      else if delta > 0
      then updated @ [ { Commander_cast_entry.commander_name; count = delta } ]
      else updated
    in
    { p with commander_casts })
;;

(* Internal move helper that preserves fresh-ID invariants, detaches dependents,
   updates stack/arrows, and returns the updated state plus the moved object. *)
let move_object_internal t (obj : Table_object.t) ~(dest : Zone_destination.t) ~face_down =
  let old_zone = obj.zone in
  let new_zone = Zone_destination.to_zone dest in
  let old_id = obj.id in
  (* Remove from old zone and clean up attachments/arrows/stack if leaving *)
  let t = { t with objects = List.filter t.objects ~f:(fun o -> o.id <> old_id) } in
  let t =
    if not (Zone.equal old_zone new_zone)
    then (
      let t = detach_dependents t old_id in
      let t = remove_arrows_for_object t old_id in
      let t = remove_stack_item_for_card t old_id in
      t)
    else t
  in
  (* Close library view if touching a library *)
  let t =
    match old_zone, new_zone with
    | Zone.Library s, _ -> close_library_view_for t s
    | _, Zone.Library s -> close_library_view_for t s
    | _ -> t
  in
  let effective_face_down =
    match new_zone with
    | Zone.Library _ | Zone.Hand _ -> false
    | _ ->
      (match face_down with
       | Some fd -> fd
       | None ->
         (match old_zone, new_zone with
          | Zone.Battlefield _, Zone.Battlefield _ -> obj.face_down
          | _ -> if Zone.equal old_zone new_zone then obj.face_down else false))
  in
  (* CRITICAL HIDDEN-INFO INVARIANT:
     Always mint a fresh monotonic ID whenever entering a hidden zone (Hand or Library),
     or when moving from a hidden zone onto a public zone face-down. *)
  let needs_fresh_id =
    Zone.is_hidden new_zone
    || (Zone.is_hidden old_zone && effective_face_down)
  in
  let new_id, t = if needs_fresh_id then alloc_object_id t else old_id, t in
  let new_controller =
    match new_zone with
    | Zone.Battlefield s -> s
    | Zone.Hand s | Zone.Library s | Zone.Graveyard s | Zone.Exile s | Zone.Command s -> s
    | Zone.Stack -> obj.controller
  in
  let new_position =
    match dest with
    | Zone_destination.Battlefield { seat; position = Some pos } ->
      ignore seat;
      Position.clamp pos
    | Zone_destination.Battlefield { seat; position = None } ->
      if Zone.equal old_zone new_zone
      then obj.position
      else
        default_battlefield_position t ~seat ~card:obj.card ~face_down:effective_face_down
    | _ -> Position.origin
  in
  let reset_for_zone_change = not (Zone.equal old_zone new_zone) in
  let new_z_index, t =
    match new_zone with
    | Zone.Battlefield _ -> alloc_z_index t
    | _ -> 0, t
  in
  let moved : Table_object.t =
    { obj with
      id = new_id
    ; controller = new_controller
    ; zone = new_zone
    ; tapped = if reset_for_zone_change then false else obj.tapped
    ; does_not_untap = if reset_for_zone_change then false else obj.does_not_untap
    ; face_down = effective_face_down
    ; active_face = if Zone.is_hidden new_zone then 0 else obj.active_face
    ; flipped = if reset_for_zone_change then false else obj.flipped
    ; counters = if reset_for_zone_change then Counter_map.empty else obj.counters
    ; attached_to = if reset_for_zone_change then None else obj.attached_to
    ; position = new_position
    ; z_index = new_z_index
    ; hand_index = None
    ; stack_count = if reset_for_zone_change then 1 else obj.stack_count
    ; revealed_to_all = if reset_for_zone_change then false else obj.revealed_to_all
    ; revealed_to_seats = if reset_for_zone_change then [] else obj.revealed_to_seats
    }
  in
  let existing_in_dest = objects_in_zone t new_zone in
  let updated_dest =
    match dest with
    | Zone_destination.Library_top _ -> moved :: existing_in_dest
    | Zone_destination.Library_bottom _ -> existing_in_dest @ [ moved ]
    | Zone_destination.Library_index { index; _ } ->
      insert_at existing_in_dest ~index moved
    | Zone_destination.Graveyard _ -> moved :: existing_in_dest
    | Zone_destination.Hand _
    | Zone_destination.Battlefield _
    | Zone_destination.Exile _
    | Zone_destination.Command _
    | Zone_destination.Stack -> existing_in_dest @ [ moved ]
  in
  let t = replace_zone_objects t new_zone updated_dest in
  let t =
    match old_zone with
    | Zone.Hand s -> reindex_hand t s
    | _ -> t
  in
  let t =
    match new_zone with
    | Zone.Hand s -> reindex_hand t s
    | _ -> t
  in
  let moved =
    match find_object t moved.id with
    | Some m -> m
    | None -> moved
  in
  t, moved
;;

let draw_cards_internal t ~seat ~count ~reason_prefix =
  let lib = objects_in_zone t (Zone.Library seat) in
  let actual = Int.min count (List.length lib) in
  let to_draw = List.take lib actual in
  let t, drawn_objs =
    List.fold to_draw ~init:(t, []) ~f:(fun (acc, drawn) obj ->
      let acc', moved =
        move_object_internal acc obj ~dest:(Zone_destination.Hand seat) ~face_down:None
      in
      acc', moved :: drawn)
  in
  let drawn_objs = List.rev drawn_objs in
  let events =
    List.map drawn_objs ~f:(fun o ->
      Table_event.Moved
        { object_id = Some o.id
        ; old_object_id = None
        ; from_zone = Zone.Library seat
        ; to_zone = Zone.Hand seat
        ; seat
        })
  in
  if actual = 0
  then (
    let t, log =
      add_log
        t
        ~actor:seat
        ~kind:Log_kind.Action
        (sprintf "%s%s tries to draw, but library is empty." reason_prefix (player_name t seat))
    in
    t, [ log ], [])
  else (
    let card_word = if actual = 1 then "a card" else sprintf "%d cards" actual in
    let names =
      List.map drawn_objs ~f:(fun o -> o.card.name) |> String.concat ~sep:", "
    in
    let public_text =
      sprintf "%s%s draws %s." reason_prefix (player_name t seat) card_word
    in
    let private_text =
      sprintf "%s%s draws %s (%s)." reason_prefix (player_name t seat) card_word names
    in
    let t, log =
      add_log
        t
        ~actor:seat
        ~kind:Log_kind.Action
        ~private_texts:[ seat, private_text ]
        ~revealed_hidden_info_to:[ seat ]
        public_text
    in
    t, [ log ], events)
;;

let shuffle_library_internal t ~seat =
  let lib = objects_in_zone t (Zone.Library seat) in
  let shuffled, rng = Rng.shuffle t.rng lib in
  let t = { t with rng } in
  (* Re-mint fresh IDs for every card in the library on shuffle so no client can
     ever track a card across a shuffle even if they previously peeked. *)
  let t, reminted_rev =
    List.fold shuffled ~init:(t, []) ~f:(fun (acc, objs) obj ->
      let id, acc' = alloc_object_id acc in
      acc', { obj with id } :: objs)
  in
  let t = replace_zone_objects t (Zone.Library seat) (List.rev reminted_rev) in
  close_library_view_for t seat
;;

let untap_all_for_seat t ~seat ~respect_does_not_untap =
  let untapped_ids = ref [] in
  let objects =
    List.map t.objects ~f:(fun o ->
      if Zone.equal o.zone (Zone.Battlefield seat)
         && o.tapped
         && ((not respect_does_not_untap) || not o.does_not_untap)
      then (
        untapped_ids := o.id :: !untapped_ids;
        { o with tapped = false })
      else o)
  in
  { t with objects }, List.rev !untapped_ids
;;

let should_auto_pass (p : Player.t) =
  match p.auto_pass with
  | Auto_pass.Off -> false
  | Auto_pass.Until_stack_changes
  | Auto_pass.Until_end_of_turn
  | Auto_pass.Until_my_next_turn -> true
;;

let max_auto_steps = 24

let rec enter_step ~auto_depth t step logs events =
  let t = { t with step; passed_seats = [] } in
  let turn_ev =
    Table_event.Turn_changed
      { turn_number = t.turn_number; active_player = t.active_player; step }
  in
  match step with
  | Step.Untap ->
    (* Reset active player's Until_my_next_turn auto-pass on entering their new turn *)
    let t =
      update_player t t.active_player ~f:(fun p ->
        if Auto_pass.equal p.auto_pass Auto_pass.Until_my_next_turn
        then { p with auto_pass = Auto_pass.Off }
        else p)
    in
    let t, untapped_ids =
      untap_all_for_seat t ~seat:t.active_player ~respect_does_not_untap:true
    in
    let untapped = List.length untapped_ids in
    let tap_evs =
      List.map untapped_ids ~f:(fun oid ->
        Table_event.Tapped { object_id = oid; tapped = false; seat = t.active_player })
    in
    let t, log =
      add_log
        t
        ~kind:Log_kind.Turn
        (sprintf
           "Turn %d — %s's turn (Untap: untapped %d permanent%s)."
           t.turn_number
           (player_name t t.active_player)
           untapped
           (if untapped = 1 then "" else "s"))
    in
    (* Untap has no priority; immediately advance to Upkeep *)
    enter_step
      ~auto_depth:(auto_depth + 1)
      t
      Step.Upkeep
      (logs @ [ log ])
      (events @ (turn_ev :: tap_evs))
  | Step.Draw ->
    let t, step_log =
      add_log
        t
        ~kind:Log_kind.Turn
        (sprintf "Step: Draw (%s)." (player_name t t.active_player))
    in
    let t, draw_logs, draw_events =
      draw_cards_internal t ~seat:t.active_player ~count:1 ~reason_prefix:"Draw step: "
    in
    let t = { t with priority = Some t.active_player; passed_seats = [] } in
    let prio_ev = Table_event.Priority_changed { priority = t.priority } in
    run_auto_pass
      ~auto_depth
      t
      (logs @ [ step_log ] @ draw_logs)
      (events @ [ turn_ev ] @ draw_events @ [ prio_ev ])
  | Step.Cleanup ->
    (* Clear battlefield arrows and reset Until_end_of_turn auto-pass *)
    let t =
      { t with
        arrows =
          List.filter t.arrows ~f:(fun a ->
            match a.source with
            | Arrow_source.Stack_item _ -> true
            | Arrow_source.Object _ -> false)
      }
    in
    let t =
      update_all_players t ~f:(fun p ->
        if Auto_pass.equal p.auto_pass Auto_pass.Until_end_of_turn
        then { p with auto_pass = Auto_pass.Off }
        else p)
    in
    let next_active = next_seat_in_order t t.active_player in
    let t =
      { t with
        turn_number = t.turn_number + 1
      ; active_player = next_active
      }
    in
    let t, log =
      add_log
        t
        ~kind:Log_kind.Turn
        (sprintf "Cleanup complete. Passing turn to %s." (player_name t next_active))
    in
    enter_step
      ~auto_depth:(auto_depth + 1)
      t
      Step.Untap
      (logs @ [ log ])
      (events @ [ turn_ev ])
  | _ ->
    (* Clear battlefield combat arrows when entering Second_main *)
    let t =
      if Step.equal step Step.Second_main
      then
        { t with
          arrows =
            List.filter t.arrows ~f:(fun a ->
              match a.source with
              | Arrow_source.Stack_item _ -> true
              | Arrow_source.Object _ -> false)
        }
      else t
    in
    let t, step_log =
      add_log
        t
        ~kind:Log_kind.Turn
        (sprintf
           "Step: %s (%s)."
           (Step.to_string step)
           (player_name t t.active_player))
    in
    let t = { t with priority = Some t.active_player; passed_seats = [] } in
    let prio_ev = Table_event.Priority_changed { priority = t.priority } in
    run_auto_pass
      ~auto_depth
      t
      (logs @ [ step_log ])
      (events @ [ turn_ev; prio_ev ])

and resolve_top_stack_internal ~auto_depth t logs events =
  match t.stack with
  | [] -> t, logs, events
  | top :: rest ->
    let t = { t with stack = rest } in
    let t = remove_arrows_for_stack_item t top.id in
    let t, res_log, res_events =
      match top.kind with
      | Stack_item_kind.Placeholder { label; _ } ->
        let t, log =
          add_log
            t
            ~kind:Log_kind.Action
            (sprintf "Stack: '%s' resolves." label)
        in
        t, log, [ Table_event.Stack_resolved { stack_item_id = top.id; label } ]
      | Stack_item_kind.Card obj_id ->
        (match find_object t obj_id with
         | None ->
           let t, log =
             add_log t ~kind:Log_kind.Action "Stack item resolves (card already moved)."
           in
           ( t
           , log
           , [ Table_event.Stack_resolved { stack_item_id = top.id; label = "spell" } ] )
         | Some obj ->
           let dest, dest_desc, resolve_face_down =
             if obj.face_down
             then
               ( Zone_destination.Battlefield { seat = top.controller; position = None }
               , sprintf "%s's battlefield" (player_name t top.controller)
               , Some true )
             else if obj.card.is_permanent
             then
               ( Zone_destination.Battlefield { seat = top.controller; position = None }
               , sprintf "%s's battlefield" (player_name t top.controller)
               , None )
             else
               ( Zone_destination.Graveyard obj.owner
               , sprintf "%s's graveyard" (player_name t obj.owner)
               , None )
           in
           let t, moved = move_object_internal t obj ~dest ~face_down:resolve_face_down in
           let label =
             if obj.face_down || moved.face_down
             then "a face-down spell"
             else moved.card.name
           in
           let t, log =
             add_log
               t
               ~kind:Log_kind.Action
               (sprintf "Stack: %s resolves to %s." label dest_desc)
           in
           let move_ev =
             Table_event.Moved
               { object_id = Some moved.id
               ; old_object_id = Some obj.id
               ; from_zone = obj.zone
               ; to_zone = moved.zone
               ; seat = top.controller
               }
           in
           let res_ev = Table_event.Stack_resolved { stack_item_id = top.id; label } in
           t, log, [ move_ev; res_ev ])
    in
    let t = { t with priority = Some t.active_player; passed_seats = [] } in
    let prio_ev = Table_event.Priority_changed { priority = t.priority } in
    run_auto_pass
      ~auto_depth:(auto_depth + 1)
      t
      (logs @ [ res_log ])
      (events @ res_events @ [ prio_ev ])

and pass_priority_internal ~auto_depth t ~seat ~is_auto logs events =
  if player_count t = 0
  then t, logs, events
  else (
    let passed_seats =
      if List.mem t.passed_seats seat ~equal:Int.equal
      then t.passed_seats
      else t.passed_seats @ [ seat ]
    in
    let t = { t with passed_seats } in
    let t, pass_log =
      if is_auto
      then
        add_log
          t
          ~actor:seat
          ~kind:Log_kind.Turn
          (sprintf "%s auto-passes priority." (player_name t seat))
      else
        add_log
          t
          ~actor:seat
          ~kind:Log_kind.Turn
          (sprintf "%s passes priority." (player_name t seat))
    in
    let logs = logs @ [ pass_log ] in
    let all_seats = turn_order_from t t.active_player in
    let next_unpassed =
      let order_after_seat = turn_order_from t (next_seat_in_order t seat) in
      List.find order_after_seat ~f:(fun s -> not (List.mem passed_seats s ~equal:Int.equal))
    in
    match next_unpassed with
    | Some next_seat ->
      let t = { t with priority = Some next_seat } in
      let prio_ev = Table_event.Priority_changed { priority = t.priority } in
      run_auto_pass ~auto_depth t logs (events @ [ prio_ev ])
    | None ->
      ignore all_seats;
      if not (List.is_empty t.stack)
      then (
        let t = clear_reopen t in
        resolve_top_stack_internal ~auto_depth t logs events)
      else (
        let reopen =
          Some
            { Reopen_snapshot.turn_number = t.turn_number
            ; active_player = t.active_player
            ; step = t.step
            }
        in
        let next_step, turn_flag = Step.next t.step in
        let t =
          match turn_flag with
          | `Same_turn -> { t with reopen_snapshot = reopen }
          | `New_turn ->
            { t with
              turn_number = t.turn_number + 1
            ; active_player = next_seat_in_order t t.active_player
            ; reopen_snapshot = None
            }
        in
        enter_step ~auto_depth:(auto_depth + 1) t next_step logs events))

and run_auto_pass ~auto_depth t logs events =
  if auto_depth >= max_auto_steps
  then t, logs, events
  else (
    match t.priority with
    | None -> t, logs, events
    | Some seat ->
      (match find_player t seat with
       | Some p when should_auto_pass p ->
         pass_priority_internal ~auto_depth t ~seat ~is_auto:true logs events
       | _ -> t, logs, events))
;;

let check_actor t actor =
  if valid_seat t actor
  then Ok ()
  else Or_error.errorf "Unknown actor seat %d" actor
;;

let check_seat t seat =
  if valid_seat t seat
  then Ok ()
  else Or_error.errorf "Unknown seat %d" seat
;;

let validate_reveal_audience t = function
  | Reveal_audience.Everyone -> Ok Reveal_audience.Everyone
  | Reveal_audience.Seats [] ->
    Or_error.error_string "No target seats specified for reveal"
  | Reveal_audience.Seats seats ->
    let open Result.Let_syntax in
    let%map () = List.fold_result seats ~init:() ~f:(fun () s -> check_seat t s) in
    Reveal_audience.Seats (List.dedup_and_sort ~compare:Int.compare seats)
;;

let check_object_accessible ~actor (obj : Table_object.t) =
  match obj.zone with
  | Zone.Library _ ->
    Or_error.error_string
      "Library cards cannot be addressed by object ID; use library commands"
  | Zone.Hand owner when owner <> actor ->
    Or_error.error_string "Cannot interact with cards in another player's hand"
  | _ -> Ok ()
;;

let check_public_zone ~actor (obj : Table_object.t) =
  match obj.zone with
  | Zone.Library _ ->
    Or_error.error_string "Cannot perform battlefield/public action on a library card"
  | Zone.Hand _ ->
    ignore actor;
    Or_error.error_string "Cannot perform battlefield/public action on a card in hand"
  | _ -> Ok ()
;;

let has_vigilance (obj : Table_object.t) =
  if obj.face_down
  then false
  else (
    let oracle =
      match List.nth obj.card.faces obj.active_face with
      | Some f -> f.oracle_text
      | None -> obj.card.oracle_text
    in
    String.is_substring (String.lowercase oracle) ~substring:"vigilance")
;;

let check_target_not_hidden t (target : Target.t) =
  match target with
  | Target.Player s -> check_seat t s
  | Target.Stack_item sid ->
    if List.exists t.stack ~f:(fun item -> item.id = sid)
    then Ok ()
    else Or_error.errorf "Stack item %d not found" sid
  | Target.Object oid ->
    (match find_object t oid with
     | None -> Or_error.errorf "Target object %d not found" oid
     | Some obj when Zone.is_hidden obj.zone ->
       Or_error.error_string "Cannot target a card in a hidden zone"
     | Some _ -> Ok ())
;;

let check_arrow_source_not_hidden t (source : Arrow_source.t) =
  match source with
  | Arrow_source.Stack_item sid ->
    if List.exists t.stack ~f:(fun item -> item.id = sid)
    then Ok ()
    else Or_error.errorf "Stack item %d not found" sid
  | Arrow_source.Object oid ->
    (match find_object t oid with
     | None -> Or_error.errorf "Source object %d not found" oid
     | Some obj when Zone.is_hidden obj.zone ->
       Or_error.error_string "Cannot source an arrow from a card in a hidden zone"
     | Some _ -> Ok ())
;;

let has_card_on_stack t obj_id =
  List.exists t.stack ~f:(fun item ->
    match item.kind with
    | Stack_item_kind.Card cid -> cid = obj_id
    | Stack_item_kind.Placeholder _ -> false)
;;

let push_moved_card_to_stack_if_needed t ~actor ~dest_zone (moved : Table_object.t) =
  if Zone.equal dest_zone Zone.Stack && not (has_card_on_stack t moved.id)
  then (
    let sid, t = alloc_stack_item_id t in
    let item : Stack_item.t =
      { id = sid
      ; controller = actor
      ; kind = Stack_item_kind.Card moved.id
      ; targets = []
      }
    in
    let t = stop_opponent_autopass t ~actor in
    let t =
      { t with
        stack = item :: t.stack
      ; priority = Some actor
      ; passed_seats = []
      }
    in
    let label = if moved.face_down then "Face-down spell" else moved.card.name in
    ( t
    , [ Table_event.Spell_cast
          { stack_item_id = sid
          ; object_id = Some moved.id
          ; seat = actor
          ; label
          ; targets = []
          }
      ; Table_event.Priority_changed { priority = Some actor }
      ] ))
  else t, []
;;

let apply_with_events t ~actor (cmd : Command.t) =
  let open Result.Let_syntax in
  let%bind () = check_actor t actor in
  match cmd with
  | Command.Undo ->
    Or_error.error_string "Undo must be applied through History.apply / History.undo"
  | Command.Load_deck { commanders; mainboard; shuffle_and_draw_opening } ->
    let t = clear_reopen t in
    let t = close_library_view_for t actor in
    (* Remove existing objects owned by actor *)
    let owned_ids =
      List.filter_map t.objects ~f:(fun o -> if o.owner = actor then Some o.id else None)
    in
    let t =
      List.fold owned_ids ~init:t ~f:(fun acc oid ->
        let acc = detach_dependents acc oid in
        let acc = remove_arrows_for_object acc oid in
        remove_stack_item_for_card acc oid)
    in
    let t = { t with objects = List.filter t.objects ~f:(fun o -> o.owner <> actor) } in
    let t =
      update_player t actor ~f:(fun p ->
        { p with commander_casts = []; mulligan_count = 0 })
    in
    let make_obj t card ~zone ~is_commander =
      let id, t = alloc_object_id t in
      let obj : Table_object.t =
        { id
        ; card
        ; owner = actor
        ; controller = actor
        ; zone
        ; tapped = false
        ; does_not_untap = false
        ; face_down = false
        ; active_face = 0
        ; flipped = false
        ; counters = Counter_map.empty
        ; attached_to = None
        ; note = ""
        ; position = Position.origin
        ; z_index = 0
        ; hand_index = None
        ; stack_count = 1
        ; is_commander
        ; revealed_to_all = false
        ; revealed_to_seats = []
        }
      in
      t, obj
    in
    let t, cmd_objs =
      List.fold commanders ~init:(t, []) ~f:(fun (acc, acc_objs) card ->
        let acc', o = make_obj acc card ~zone:(Zone.Command actor) ~is_commander:true in
        acc', acc_objs @ [ o ])
    in
    let t, lib_objs =
      List.fold mainboard ~init:(t, []) ~f:(fun (acc, acc_objs) card ->
        let acc', o = make_obj acc card ~zone:(Zone.Library actor) ~is_commander:false in
        acc', acc_objs @ [ o ])
    in
    let t = { t with objects = t.objects @ cmd_objs @ lib_objs } in
    let cmd_names =
      match commanders with
      | [] -> "no commander"
      | cs -> List.map cs ~f:(fun c -> c.name) |> String.concat ~sep:" & "
    in
    let t, load_log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s loads a deck (%s; %d cards in library)."
           (player_name t actor)
           cmd_names
           (List.length mainboard))
    in
    if shuffle_and_draw_opening
    then (
      let t = shuffle_library_internal t ~seat:actor in
      let t, draw_logs, draw_events =
        draw_cards_internal t ~seat:actor ~count:7 ~reason_prefix:"Opening hand: "
      in
      Ok (t, load_log :: draw_logs, draw_events))
    else Ok (t, [ load_log ], [])
  | Command.Move_object { object_id; destination; face_down } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_object_accessible ~actor obj in
    let dest_zone = Zone_destination.to_zone destination in
    let%bind () =
      match Zone.owner_opt dest_zone with
      | Some s -> check_seat t s
      | None -> Ok ()
    in
    (* Do not allow someone else to expose or take control of a face-down object
       they do not control/own *)
    let%bind () =
      if obj.face_down && obj.controller <> actor && obj.owner <> actor
      then (
        let allowed =
          match destination with
          | Zone_destination.Hand s -> s = obj.owner
          | Zone_destination.Library_top s -> s = obj.owner
          | Zone_destination.Library_bottom s -> s = obj.owner
          | Zone_destination.Library_index { seat = s; _ } -> s = obj.owner
          | Zone_destination.Battlefield { seat = s; _ } when s = obj.controller ->
            (match face_down with
             | Some true -> true
             | Some false -> false
             | None -> Zone.equal obj.zone (Zone.Battlefield obj.controller))
          | Zone_destination.Battlefield _
          | Zone_destination.Graveyard _
          | Zone_destination.Exile _
          | Zone_destination.Command _
          | Zone_destination.Stack -> false
        in
        if not allowed
        then
          Or_error.error_string
            "Cannot expose or take control of another player's face-down card without their action"
        else Ok ())
      else Ok ()
    in
    let was_hidden = Zone.is_hidden obj.zone || obj.face_down in
    let t, moved = move_object_internal t obj ~dest:destination ~face_down in
    let is_now_hidden = Zone.is_hidden moved.zone || moved.face_down in
    let move_ev =
      Table_event.Moved
        { object_id = Some moved.id
        ; old_object_id = Some obj.id
        ; from_zone = obj.zone
        ; to_zone = moved.zone
        ; seat = actor
        }
    in
    let t, stack_events = push_moved_card_to_stack_if_needed t ~actor ~dest_zone moved in
    let dest_label =
      match destination with
      | Library_top s -> sprintf "top of %s's library" (player_name t s)
      | Library_bottom s -> sprintf "bottom of %s's library" (player_name t s)
      | Library_index { seat = s; index } ->
        sprintf "position %d of %s's library" (index + 1) (player_name t s)
      | Hand s -> sprintf "%s's hand" (player_name t s)
      | Battlefield { seat = s; _ } -> sprintf "%s's battlefield" (player_name t s)
      | Graveyard s -> sprintf "%s's graveyard" (player_name t s)
      | Exile s -> sprintf "%s's exile" (player_name t s)
      | Command s -> sprintf "%s's command zone" (player_name t s)
      | Stack -> "the stack"
    in
    let from_label = Zone.to_string obj.zone in
    let public_card_desc =
      if was_hidden && is_now_hidden
      then "a card"
      else if moved.face_down
      then "a face-down card"
      else obj.card.name
    in
    let extra_owner = owner_prefix t ~actor ~subject_seat:obj.owner in
    let public_text =
      sprintf
        "%s moves %s%s from %s to %s%s."
        (player_name t actor)
        public_card_desc
        extra_owner
        from_label
        dest_label
        (if moved.face_down then " (face-down)" else "")
    in
    let private_texts =
      if String.equal public_card_desc obj.card.name
      then []
      else (
        let priv =
          sprintf
            "%s moves %s%s from %s to %s%s."
            (player_name t actor)
            obj.card.name
            extra_owner
            from_label
            dest_label
            (if moved.face_down then " (face-down)" else "")
        in
        let can_see_before s =
          if obj.face_down
          then
            s = obj.owner
            || s = obj.controller
            || Table_object.is_revealed_to obj (Viewer.Seat s)
          else (
            match obj.zone with
            | Zone.Hand owner ->
              s = owner || Table_object.is_revealed_to obj (Viewer.Seat s)
            | Zone.Library _ -> false
            | _ -> true)
        in
        let candidates =
          List.dedup_and_sort
            ~compare:Int.compare
            (actor :: obj.owner :: obj.controller :: moved.controller :: obj.revealed_to_seats)
        in
        let recipients = List.filter candidates ~f:can_see_before in
        List.map recipients ~f:(fun s -> s, priv))
    in
    let t, log = add_log t ~actor ~kind:Log_kind.Action ~private_texts public_text in
    Ok (t, [ log ], move_ev :: stack_events)
  | Command.Move_from_library { seat; index; destination; face_down } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let%bind () =
      if seat <> actor
      then Or_error.error_string "Cannot move cards directly from another player's library"
      else Ok ()
    in
    let lib = objects_in_zone t (Zone.Library seat) in
    let%bind obj =
      match List.nth lib index with
      | Some o -> Ok o
      | None -> Or_error.errorf "Library index %d out of range (size %d)" index (List.length lib)
    in
    let dest_zone = Zone_destination.to_zone destination in
    let%bind () =
      match Zone.owner_opt dest_zone with
      | Some s -> check_seat t s
      | None -> Ok ()
    in
    let t, moved = move_object_internal t obj ~dest:destination ~face_down in
    let t, stack_events = push_moved_card_to_stack_if_needed t ~actor ~dest_zone moved in
    let is_now_hidden = Zone.is_hidden moved.zone || moved.face_down in
    let dest_label =
      match destination with
      | Library_top s -> sprintf "top of %s's library" (player_name t s)
      | Library_bottom s -> sprintf "bottom of %s's library" (player_name t s)
      | Library_index { seat = s; index = idx } ->
        sprintf "position %d of %s's library" (idx + 1) (player_name t s)
      | Hand s -> sprintf "%s's hand" (player_name t s)
      | Battlefield { seat = s; _ } -> sprintf "%s's battlefield" (player_name t s)
      | Graveyard s -> sprintf "%s's graveyard" (player_name t s)
      | Exile s -> sprintf "%s's exile" (player_name t s)
      | Command s -> sprintf "%s's command zone" (player_name t s)
      | Stack -> "the stack"
    in
    let public_desc = if is_now_hidden then "a card" else obj.card.name in
    let public_text =
      sprintf
        "%s moves %s from library to %s%s."
        (player_name t actor)
        public_desc
        dest_label
        (if moved.face_down then " (face-down)" else "")
    in
    let private_texts =
      if is_now_hidden
      then
        [ ( actor
          , sprintf
              "%s moves %s from library to %s%s."
              (player_name t actor)
              obj.card.name
              dest_label
              (if moved.face_down then " (face-down)" else "") )
        ]
      else []
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        ~private_texts
        ~revealed_hidden_info_to:[ actor ]
        public_text
    in
    let move_ev =
      Table_event.Moved
        { object_id = Some moved.id
        ; old_object_id = None
        ; from_zone = Zone.Library seat
        ; to_zone = moved.zone
        ; seat = actor
        }
    in
    Ok (t, [ log ], move_ev :: stack_events)
  | Command.Reorder_library_top { seat; new_order } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let%bind () =
      if seat <> actor
      then Or_error.error_string "Cannot reorder another player's library"
      else Ok ()
    in
    let lib = objects_in_zone t (Zone.Library seat) in
    let k = List.length new_order in
    if k > List.length lib
    then Or_error.errorf "Cannot reorder top %d cards (library has %d)" k (List.length lib)
    else (
      let sorted = List.sort new_order ~compare:Int.compare in
      let expected = List.init k ~f:Fn.id in
      if not (List.equal Int.equal sorted expected)
      then Or_error.error_string "Reorder indices must be a permutation of 0..k-1"
      else (
        let #(top_k, rest) = List.split_n lib k in
        let reordered =
          List.map new_order ~f:(fun idx -> List.nth_exn top_k idx)
        in
        let t = replace_zone_objects t (Zone.Library seat) (reordered @ rest) in
        let t, log =
          add_log
            t
            ~actor
            ~kind:Log_kind.Action
            ~revealed_hidden_info_to:[ actor ]
            (sprintf "%s reorders the top %d cards of their library." (player_name t actor) k)
        in
        Ok (t, [ log ], [])))
  | Command.Move_position { object_id; position } ->
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let position = Position.clamp position in
    let z_index, t = alloc_z_index t in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id then { o with position; z_index } else o)
    in
    Ok ({ t with objects }, [], [])
  | Command.Move_positions { moves } ->
    if List.is_empty moves
    then Ok (t, [], [])
    else (
      let%bind () =
        List.fold_result moves ~init:() ~f:(fun () (oid, _pos) ->
          match find_object t oid with
          | None -> Or_error.errorf "Object %d not found" oid
          | Some obj -> check_public_zone ~actor obj)
      in
      let t, updates =
        List.fold moves ~init:(t, Int.Map.empty) ~f:(fun (acc, map) (oid, pos) ->
          let z, acc' = alloc_z_index acc in
          acc', Map.set map ~key:oid ~data:(Position.clamp pos, z))
      in
      let objects =
        List.map t.objects ~f:(fun o ->
          match Map.find updates o.id with
          | Some (position, z_index) -> { o with position; z_index }
          | None -> o)
      in
      Ok ({ t with objects }, [], []))
  | Command.Bring_to_front { object_id } ->
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let z_index, t = alloc_z_index t in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id then { o with z_index } else o)
    in
    Ok ({ t with objects }, [], [])
  | Command.Reorder_hand { order } ->
    let hand = objects_in_zone t (Zone.Hand actor) in
    let by_id =
      List.map hand ~f:(fun o -> o.id, o) |> Int.Map.of_alist_exn
    in
    let%bind deduped_order =
      List.fold_result order ~init:([], Int.Set.empty) ~f:(fun (acc, seen) oid ->
        if not (Map.mem by_id oid)
        then Or_error.errorf "Object %d is not in your hand" oid
        else if Set.mem seen oid
        then Ok (acc, seen)
        else Ok (oid :: acc, Set.add seen oid))
      >>| fun (rev_ids, _) -> List.rev rev_ids
    in
    let specified_set = Int.Set.of_list deduped_order in
    let specified_objs = List.map deduped_order ~f:(Map.find_exn by_id) in
    let remaining_objs =
      List.filter hand ~f:(fun o -> not (Set.mem specified_set o.id))
    in
    let reordered = specified_objs @ remaining_objs in
    let t = replace_zone_objects t (Zone.Hand actor) reordered in
    let t = reindex_hand t actor in
    Ok (t, [], [])
  | Command.Set_stack_count { object_id; count } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let%bind () =
      if count < 1 || count > 9999
      then Or_error.error_string "Stack count must be between 1 and 9999"
      else Ok ()
    in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id then { o with stack_count = count } else o)
    in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s sets %s%s stack count to %d."
           (player_name t actor)
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller)
           count)
    in
    Ok (t, [ log ], [])
  | Command.Declare_attackers { attacker_ids; target_seat } ->
    let t = clear_reopen t in
    let%bind () = check_seat t target_seat in
    let unique_ids =
      List.fold attacker_ids ~init:([], Int.Set.empty) ~f:(fun (acc, seen) oid ->
        if Set.mem seen oid then acc, seen else oid :: acc, Set.add seen oid)
      |> fst
      |> List.rev
    in
    let%bind () =
      if List.is_empty unique_ids
      then Or_error.error_string "Must declare at least one attacker"
      else Ok ()
    in
    let%bind attackers =
      List.fold_result unique_ids ~init:[] ~f:(fun acc oid ->
        match find_object t oid with
        | None -> Or_error.errorf "Object %d not found" oid
        | Some obj ->
          (match obj.zone with
           | Zone.Battlefield _ -> Ok (acc @ [ obj ])
           | _ -> Or_error.errorf "Object %d must be on the battlefield to attack" oid))
    in
    let to_tap_set =
      List.filter_map attackers ~f:(fun obj ->
        if (not obj.tapped) && not (has_vigilance obj) then Some obj.id else None)
      |> Int.Set.of_list
    in
    let objects =
      List.map t.objects ~f:(fun o ->
        if Set.mem to_tap_set o.id then { o with tapped = true } else o)
    in
    let tap_events =
      List.filter_map attackers ~f:(fun obj ->
        if Set.mem to_tap_set obj.id
        then Some (Table_event.Tapped { object_id = obj.id; tapped = true; seat = actor })
        else None)
    in
    let new_arrows =
      List.map unique_ids ~f:(fun oid ->
        { Arrow.source = Arrow_source.Object oid; target = Target.Player target_seat })
    in
    let arrows, added_arrow_events =
      List.fold new_arrows ~init:(t.arrows, []) ~f:(fun (acc_arrows, acc_evs) arrow ->
        if List.mem acc_arrows arrow ~equal:Arrow.equal
        then acc_arrows, acc_evs
        else acc_arrows @ [ arrow ], acc_evs @ [ Table_event.Arrow_added { arrow } ])
    in
    let t = { t with objects; arrows } in
    let attacker_names =
      List.map attackers ~f:public_object_label |> String.concat ~sep:", "
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s declares attackers at %s: %s."
           (player_name t actor)
           (player_name t target_seat)
           attacker_names)
    in
    let atk_event =
      Table_event.Attackers_declared
        { seat = actor; attacker_ids = unique_ids; target_seat }
    in
    Ok (t, [ log ], tap_events @ added_arrow_events @ [ atk_event ])
  | Command.Draw { seat; count } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let%bind () =
      if seat <> actor
      then Or_error.error_string "Cannot draw from another player's library"
      else Ok ()
    in
    if count <= 0
    then Or_error.error_string "Draw count must be positive"
    else (
      let t, logs, events = draw_cards_internal t ~seat ~count ~reason_prefix:"" in
      Ok (t, logs, events))
  | Command.Shuffle { seat } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let t = shuffle_library_internal t ~seat in
    let text =
      if seat = actor
      then sprintf "%s shuffles their library." (player_name t actor)
      else sprintf "%s shuffles %s's library." (player_name t actor) (player_name t seat)
    in
    let t, log = add_log t ~actor ~kind:Log_kind.Action text in
    Ok (t, [ log ], [])
  | Command.Mill { seat; count } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    if count <= 0
    then Or_error.error_string "Mill count must be positive"
    else (
      let lib = objects_in_zone t (Zone.Library seat) in
      let actual = Int.min count (List.length lib) in
      let to_mill = List.take lib actual in
      let t, milled_names, mill_events =
        List.fold to_mill ~init:(t, [], []) ~f:(fun (acc, names, evs) obj ->
          let acc', moved =
            move_object_internal
              acc
              obj
              ~dest:(Zone_destination.Graveyard seat)
              ~face_down:None
          in
          let ev =
            Table_event.Moved
              { object_id = Some moved.id
              ; old_object_id = None
              ; from_zone = Zone.Library seat
              ; to_zone = Zone.Graveyard seat
              ; seat = actor
              }
          in
          acc', names @ [ moved.card.name ], evs @ [ ev ])
      in
      let target_desc =
        if seat = actor then "their" else sprintf "%s's" (player_name t seat)
      in
      let text =
        if actual = 0
        then sprintf "%s tries to mill %s library, but it is empty." (player_name t actor) target_desc
        else
          sprintf
            "%s mills %d from %s library: %s."
            (player_name t actor)
            actual
            target_desc
            (String.concat ~sep:", " milled_names)
      in
      let t, log = add_log t ~actor ~kind:Log_kind.Action text in
      Ok (t, [ log ], mill_events))
  | Command.Look_top_library { count } ->
    let t = clear_reopen t in
    if count <= 0
    then Or_error.error_string "Look count must be positive"
    else (
      let lib = objects_in_zone t (Zone.Library actor) in
      let actual = Int.min count (List.length lib) in
      let t = close_library_view_for t actor in
      let t =
        { t with
          library_views =
            { Library_view_spec.seat = actor; count = Some actual } :: t.library_views
        }
      in
      let top_names =
        List.take lib actual |> List.map ~f:(fun o -> o.card.name) |> String.concat ~sep:", "
      in
      let public_text =
        sprintf
          "%s looks at the top %d card%s of their library."
          (player_name t actor)
          actual
          (if actual = 1 then "" else "s")
      in
      let private_text =
        sprintf
          "%s looks at the top %d card%s of their library (%s)."
          (player_name t actor)
          actual
          (if actual = 1 then "" else "s")
          top_names
      in
      let t, log =
        add_log
          t
          ~actor
          ~kind:Log_kind.Action
          ~private_texts:[ actor, private_text ]
          ~revealed_hidden_info_to:[ actor ]
          public_text
      in
      Ok (t, [ log ], []))
  | Command.Search_library ->
    let t = clear_reopen t in
    let t = close_library_view_for t actor in
    let t =
      { t with
        library_views =
          { Library_view_spec.seat = actor; count = None } :: t.library_views
      }
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        ~revealed_hidden_info_to:[ actor ]
        (sprintf "%s searches their library." (player_name t actor))
    in
    Ok (t, [ log ], [])
  | Command.Close_library_view ->
    let t = close_library_view_for t actor in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf "%s finishes looking at their library." (player_name t actor))
    in
    Ok (t, [ log ], [])
  | Command.Reveal_objects { object_ids; audience } ->
    let t = clear_reopen t in
    let%bind audience = validate_reveal_audience t audience in
    if List.is_empty object_ids
    then Or_error.error_string "No objects specified to reveal"
    else (
      let%bind objs =
        List.fold_result object_ids ~init:[] ~f:(fun acc oid ->
          match find_object t oid with
          | None -> Or_error.errorf "Object %d not found" oid
          | Some obj ->
            let%bind () = check_object_accessible ~actor obj in
            if obj.owner <> actor && obj.controller <> actor
            then
              Or_error.error_string "You can only reveal objects you own or control"
            else Ok (acc @ [ obj ]))
      in
      let apply_reveal (o : Table_object.t) =
        match audience with
        | Reveal_audience.Everyone -> { o with revealed_to_all = true }
        | Reveal_audience.Seats valid_targets ->
          let merged =
            List.dedup_and_sort ~compare:Int.compare (o.revealed_to_seats @ valid_targets)
          in
          { o with revealed_to_seats = merged }
      in
      let id_set = Int.Set.of_list object_ids in
      let objects =
        List.map t.objects ~f:(fun o ->
          if Set.mem id_set o.id then apply_reveal o else o)
      in
      let t = { t with objects } in
      let names = List.map objs ~f:(fun o -> o.card.name) |> String.concat ~sep:", " in
      let count = List.length objs in
      let t, log =
        match audience with
        | Reveal_audience.Everyone ->
          add_log
            t
            ~actor
            ~kind:Log_kind.Action
            ~revealed_hidden_info_to:(List.map t.players ~f:(fun p -> p.seat))
            (sprintf "%s reveals %s to everyone." (player_name t actor) names)
        | Reveal_audience.Seats valid_targets ->
          let target_names =
            List.map valid_targets ~f:(player_name t) |> String.concat ~sep:", "
          in
          let public_text =
            sprintf
              "%s reveals %d card%s to %s."
              (player_name t actor)
              count
              (if count = 1 then "" else "s")
              target_names
          in
          let priv_text =
            sprintf "%s reveals %s to %s." (player_name t actor) names target_names
          in
          let recipients =
            List.dedup_and_sort ~compare:Int.compare (actor :: valid_targets)
          in
          add_log
            t
            ~actor
            ~kind:Log_kind.Action
            ~private_texts:(List.map recipients ~f:(fun s -> s, priv_text))
            ~revealed_hidden_info_to:recipients
            public_text
      in
      Ok (t, [ log ], []))
  | Command.Reveal_hand { audience } ->
    let%bind audience = validate_reveal_audience t audience in
    let hand_ids =
      objects_in_zone t (Zone.Hand actor) |> List.map ~f:(fun o -> o.id)
    in
    if List.is_empty hand_ids
    then (
      let t, log =
        add_log
          t
          ~actor
          ~kind:Log_kind.Action
          (sprintf "%s reveals an empty hand." (player_name t actor))
      in
      Ok (t, [ log ], []))
    else (
      let t = clear_reopen t in
      let hand_objs = objects_in_zone t (Zone.Hand actor) in
      let id_set = Int.Set.of_list hand_ids in
      let objects =
        List.map t.objects ~f:(fun o ->
          if Set.mem id_set o.id
          then (
            match audience with
            | Reveal_audience.Everyone -> { o with revealed_to_all = true }
            | Reveal_audience.Seats valid_targets ->
              { o with
                revealed_to_seats =
                  List.dedup_and_sort
                    ~compare:Int.compare
                    (o.revealed_to_seats @ valid_targets)
              })
          else o)
      in
      let t = { t with objects } in
      let names = List.map hand_objs ~f:(fun o -> o.card.name) |> String.concat ~sep:", " in
      let t, log =
        match audience with
        | Reveal_audience.Everyone ->
          add_log
            t
            ~actor
            ~kind:Log_kind.Action
            ~revealed_hidden_info_to:(List.map t.players ~f:(fun p -> p.seat))
            (sprintf "%s reveals their hand to everyone: %s." (player_name t actor) names)
        | Reveal_audience.Seats valid_targets ->
          let target_names =
            List.map valid_targets ~f:(player_name t) |> String.concat ~sep:", "
          in
          let public_text =
            sprintf
              "%s reveals their hand (%d cards) to %s."
              (player_name t actor)
              (List.length hand_objs)
              target_names
          in
          let priv_text =
            sprintf
              "%s reveals their hand to %s: %s."
              (player_name t actor)
              target_names
              names
          in
          let recipients =
            List.dedup_and_sort ~compare:Int.compare (actor :: valid_targets)
          in
          add_log
            t
            ~actor
            ~kind:Log_kind.Action
            ~private_texts:(List.map recipients ~f:(fun s -> s, priv_text))
            ~revealed_hidden_info_to:recipients
            public_text
      in
      Ok (t, [ log ], []))
  | Command.Hide_reveal { object_id } ->
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () =
      if obj.owner <> actor && obj.controller <> actor
      then Or_error.error_string "Only the owner or controller can hide a revealed card"
      else Ok ()
    in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id
        then { o with revealed_to_all = false; revealed_to_seats = [] }
        else o)
    in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf "%s hides a previously revealed card." (player_name t actor))
    in
    Ok (t, [ log ], [])
  | Command.Tap { object_id } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let objects =
      List.map t.objects ~f:(fun o -> if o.id = object_id then { o with tapped = true } else o)
    in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s taps %s%s."
           (player_name t actor)
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller))
    in
    Ok (t, [ log ], [ Table_event.Tapped { object_id; tapped = true; seat = actor } ])
  | Command.Untap { object_id } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let objects =
      List.map t.objects ~f:(fun o -> if o.id = object_id then { o with tapped = false } else o)
    in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s untaps %s%s."
           (player_name t actor)
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller))
    in
    Ok (t, [ log ], [ Table_event.Tapped { object_id; tapped = false; seat = actor } ])
  | Command.Untap_all { seat } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let t, untapped_ids = untap_all_for_seat t ~seat ~respect_does_not_untap:true in
    let count = List.length untapped_ids in
    let target =
      if seat = actor then "their" else sprintf "%s's" (player_name t seat)
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s untaps %s permanents (%d untapped)."
           (player_name t actor)
           target
           count)
    in
    let events =
      List.map untapped_ids ~f:(fun oid ->
        Table_event.Tapped { object_id = oid; tapped = false; seat = actor })
    in
    Ok (t, [ log ], events)
  | Command.Set_does_not_untap { object_id; does_not_untap } ->
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id then { o with does_not_untap } else o)
    in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s sets %s%s to %s."
           (player_name t actor)
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller)
           (if does_not_untap then "not untap automatically" else "untap normally"))
    in
    Ok (t, [ log ], [])
  | Command.Set_object_counter { object_id; counter; value } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let old_val = Counter_map.get obj.counters counter in
    let new_counters = Counter_map.set obj.counters ~key:counter ~data:value in
    let new_val = Counter_map.get new_counters counter in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id then { o with counters = new_counters } else o)
    in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s sets %s counters on %s%s to %d."
           (player_name t actor)
           counter
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller)
           new_val)
    in
    let ev =
      Table_event.Counter_changed
        { object_id; counter; delta = new_val - old_val; new_value = new_val }
    in
    Ok (t, [ log ], [ ev ])
  | Command.Adjust_object_counter { object_id; counter; delta } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let old_val = Counter_map.get obj.counters counter in
    let new_counters = Counter_map.adjust obj.counters ~key:counter ~delta in
    let new_val = Counter_map.get new_counters counter in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id then { o with counters = new_counters } else o)
    in
    let sign = if delta >= 0 then sprintf "+%d" delta else Int.to_string delta in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s adjusts %s counters on %s%s by %s (now %d)."
           (player_name t actor)
           counter
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller)
           sign
           new_val)
    in
    let ev =
      Table_event.Counter_changed
        { object_id; counter; delta = new_val - old_val; new_value = new_val }
    in
    Ok (t, [ log ], [ ev ])
  | Command.Set_player_counter { seat; counter; value } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let t =
      update_player t seat ~f:(fun p ->
        { p with counters = Counter_map.set p.counters ~key:counter ~data:value })
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s sets %s's %s counters to %d."
           (player_name t actor)
           (player_name t seat)
           counter
           (Int.max 0 value))
    in
    Ok (t, [ log ], [])
  | Command.Adjust_player_counter { seat; counter; delta } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let new_val =
      match find_player t seat with
      | Some p -> Counter_map.get (Counter_map.adjust p.counters ~key:counter ~delta) counter
      | None -> 0
    in
    let t =
      update_player t seat ~f:(fun p ->
        { p with counters = Counter_map.adjust p.counters ~key:counter ~delta })
    in
    let sign = if delta >= 0 then sprintf "+%d" delta else Int.to_string delta in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s adjusts %s's %s counters by %s (now %d)."
           (player_name t actor)
           (player_name t seat)
           counter
           sign
           new_val)
    in
    Ok (t, [ log ], [])
  | Command.Set_life { seat; life } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let old_life =
      find_player t seat |> Option.value_map ~default:40 ~f:(fun p -> p.life)
    in
    let t = update_player t seat ~f:(fun p -> { p with life }) in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf "%s sets %s's life to %d." (player_name t actor) (player_name t seat) life)
    in
    let ev =
      Table_event.Life_changed { seat; delta = life - old_life; new_life = life }
    in
    Ok (t, [ log ], [ ev ])
  | Command.Adjust_life { seat; delta } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let old_life =
      find_player t seat |> Option.value_map ~default:40 ~f:(fun p -> p.life)
    in
    let new_life = old_life + delta in
    let t = update_player t seat ~f:(fun p -> { p with life = new_life }) in
    let sign = if delta >= 0 then sprintf "+%d" delta else Int.to_string delta in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s changes %s's life by %s (%d -> %d)."
           (player_name t actor)
           (player_name t seat)
           sign
           old_life
           new_life)
    in
    let ev = Table_event.Life_changed { seat; delta; new_life } in
    Ok (t, [ log ], [ ev ])
  | Command.Adjust_commander_damage
      { target_seat; source_seat; commander_name; delta; also_adjust_life } ->
    let t = clear_reopen t in
    let%bind () = check_seat t target_seat in
    let%bind () = check_seat t source_seat in
    let new_dmg = ref 0 in
    let new_life_ref = ref 40 in
    let t =
      update_player t target_seat ~f:(fun p ->
        let found = ref false in
        let updated =
          List.filter_map p.commander_damage ~f:(fun entry ->
            if entry.from_seat = source_seat
               && String.equal entry.commander_name commander_name
            then (
              found := true;
              let dmg = Int.max 0 (entry.damage + delta) in
              new_dmg := dmg;
              if dmg = 0 then None else Some { entry with damage = dmg })
            else Some entry)
        in
        let commander_damage =
          if !found
          then updated
          else if delta > 0
          then (
            new_dmg := delta;
            updated @ [ { Commander_damage_entry.from_seat = source_seat; commander_name; damage = delta } ])
          else updated
        in
        let life = if also_adjust_life then p.life - delta else p.life in
        new_life_ref := life;
        { p with commander_damage; life })
    in
    let sign = if delta >= 0 then sprintf "+%d" delta else Int.to_string delta in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s records %s commander damage on %s from %s (%s) — total %d%s."
           (player_name t actor)
           sign
           (player_name t target_seat)
           commander_name
           (player_name t source_seat)
           !new_dmg
           (if also_adjust_life then " (life adjusted)" else ""))
    in
    let events =
      if also_adjust_life
      then
        [ Table_event.Life_changed
            { seat = target_seat; delta = -delta; new_life = !new_life_ref }
        ]
      else []
    in
    Ok (t, [ log ], events)
  | Command.Adjust_commander_casts { seat; commander_name; delta } ->
    let t = clear_reopen t in
    let%bind () = check_seat t seat in
    let t = record_commander_cast t ~seat ~commander_name ~delta in
    let sign = if delta >= 0 then sprintf "+%d" delta else Int.to_string delta in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s adjusts commander cast count for %s (%s) by %s."
           (player_name t actor)
           commander_name
           (player_name t seat)
           sign)
    in
    Ok (t, [ log ], [])
  | Command.Create_token { card; count; position } ->
    let t = clear_reopen t in
    let count = Int.clamp_exn count ~min:1 ~max:50 in
    let token_card = { card with is_token = true; is_permanent = true } in
    let t, created_ids_rev =
      List.fold (List.init count ~f:Fn.id) ~init:(t, []) ~f:(fun (acc, ids) i ->
        let id, acc = alloc_object_id acc in
        let z_index, acc = alloc_z_index acc in
        let pos =
          match position with
          | Some p ->
            Position.clamp
              { Position.x = p.x +. (Float.of_int i *. 0.35)
              ; y = p.y +. (Float.of_int i *. 0.25)
              }
          | None ->
            default_battlefield_position acc ~seat:actor ~card:token_card ~face_down:false
        in
        let obj : Table_object.t =
          { id
          ; card = token_card
          ; owner = actor
          ; controller = actor
          ; zone = Zone.Battlefield actor
          ; tapped = false
          ; does_not_untap = false
          ; face_down = false
          ; active_face = 0
          ; flipped = false
          ; counters = Counter_map.empty
          ; attached_to = None
          ; note = ""
          ; position = pos
          ; z_index
          ; hand_index = None
          ; stack_count = 1
          ; is_commander = false
          ; revealed_to_all = false
          ; revealed_to_seats = []
          }
        in
        { acc with objects = acc.objects @ [ obj ] }, id :: ids)
    in
    let created_ids = List.rev created_ids_rev in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s creates %d %s token%s."
           (player_name t actor)
           count
           token_card.name
           (if count = 1 then "" else "s"))
    in
    let ev =
      Table_event.Token_created
        { object_ids = created_ids; seat = actor; name = token_card.name; count }
    in
    Ok (t, [ log ], [ ev ])
  | Command.Copy_object { object_id; position } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let%bind () =
      if obj.face_down && obj.controller <> actor
      then Or_error.error_string "Cannot copy a face-down object you do not control"
      else Ok ()
    in
    let token_card = { obj.card with is_token = true; is_permanent = true } in
    let id, t = alloc_object_id t in
    let z_index, t = alloc_z_index t in
    let pos =
      match position with
      | Some p -> Position.clamp p
      | None ->
        default_battlefield_position t ~seat:actor ~card:token_card ~face_down:false
    in
    let copy_obj : Table_object.t =
      { id
      ; card = token_card
      ; owner = actor
      ; controller = actor
      ; zone = Zone.Battlefield actor
      ; tapped = false
      ; does_not_untap = false
      ; face_down = false
      ; active_face = obj.active_face
      ; flipped = obj.flipped
      ; counters = Counter_map.empty
      ; attached_to = None
      ; note = "Copy"
      ; position = pos
      ; z_index
      ; hand_index = None
      ; stack_count = 1
      ; is_commander = false
      ; revealed_to_all = false
      ; revealed_to_seats = []
      }
    in
    let t = { t with objects = t.objects @ [ copy_obj ] } in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s creates a token copy of %s."
           (player_name t actor)
           (Table_object.active_face_name obj))
    in
    let ev =
      Table_event.Token_created
        { object_ids = [ id ]; seat = actor; name = token_card.name; count = 1 }
    in
    Ok (t, [ log ], [ ev ])
  | Command.Remove_token { object_id } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_object_accessible ~actor obj in
    let%bind () =
      if obj.face_down && obj.controller <> actor && obj.owner <> actor
      then
        Or_error.error_string
          "Cannot remove another player's face-down object without their action"
      else Ok ()
    in
    let%bind () =
      if not obj.card.is_token
      then Or_error.error_string "Only tokens can be removed from the game entirely"
      else Ok ()
    in
    let t = detach_dependents t object_id in
    let t = remove_arrows_for_object t object_id in
    let t = remove_stack_item_for_card t object_id in
    let t = { t with objects = List.filter t.objects ~f:(fun o -> o.id <> object_id) } in
    let t =
      match obj.zone with
      | Zone.Hand s -> reindex_hand t s
      | _ -> t
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s removes token %s%s."
           (player_name t actor)
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller))
    in
    Ok (t, [ log ], [])
  | Command.Attach { object_id; target_object_id } ->
    let t = clear_reopen t in
    if object_id = target_object_id
    then Or_error.error_string "Cannot attach an object to itself"
    else (
      let%bind obj =
        match find_object t object_id with
        | Some o -> Ok o
        | None -> Or_error.errorf "Object %d not found" object_id
      in
      let%bind target =
        match find_object t target_object_id with
        | Some o -> Ok o
        | None -> Or_error.errorf "Target object %d not found" target_object_id
      in
      let%bind () =
        match obj.zone, target.zone with
        | Zone.Battlefield _, Zone.Battlefield _ -> Ok ()
        | _ -> Or_error.error_string "Can only attach permanents on the battlefield"
      in
      let%bind () =
        if would_create_attachment_cycle t ~source_id:object_id ~target_id:target_object_id
        then Or_error.error_string "Cannot create circular attachment"
        else Ok ()
      in
      let objects =
        List.map t.objects ~f:(fun o ->
          if o.id = object_id then { o with attached_to = Some target_object_id } else o)
      in
      let t, log =
        add_log
          { t with objects }
          ~actor
          ~kind:Log_kind.Action
          (sprintf
             "%s attaches %s to %s."
             (player_name t actor)
             (public_object_label obj)
             (public_object_label target))
      in
      Ok (t, [ log ], []))
  | Command.Detach { object_id } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id then { o with attached_to = None } else o)
    in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s detaches %s%s."
           (player_name t actor)
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller))
    in
    Ok (t, [ log ], [])
  | Command.Set_face_down { object_id; face_down } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let%bind () =
      if obj.face_down && (not face_down) && obj.controller <> actor && obj.owner <> actor
      then Or_error.error_string "Cannot turn another player's face-down object face-up"
      else Ok ()
    in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id then { o with face_down } else o)
    in
    let text =
      if face_down
      then
        sprintf
          "%s turns %s%s face-down."
          (player_name t actor)
          (public_object_label obj)
          (owner_prefix t ~actor ~subject_seat:obj.controller)
      else
        sprintf
          "%s turns %s%s face-up."
          (player_name t actor)
          (Table_object.active_face_name obj)
          (owner_prefix t ~actor ~subject_seat:obj.controller)
    in
    let t, log = add_log { t with objects } ~actor ~kind:Log_kind.Action text in
    Ok (t, [ log ], [])
  | Command.Transform { object_id } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let face_count = Int.max 1 (List.length obj.card.faces) in
    let next_face = (obj.active_face + 1) mod face_count in
    let updated = { obj with active_face = next_face } in
    let objects =
      List.map t.objects ~f:(fun o -> if o.id = object_id then updated else o)
    in
    let text =
      if obj.face_down
      then
        sprintf
          "%s transforms a face-down card%s."
          (player_name t actor)
          (owner_prefix t ~actor ~subject_seat:obj.controller)
      else
        sprintf
          "%s transforms %s into %s%s."
          (player_name t actor)
          (Table_object.active_face_name obj)
          (Table_object.active_face_name updated)
          (owner_prefix t ~actor ~subject_seat:obj.controller)
    in
    let t, log = add_log { t with objects } ~actor ~kind:Log_kind.Action text in
    Ok (t, [ log ], [])
  | Command.Flip { object_id } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id then { o with flipped = not o.flipped } else o)
    in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s flips %s%s."
           (player_name t actor)
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller))
    in
    Ok (t, [ log ], [])
  | Command.Change_controller { object_id; new_controller } ->
    let t = clear_reopen t in
    let%bind () = check_seat t new_controller in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let%bind () =
      if obj.face_down && obj.controller <> actor && obj.owner <> actor
      then Or_error.error_string "Cannot change controller of another player's face-down card"
      else Ok ()
    in
    let new_zone =
      match obj.zone with
      | Zone.Battlefield _ -> Zone.Battlefield new_controller
      | other -> other
    in
    let new_pos =
      match new_zone with
      | Zone.Battlefield seat ->
        if Zone.equal obj.zone new_zone
        then obj.position
        else default_battlefield_position t ~seat ~card:obj.card ~face_down:obj.face_down
      | _ -> obj.position
    in
    let z_index, t =
      match new_zone with
      | Zone.Battlefield _ -> alloc_z_index t
      | _ -> obj.z_index, t
    in
    let objects =
      List.map t.objects ~f:(fun o ->
        if o.id = object_id
        then
          { o with controller = new_controller; zone = new_zone; position = new_pos; z_index }
        else o)
    in
    let stack =
      List.map t.stack ~f:(fun item ->
        match item.kind with
        | Stack_item_kind.Card cid when cid = object_id ->
          { item with controller = new_controller }
        | _ -> item)
    in
    let t, log =
      add_log
        { t with objects; stack }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s gives control of %s to %s."
           (player_name t actor)
           (public_object_label obj)
           (player_name t new_controller))
    in
    let events =
      if not (Zone.equal obj.zone new_zone)
      then
        [ Table_event.Moved
            { object_id = Some object_id
            ; old_object_id = Some object_id
            ; from_zone = obj.zone
            ; to_zone = new_zone
            ; seat = actor
            }
        ]
      else []
    in
    Ok (t, [ log ], events)
  | Command.Set_note { object_id; note } ->
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_public_zone ~actor obj in
    let note = String.strip note in
    let objects =
      List.map t.objects ~f:(fun o -> if o.id = object_id then { o with note } else o)
    in
    let t, log =
      add_log
        { t with objects }
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s sets note on %s%s to \"%s\"."
           (player_name t actor)
           (public_object_label obj)
           (owner_prefix t ~actor ~subject_seat:obj.controller)
           note)
    in
    Ok (t, [ log ], [])
  | Command.Cast { object_id; targets } ->
    let t = clear_reopen t in
    let%bind obj =
      match find_object t object_id with
      | Some o -> Ok o
      | None -> Or_error.errorf "Object %d not found" object_id
    in
    let%bind () = check_object_accessible ~actor obj in
    let%bind () =
      if Zone.equal obj.zone Zone.Stack
      then Or_error.error_string "Card is already on the stack"
      else Ok ()
    in
    let%bind () =
      if obj.face_down && obj.controller <> actor && obj.owner <> actor
      then Or_error.error_string "Cannot cast another player's face-down card"
      else Ok ()
    in
    let%bind () = List.fold_result targets ~init:() ~f:(fun () tgt -> check_target_not_hidden t tgt) in
    let from_command_zone =
      match obj.zone with
      | Zone.Command _ -> true
      | _ -> false
    in
    let t =
      if from_command_zone && obj.is_commander
      then record_commander_cast t ~seat:obj.owner ~commander_name:obj.card.name ~delta:1
      else t
    in
    let t, moved =
      move_object_internal t obj ~dest:Zone_destination.Stack ~face_down:(Some false)
    in
    let moved = { moved with controller = actor } in
    let t =
      { t with
        objects =
          List.map t.objects ~f:(fun o -> if o.id = moved.id then moved else o)
      }
    in
    let sid, t = alloc_stack_item_id t in
    let item : Stack_item.t =
      { id = sid
      ; controller = actor
      ; kind = Stack_item_kind.Card moved.id
      ; targets
      }
    in
    let new_arrows =
      List.map targets ~f:(fun target ->
        { Arrow.source = Arrow_source.Stack_item sid; target })
    in
    let arrows = t.arrows @ new_arrows in
    let t = stop_opponent_autopass t ~actor in
    let t =
      { t with
        stack = item :: t.stack
      ; arrows
      ; priority = Some actor
      ; passed_seats = []
      }
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s casts %s%s."
           (player_name t actor)
           moved.card.name
           (if from_command_zone then " from the command zone" else ""))
    in
    let events =
      [ Table_event.Moved
          { object_id = Some moved.id
          ; old_object_id = Some obj.id
          ; from_zone = obj.zone
          ; to_zone = Zone.Stack
          ; seat = actor
          }
      ; Table_event.Spell_cast
          { stack_item_id = sid
          ; object_id = Some moved.id
          ; seat = actor
          ; label = moved.card.name
          ; targets
          }
      ]
      @ List.map new_arrows ~f:(fun arrow -> Table_event.Arrow_added { arrow })
      @ [ Table_event.Priority_changed { priority = Some actor } ]
    in
    Ok (t, [ log ], events)
  | Command.Add_stack_placeholder { label; source_object_id; targets } ->
    let t = clear_reopen t in
    let clean_label = String.strip label in
    let%bind () =
      if String.is_empty clean_label
      then Or_error.error_string "Stack placeholder label cannot be empty"
      else Ok ()
    in
    let%bind () =
      match source_object_id with
      | None -> Ok ()
      | Some oid ->
        (match find_object t oid with
         | Some obj when Zone.is_hidden obj.zone ->
           Or_error.error_string "Cannot reference a hidden card as stack source"
         | _ -> Ok ())
    in
    let%bind () = List.fold_result targets ~init:() ~f:(fun () tgt -> check_target_not_hidden t tgt) in
    let sid, t = alloc_stack_item_id t in
    let item : Stack_item.t =
      { id = sid
      ; controller = actor
      ; kind = Stack_item_kind.Placeholder { label = clean_label; source_object_id }
      ; targets
      }
    in
    let new_arrows =
      List.map targets ~f:(fun target ->
        { Arrow.source = Arrow_source.Stack_item sid; target })
    in
    let arrows = t.arrows @ new_arrows in
    let t = stop_opponent_autopass t ~actor in
    let t =
      { t with
        stack = item :: t.stack
      ; arrows
      ; priority = Some actor
      ; passed_seats = []
      }
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf "%s puts '%s' on the stack." (player_name t actor) clean_label)
    in
    let events =
      [ Table_event.Spell_cast
          { stack_item_id = sid
          ; object_id = source_object_id
          ; seat = actor
          ; label = clean_label
          ; targets
          }
      ]
      @ List.map new_arrows ~f:(fun arrow -> Table_event.Arrow_added { arrow })
      @ [ Table_event.Priority_changed { priority = Some actor } ]
    in
    Ok (t, [ log ], events)
  | Command.Add_target_arrow { source; target } ->
    let%bind () = check_arrow_source_not_hidden t source in
    let%bind () = check_target_not_hidden t target in
    let arrow = { Arrow.source; target } in
    let arrows =
      if List.mem t.arrows arrow ~equal:Arrow.equal
      then t.arrows
      else t.arrows @ [ arrow ]
    in
    let stack =
      match source with
      | Arrow_source.Stack_item sid ->
        List.map t.stack ~f:(fun item ->
          if item.id = sid && not (List.mem item.targets target ~equal:Target.equal)
          then { item with targets = item.targets @ [ target ] }
          else item)
      | Arrow_source.Object _ -> t.stack
    in
    let target_label =
      match target with
      | Target.Player s -> player_name t s
      | Target.Object oid ->
        (match find_object t oid with
         | Some o -> public_object_label o
         | None -> sprintf "object #%d" oid)
      | Target.Stack_item sid -> sprintf "stack item #%d" sid
    in
    let source_label =
      match source with
      | Arrow_source.Stack_item sid -> sprintf "stack item #%d" sid
      | Arrow_source.Object oid ->
        (match find_object t oid with
         | Some o -> public_object_label o
         | None -> sprintf "object #%d" oid)
    in
    let t, log =
      add_log
        { t with arrows; stack }
        ~actor
        ~kind:Log_kind.Action
        (sprintf "%s targets %s with %s." (player_name t actor) target_label source_label)
    in
    Ok (t, [ log ], [ Table_event.Arrow_added { arrow } ])
  | Command.Remove_target_arrow { source; target } ->
    let arrow = { Arrow.source; target } in
    let arrows = List.filter t.arrows ~f:(fun a -> not (Arrow.equal a arrow)) in
    let stack =
      match source with
      | Arrow_source.Stack_item sid ->
        List.map t.stack ~f:(fun item ->
          if item.id = sid
          then { item with targets = List.filter item.targets ~f:(fun x -> not (Target.equal x target)) }
          else item)
      | Arrow_source.Object _ -> t.stack
    in
    Ok ({ t with arrows; stack }, [], [])
  | Command.Clear_arrows ->
    let stack = List.map t.stack ~f:(fun item -> { item with targets = [] }) in
    let t, log =
      add_log
        { t with arrows = []; stack }
        ~actor
        ~kind:Log_kind.Action
        (sprintf "%s clears all target arrows." (player_name t actor))
    in
    Ok (t, [ log ], [])
  | Command.Pass_priority ->
    let seat_to_pass = Option.value t.priority ~default:actor in
    (* Allow passing for yourself when you have priority; if another seat currently
       holds priority, still allow manual pass for the actor (adding actor to passed)
       or advance if actor holds priority. *)
    let t, logs, events =
      if seat_to_pass = actor
      then pass_priority_internal ~auto_depth:0 t ~seat:actor ~is_auto:false [] []
      else (
        (* Manual out-of-order pass: record actor as passed without blocking *)
        let passed_seats =
          if List.mem t.passed_seats actor ~equal:Int.equal
          then t.passed_seats
          else t.passed_seats @ [ actor ]
        in
        let t = { t with passed_seats } in
        let t, log =
          add_log
            t
            ~actor
            ~kind:Log_kind.Turn
            (sprintf "%s pre-passes priority." (player_name t actor))
        in
        t, [ log ], [])
    in
    Ok (t, logs, events)
  | Command.Reopen_priority ->
    let t = update_player t actor ~f:(fun p -> { p with auto_pass = Auto_pass.Off }) in
    let t, step_msg, turn_events =
      match t.reopen_snapshot with
      | Some snap when List.is_empty t.passed_seats ->
        ( { t with
            turn_number = snap.turn_number
          ; active_player = snap.active_player
          ; step = snap.step
          ; priority = Some actor
          ; passed_seats = []
          ; reopen_snapshot = None
          }
        , sprintf " (reopened %s)" (Step.to_string snap.step)
        , [ Table_event.Turn_changed
              { turn_number = snap.turn_number
              ; active_player = snap.active_player
              ; step = snap.step
              }
          ] )
      | _ ->
        { t with priority = Some actor; passed_seats = []; reopen_snapshot = None }, "", []
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Turn
        (sprintf
           "%s says: Hold on, I have a response! Priority reopened%s."
           (player_name t actor)
           step_msg)
    in
    let events = turn_events @ [ Table_event.Priority_changed { priority = Some actor } ] in
    Ok (t, [ log ], events)
  | Command.Set_auto_pass { mode } ->
    let t = update_player t actor ~f:(fun p -> { p with auto_pass = mode }) in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Turn
        (sprintf "%s sets auto-pass: %s." (player_name t actor) (Auto_pass.to_string mode))
    in
    let t, extra_logs, events = run_auto_pass ~auto_depth:0 t [ log ] [] in
    Ok (t, extra_logs, events)
  | Command.Resolve_top_of_stack ->
    let t = clear_reopen t in
    if List.is_empty t.stack
    then Or_error.error_string "The stack is empty"
    else (
      let t, logs, events = resolve_top_stack_internal ~auto_depth:0 t [] [] in
      Ok (t, logs, events))
  | Command.Counter_stack_item { stack_item_id } ->
    let t = clear_reopen t in
    let%bind item =
      match List.find t.stack ~f:(fun i -> i.id = stack_item_id) with
      | Some i -> Ok i
      | None -> Or_error.errorf "Stack item %d not found" stack_item_id
    in
    let%bind () =
      match item.kind with
      | Stack_item_kind.Placeholder _ -> Ok ()
      | Stack_item_kind.Card obj_id ->
        (match find_object t obj_id with
         | Some obj when obj.face_down && obj.controller <> actor && obj.owner <> actor ->
           Or_error.error_string
             "Cannot counter another player's face-down spell without their action"
         | _ -> Ok ())
    in
    let t = { t with stack = List.filter t.stack ~f:(fun i -> i.id <> stack_item_id) } in
    let t = remove_arrows_for_stack_item t stack_item_id in
    let t, label, move_events =
      match item.kind with
      | Stack_item_kind.Placeholder { label; _ } -> t, sprintf "'%s'" label, []
      | Stack_item_kind.Card obj_id ->
        (match find_object t obj_id with
         | None -> t, "spell", []
         | Some obj ->
           let t, moved =
             move_object_internal
               t
               obj
               ~dest:(Zone_destination.Graveyard obj.owner)
               ~face_down:None
           in
           let ev =
             Table_event.Moved
               { object_id = Some moved.id
               ; old_object_id = Some obj.id
               ; from_zone = obj.zone
               ; to_zone = moved.zone
               ; seat = actor
               }
           in
           t, obj.card.name, [ ev ])
    in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf "%s counters %s." (player_name t actor) label)
    in
    let events =
      move_events @ [ Table_event.Stack_countered { stack_item_id; label } ]
    in
    Ok (t, [ log ], events)
  | Command.Next_step ->
    let t = clear_reopen t in
    let next_step, turn_flag = Step.next t.step in
    let t =
      match turn_flag with
      | `Same_turn -> t
      | `New_turn ->
        { t with
          turn_number = t.turn_number + 1
        ; active_player = next_seat_in_order t t.active_player
        }
    in
    let t, logs, events = enter_step ~auto_depth:0 t next_step [] [] in
    Ok (t, logs, events)
  | Command.Set_step { step } ->
    let t = clear_reopen t in
    let t, logs, events = enter_step ~auto_depth:0 t step [] [] in
    Ok (t, logs, events)
  | Command.End_turn ->
    let t = clear_reopen t in
    let t, logs, events = enter_step ~auto_depth:0 t Step.Cleanup [] [] in
    Ok (t, logs, events)
  | Command.Mulligan { free } ->
    let t = clear_reopen t in
    let hand = objects_in_zone t (Zone.Hand actor) in
    let t =
      List.fold hand ~init:t ~f:(fun acc obj ->
        let acc', _ =
          move_object_internal acc obj ~dest:(Zone_destination.Library_top actor) ~face_down:None
        in
        acc')
    in
    let t = shuffle_library_internal t ~seat:actor in
    let t =
      update_player t actor ~f:(fun p ->
        { p with mulligan_count = if free then p.mulligan_count else p.mulligan_count + 1 })
    in
    let mull_num =
      find_player t actor |> Option.value_map ~default:0 ~f:(fun p -> p.mulligan_count)
    in
    let t, mull_log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s takes a %smulligan (count: %d)."
           (player_name t actor)
           (if free then "free " else "")
           mull_num)
    in
    let t, draw_logs, draw_events =
      draw_cards_internal t ~seat:actor ~count:7 ~reason_prefix:"Mulligan: "
    in
    Ok (t, mull_log :: draw_logs, draw_events)
  | Command.Roll_die { sides } ->
    if sides < 2 || sides > 1000
    then Or_error.error_string "Die sides must be between 2 and 1000"
    else (
      let result, rng = Rng.roll_die t.rng ~sides in
      let t = { t with rng } in
      let t, log =
        add_log
          t
          ~actor
          ~kind:Log_kind.Action
          (sprintf "%s rolls a d%d: %d." (player_name t actor) sides result)
      in
      Ok (t, [ log ], []))
  | Command.Flip_coin ->
    let heads, rng = Rng.flip_coin t.rng in
    let t = { t with rng } in
    let t, log =
      add_log
        t
        ~actor
        ~kind:Log_kind.Action
        (sprintf
           "%s flips a coin: %s."
           (player_name t actor)
           (if heads then "Heads" else "Tails"))
    in
    Ok (t, [ log ], [])
  | Command.Chat { message } ->
    let clean = String.strip message in
    if String.is_empty clean
    then Or_error.error_string "Chat message cannot be empty"
    else (
      let t, log =
        add_log
          t
          ~actor
          ~kind:Log_kind.Chat
          (sprintf "%s: %s" (player_name t actor) clean)
      in
      Ok (t, [ log ], [ Table_event.Chat_posted { seat = actor; message = clean } ]))
;;

let apply t ~actor cmd =
  match apply_with_events t ~actor cmd with
  | Error _ as err -> err
  | Ok (t', logs, _events) -> Ok (t', logs)
;;

let invariant (t : t) : unit =
  Invariant.invariant ~here:[%here] t [%sexp_of: t] (fun () ->
    let n = List.length t.players in
    assert (n >= 0 && n <= Seat.max_seats);
    List.iteri t.players ~f:(fun idx (p : Player.t) -> assert (p.seat = idx));
    if n = 0
    then (
      assert (t.active_player = 0);
      assert (Option.is_none t.priority);
      assert (List.is_empty t.passed_seats);
      assert (Option.is_none t.reopen_snapshot);
      assert (List.is_empty t.objects);
      assert (List.is_empty t.stack);
      assert (List.is_empty t.arrows);
      assert (List.is_empty t.library_views))
    else (
      assert (valid_seat t t.active_player);
      Option.iter t.priority ~f:(fun s -> assert (valid_seat t s));
      assert (not (List.contains_dup t.passed_seats ~compare:Int.compare));
      List.iter t.passed_seats ~f:(fun s -> assert (valid_seat t s));
      Option.iter t.reopen_snapshot ~f:(fun (snap : Reopen_snapshot.t) ->
        assert (snap.turn_number >= 1 && valid_seat t snap.active_player)));
    let object_by_id =
      List.fold t.objects ~init:Int.Map.empty ~f:(fun acc (o : Table_object.t) ->
        assert (not (Map.mem acc o.id));
        assert (o.id >= 1 && o.id < t.next_object_id);
        assert (valid_seat t o.owner);
        assert (valid_seat t o.controller);
        assert (o.stack_count >= 1);
        assert (not (List.contains_dup o.revealed_to_seats ~compare:Int.compare));
        List.iter o.revealed_to_seats ~f:(fun s -> assert (valid_seat t s));
        Map.set acc ~key:o.id ~data:o)
    in
    List.iter t.objects ~f:(fun (o : Table_object.t) ->
      (match o.zone with
       | Zone.Library s
       | Zone.Hand s
       | Zone.Graveyard s
       | Zone.Exile s
       | Zone.Command s -> assert (valid_seat t s)
       | Zone.Battlefield s -> assert (valid_seat t s && s = o.controller)
       | Zone.Stack ->
         let matching =
           List.count t.stack ~f:(fun (item : Stack_item.t) ->
             match item.kind with
             | Stack_item_kind.Card cid -> cid = o.id
             | Stack_item_kind.Placeholder _ -> false)
         in
         assert (matching = 1));
      match o.attached_to with
      | None -> ()
      | Some target_id ->
        assert (o.id <> target_id);
        assert (
          match o.zone with
          | Zone.Battlefield _ -> true
          | _ -> false);
        (match Map.find object_by_id target_id with
         | Some target_obj ->
           assert (
             match target_obj.zone with
             | Zone.Battlefield _ -> true
             | _ -> false)
         | None -> assert false);
        let max_steps = Map.length object_by_id in
        let rec check_acyclic current steps visited =
          assert (steps <= max_steps);
          assert (not (Set.mem visited current));
          let visited = Set.add visited current in
          match Map.find object_by_id current with
          | None -> assert false
          | Some curr_obj ->
            (match curr_obj.attached_to with
             | None -> ()
             | Some next_id -> check_acyclic next_id (steps + 1) visited)
        in
        check_acyclic target_id 1 (Int.Set.singleton o.id));
    let stack_ids =
      List.fold t.stack ~init:Int.Set.empty ~f:(fun acc (item : Stack_item.t) ->
        assert (not (Set.mem acc item.id));
        assert (item.id >= 1 && item.id < t.next_stack_item_id);
        assert (valid_seat t item.controller);
        (match item.kind with
         | Stack_item_kind.Card oid ->
           (match Map.find object_by_id oid with
            | Some obj -> assert (Zone.equal obj.zone Zone.Stack)
            | None -> assert false)
         | Stack_item_kind.Placeholder _ ->
           (* Source objects may leave the table or be re-minted before a placeholder resolves. *)
           ());
        Set.add acc item.id)
    in
    List.iter t.arrows ~f:(fun (arrow : Arrow.t) ->
      (match arrow.source with
       | Arrow_source.Object oid -> assert (Map.mem object_by_id oid)
       | Arrow_source.Stack_item sid -> assert (Set.mem stack_ids sid));
      match arrow.target with
      | Target.Object oid -> assert (Map.mem object_by_id oid)
      | Target.Stack_item sid -> assert (Set.mem stack_ids sid)
      | Target.Player s -> assert (valid_seat t s));
    assert (
      not
        (List.contains_dup
           (List.map t.library_views ~f:(fun (lv : Library_view_spec.t) -> lv.seat))
           ~compare:Int.compare));
    List.iter t.library_views ~f:(fun (lv : Library_view_spec.t) ->
      assert (valid_seat t lv.seat)))
;;
