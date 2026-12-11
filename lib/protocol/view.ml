open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Stack_entry_view = struct
  type t =
    { stack_id : Ids.Stack_item_id.t
    ; source_card_id : Ids.Card_instance_id.t
    ; controller : Seat.t
    ; card_name : string
    ; oracle_text : string
    ; target : Action.Target.t option
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Hand_card_view = struct
  type t =
    { instance_id : Ids.Card_instance_id.t
    ; oracle : Card.Oracle_card.t
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Public_player_summary = struct
  type t =
    { seat : Seat.t
    ; deck_name : string
    ; alive : bool
    ; life : int
    ; hand_count : int
    ; library_count : int
    ; graveyard_top : string list
    ; command_zone : Hand_card_view.t list
    ; commander_casts : int
    ; commander_damage_taken : (Seat.t * int) list
    ; open_mana_sources : int
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Seat_view = struct
  type t =
    { game_id : Ids.Game_id.t
    ; for_seat : Seat.t
    ; turn : int
    ; active_seat : Seat.t
    ; priority_seat : Seat.t
    ; phase : Phase.t
    ; players : Public_player_summary.t list
    ; battlefield : Card.Permanent_view.t list
    ; stack : Stack_entry_view.t list
    ; my_hand : Hand_card_view.t list
    ; privately_revealed_to_me : (Seat.t * Hand_card_view.t) list
    ; recent_talk : Table_talk.Public_utterance.t list
    ; recent_public_log : string list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let target_to_string = function
    | None -> ""
    | Some (Action.Target.Player s) -> sprintf " -> %s" (Seat.to_string s)
    | Some (Permanent id) -> sprintf " -> %s" (Ids.Card_instance_id.to_string id)
    | Some (Stack_item id) -> sprintf " -> %s" (Ids.Stack_item_id.to_string id)
  ;;

  let to_prompt_text ?(include_verbatim_talk = false) ?social_ledger t =
    let buf = Buffer.create 1024 in
    let add fmt = ksprintf (fun s -> Buffer.add_string buf s) fmt in
    (* 1. Stable-first: deduplicated non-land Oracle glossary (sorted by card name) *)
    let seen_nonlands = String.Table.create () in
    let record_oracle (o : Card.Oracle_card.t) =
      if (not (Card.Oracle_card.is_land o)) && not (String.is_empty (String.strip o.oracle_text))
      then Hashtbl.set seen_nonlands ~key:o.name ~data:o.oracle_text
    in
    List.iter t.battlefield ~f:(fun p -> record_oracle p.oracle);
    List.iter t.my_hand ~f:(fun c -> record_oracle c.oracle);
    List.iter t.players ~f:(fun p ->
      List.iter p.command_zone ~f:(fun c -> record_oracle c.oracle));
    let glossary =
      Hashtbl.to_alist seen_nonlands
      |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    in
    if not (List.is_empty glossary)
    then (
      add "CARD ORACLE GLOSSARY:\n";
      List.iter glossary ~f:(fun (name, text) -> add "  %s: %s\n" name text));
    (* 2. Append-only public deed log so seats remember who attacked/countered/killed whom *)
    if not (List.is_empty t.recent_public_log)
    then (
      add "RECENT PUBLIC ACTIONS:\n";
      List.iter (List.take (List.rev t.recent_public_log) 10 |> List.rev) ~f:(fun line ->
        add "  %s\n" line));
    (* 3. Structured social ledger (avoids verbatim echo copying) *)
    Option.iter social_ledger ~f:(fun s -> add "YOUR SOCIAL LEDGER: %s\n" s);
    if include_verbatim_talk && not (List.is_empty t.recent_talk)
    then (
      add "RECENT TABLE CLAIMS:\n";
      List.iter (List.take (List.rev t.recent_talk) 4 |> List.rev) ~f:(fun u ->
        add "  [T%d %s]: %s\n" u.turn (Seat.to_string u.speaker) u.text));
    (* 4. Volatile turn & player summary *)
    add
      "=== TURN %d | ACTIVE: %s | PHASE: %s | YOU: %s ===\n"
      t.turn
      (Seat.to_string t.active_seat)
      (Phase.to_string t.phase)
      (Seat.to_string t.for_seat);
    add "PLAYERS:\n";
    List.iter t.players ~f:(fun p ->
      let status = if p.alive then sprintf "Life=%d" p.life else "ELIMINATED" in
      let cz =
        List.map p.command_zone ~f:(fun c -> c.oracle.name) |> String.concat ~sep:", "
      in
      let cmd_dmg =
        List.filter_map p.commander_damage_taken ~f:(fun (src, dmg) ->
          if dmg > 0 then Some (sprintf "%s:%d" (Seat.to_string src) dmg) else None)
        |> String.concat ~sep:", "
      in
      add
        "  %s (%s): %s | Hand=%d | Lib=%d | OpenMana=%d | CmdTax=+%d | CZ=[%s]%s\n"
        (Seat.to_string p.seat)
        p.deck_name
        status
        p.hand_count
        p.library_count
        p.open_mana_sources
        (p.commander_casts * 2)
        cz
        (if String.is_empty cmd_dmg then "" else sprintf " | CmdDmg=[%s]" cmd_dmg));
    (* 5. Compact battlefield: lands collapsed per seat, nonlands listed concisely *)
    add "BATTLEFIELD:\n";
    List.iter t.players ~f:(fun p ->
      let perms =
        List.filter t.battlefield ~f:(fun perm -> Seat.equal perm.controller p.seat)
      in
      let lands, nonlands =
        List.partition_tf perms ~f:(fun perm -> Card.Oracle_card.is_land perm.oracle)
      in
      if not (List.is_empty perms)
      then (
        let untapped_lands = List.filter lands ~f:(fun l -> not l.tapped) in
        let land_colors =
          List.concat_map untapped_lands ~f:(fun l ->
            match l.oracle.effect_spec with
            | Basic_or_dual_land cols -> List.map cols ~f:Card.Color.to_symbol
            | _ -> [])
          |> List.dedup_and_sort ~compare:String.compare
          |> String.concat ~sep:""
        in
        add
          "  %s: Lands=%d (%d untapped%s)"
          (Seat.to_string p.seat)
          (List.length lands)
          (List.length untapped_lands)
          (if String.is_empty land_colors then "" else sprintf ":%s" land_colors);
        if List.is_empty nonlands
        then add "\n"
        else (
          add "\n";
          List.iter nonlands ~f:(fun perm ->
            let pt =
              if Card.Oracle_card.is_creature perm.oracle
              then
                sprintf
                  " %d/%d"
                  (Card.Permanent_view.effective_power perm)
                  (Card.Permanent_view.effective_toughness perm)
              else ""
            in
            let flags =
              List.filter_opt
                [ (if perm.is_commander then Some "CMDR" else None)
                ; (if perm.tapped then Some "TAPPED" else None)
                ; (if perm.summoning_sick then Some "SICK" else None)
                ; (if perm.damage_marked > 0
                   then Some (sprintf "DMG=%d" perm.damage_marked)
                   else None)
                ]
              |> String.concat ~sep:","
            in
            add
              "    [%s] %s%s%s\n"
              (Ids.Card_instance_id.to_string perm.instance_id)
              perm.oracle.name
              pt
              (if String.is_empty flags then "" else sprintf " (%s)" flags)))));
    if not (List.is_empty t.stack)
    then (
      add "STACK (top first):\n";
      List.iter t.stack ~f:(fun s ->
        add
          "  [%s] %s by %s%s\n"
          (Ids.Stack_item_id.to_string s.stack_id)
          s.card_name
          (Seat.to_string s.controller)
          (target_to_string s.target)));
    add "YOUR HAND (%d):\n" (List.length t.my_hand);
    List.iter t.my_hand ~f:(fun c ->
      add
        "  [%s] %s %s\n"
        (Ids.Card_instance_id.to_string c.instance_id)
        c.oracle.name
        (Card.Mana_cost.to_string c.oracle.mana_cost));
    if not (List.is_empty t.privately_revealed_to_me)
    then (
      add "PRIVATELY REVEALED TO YOU:\n";
      List.iter t.privately_revealed_to_me ~f:(fun (owner, c) ->
        add
          "  (%s) [%s] %s\n"
          (Seat.to_string owner)
          (Ids.Card_instance_id.to_string c.instance_id)
          c.oracle.name));
    Buffer.contents buf
  ;;
end
