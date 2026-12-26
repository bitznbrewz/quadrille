open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Stack_entry_view = struct
  type t =
    { stack_id : Ids.Stack_item_id.t
    ; source_card_id : Ids.Card_instance_id.t
    ; controller : Seat.t
    ; owner : Seat.t option [@sexp.default None] [@yojson.default None]
    ; is_copy : bool [@sexp.default false] [@yojson.default false]
    ; is_commander : bool [@sexp.default false] [@yojson.default false]
    ; card_name : string
    ; oracle_text : string
    ; target : Action.Target.t option
    ; additional_targets : Action.Target.t list [@sexp.default []] [@yojson.default []]
    ; announcements : string list [@sexp.default []] [@yojson.default []]
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let label t = String.concat ~sep:" — " (t.card_name :: t.announcements)
  let targets t = Option.to_list t.target @ t.additional_targets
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
    ; graveyard_top_cards : Card.Oracle_card.t list
         [@sexp.default []] [@yojson.default []]
    ; command_zone : Hand_card_view.t list
    ; commander_color_identity : Card.Color.t list
         [@sexp.default []] [@yojson.default []]
    ; has_commander_identity : bool [@sexp.default false] [@yojson.default false]
    ; commander_casts : (string * int) list
    ; emblems : string list
    ; rules_status : Quadrille_core.Rules_view.player_status option
         [@yojson.default None] [@sexp.default None]
    ; commander_damage_taken : (Seat.t * string * int) list
    ; open_mana_sources : int
    ; floating_mana : (Card.Color.t option * int) list
         [@sexp.default []] [@yojson.default []]
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Revealed_zone = struct
  type t =
    | Hand
    | Library_top
    | Library_other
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
    ; revealed_card_zones : (Ids.Card_instance_id.t * Revealed_zone.t) list
         [@sexp.default []] [@yojson.default []]
    ; recent_talk : Table_talk.Public_utterance.t list
    ; recent_public_log : string list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  module Prompt_history = struct
    type view = t

    type t =
      { seen_cards : String.Hash_set.t
      ; mutable last_log_seq : int
      }

    module Pending_delta = struct
      type t =
        { new_card_names : string list
        ; new_last_log_seq : int
        }
    end

    let create () = { seen_cards = String.Hash_set.create (); last_log_seq = 0 }

    let parse_seq line =
      if not (String.is_prefix line ~prefix:"[T")
      then None
      else (
        match String.substr_index line ~pattern:"] " with
        | None -> None
        | Some close_idx ->
          let inside = String.sub line ~pos:2 ~len:(close_idx - 2) in
          (match String.lsplit2 inside ~on:'#' with
           | Some (_, seq_s) -> Int.of_string_opt (String.strip seq_s)
           | None -> None))
    ;;

    (** Pure inspection: computes unseen glossary cards and unseen log lines
        WITHOUT mutating [t]. *)
    let peek_delta t (view : view) =
      let newly_seen = String.Hash_set.create () in
      let new_cards_rev = ref [] in
      let record_oracle (o : Card.Oracle_card.t) =
        if (not (Card.Oracle_card.is_land o))
           && (not (String.is_empty (String.strip o.oracle_text)))
           && (not (Hash_set.mem t.seen_cards o.name))
           && not (Hash_set.mem newly_seen o.name)
        then (
          Hash_set.add newly_seen o.name;
          new_cards_rev := (o.name, o.oracle_text) :: !new_cards_rev)
      in
      (* Deterministic order: commanders (Seat_0..Seat_3) first, then battlefield, then hand *)
      List.iter view.players ~f:(fun p ->
        List.iter p.command_zone ~f:(fun c -> record_oracle c.oracle));
      List.iter (List.rev view.battlefield) ~f:(fun p -> record_oracle p.oracle);
      List.iter (List.rev view.my_hand) ~f:(fun c -> record_oracle c.oracle);
      let new_logs_rev = ref [] in
      let next_seq = ref t.last_log_seq in
      List.iter view.recent_public_log ~f:(fun line ->
        match parse_seq line with
        | Some seq ->
          if seq > !next_seq
          then (
            next_seq := seq;
            new_logs_rev := line :: !new_logs_rev)
        | None -> new_logs_rev := line :: !new_logs_rev);
      let new_cards = List.rev !new_cards_rev in
      let pending : Pending_delta.t =
        { new_card_names = List.map new_cards ~f:fst; new_last_log_seq = !next_seq }
      in
      new_cards, List.rev !new_logs_rev, pending
    ;;

    let commit t (delta : Pending_delta.t) =
      List.iter delta.new_card_names ~f:(Hash_set.add t.seen_cards);
      if delta.new_last_log_seq > t.last_log_seq
      then t.last_log_seq <- delta.new_last_log_seq
    ;;
  end

  let target_to_string = function
    | Action.Target.Player s -> sprintf " -> %s" (Seat.to_string s)
    | Permanent id -> sprintf " -> %s" (Ids.Card_instance_id.to_string id)
    | Stack_item id -> sprintf " -> %s" (Ids.Stack_item_id.to_string id)
  ;;

  let render_volatile_board ?(include_verbatim_talk = false) ?social_ledger t =
    let vol_buf = Buffer.create 1024 in
    let add fmt = ksprintf (fun s -> Buffer.add_string vol_buf s) fmt in
    Option.iter social_ledger ~f:(fun s -> add "YOUR SOCIAL LEDGER: %s\n" s);
    if include_verbatim_talk && not (List.is_empty t.recent_talk)
    then (
      add "RECENT TABLE CLAIMS:\n";
      List.iter (List.take (List.rev t.recent_talk) 5 |> List.rev) ~f:(fun u ->
        add "  [T%d %s]: %s\n" u.turn (Seat.to_string u.speaker) u.text));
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
        List.map p.command_zone ~f:(fun c ->
          if Seat.equal p.seat t.for_seat
          then
            sprintf
              "[%s] %s %s"
              (Ids.Card_instance_id.to_string c.instance_id)
              c.oracle.name
              (Card.Mana_cost.to_string c.oracle.mana_cost)
          else c.oracle.name)
        |> String.concat ~sep:", "
      in
      let cmd_tax =
        match p.commander_casts with
        | [] -> "+0"
        | [ _, casts ] -> sprintf "+%d" (casts * 2)
        | casts ->
          List.map casts ~f:(fun (name, n) -> sprintf "%s +%d" name (2 * n))
          |> String.concat ~sep:", "
      in
      let cmd_dmg =
        List.filter_map p.commander_damage_taken ~f:(fun (src, name, dmg) ->
          if dmg > 0 then Some (sprintf "%s %s:%d" (Seat.to_string src) name dmg) else None)
        |> String.concat ~sep:", "
      in
      add
        "  %s (%s): %s | Hand=%d | Lib=%d | OpenMana=%d | CmdTax=%s | CZ=[%s]%s\n"
        (Seat.to_string p.seat)
        p.deck_name
        status
        p.hand_count
        p.library_count
        p.open_mana_sources
        cmd_tax
        cz
        (if String.is_empty cmd_dmg then "" else sprintf " | CmdDmg=[%s]" cmd_dmg);
      Option.iter p.rules_status ~f:(fun status ->
        add
          "    Attractions=%d Junkyard=%d Visits=%d Wishboard=%d Tickets=%d\n"
          status.attraction_deck_count
          (List.length status.junkyard)
          status.visits_this_turn
          status.wishboard_count
          status.tickets;
        Option.iter status.last_visit ~f:(fun roll ->
          add
            "    Last visit roll=%d [%s]\n"
            roll.result
            (String.concat ~sep:", " roll.attractions));
        List.iter status.restricted_mana ~f:(fun (symbol, types) ->
          add "    Floating %s for %s spells only\n" symbol (String.concat ~sep:"/" types)));
      List.iter p.emblems ~f:(fun text -> add "    Emblem: %s\n" text));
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
                ; Option.map perm.prepared_spell ~f:(sprintf "PREPARED=%s")
                ; Option.map perm.rules_status ~f:(fun status ->
                    List.filter_opt
                      [ Option.some_if status.ring_bearer "RING-BEARER"
                      ; Option.map status.class_level ~f:(sprintf "CLASS=%d")
                      ; Option.some_if
                          (not (List.is_empty status.attraction_lights))
                          ("LIGHTS="
                           ^ String.concat
                               ~sep:"/"
                               (List.map status.attraction_lights ~f:Int.to_string))
                      ; Option.some_if
                          (not (List.is_empty status.midway))
                          ("MIDWAY=" ^ String.concat ~sep:"/" status.midway)
                      ]
                    |> String.concat ~sep:",")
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
          (Stack_entry_view.label s)
          (Seat.to_string s.controller)
          (List.map (Stack_entry_view.targets s) ~f:target_to_string |> String.concat)));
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
    Buffer.contents vol_buf
  ;;

  let to_prompt_text ?(include_verbatim_talk = false) ?social_ledger t =
    let stable_buf = Buffer.create 1024 in
    let add_stable fmt = ksprintf (fun s -> Buffer.add_string stable_buf s) fmt in
    let seen_nonlands = String.Table.create () in
    let record_oracle (o : Card.Oracle_card.t) =
      if (not (Card.Oracle_card.is_land o))
         && not (String.is_empty (String.strip o.oracle_text))
      then Hashtbl.set seen_nonlands ~key:o.name ~data:o.oracle_text
    in
    List.iter t.players ~f:(fun p ->
      List.iter p.command_zone ~f:(fun c -> record_oracle c.oracle));
    List.iter t.battlefield ~f:(fun p -> record_oracle p.oracle);
    List.iter t.my_hand ~f:(fun c -> record_oracle c.oracle);
    let glossary =
      Hashtbl.to_alist seen_nonlands
      |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    in
    if not (List.is_empty glossary)
    then (
      add_stable "CARD ORACLE GLOSSARY:\n";
      List.iter glossary ~f:(fun (name, text) -> add_stable "  %s: %s\n" name text));
    let log_lines = List.take (List.rev t.recent_public_log) 10 |> List.rev in
    if not (List.is_empty log_lines)
    then (
      add_stable "RECENT PUBLIC ACTIONS:\n";
      List.iter log_lines ~f:(fun line -> add_stable "  %s\n" line));
    let volatile = render_volatile_board ~include_verbatim_talk ?social_ledger t in
    Buffer.contents stable_buf ^ volatile
  ;;

  let to_delta_prompt_text ?(include_verbatim_talk = false) ?social_ledger ~history t =
    let new_cards, new_logs, pending = Prompt_history.peek_delta history t in
    let volatile = render_volatile_board ~include_verbatim_talk ?social_ledger t in
    let buf = Buffer.create (String.length volatile + 512) in
    let add fmt = ksprintf (fun s -> Buffer.add_string buf s) fmt in
    if not (List.is_empty new_cards)
    then (
      add "NEW CARD ORACLE GLOSSARY:\n";
      List.iter new_cards ~f:(fun (name, text) -> add "  %s: %s\n" name text));
    if not (List.is_empty new_logs)
    then (
      add "NEW PUBLIC ACTIONS:\n";
      List.iter new_logs ~f:(fun line -> add "  %s\n" line));
    Buffer.add_string buf volatile;
    Buffer.contents buf, pending
  ;;
end
