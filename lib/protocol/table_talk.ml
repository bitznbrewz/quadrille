open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Trigger = struct
  type t =
    | Start_of_turn of { active : Seat.t }
    | Attack_bargaining of { attacker : Seat.t }
    | High_leverage_stack of
        { caster : Seat.t
        ; spell_name : string
        }
    | Deal_reply of
        { proposer : Seat.t
        ; offer_text : string
        ; allow_counter : bool
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Public_utterance = struct
  type t =
    { seq : Ids.Event_seq.t
    ; turn : int
    ; speaker : Seat.t
    ; trigger : Trigger.t
    ; text : string
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Submission = struct
  type t =
    | Silent
    | Speak of
        { text : string
        ; private_plan : string option
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  (** Truncate to at most [max_bytes] without slicing inside a multi-byte UTF-8 sequence. *)
  let utf8_safe_prefix s ~max_bytes =
    if String.length s <= max_bytes
    then s
    else (
      let rec back i =
        if i <= 0
        then 0
        else if Char.to_int s.[i] land 0xC0 = 0x80
        then back (i - 1)
        else i
      in
      let cut = back max_bytes in
      String.prefix s cut)
  ;;

  let sanitize ~max_chars = function
    | Silent -> Silent
    | Speak { text; private_plan } ->
      let cleaned = String.strip text in
      if String.is_empty cleaned
      then Silent
      else (
        let truncated =
          if String.length cleaned <= max_chars
          then cleaned
          else utf8_safe_prefix cleaned ~max_bytes:max_chars ^ "..."
        in
        let clean_plan =
          Option.map private_plan ~f:(fun p ->
            let p = String.strip p in
            if String.length p <= 200
            then p
            else utf8_safe_prefix p ~max_bytes:200 ^ "...")
        in
        Speak { text = truncated; private_plan = clean_plan })
  ;;

  let word_trigrams s =
    let words =
      String.lowercase s
      |> String.split_on_chars
           ~on:[ ' '; '\t'; '\n'; ','; '.'; '!'; '?'; ':'; ';'; '"'; '('; ')'; '-' ]
      |> List.filter ~f:(fun w -> String.length w >= 2)
      |> Array.of_list
    in
    let n = Array.length words in
    if n < 3
    then String.Set.empty
    else
      List.init (n - 2) ~f:(fun i ->
        sprintf "%s %s %s" words.(i) words.(i + 1) words.(i + 2))
      |> String.Set.of_list
  ;;

  let is_echo ~(recent : Public_utterance.t list) ~candidate =
    let cand_grams = word_trigrams candidate in
    if Set.length cand_grams < 3
    then false
    else
      List.exists (List.take recent 8) ~f:(fun u ->
        let prev_grams = word_trigrams u.text in
        if Set.is_empty prev_grams
        then false
        else (
          let overlap = Set.length (Set.inter cand_grams prev_grams) in
          let total = Set.length cand_grams in
          Float.(Float.of_int overlap /. Float.of_int total >= 0.45)))
  ;;
end

module Deal_kind = struct
  type t =
    | Truce
    | Dont_attack_me
    | Attack_seat of { target : Seat.t }
    | Spare_board
    | Help_stop of { target : Seat.t }
    | Custom
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let to_short_string = function
    | Truce -> "truce"
    | Dont_attack_me -> "dont_attack"
    | Attack_seat { target } -> sprintf "attack_%s" (Seat.to_string target)
    | Spare_board -> "spare_board"
    | Help_stop { target } -> sprintf "help_stop_%s" (Seat.to_string target)
    | Custom -> "custom"
  ;;

  let of_string_and_target ~kind_str ~focus_seat =
    match String.lowercase (String.strip kind_str) with
    | "truce" | "nap" | "non_aggression" -> Truce
    | "dont_attack" | "dont_attack_me" | "spare_me" | "no_attack" -> Dont_attack_me
    | "spare_board" | "no_wipe" | "dont_remove" -> Spare_board
    | "attack_seat" | "attack_target" | "swing_at" ->
      (match focus_seat with
       | Some target -> Attack_seat { target }
       | None -> Custom)
    | "help_stop" | "counter_or_remove" | "stop_seat" ->
      (match focus_seat with
       | Some target -> Help_stop { target }
       | None -> Custom)
    | _ -> Custom
  ;;
end

module Deal_intent = struct
  type t =
    | Banter
    | Propose of
        { to_seat : Seat.t option
        ; kind : Deal_kind.t
        ; summary : string
        ; duration_turns : int
        }
    | Accept of { proposer : Seat.t }
    | Decline of { proposer : Seat.t }
    | Counteroffer of
        { to_seat : Seat.t
        ; kind : Deal_kind.t
        ; summary : string
        ; duration_turns : int
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let tokenize_words s =
    (* Normalize UTF-8 em-dash / curly apostrophe before splitting on word boundaries *)
    let normalized =
      String.lowercase s
      |> String.substr_replace_all ~pattern:"\xe2\x80\x94" ~with_:" "
      |> String.substr_replace_all ~pattern:"\xe2\x80\x93" ~with_:" "
      |> String.substr_replace_all ~pattern:"\xe2\x80\x99" ~with_:"'"
    in
    String.split_on_chars
      normalized
      ~on:[ ' '; '\t'; '\n'; '\r'; ','; '.'; '!'; '?'; ':'; ';'; '"'; '('; ')'; '-' ]
    |> List.filter ~f:(fun w -> not (String.is_empty w))
  ;;

  let has_word words w = List.mem words w ~equal:String.equal

  let rec has_phrase words phrase =
    match phrase with
    | [] -> true
    | _ ->
      let rec prefix_match ws ps =
        match ws, ps with
        | _, [] -> true
        | w :: wt, p :: pt when String.equal w p -> prefix_match wt pt
        | _ -> false
      in
      if prefix_match words phrase
      then true
      else (
        match words with
        | [] -> false
        | _ :: tl -> has_phrase tl phrase)
  ;;

  let negation_or_refusal_words =
    String.Set.of_list
      [ "no"
      ; "not"
      ; "nope"
      ; "never"
      ; "don't"
      ; "dont"
      ; "won't"
      ; "wont"
      ; "can't"
      ; "cant"
      ; "cannot"
      ; "decline"
      ; "declined"
      ; "refuse"
      ; "reject"
      ; "rejected"
      ; "disagree"
      ; "terrible"
      ; "bad"
      ; "awful"
      ; "rather"
      ]
  ;;

  let infer_from_text ~speaker:_ ~(trigger : Trigger.t) ~text =
    match trigger with
    | Start_of_turn _ | Attack_bargaining _ | High_leverage_stack _ ->
      (* Never manufacture a deal proposal from unparsed free text. *)
      Banter
    | Deal_reply { proposer; _ } ->
      let words = tokenize_words text in
      let has_negation = List.exists words ~f:(Set.mem negation_or_refusal_words) in
      let has_pass_on = has_phrase words [ "pass"; "on" ] in
      if has_negation || has_pass_on
      then (
        let explicit_decline =
          has_word words "decline"
          || has_word words "declined"
          || has_word words "refuse"
          || has_word words "reject"
          || has_word words "disagree"
          || has_word words "nope"
          || has_word words "never"
          || has_phrase words [ "no"; "deal" ]
          || has_phrase words [ "not"; "a"; "deal" ]
          || has_phrase words [ "terrible"; "deal" ]
          || has_phrase words [ "bad"; "deal" ]
          || has_phrase words [ "don't"; "agree" ]
          || has_phrase words [ "dont"; "agree" ]
          || has_phrase words [ "can't"; "accept" ]
          || has_phrase words [ "cant"; "accept" ]
          || has_phrase words [ "cannot"; "accept" ]
          || has_pass_on
        in
        if explicit_decline then Decline { proposer } else Banter)
      else (
        let unambiguous_accept =
          (match words with
           | "deal" :: _ | "accepted" :: _ | "agreed" :: _ -> true
           | _ -> false)
          || has_phrase words [ "i"; "accept" ]
          || has_phrase words [ "i"; "agree" ]
          || has_phrase words [ "i"; "take"; "your"; "deal" ]
          || has_phrase words [ "you"; "have"; "a"; "deal" ]
          || has_phrase words [ "you"; "got"; "a"; "deal" ]
          || has_phrase words [ "sounds"; "good" ]
          || has_phrase words [ "pact"; "stands" ]
        in
        if unambiguous_accept then Accept { proposer } else Banter)
  ;;
end

module Deal_status = struct
  type t =
    | Active
    | Honored
    | Broken
    | Expired
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Deal_entry = struct
  type t =
    { proposer : Seat.t
    ; counterparty : Seat.t
    ; kind : Deal_kind.t
    ; summary : string
    ; turn_made : int
    ; expires_turn : int
    ; status : Deal_status.t
    ; created_seq : int
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Public_deed = struct
  type t =
    | Combat_damage of
        { seq : int
        ; attacker : Seat.t
        ; victim : Seat.t
        ; amount : int
        }
    | Destroyed_permanent of
        { seq : int
        ; actor : Seat.t
        ; victim : Seat.t
        ; card_name : string
        ; spell_name : string
        }
    | Countered_spell of
        { seq : int
        ; actor : Seat.t
        ; victim : Seat.t
        ; card_name : string
        }
    | Spell_damage of
        { seq : int
        ; actor : Seat.t
        ; victim : Seat.t
        ; amount : int
        ; spell_name : string
        }
  [@@deriving sexp, compare, equal]

  let seq = function
    | Combat_damage { seq; _ }
    | Destroyed_permanent { seq; _ }
    | Countered_spell { seq; _ }
    | Spell_damage { seq; _ } -> seq
  ;;

  let seat_of_prefix s =
    if String.is_prefix s ~prefix:"Seat_0"
    then Some Seat.Seat_0
    else if String.is_prefix s ~prefix:"Seat_1"
    then Some Seat.Seat_1
    else if String.is_prefix s ~prefix:"Seat_2"
    then Some Seat.Seat_2
    else if String.is_prefix s ~prefix:"Seat_3"
    then Some Seat.Seat_3
    else None
  ;;

  let seat_of_exact s =
    match String.strip s with
    | "Seat_0" -> Some Seat.Seat_0
    | "Seat_1" -> Some Seat.Seat_1
    | "Seat_2" -> Some Seat.Seat_2
    | "Seat_3" -> Some Seat.Seat_3
    | _ -> None
  ;;

  (** Parse "[T05 #0123] body..." -> Some (5, 123, "body...") *)
  let parse_log_header line =
    if not (String.is_prefix line ~prefix:"[T")
    then None
    else (
      match String.substr_index line ~pattern:"] " with
      | None -> None
      | Some close_idx ->
        let inside = String.sub line ~pos:2 ~len:(close_idx - 2) in
        let body = String.drop_prefix line (close_idx + 2) in
        (match String.lsplit2 inside ~on:'#' with
         | None -> None
         | Some (t_part, seq_part) ->
           (match
              Int.of_string_opt (String.strip t_part), Int.of_string_opt (String.strip seq_part)
            with
            | Some turn, Some seq -> Some (turn, seq, body)
            | _ -> None)))
  ;;

  let is_non_rules_line body =
    String.is_prefix body ~prefix:"TALK "
    || String.is_prefix body ~prefix:"DEAL "
    || String.is_prefix body ~prefix:"[ILLEGAL ACTION]"
    || String.is_prefix body ~prefix:"[FALLBACK"
    || String.is_prefix body ~prefix:"[TIMEOUT"
    || String.is_prefix body ~prefix:"GAME START"
    || String.is_prefix body ~prefix:"=== GAME OVER"
  ;;

  let parse_deeds_since ?active_seat ~after_seq (lines : string list) : int * t list =
    let max_seq = ref after_seq in
    let current_attacker = ref None in
    let last_caster_of_card = String.Table.create () in
    let pending_destroys : (int * Seat.t * string) list ref = ref [] in
    let last_burn_resolve : (Seat.t * string * int) option ref = ref None in
    let deeds_rev = ref [] in
    let emit_if_new seq deed =
      if seq > after_seq then deeds_rev := deed :: !deeds_rev
    in
    List.iter lines ~f:(fun line ->
      match parse_log_header line with
      | None -> ()
      | Some (_turn, seq, body) ->
        if seq > !max_seq then max_seq := seq;
        if is_non_rules_line body
        then ()
        else if String.is_prefix body ~prefix:"--- Turn "
        then (
          current_attacker := None;
          pending_destroys := [];
          last_burn_resolve := None)
        else if String.is_substring body ~substring:" attacked with "
        then (
          current_attacker := seat_of_prefix body;
          pending_destroys := [];
          last_burn_resolve := None)
        else if String.is_prefix body ~prefix:"Combat: "
        then (
          pending_destroys := [];
          last_burn_resolve := None;
          let eff_attacker =
            match !current_attacker with
            | Some _ as a -> a
            | None -> active_seat
          in
          (match eff_attacker with
           | None -> ()
           | Some attacker ->
             let rest = String.drop_prefix body (String.length "Combat: ") in
             let segments = String.split rest ~on:';' in
             List.iter segments ~f:(fun seg ->
               match String.substr_index seg ~pattern:" dealt " with
               | None -> ()
               | Some d_idx ->
                 let after_dealt = String.drop_prefix seg (d_idx + 7) in
                 (match String.substr_index after_dealt ~pattern:" to " with
                  | None -> ()
                  | Some to_idx ->
                    let amt_s = String.prefix after_dealt to_idx |> String.strip in
                    let seat_s = String.drop_prefix after_dealt (to_idx + 4) |> String.strip in
                    (match Int.of_string_opt amt_s, seat_of_prefix seat_s with
                     | Some amount, Some victim when not (Seat.equal attacker victim) ->
                       emit_if_new seq (Combat_damage { seq; attacker; victim; amount })
                     | _ -> ()))));
          current_attacker := None)
        else if String.is_substring body ~substring:" cast "
        then (
          pending_destroys := [];
          last_burn_resolve := None;
          match seat_of_prefix body, String.substr_index body ~pattern:" cast " with
          | Some caster, Some idx ->
            let raw_card = String.drop_prefix body (idx + 6) in
            let card_name =
              String.chop_suffix raw_card ~suffix:" from Command Zone"
              |> Option.value ~default:raw_card
              |> String.strip
            in
            Hashtbl.set last_caster_of_card ~key:card_name ~data:caster
          | _ -> ())
        else if String.is_prefix body ~prefix:"COUNTERED "
        then (
          pending_destroys := [];
          last_burn_resolve := None;
          let rest = String.drop_prefix body (String.length "COUNTERED ") in
          match String.substr_index rest ~pattern:" by " with
          | None -> ()
          | Some by_idx ->
            let card_name = String.prefix rest by_idx |> String.strip in
            let actor_s = String.drop_prefix rest (by_idx + 4) in
            (match seat_of_prefix actor_s, Hashtbl.find last_caster_of_card card_name with
             | Some actor, Some victim when not (Seat.equal actor victim) ->
               emit_if_new seq (Countered_spell { seq; actor; victim; card_name })
             | _ -> ()))
        else if String.is_substring body ~substring:"'s "
                && String.is_substring body ~substring:" destroyed"
        then (
          match
            ( seat_of_prefix body
            , String.substr_index body ~pattern:"'s "
            , String.substr_index body ~pattern:" destroyed" )
          with
          | Some victim, Some s_idx, Some d_idx when d_idx > s_idx + 3 ->
            let card_name = String.sub body ~pos:(s_idx + 3) ~len:(d_idx - s_idx - 3) in
            (match !last_burn_resolve with
             | Some (actor, spell_name, burn_seq) when seq - burn_seq <= 5 ->
               if not (Seat.equal actor victim)
               then
                 emit_if_new
                   seq
                   (Destroyed_permanent { seq; actor; victim; card_name; spell_name })
             | _ -> pending_destroys := (seq, victim, card_name) :: !pending_destroys)
          | _ -> ())
        else if String.is_prefix body ~prefix:"Resolved "
        then (
          last_burn_resolve := None;
          let rest = String.drop_prefix body (String.length "Resolved ") in
          match String.substr_index rest ~pattern:": " with
          | None -> pending_destroys := []
          | Some colon_idx ->
            let header = String.prefix rest colon_idx in
            let summary = String.drop_prefix rest (colon_idx + 2) in
            let spell_and_actor =
              match String.rsplit2 header ~on:'(' with
              | None -> None
              | Some (sp, seat_paren) ->
                let seat_s =
                  String.chop_suffix seat_paren ~suffix:")" |> Option.value ~default:seat_paren
                in
                Option.map (seat_of_exact seat_s) ~f:(fun actor -> String.strip sp, actor)
            in
            (match spell_and_actor with
             | None -> ()
             | Some (spell_name, actor) ->
               if String.is_substring summary ~substring:"Destroyed "
                  || String.is_substring summary ~substring:"destroyed "
               then
                 List.iter (List.rev !pending_destroys) ~f:(fun (dseq, victim, card_name) ->
                   if seq - dseq <= 20 && not (Seat.equal actor victim)
                   then
                     emit_if_new
                       seq
                       (Destroyed_permanent { seq; actor; victim; card_name; spell_name }));
               if String.is_prefix summary ~prefix:"Dealt "
               then (
                 let after = String.drop_prefix summary 6 in
                 match String.substr_index after ~pattern:" damage to " with
                 | Some idx ->
                   let amt_s = String.prefix after idx |> String.strip in
                   let tgt_s = String.drop_prefix after (idx + 11) |> String.strip in
                   (match Int.of_string_opt amt_s, seat_of_prefix tgt_s with
                    | Some amount, Some victim when not (Seat.equal actor victim) ->
                      emit_if_new
                        seq
                        (Spell_damage { seq; actor; victim; amount; spell_name })
                    | Some _, None ->
                      (* Creature burn: SBA Permanent_destroyed is logged immediately AFTER Resolved *)
                      last_burn_resolve := Some (actor, spell_name, seq)
                    | _ -> ())
                 | None -> ())
               else if String.is_prefix summary ~prefix:"Entered battlefield and dealt "
               then (
                 let after = String.drop_prefix summary 30 in
                 match String.substr_index after ~pattern:" to each opponent" with
                 | Some idx ->
                   let amt_s = String.prefix after idx |> String.strip in
                   (match Int.of_string_opt amt_s with
                    | Some amount ->
                      List.iter (Seat.opponents actor) ~f:(fun victim ->
                        emit_if_new
                          seq
                          (Spell_damage { seq; actor; victim; amount; spell_name }))
                    | None -> ())
                 | None -> ()));
            pending_destroys := []));
    !max_seq, List.rev !deeds_rev
  ;;

  let actor_victim_desc = function
    | Combat_damage { attacker; victim; amount; _ } ->
      ( attacker
      , victim
      , sprintf
          "%s dealt %d combat dmg to %s"
          (Seat.to_string attacker)
          amount
          (Seat.to_string victim) )
    | Destroyed_permanent { actor; victim; card_name; spell_name; _ } ->
      ( actor
      , victim
      , sprintf
          "%s destroyed %s's %s (%s)"
          (Seat.to_string actor)
          (Seat.to_string victim)
          card_name
          spell_name )
    | Countered_spell { actor; victim; card_name; _ } ->
      ( actor
      , victim
      , sprintf
          "%s countered %s's %s"
          (Seat.to_string actor)
          (Seat.to_string victim)
          card_name )
    | Spell_damage { actor; victim; amount; spell_name; _ } ->
      ( actor
      , victim
      , sprintf
          "%s dealt %d spell dmg to %s (%s)"
          (Seat.to_string actor)
          amount
          (Seat.to_string victim)
          spell_name )
  ;;
end

module Social_ledger = struct
  type t =
    { trust_scores : (Seat.t * float) list
    ; threat_scores : (Seat.t * float) list
    ; active_deals : Deal_entry.t list
    ; past_deals : Deal_entry.t list
    ; grudges : (Seat.t * string) list
    ; last_reconciled_seq : int
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let empty ~self =
    let opps = Seat.opponents self in
    { trust_scores = List.map opps ~f:(fun s -> s, 0.5)
    ; threat_scores = List.map opps ~f:(fun s -> s, 0.25)
    ; active_deals = []
    ; past_deals = []
    ; grudges = []
    ; last_reconciled_seq = 0
    }
  ;;

  let clamp v = Float.clamp_exn v ~min:0.0 ~max:1.0

  let adjust_trust t seat ~delta =
    let trust_scores =
      List.map t.trust_scores ~f:(fun (s, score) ->
        if Seat.equal s seat then s, clamp (score +. delta) else s, score)
    in
    { t with trust_scores }
  ;;

  let add_grudge t seat ~reason =
    let grudges = (seat, reason) :: List.take t.grudges 5 in
    { t with grudges }
  ;;

  let max_active_deals = 6

  let record_deal_with_evicted t (deal : Deal_entry.t) =
    let is_duplicate (d : Deal_entry.t) =
      Deal_status.equal d.status Active
      && Deal_kind.equal d.kind deal.kind
      && ((Seat.equal d.proposer deal.proposer
           && Seat.equal d.counterparty deal.counterparty)
          || (Seat.equal d.proposer deal.counterparty
              && Seat.equal d.counterparty deal.proposer))
    in
    let deduped = List.filter t.active_deals ~f:(fun d -> not (is_duplicate d)) in
    let kept = List.take deduped (max_active_deals - 1) in
    let dropped = List.drop deduped (max_active_deals - 1) in
    let evicted = List.map dropped ~f:(fun d -> { d with status = Expired }) in
    let past_deals = evicted @ t.past_deals |> fun xs -> List.take xs 4 in
    let last_reconciled_seq = Int.max t.last_reconciled_seq deal.created_seq in
    { t with active_deals = deal :: kept; past_deals; last_reconciled_seq }, evicted
  ;;

  let record_deal t deal = fst (record_deal_with_evicted t deal)

  let trust_of t seat =
    List.Assoc.find t.trust_scores seat ~equal:Seat.equal |> Option.value ~default:0.5
  ;;

  let involves_pair (d : Deal_entry.t) a b =
    (Seat.equal a d.proposer && Seat.equal b d.counterparty)
    || (Seat.equal a d.counterparty && Seat.equal b d.proposer)
  ;;

  let evaluate_deal (d : Deal_entry.t) ~current_turn ~(deeds : Public_deed.t list)
    : (Deal_status.t * Seat.t option * string) option
    =
    (* Never attribute a deed that occurred at or before the deal was agreed. *)
    let relevant_deeds =
      List.filter deeds ~f:(fun deed -> Public_deed.seq deed > d.created_seq)
    in
    let deed_outcome =
      List.find_map relevant_deeds ~f:(fun deed ->
        let actor, victim, desc = Public_deed.actor_victim_desc deed in
        match d.kind with
        | Truce ->
          if involves_pair d actor victim
          then Some (Deal_status.Broken, Some actor, desc)
          else None
        | Dont_attack_me ->
          (match deed with
           | Combat_damage { attacker; victim; _ } when involves_pair d attacker victim ->
             Some (Deal_status.Broken, Some attacker, desc)
           | _ -> None)
        | Spare_board ->
          (match deed with
           | Destroyed_permanent { actor; victim; _ }
             when Seat.equal actor d.counterparty && Seat.equal victim d.proposer ->
             Some (Deal_status.Broken, Some actor, desc)
           | _ -> None)
        | Attack_seat { target } ->
          (match deed with
           | Combat_damage { attacker; victim; _ }
             when Seat.equal attacker d.counterparty && Seat.equal victim target ->
             Some (Deal_status.Honored, None, desc)
           | Combat_damage { attacker; victim; _ }
             when Seat.equal attacker d.counterparty && Seat.equal victim d.proposer ->
             Some (Deal_status.Broken, Some attacker, desc)
           | _ -> None)
        | Help_stop { target } ->
          if Seat.equal actor d.counterparty && Seat.equal victim target
          then Some (Deal_status.Honored, None, desc)
          else None
        | Custom ->
          if involves_pair d actor victim
          then Some (Deal_status.Broken, Some actor, desc)
          else None)
    in
    match deed_outcome with
    | Some _ as res -> res
    | None ->
      if current_turn > d.expires_turn
      then (
        match d.kind with
        | Truce | Dont_attack_me | Spare_board ->
          Some
            ( Deal_status.Honored
            , None
            , sprintf
                "T%d %s held through T%d"
                d.turn_made
                (Deal_kind.to_short_string d.kind)
                d.expires_turn )
        | Attack_seat _ | Help_stop _ | Custom ->
          Some
            ( Deal_status.Expired
            , None
            , sprintf
                "T%d %s expired at T%d"
                d.turn_made
                (Deal_kind.to_short_string d.kind)
                d.expires_turn ))
      else None
  ;;

  let reconcile_with_deeds t ~self ~current_turn ~max_seq ~(deeds : Public_deed.t list) =
    let ledger = ref { t with last_reconciled_seq = Int.max t.last_reconciled_seq max_seq } in
    let still_active_rev = ref [] in
    let changes_rev = ref [] in
    List.iter t.active_deals ~f:(fun d ->
      if not (Deal_status.equal d.status Active)
      then ()
      else (
        match evaluate_deal d ~current_turn ~deeds with
        | None -> still_active_rev := d :: !still_active_rev
        | Some (new_status, culprit, reason) ->
          let updated_deal = { d with status = new_status } in
          changes_rev := (updated_deal, culprit, reason) :: !changes_rev;
          let past_deals = updated_deal :: List.take !ledger.past_deals 3 in
          ledger := { !ledger with past_deals };
          let involves_self =
            Seat.equal self d.proposer || Seat.equal self d.counterparty
          in
          let other_party =
            if Seat.equal self d.proposer then d.counterparty else d.proposer
          in
          match new_status with
          | Broken ->
            (match culprit with
             | Some offender when not (Seat.equal offender self) ->
               let delta = if involves_self then -0.35 else -0.15 in
               let grudge_msg =
                 if involves_self
                 then sprintf "broke T%d deal (%s)" d.turn_made reason
                 else
                   sprintf
                     "broke T%d deal with %s"
                     d.turn_made
                     (Seat.to_string
                        (if Seat.equal offender d.proposer then d.counterparty else d.proposer))
               in
               ledger := adjust_trust !ledger offender ~delta;
               ledger := add_grudge !ledger offender ~reason:grudge_msg
             | _ -> ())
          | Honored ->
            if involves_self && not (Seat.equal other_party self)
            then ledger := adjust_trust !ledger other_party ~delta:0.15
            else if not (Seat.equal d.counterparty self)
            then ledger := adjust_trust !ledger d.counterparty ~delta:0.05
          | Expired ->
            if involves_self && not (Seat.equal other_party self)
            then (
              match d.kind with
              | Attack_seat _ | Help_stop _ ->
                ledger := adjust_trust !ledger other_party ~delta:(-0.08)
              | _ -> ())
          | Active -> ()));
    let final_ledger = { !ledger with active_deals = List.rev !still_active_rev } in
    final_ledger, List.rev !changes_rev
  ;;

  let reconcile_with_public_log ?active_seat t ~self ~current_turn ~recent_public_log =
    let max_seq, new_deeds =
      Public_deed.parse_deeds_since
        ?active_seat
        ~after_seq:t.last_reconciled_seq
        recent_public_log
    in
    reconcile_with_deeds t ~self ~current_turn ~max_seq ~deeds:new_deeds
  ;;

  let to_prompt_text t =
    let trust =
      List.map t.trust_scores ~f:(fun (s, sc) -> sprintf "%s=%.2f" (Seat.to_string s) sc)
      |> String.concat ~sep:", "
    in
    let deals =
      match t.active_deals with
      | [] -> "none"
      | ds ->
        List.map ds ~f:(fun d ->
          sprintf
            "T%d-T%d %s<->%s [%s]: %s"
            d.turn_made
            d.expires_turn
            (Seat.to_string d.proposer)
            (Seat.to_string d.counterparty)
            (Deal_kind.to_short_string d.kind)
            d.summary)
        |> String.concat ~sep:"; "
    in
    let past =
      match t.past_deals with
      | [] -> ""
      | ps ->
        let s =
          List.map ps ~f:(fun d ->
            let tag =
              match d.status with
              | Honored -> "HONORED"
              | Broken -> "BROKEN"
              | Expired -> "EXPIRED"
              | Active -> "ACTIVE"
            in
            sprintf
              "%s(T%d %s<->%s %s)"
              tag
              d.turn_made
              (Seat.to_string d.proposer)
              (Seat.to_string d.counterparty)
              (Deal_kind.to_short_string d.kind))
          |> String.concat ~sep:", "
        in
        sprintf " | PastDeals=[%s]" s
    in
    let grudges =
      match t.grudges with
      | [] -> "none"
      | gs ->
        List.map gs ~f:(fun (s, r) -> sprintf "%s (%s)" (Seat.to_string s) r)
        |> String.concat ~sep:"; "
    in
    sprintf "Trust=[%s] | ActiveDeals=[%s]%s | Grudges=[%s]" trust deals past grudges
  ;;
end
