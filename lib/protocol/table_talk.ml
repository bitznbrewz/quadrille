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

  let is_exact_seat s =
    String.equal s "Seat_0"
    || String.equal s "Seat_1"
    || String.equal s "Seat_2"
    || String.equal s "Seat_3"
  ;;

  let is_short_deal_kind s =
    match s with
    | "truce" | "dont_attack" | "spare_board" | "custom" -> true
    | _ ->
      (String.is_prefix s ~prefix:"attack_"
       && is_exact_seat (String.drop_prefix s 7))
      || (String.is_prefix s ~prefix:"help_stop_"
          && is_exact_seat (String.drop_prefix s 10))
  ;;

  let is_canonical_move_line text =
    match String.split (String.strip text) ~on:' ' with
    | [ s1; "offers"; s2; kind_dot ] ->
      is_exact_seat s1
      && (String.equal s2 "table" || is_exact_seat s2)
      &&
      (match String.chop_suffix kind_dot ~suffix:"." with
       | Some k -> is_short_deal_kind k
       | None -> false)
    | [ s1; ("accepts" | "declines"); s2; "deal." ] ->
      is_exact_seat s1
      &&
      (match String.chop_suffix s2 ~suffix:"'s" with
       | Some p -> is_exact_seat p
       | None -> false)
    | [ s1; "counters"; s2; kind_dot ] ->
      is_exact_seat s1
      && is_exact_seat s2
      &&
      (match String.chop_suffix kind_dot ~suffix:"." with
       | Some k -> is_short_deal_kind k
       | None -> false)
    | _ -> false
  ;;

  let is_echo ~(recent : Public_utterance.t list) ~candidate =
    if is_canonical_move_line candidate
    then false
    else (
      let cand_grams = word_trigrams candidate in
      if Set.length cand_grams < 3
      then false
      else (
        let non_canonical =
          List.filter recent ~f:(fun u -> not (is_canonical_move_line u.text))
        in
        List.exists (List.take non_canonical 8) ~f:(fun u ->
          let prev_grams = word_trigrams u.text in
          if Set.is_empty prev_grams
          then false
          else (
            let overlap = Set.length (Set.inter cand_grams prev_grams) in
            let total = Set.length cand_grams in
            Float.(Float.of_int overlap /. Float.of_int total >= 0.45)))))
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

  (** Free text must never form a deal ([Accept], [Propose], or [Counteroffer]).
      Only structured JSON/RPC intent can create or accept commitments; text-only
      fallback returns [Decline] on explicit refusal in a [Deal_reply] window and
      [Banter] everywhere else. *)
  let infer_from_text ~(trigger : Trigger.t) ~text =
    match trigger with
    | Start_of_turn _ | Attack_bargaining _ | High_leverage_stack _ -> Banter
    | Deal_reply { proposer; _ } ->
      let words = tokenize_words text in
      let explicit_decline =
        has_word words "decline"
        || has_word words "declined"
        || has_word words "refuse"
        || has_word words "reject"
        || has_word words "rejected"
        || has_word words "disagree"
        || has_word words "nope"
        || has_phrase words [ "no"; "deal" ]
      in
      if explicit_decline then Decline { proposer } else Banter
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
    ; created_seq : int [@sexp.default 0] [@yojson.default 0]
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

  let empty_for_seats ~seats ~self =
    let opps = List.filter seats ~f:(fun s -> not (Seat.equal s self)) in
    { trust_scores = List.map opps ~f:(fun s -> s, 0.5)
    ; threat_scores = List.map opps ~f:(fun s -> s, 0.25)
    ; active_deals = []
    ; past_deals = []
    ; grudges = []
    ; last_reconciled_seq = 0
    }
  ;;

  let empty ~self = empty_for_seats ~seats:(Seat.opponents self) ~self

  let filter_seats t ~seats =
    let keep s = List.mem seats s ~equal:Seat.equal in
    { t with
      trust_scores = List.filter t.trust_scores ~f:(fun (s, _) -> keep s)
    ; threat_scores = List.filter t.threat_scores ~f:(fun (s, _) -> keep s)
    ; grudges = List.filter t.grudges ~f:(fun (s, _) -> keep s)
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
    (* Never bump [last_reconciled_seq] here: other active deals may still have
       unreconciled deeds <= [deal.created_seq], and [evaluate_deal] filters per deal
       on [deed.seq > d.created_seq]. *)
    { t with active_deals = deal :: kept; past_deals }, evicted
  ;;

  let record_deal t deal = fst (record_deal_with_evicted t deal)

  let trust_of t seat =
    List.Assoc.find t.trust_scores seat ~equal:Seat.equal |> Option.value ~default:0.5
  ;;

  let involves_pair (d : Deal_entry.t) a b =
    (Seat.equal a d.proposer && Seat.equal b d.counterparty)
    || (Seat.equal a d.counterparty && Seat.equal b d.proposer)
  ;;

  let apply_status_effects t ~self ~(deal : Deal_entry.t) ~culprit ~reason =
    let past_deals = deal :: List.take t.past_deals 3 in
    let ledger = ref { t with past_deals } in
    let involves_self =
      Seat.equal self deal.proposer || Seat.equal self deal.counterparty
    in
    let other_party =
      if Seat.equal self deal.proposer then deal.counterparty else deal.proposer
    in
    (match deal.status with
     | Broken ->
       (match culprit with
        | Some offender when not (Seat.equal offender self) ->
          let delta = if involves_self then -0.35 else -0.15 in
          let grudge_msg =
            if involves_self
            then sprintf "broke T%d deal (%s)" deal.turn_made reason
            else
              sprintf
                "broke T%d deal with %s"
                deal.turn_made
                (Seat.to_string
                   (if Seat.equal offender deal.proposer
                    then deal.counterparty
                    else deal.proposer))
          in
          ledger := adjust_trust !ledger offender ~delta;
          ledger := add_grudge !ledger offender ~reason:grudge_msg
        | _ -> ())
     | Honored ->
       if involves_self && not (Seat.equal other_party self)
       then ledger := adjust_trust !ledger other_party ~delta:0.15
       else if not (Seat.equal deal.counterparty self)
       then ledger := adjust_trust !ledger deal.counterparty ~delta:0.05
     | Expired ->
       if involves_self && not (Seat.equal other_party self)
       then (
         match deal.kind with
         | Attack_seat _ | Help_stop _ ->
           ledger := adjust_trust !ledger other_party ~delta:(-0.08)
         | _ -> ())
     | Active -> ());
    !ledger
  ;;

  let same_deal_identity (a : Deal_entry.t) (b : Deal_entry.t) =
    Seat.equal a.proposer b.proposer
    && Seat.equal a.counterparty b.counterparty
    && Deal_kind.equal a.kind b.kind
    && a.turn_made = b.turn_made
    && a.created_seq = b.created_seq
  ;;

  let apply_deal_verdict t ~self ~(deal : Deal_entry.t) ~culprit ~reason =
    let remaining_active =
      List.filter t.active_deals ~f:(fun d -> not (same_deal_identity d deal))
    in
    apply_status_effects { t with active_deals = remaining_active } ~self ~deal ~culprit ~reason
  ;;

  let evaluate_deal (d : Deal_entry.t) ~current_turn ~(deeds : Public_deed.t list)
    : (Deal_status.t * Seat.t option * string) option
    =
    (* Finalize already-expired deals BEFORE evaluating deeds on a later turn so a
       post-expiration attack never falsely marks an expired truce as Broken. *)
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
    else (
      (* Never attribute a deed that occurred at or before the deal was agreed. *)
      let relevant_deeds =
        List.filter deeds ~f:(fun deed -> Public_deed.seq deed > d.created_seq)
      in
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
          else None))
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
          ledger := apply_status_effects !ledger ~self ~deal:updated_deal ~culprit ~reason));
    let final_ledger = { !ledger with active_deals = List.rev !still_active_rev } in
    final_ledger, List.rev !changes_rev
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
