open! Core
open Quadrille_protocol

let is_seat_alive (view : View.Seat_view.t) seat =
  List.exists view.players ~f:(fun p -> Seat.equal p.seat seat && p.alive && p.life > 0)
;;

let deal_is_active_at ~turn (deal : Table_talk.Deal_entry.t) =
  Table_talk.Deal_status.equal deal.status Active
  && deal.turn_made <= turn
  && turn <= deal.expires_turn
;;

let deal_involves ~self ~other (deal : Table_talk.Deal_entry.t) =
  (Seat.equal deal.proposer self && Seat.equal deal.counterparty other)
  || (Seat.equal deal.proposer other && Seat.equal deal.counterparty self)
;;

let active_deals_with (ledger : Table_talk.Social_ledger.t) ~turn ~self ~other =
  List.filter ledger.active_deals ~f:(fun d ->
    deal_is_active_at ~turn d && deal_involves ~self ~other d)
;;

let is_attack_restricted
  (ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~self
  ~target
  =
  if Seat.equal self target
  then false
  else
    active_deals_with ledger ~turn:view.turn ~self ~other:target
    |> List.exists ~f:(fun d ->
      match d.kind with
      | Truce | Dont_attack_me | Custom -> true
      | Attack_seat _ ->
        (* Matches Table_talk.Social_ledger.reconcile_with_deeds: attacking the proposer
           while the deal is active breaches Attack_seat even if the designated target
           already died. *)
        Seat.equal self d.counterparty && Seat.equal target d.proposer
      | Help_stop { target = focus } -> is_seat_alive view focus
      | Spare_board -> false)
;;

let is_board_protected
  (ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~self
  ~target
  =
  if Seat.equal self target
  then false
  else
    active_deals_with ledger ~turn:view.turn ~self ~other:target
    |> List.exists ~f:(fun d ->
      match d.kind with
      | Truce | Custom -> true
      | Spare_board -> Seat.equal self d.counterparty && Seat.equal target d.proposer
      | Help_stop { target = focus } -> is_seat_alive view focus
      | Attack_seat _ -> Seat.equal self d.counterparty && Seat.equal target d.proposer
      | Dont_attack_me -> false)
;;

let coalition_targets
  (ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~self
  =
  List.fold ledger.active_deals ~init:Seat.Set.empty ~f:(fun acc d ->
    if (not (deal_is_active_at ~turn:view.turn d))
       || not (Seat.equal d.proposer self || Seat.equal d.counterparty self)
    then acc
    else (
      match d.kind with
      | (Help_stop { target } | Attack_seat { target })
        when (not (Seat.equal target self)) && is_seat_alive view target ->
        Set.add acc target
      | Help_stop _ | Attack_seat _ | Truce | Dont_attack_me | Spare_board | Custom -> acc))
;;

(* Use only explicit culprit grudges recorded by [Social_ledger.apply_deal_verdict] or
   [add_grudge] so innocent counterparties of broken deals are never blamed. *)
let has_grudge_against (ledger : Table_talk.Social_ledger.t) seat =
  List.exists ledger.grudges ~f:(fun (s, _) -> Seat.equal s seat)
;;

let hostile_action_adjustment
  (ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~self
  ~target
  ~kind
  ~is_game_winning
  =
  if Seat.equal self target
  then 0.0
  else (
    let pact_blocked =
      match kind with
      | `Attack -> is_attack_restricted ledger ~view ~self ~target
      | `Remove_permanent -> is_board_protected ledger ~view ~self ~target
      | `Harm_stack ->
        is_board_protected ledger ~view ~self ~target
        && not (Set.mem (coalition_targets ledger ~view ~self) target)
    in
    if pact_blocked && not is_game_winning
    then -1000.0
    else (
      let coalition_bonus =
        if Set.mem (coalition_targets ledger ~view ~self) target then 55.0 else 0.0
      in
      let grudge_bonus = if has_grudge_against ledger target then 40.0 else 0.0 in
      let trust = Table_talk.Social_ledger.trust_of ledger target in
      let trust_term = (0.5 -. trust) *. 25.0 in
      coalition_bonus +. grudge_bonus +. trust_term))
;;

let board_wipe_adjustment
  (ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~self
  =
  let targets_coalition = coalition_targets ledger ~view ~self in
  Seat.opponents self
  |> List.sum (module Float) ~f:(fun opp ->
    let opp_creatures =
      List.filter view.battlefield ~f:(fun p ->
        Seat.equal p.controller opp
        && Card.Oracle_card.is_creature p.oracle
        && not (Bot_state_eval.Combat_abilities.of_permanent p).indestructible)
    in
    if List.is_empty opp_creatures
    then 0.0
    else if is_board_protected ledger ~view ~self ~target:opp
    then -220.0
    else if Set.mem targets_coalition opp || has_grudge_against ledger opp
    then 18.0
    else 0.0)
;;
