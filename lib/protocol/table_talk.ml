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
      |> String.split_on_chars ~on:[ ' '; '\t'; '\n'; ','; '.'; '!'; '?'; ':'; ';'; '"'; '('; ')'; '-' ]
      |> List.filter ~f:(fun w -> String.length w >= 2)
      |> Array.of_list
    in
    let n = Array.length words in
    if n < 3
    then String.Set.empty
    else
      List.init (n - 2) ~f:(fun i -> sprintf "%s %s %s" words.(i) words.(i + 1) words.(i + 2))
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
    ; summary : string
    ; turn_made : int
    ; status : Deal_status.t
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Social_ledger = struct
  type t =
    { trust_scores : (Seat.t * float) list
    ; threat_scores : (Seat.t * float) list
    ; active_deals : Deal_entry.t list
    ; grudges : (Seat.t * string) list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let empty ~self =
    let opps = Seat.opponents self in
    { trust_scores = List.map opps ~f:(fun s -> s, 0.5)
    ; threat_scores = List.map opps ~f:(fun s -> s, 0.25)
    ; active_deals = []
    ; grudges = []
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
    let grudges = (seat, reason) :: List.take t.grudges 7 in
    { t with grudges }
  ;;

  let trust_of t seat =
    List.Assoc.find t.trust_scores seat ~equal:Seat.equal |> Option.value ~default:0.5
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
            "T%d %s->%s: %s"
            d.turn_made
            (Seat.to_string d.proposer)
            (Seat.to_string d.counterparty)
            d.summary)
        |> String.concat ~sep:"; "
    in
    let grudges =
      match t.grudges with
      | [] -> "none"
      | gs ->
        List.map gs ~f:(fun (s, r) -> sprintf "%s (%s)" (Seat.to_string s) r)
        |> String.concat ~sep:"; "
    in
    sprintf "Trust=[%s] | Deals=[%s] | Grudges=[%s]" trust deals grudges
  ;;
end
