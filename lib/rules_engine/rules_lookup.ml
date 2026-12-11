open! Core
open Quadrille_protocol

type entry =
  { hit : Rpc_protocol.Rules_hit.t
  ; tokens : String.Set.t
  }

type t = { entries : entry list }

let tokenize s =
  String.lowercase s
  |> String.split_on_chars ~on:[ ' '; '\t'; '\n'; '\r'; ','; ';'; ':'; '('; ')'; '"'; '\''; '/'; '?' ]
  |> List.filter ~f:(fun tok -> String.length tok >= 2)
  |> String.Set.of_list
;;

let make_entry ~rule_id ~title ~text =
  let hit : Rpc_protocol.Rules_hit.t = { rule_id; title; text } in
  let tokens = tokenize (rule_id ^ " " ^ title ^ " " ^ text) in
  { hit; tokens }
;;

let builtin_entries =
  [ make_entry
      ~rule_id:"CR 103.8c"
      ~title:"Multiplayer Starting Draw"
      ~text:
        "In a multiplayer game (including 4-player Commander), no player skips their draw \
         step on the first turn of the game."
  ; make_entry
      ~rule_id:"CR 117.3"
      ~title:"APNAP Priority Order"
      ~text:
        "The active player receives priority at the beginning of most steps and phases. \
         When a player passes priority, the next player in turn order receives priority. \
         After casting a spell or activating an ability, that same player retains priority."
  ; make_entry
      ~rule_id:"CR 405.5"
      ~title:"Stack LIFO Resolution"
      ~text:
        "When all players pass in succession, the top (last-added) spell or ability on the \
         stack resolves. If all its targets have become illegal upon resolution, the spell \
         or ability does not resolve and is put into its owner's graveyard."
  ; make_entry
      ~rule_id:"CR 508-510"
      ~title:"Combat Phase, First Strike, Deathtouch, Trample"
      ~text:
        "Creatures with flying can only be blocked by creatures with flying or reach. \
         First strike deals combat damage in an earlier step. Any nonzero damage from a \
         source with deathtouch is lethal; combined with trample, only 1 damage needs to \
         be assigned to each blocker before excess damage tramples over to the defender."
  ; make_entry
      ~rule_id:"CR 603.3b"
      ~title:"Simultaneous Triggers in APNAP Order"
      ~text:
        "If multiple triggered abilities would be put on the stack at the same time, the \
         active player puts all of theirs on the stack first (in any order), then each \
         other player in turn order. Because the stack is LIFO, the last player in turn \
         order has their triggers resolve first."
  ; make_entry
      ~rule_id:"CR 613.1"
      ~title:"Interaction of Continuous Effects (Layer System)"
      ~text:
        "Continuous effects apply in strict layer order: Layer 1 copy, Layer 2 control, \
         Layer 3 text, Layer 4 type-changing (e.g., Blood Moon), Layer 5 color, Layer 6 \
         ability-adding/removing (e.g., Humility, Dress Down), Layer 7 power/toughness. \
         Because Layer 4 precedes Layer 6, removing Magus of the Moon's abilities in Layer \
         6 does not undo its Layer 4 Mountain type-changing effect."
  ; make_entry
      ~rule_id:"CR 614-616"
      ~title:"Replacement Effects"
      ~text:
        "Replacement effects use 'instead' or 'as ... enters' and do not use the stack. \
         If multiple replacement effects apply to the same event, the affected player or \
         controller of the affected object chooses the order in which to apply them."
  ; make_entry
      ~rule_id:"CR 704.5"
      ~title:"State-Based Actions (SBAs)"
      ~text:
        "Checked whenever a player would receive priority, before triggers go on the stack: \
         0 or less life loses the game; 21+ combat damage from a single commander loses the \
         game; creatures with toughness <= 0 or lethal damage (>= toughness or any \
         deathtouch damage) are destroyed unless indestructible."
  ; make_entry
      ~rule_id:"CR 729"
      ~title:"Handling Infinite Loops"
      ~text:
        "For optional loops, the active player chooses a finite iteration count N and \
         shortcuts to that state. If a loop consists solely of mandatory actions and no \
         player chooses to intervene, the game ends in a draw."
  ; make_entry
      ~rule_id:"CR 903.8"
      ~title:"Commander Tax"
      ~text:
        "A player may cast their commander from the command zone. It costs an additional \
         {2} generic mana for each previous time that commander was cast from the command \
         zone this game. Commander tax applies even to alternate costs."
  ; make_entry
      ~rule_id:"CR 903.9a"
      ~title:"Commander Return to Command Zone (SBA)"
      ~text:
        "If a commander is in a graveyard or in exile and was put there since the last \
         time state-based actions were checked, its owner may put it into the command zone \
         as a state-based action. Because it briefly hits the graveyard, 'dies' triggers \
         still fire."
  ; make_entry
      ~rule_id:"CR 903.10a"
      ~title:"Commander Combat Damage (21 Lethal)"
      ~text:
        "A player who has been dealt 21 or more combat damage by the same commander over \
         the course of the game loses the game as a state-based action. Non-combat damage \
         from a commander does NOT count toward the 21-damage threshold."
  ]
;;

let default () = { entries = builtin_entries }

let of_comp_rules_text raw =
  let lines = String.split_lines raw in
  let parsed =
    List.filter_map lines ~f:(fun line ->
      let trimmed = String.strip line in
      match String.lsplit2 trimmed ~on:' ' with
      | Some (prefix, rest)
        when String.length prefix >= 3
             && Char.is_digit prefix.[0]
             && String.contains prefix '.' ->
        Some (make_entry ~rule_id:("CR " ^ prefix) ~title:prefix ~text:rest)
      | _ -> None)
  in
  { entries = builtin_entries @ parsed }
;;

let search t ?(limit = 4) query =
  let q_tokens = tokenize query in
  if Set.is_empty q_tokens
  then List.take (List.map t.entries ~f:(fun e -> e.hit)) limit
  else (
    let scored =
      List.filter_map t.entries ~f:(fun entry ->
        let exact_rule_boost =
          if String.is_substring
               (String.lowercase entry.hit.rule_id)
               ~substring:(String.lowercase (String.strip query))
          then 10
          else 0
        in
        let overlap = Set.length (Set.inter q_tokens entry.tokens) in
        let score = overlap + exact_rule_boost in
        if score > 0 then Some (score, entry.hit) else None)
      |> List.sort ~compare:(fun (s1, _) (s2, _) -> Int.descending s1 s2)
    in
    List.take (List.map scored ~f:snd) limit)
;;
