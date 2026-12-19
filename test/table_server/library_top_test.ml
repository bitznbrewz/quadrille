open! Core
open Quadrille_table
open Quadrille_table_server
module S = Rules_session
module P = Protocol
module D = Quadrille_rules.Cr_card_dsl
module E = Quadrille_rules.Cr_engine
module Game = Stale_action_test

let room_code = "library-top"
let owner = Viewer.Seat 0
let observers = [ Viewer.Seat 1; Seat 2; Spectator ]
let seated = lazy (Game.seats_with "Sol Ring")

(* Use the same seed as reach_spell. Learn the permutation once from the engine so these
   games can use real opening hands and pay printed costs. *)
let positions =
  lazy
    (let decks =
       List.map2_exn
         (force seated)
         (List.take Quadrille_protocol.Seat.all 3)
         ~f:(fun setup seat ->
           let deck = setup.deck.deck in
           let mainboard =
             List.mapi deck.mainboard ~f:(fun i card ->
               { card with name = Int.to_string i })
           in
           seat, { deck with mainboard })
     in
     let t =
       E.create ~game_id:(Quadrille_protocol.Ids.Game_id.of_int 1) ~seed:15 ~decks ()
       |> Result.ok_or_failwith
     in
     E.set_check_invariants t true;
     let index obj =
       Quadrille_rules.Cr_types.Cr_object.physical_name obj |> Int.of_string
     in
     ( index (List.hd_exn (E.Inspect.hand t Seat_0))
     , List.map (E.Inspect.library t Seat_0) ~f:index ))
;;

let basic name = Card_ref.simple ~is_land:true ~type_line:("Basic Land — " ^ name) name

let thopter =
  Card_ref.simple
    ~type_line:"Artifact Creature — Thopter"
    ~power:"0"
    ~toughness:"2"
    ~mana_cost:"{0}"
    ~image_uri:"/cards/ornithopter.jpg"
    "Ornithopter"
;;

let setup ?(mana = "Island") ?extra_defs ?draw_before ~turn (source : Card_ref.t) =
  let opening, library = force positions in
  let mainboard =
    List.init 99 ~f:(fun i ->
      if i = opening
      then source
      else if i = List.nth_exn library turn
      then thopter
      else if i = List.nth_exn library (turn - 1)
      then Option.value draw_before ~default:(basic mana)
      else basic mana)
  in
  let commander =
    Card_ref.simple
      ~type_line:"Legendary Creature — Human Wizard"
      ~mana_cost:"{U}{B}"
      ~power:"3"
      ~toughness:"3"
      "Golbez, Crystal Collector"
  in
  let deck =
    Rules_deck.of_card_refs ~name:"Library" ~commanders:[ commander ] ~mainboard ()
    |> Result.ok_or_failwith
  in
  let seats =
    List.map (force seated) ~f:(fun s -> if s.seat = 0 then { s with deck } else s)
  in
  Game.reach_spell ~seats ?extra_defs ~room_code source.name
;;

let rec settle t =
  let open Async in
  let%bind () = S.advance_until_human_or_done t in
  let view = Game.view t in
  if List.is_empty view.stack
  then return ()
  else (
    let seat = Option.value_exn (Game.state t owner).awaiting_seat in
    Game.apply t seat (Pass { standing_yield = None });
    settle t)
;;

let check t ~public ~playable =
  List.iter (owner :: observers) ~f:(fun viewer ->
    let v, catalog = Rules_visibility_law_test.projection t viewer in
    let rules = Game.state t viewer in
    let self = Viewer.equal viewer owner in
    let player = List.find_exn v.players ~f:(fun p -> p.seat = 0) in
    [%test_eq: Card_ref.t option]
      (Option.some_if public thopter)
      player.revealed_library_top;
    assert (
      List.for_all catalog ~f:(fun entry ->
        not (String.equal thopter.name entry.card.name)));
    assert (List.is_empty v.alerts);
    (match self, v.library_view with
     | ( true
       , Some
           { seat = 0
           ; cards = [ { index = 0; card } ]
           ; total_count
           ; is_full_search = false
           } ) ->
       [%test_eq: int] player.library_count total_count;
       [%test_eq: Card_ref.t] thopter card
     | false, None -> ()
     | _ -> failwith "Incorrect private library view");
    [%test_eq: int list] v.castable_ids rules.playable_card_ids;
    [%test_eq: bool] (self && playable) (Option.is_some rules.playable_library_top_id);
    if not self
    then (
      assert (List.is_empty v.castable_ids && Option.is_none rules.pending_prompt);
      if not public
      then (
        let wire = View.yojson_of_t v |> Yojson.Safe.to_string in
        assert (not (String.is_substring wire ~substring:thopter.name)))))
;;

let play_top t ~is_land =
  let rules = Game.state t owner in
  let id = Option.value_exn rules.playable_library_top_id in
  assert (List.mem (Game.view t).castable_ids id ~equal:Int.equal);
  let choices =
    match rules.pending_prompt with
    | Some (Priority { choices }) -> choices
    | _ -> failwith "Expected legal priority choices"
  in
  let choice =
    List.find_exn choices ~f:(fun c ->
      match c.kind with
      | Play_land { card_id; _ } -> is_land && id = card_id
      | Cast_spell { card_id; _ } -> (not is_land) && id = card_id
      | Pass | Special_action _ -> false)
  in
  Game.apply t 0 (Choose_legal_index { index = choice.index })
;;

let chip =
  Card_ref.simple
    ~type_line:"Legendary Artifact Creature — Equipment Jellyfish"
    ~mana_cost:"{1}{U}"
    ~power:"0"
    ~toughness:"4"
    "The Reality Chip"
;;

let%test_unit "Real tables project the correct audience and play permission" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Deferred.List.iter
      ~how:`Sequential
      [ ( "Swamp"
        , 6
        , Card_ref.simple
            ~type_line:"Artifact"
            ~mana_cost:"{3}{B}{B}{B}"
            "Bolas's Citadel"
        , false
        , true )
      ; ( "Island"
        , 4
        , Card_ref.simple ~type_line:"Artifact" ~mana_cost:"{4}" "Mystic Forge"
        , false
        , true )
      ; ( "Island"
        , 5
        , Card_ref.simple
            ~type_line:"Enchantment"
            ~mana_cost:"{2}{U}{U}{U}"
            "Future Sight"
        , true
        , true )
      ; "Island", 2, chip, false, false
      ]
      ~f:(fun (mana, turn, card, public, playable) ->
        let%bind t = setup ~mana ~turn card in
        assert (Option.is_none (Game.view t).library_view);
        let%map () = settle t in
        check t ~public ~playable;
        if playable
        then (
          play_top t ~is_land:false;
          let next = (Option.value_exn (Game.view t).library_view).cards in
          [%test_eq: string] mana (List.hd_exn next).card.name;
          List.iter observers ~f:(fun viewer ->
            let p = List.hd_exn (Game.view t ~viewer).players in
            [%test_eq: string option]
              (Option.some_if public mana)
              (Option.map p.revealed_library_top ~f:(fun card -> card.name))));
        S.close t))
;;

let%test_unit "Resolving reconfigure makes the same private top card playable" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let wearer =
      Card_ref.simple
        ~type_line:"Artifact Creature — Construct"
        ~mana_cost:"{0}"
        ~power:"1"
        ~toughness:"1"
        "Memnite"
    in
    let%bind t = setup ~turn:3 ~draw_before:wearer chip in
    let%bind () = settle t in
    let preview = Option.value_exn (Game.view t).library_view in
    [%test_eq: Card_ref.t] wearer (List.hd_exn preview.cards).card;
    let%bind _ = Game.reach_action t "Memnite" in
    let%bind () = settle t in
    check t ~public:false ~playable:false;
    let%bind _ = Game.reach_action t "Activate: The Reality Chip — Reconfigure {2}{U}" in
    check t ~public:false ~playable:false;
    let%bind () = settle t in
    check t ~public:false ~playable:true;
    play_top t ~is_land:false;
    let%map () = settle t in
    assert (Option.is_none (Game.state t owner).playable_library_top_id);
    S.close t)
;;

let%test_unit "Sensei's Divining Top projects only the temporary look to its controller" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let top =
      Card_ref.simple ~type_line:"Artifact" ~mana_cost:"{1}" "Sensei's Divining Top"
    in
    (* The first available activation is in the next upkeep, before the next draw. *)
    let%bind t = setup ~turn:1 top in
    let%bind () = settle t in
    assert (Option.is_none (Game.view t).library_view);
    let%bind _ = Game.reach_action t "Activate: Sensei's Divining Top — Look at top 3" in
    assert (Option.is_none (Game.view t).library_view);
    let%bind seat, _, _ = Game.next_choice t in
    assert (seat = 0);
    check t ~public:false ~playable:false;
    Game.apply t seat (Choose_option_indices { indices = [ 0 ] });
    let%map () = settle t in
    assert (Option.is_none (Game.view t).library_view);
    S.close t)
;;

let%test_unit "Compiled looks survive restore and expose only the correct card and action"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Deferred.List.iter
      ~how:`Sequential
      [ false, false; true, false; false, true; true, true ]
      ~f:(fun (public, playable) ->
        let card = Card_ref.simple ~type_line:"Artifact" ~mana_cost:"{0}" "Lens" in
        let play =
          if playable
          then {|,{"kind":"play_from_top","filter":"any","lands":true}|}
          else ""
        in
        let ir =
          sprintf
            {|{"statics":[{"kind":"look_at_library_top","public":%b}%s]}|}
            public
            play
        in
        let key, def = Stage4_ir_test.compile card ir in
        [%test_eq: D.Static_def.t]
          (Look_at_library_top { public })
          (List.hd_exn def.statics);
        let%bind t = setup ~turn:1 ~extra_defs:(String.Map.singleton key def) card in
        let%bind () = settle t in
        check t ~public ~playable;
        let persisted =
          S.export_persisted_state t
          |> S.Persisted_state.yojson_of_t
          |> S.Persisted_state.t_of_yojson
        in
        S.close t;
        let%bind restored =
          S.restore
            ~room_code
            ~persisted
            ~on_update:Game.on_update
            ~on_bots_changed:Game.on_bots_changed
            ()
          >>| Result.ok_or_failwith
        in
        let%bind () = S.advance_until_human_or_done restored in
        check restored ~public ~playable;
        let%map () =
          if not playable
          then return ()
          else (
            play_top restored ~is_land:false;
            let%map () = settle restored in
            let view = Game.view restored in
            let next = Option.value_exn view.library_view in
            [%test_eq: string] "Island" (List.hd_exn next.cards).card.name;
            (* Same-name Islands in hand must not steal the top-card play. *)
            play_top restored ~is_land:true;
            let after = Option.value_exn (Game.view restored).library_view in
            [%test_eq: int] (next.total_count - 1) after.total_count)
        in
        S.close restored))
;;

let%test_unit "The compiler rejects malformed visibility and unrelated play fields" =
  let card = Card_ref.simple ~type_line:"Artifact" "Lens" in
  List.iter
    [ {|"public":"false"|}
    ; {|"public":1|}
    ; {|"public":true,"lands":true|}
    ; {|"pubic":true|}
    ]
    ~f:(fun fields ->
      let ir = sprintf {|{"statics":[{"kind":"look_at_library_top",%s}]}|} fields in
      assert (
        Result.is_error
          (Card_compiler.lower_cr_dsl_json ~card (Yojson.Safe.from_string ir))))
;;
