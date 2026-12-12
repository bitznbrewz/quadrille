(** Comprehensive [ppx_expect] tests for [quadrille.core]:
    - Color & Color_identity normalization and round-trips (sexp, bin_io, yojson)
    - Mana_cost parsing (generic, WUBRG, {C}, {S}, {X}, hybrid, twobrid, C/color, Phyrexian)
    - Exact min-cost bipartite pip solver (anti-greedy tests for hybrid, twobrid, snow, Phyrexian, {C}, {X})
    - Card_metadata parsing (type lines, MDFC, Split, Adventure, Transform, Scryfall JSON, pod JSON)
    - Decklist parsing (Moxfield, Archidekt, MTGO, partners, inline specs, playgroup_pod.json)
    - Fast O(1) 6,026-card Catalog indexing, trait extraction, and 400-card pod coverage audit *)

open! Core
open Expect_test_helpers_core
open Quadrille_core

let%expect_test "Color and Color_identity canonical ordering and serialization" =
  let ci = Color_identity.of_string "R, W / U W" |> Or_error.ok_exn in
  let subset_ok =
    Color_identity.is_subset
      (Color_identity.of_string "UW" |> Or_error.ok_exn)
      ~of_:ci
  in
  let subset_bad =
    Color_identity.is_subset
      (Color_identity.of_string "UB" |> Or_error.ok_exn)
      ~of_:ci
  in
  let diff =
    Color_identity.diff (Color_identity.of_string "WUBRG" |> Or_error.ok_exn) ci
  in
  (* Verify sexp, bin_io, and yojson round-trips *)
  let sexp_rt = Color_identity.sexp_of_t ci |> Color_identity.t_of_sexp in
  require_equal (module Color_identity) ci sexp_rt;
  let bin_rt =
    Bin_prot.Writer.to_string Color_identity.bin_writer_t ci
    |> Bin_prot.Reader.of_string Color_identity.bin_reader_t
  in
  require_equal (module Color_identity) ci bin_rt;
  let json_rt =
    Color_identity.yojson_of_t ci |> Color_identity.t_of_yojson
  in
  require_equal (module Color_identity) ci json_rt;
  print_s
    [%message
      "color identity"
        ~jeskai:(Color_identity.to_string ci)
        ~colorless:(Color_identity.to_string Color_identity.empty)
        (subset_ok : bool)
        (subset_bad : bool)
        (diff : Color.t list)];
  [%expect {|
    ("color identity"
      (jeskai     WUR)
      (colorless  Colorless)
      (subset_ok  true)
      (subset_bad false)
      (diff (Black Green)))
    |}]
;;

let%expect_test "Mana_cost parsing across all MTG pip kinds and compact notation" =
  let samples =
    [ "{4}{G}{U}"
    ; "2UG"
    ; "{X}{X}{R}"
    ; "{1}{C}{S}{W/U}"
    ; "{2/W}{2/U}{2/B}{2/R}{2/G}"
    ; "{1}{B/P}{B/P}"
    ; "{G/W/P}{C/U}"
    ; "{0}"
    ; ""
    ]
  in
  List.iter samples ~f:(fun raw ->
    let cost = Mana_cost.of_string_exn raw in
    let sexp_rt = Mana_cost.sexp_of_t cost |> Mana_cost.t_of_sexp in
    require_equal (module Mana_cost) cost sexp_rt;
    let bin_rt =
      Bin_prot.Writer.to_string Mana_cost.bin_writer_t cost
      |> Bin_prot.Reader.of_string Mana_cost.bin_reader_t
    in
    require_equal (module Mana_cost) cost bin_rt;
    let json_rt = Mana_cost.yojson_of_t cost |> Mana_cost.t_of_yojson in
    require_equal (module Mana_cost) cost json_rt;
    print_s
      [%message
        raw
          ~formatted:(Mana_cost.to_string cost)
          ~cmc:(Mana_cost.cmc cost : int)
          ~mv_x3:(Mana_cost.mana_value ~x:3 cost : int)
          ~colors:(Mana_cost.colors cost : Color.t list)]);
  (* Verify standard 7-field sexp omits default snow/x_count/special_pips *)
  let simple = Mana_cost.of_string_exn "{2}{G}" in
  print_s [%sexp (simple : Mana_cost.t)];
  (* Verify invalid mana symbol returns Error *)
  let bad = Mana_cost.of_string "{1}{Z}" in
  print_s [%message "invalid symbol is error" ~is_error:(Or_error.is_error bad : bool)];
  [%expect {|
    ({4}{G}{U}
      (formatted {4}{U}{G})
      (cmc       6)
      (mv_x3     6)
      (colors (Blue Green)))
    (2UG
      (formatted {2}{U}{G})
      (cmc       4)
      (mv_x3     4)
      (colors (Blue Green)))
    ({X}{X}{R}
      (formatted {X}{X}{R})
      (cmc       1)
      (mv_x3     7)
      (colors (Red)))
    ({1}{C}{S}{W/U}
      (formatted {1}{C}{S}{W/U})
      (cmc       4)
      (mv_x3     4)
      (colors (White Blue)))
    ({2/W}{2/U}{2/B}{2/R}{2/G}
      (formatted {2/W}{2/U}{2/B}{2/R}{2/G})
      (cmc       10)
      (mv_x3     10)
      (colors (White Blue Black Red Green)))
    ({1}{B/P}{B/P}
      (formatted {1}{B/P}{B/P})
      (cmc       3)
      (mv_x3     3)
      (colors (Black)))
    ({G/W/P}{C/U}
      (formatted {G/W/P}{C/U})
      (cmc       2)
      (mv_x3     2)
      (colors (White Blue Green)))
    ({0}
      (formatted {0})
      (cmc       0)
      (mv_x3     0)
      (colors ()))
    (""
      (formatted {0})
      (cmc       0)
      (mv_x3     0)
      (colors ()))
    ((generic   2)
     (white     0)
     (blue      0)
     (black     0)
     (red       0)
     (green     1)
     (colorless 0))
    ("invalid symbol is error" (is_error true))
    |}]
;;

let%expect_test "Exact bipartite pip solver avoids greedy failures across hybrid, twobrid, snow, colorless, Phyrexian, and X" =
  let open Mana in
  (* 1. Hybrid non-greedy trap: cost {W/U}{U/B} paid by {W} + {U} *)
  let hybrid_cost = Cost.of_string_exn "{W/U}{U/B}" in
  let hybrid_pool = Pool.empty |> Pool.add (Fixed Blue) |> Pool.add (Fixed White) in
  let hybrid_ok = Pool.can_pay hybrid_pool hybrid_cost in
  (* 2. Dual-land bipartite chain: Choice[W;U] + Choice[U;B] + Choice[B;R] paying {W}{B}{R} *)
  let chain_cost = Cost.of_string_exn "{W}{B}{R}" in
  let chain_pool =
    Pool.empty
    |> Pool.add (Choice [ White; Blue ])
    |> Pool.add (Choice [ Blue; Black ])
    |> Pool.add (Choice [ Black; Red ])
  in
  let chain_ok = Pool.can_pay chain_pool chain_cost in
  (* 3. Twobrid non-greedy trap: {2/W}{W} with {W}{C}{C} must use {C}{C} for {2/W} and {W} for {W} *)
  let twobrid_cost = Cost.of_string_exn "{2/W}{W}" in
  let twobrid_pool =
    Pool.empty |> Pool.add (Fixed White) |> Pool.add ~amount:2 Colorless
  in
  let twobrid_res = Pool.pay_detailed twobrid_pool twobrid_cost in
  (* When {W}{W}{C} is available for {2/W}{W}, prefer spending {W}{W} leaving {C} (1 mana left > 0) *)
  let twobrid_opt_pool =
    Pool.empty |> Pool.add ~amount:2 (Fixed White) |> Pool.add Colorless
  in
  let twobrid_opt_res = Pool.pay_detailed twobrid_opt_pool twobrid_cost in
  (* 4. Colorless {C} cannot be paid by Any_color, only Colorless; {C/W} accepts either *)
  let c_cost = Cost.of_string_exn "{1}{C}" in
  let any_only_pool = Pool.empty |> Pool.add ~amount:3 Any_color in
  let c_with_any = Pool.can_pay any_only_pool c_cost in
  let c_with_colorless =
    Pool.can_pay (Pool.add Colorless any_only_pool) c_cost
  in
  let cw_cost = Cost.of_string_exn "{C/W}" in
  let cw_with_c = Pool.can_pay (Pool.add Colorless Pool.empty) cw_cost in
  let cw_with_w = Pool.can_pay (Pool.add (Fixed White) Pool.empty) cw_cost in
  let cw_with_u = Pool.can_pay (Pool.add (Fixed Blue) Pool.empty) cw_cost in
  (* 5. Snow non-greedy trap: {W}{S} with Snow{W} + Non-snow{W} must use Non-snow{W} for {W} and Snow{W} for {S} *)
  let snow_cost = Cost.of_string_exn "{W}{S}" in
  let snow_pool =
    Pool.empty
    |> Pool.add ~snow:true (Fixed White)
    |> Pool.add (Fixed White)
  in
  let snow_ok = Pool.can_pay snow_pool snow_cost in
  (* And paying just {W} from that pool preserves the snow unit! *)
  let snow_preserved =
    Pool.pay snow_pool (Cost.of_string_exn "{W}")
    |> Option.map ~f:Pool.snow_count
  in
  (* 6. Phyrexian {1}{B/P}{B/P}: with {1}{B}, prefers spending {B} + 2 life (minimizing life) *)
  let dismember = Cost.of_string_exn "{1}{B/P}{B/P}" in
  let phy_pool = Pool.empty |> Pool.add Colorless |> Pool.add (Fixed Black) in
  let phy_no_life = Pool.can_pay ~life_budget:0 phy_pool dismember in
  let phy_2_life = Pool.pay_detailed ~life_budget:4 phy_pool dismember in
  (* With only {1}, needs 4 life *)
  let phy_only_1 =
    Pool.pay_detailed ~life_budget:4 (Pool.add Colorless Pool.empty) dismember
  in
  (* 7. {X}{X}{R} max_x computation *)
  let xxr = Cost.of_string_exn "{X}{X}{R}" in
  let x_pool =
    Pool.empty |> Pool.add (Fixed Red) |> Pool.add ~amount:5 Colorless
  in
  let max_x_val = Pool.max_x x_pool xxr in
  print_s
    [%message
      "bipartite solver"
        (hybrid_ok : bool)
        (chain_ok : bool)
        ~twobrid_ccw_paid:(Option.is_some twobrid_res : bool)
        ~twobrid_wwc_left:(Option.map twobrid_opt_res ~f:(fun r -> Pool.total r.remaining) : int option)
        (c_with_any : bool)
        (c_with_colorless : bool)
        (cw_with_c : bool)
        (cw_with_w : bool)
        (cw_with_u : bool)
        (snow_ok : bool)
        (snow_preserved : int option)
        (phy_no_life : bool)
        ~phy_2_life_paid:(Option.map phy_2_life ~f:(fun r -> r.life_paid) : int option)
        ~phy_only_1_life_paid:(Option.map phy_only_1 ~f:(fun r -> r.life_paid) : int option)
        (max_x_val : int option)];
  [%expect {|
    ("bipartite solver"
      (hybrid_ok        true)
      (chain_ok         true)
      (twobrid_ccw_paid true)
      (twobrid_wwc_left (1))
      (c_with_any       false)
      (c_with_colorless true)
      (cw_with_c        true)
      (cw_with_w        true)
      (cw_with_u        false)
      (snow_ok          true)
      (snow_preserved (1))
      (phy_no_life false)
      (phy_2_life_paid      (2))
      (phy_only_1_life_paid (4))
      (max_x_val            (2)))
    |}]
;;

let%expect_test "Card_metadata MDFC, Split, Adventure, Transform, and Extort reminder handling" =
  let mdfc_json =
    Yojson.Safe.from_string
      {|
      {
        "name": "Bala Ged Recovery // Bala Ged Sanctuary",
        "layout": "modal_dfc",
        "cmc": 3.0,
        "type_line": "Sorcery // Land",
        "color_identity": ["G"],
        "keywords": [],
        "legalities": {"commander": "legal"},
        "card_faces": [
          {
            "name": "Bala Ged Recovery",
            "mana_cost": "{2}{G}",
            "type_line": "Sorcery",
            "oracle_text": "Return target card from your graveyard to your hand."
          },
          {
            "name": "Bala Ged Sanctuary",
            "mana_cost": "",
            "type_line": "Land",
            "oracle_text": "Bala Ged Sanctuary enters tapped.\n{T}: Add {G}."
          }
        ]
      }
      |}
  in
  let split_json =
    Yojson.Safe.from_string
      {|
      {
        "name": "Fire // Ice",
        "layout": "split",
        "cmc": 4.0,
        "mana_cost": "{1}{R} // {1}{U}",
        "type_line": "Instant // Instant",
        "color_identity": ["R", "U"],
        "keywords": [],
        "legalities": {"commander": "legal"},
        "card_faces": [
          {"name": "Fire", "mana_cost": "{1}{R}", "type_line": "Instant", "oracle_text": "Fire deals 2 damage divided as you choose among one or two targets."},
          {"name": "Ice", "mana_cost": "{1}{U}", "type_line": "Instant", "oracle_text": "Tap target permanent. Draw a card."}
        ]
      }
      |}
  in
  let adv_json =
    Yojson.Safe.from_string
      {|
      {
        "name": "Bonecrusher Giant // Stomp",
        "layout": "adventure",
        "cmc": 3.0,
        "mana_cost": "{2}{R} // {1}{R}",
        "type_line": "Creature — Giant // Instant — Adventure",
        "color_identity": ["R"],
        "power": "4",
        "toughness": "3",
        "keywords": [],
        "legalities": {"commander": "legal"},
        "card_faces": [
          {"name": "Bonecrusher Giant", "mana_cost": "{2}{R}", "type_line": "Creature — Giant", "power": "4", "toughness": "3", "oracle_text": "Whenever Bonecrusher Giant becomes the target of a spell, it deals 2 damage to that spell's controller."},
          {"name": "Stomp", "mana_cost": "{1}{R}", "type_line": "Instant — Adventure", "oracle_text": "Damage can't be prevented this turn. Stomp deals 2 damage to any target."}
        ]
      }
      |}
  in
  let mdfc = Card_metadata.of_scryfall_json mdfc_json |> Or_error.ok_exn in
  let split = Card_metadata.of_scryfall_json split_json |> Or_error.ok_exn in
  let adv = Card_metadata.of_scryfall_json adv_json |> Or_error.ok_exn in
  (* Verify Extort reminder text ({W/B}) does not pollute oracle color identity *)
  let extort_colors =
    Card_metadata.oracle_mana_colors
      "Extort (Whenever you cast a spell, you may pay {W/B}. If you do, each opponent loses 1 life and you gain that much life.)"
  in
  (* Verify bin_io & yojson round-trip on MDFC *)
  let mdfc_bin =
    Bin_prot.Writer.to_string Card_metadata.bin_writer_t mdfc
    |> Bin_prot.Reader.of_string Card_metadata.bin_reader_t
  in
  require_equal (module Card_metadata) mdfc mdfc_bin;
  let mdfc_json_rt = Card_metadata.yojson_of_t mdfc |> Card_metadata.t_of_yojson in
  require_equal (module Card_metadata) mdfc mdfc_json_rt;
  print_s
    [%message
      "multi-face metadata"
        ~mdfc_is_land:(Card_metadata.is_land mdfc : bool)
        ~mdfc_playable_as_land:(Card_metadata.can_be_played_as_land mdfc : bool)
        ~mdfc_faces:(List.map mdfc.faces ~f:(fun f -> f.name) : string list)
        ~split_cmc:(split.cmc : int)
        ~split_ci:(Color_identity.to_string split.color_identity)
        ~adv_is_adventure:(Card_metadata.is_adventure adv : bool)
        ~adv_pt:((adv.power, adv.toughness) : int option * int option)
        ~adv_subtypes:(adv.subtypes : string list)
        ~extort_colors:(extort_colors : Color.t list)];
  [%expect {|
    ("multi-face metadata"
      (mdfc_is_land          false)
      (mdfc_playable_as_land true)
      (mdfc_faces ("Bala Ged Recovery" "Bala Ged Sanctuary"))
      (split_cmc        4)
      (split_ci         UR)
      (adv_is_adventure true)
      (adv_pt (
        (4)
        (3)))
      (adv_subtypes (Giant))
      (extort_colors ()))
    |}]
;;

let%expect_test "Decklist parser handles Moxfield, Archidekt, partners, sideboards, and playgroup_pod.json" =
  let raw =
    {|
      // Commander
      1 Thrasios, Triton Hero (CMR) 519 *F*
      1 Tymna the Weaver (C16) 48 [Commander]

      // Deck
      1x Sol Ring (CMM) 410 *F*
      1 Arcane Signet (LCC) 299 [Ramp] ^Have,#37d67a^
      1 Custom Sprite # {1}{G} | Creature - Faerie | mana:G, draw:1
      2 Forest

      Sideboard:
      1 Swords to Plowshares
    |}
  in
  let dl = Decklist.of_string ~name:"PartnersTest" raw |> Or_error.ok_exn in
  print_s
    [%message
      "parsed txt decklist"
        ~commanders:(List.map dl.commanders ~f:(fun e -> e.name) : string list)
        ~mainboard:(List.map dl.mainboard ~f:(fun e -> e.quantity, e.name, e.inline_spec) : (int * string * string option) list)
        ~sideboard:(List.map dl.sideboard ~f:(fun e -> e.name) : string list)
        ~total_cards:(Decklist.total_cards dl : int)];
  let pod = Decklist.Pod.of_file "../../data/playgroup_pod.json" |> Or_error.ok_exn in
  let seat_summaries =
    List.map pod ~f:(fun s ->
      let cmdr =
        Option.value_map (Decklist.commander s.deck) ~default:"?" ~f:(fun c -> c.name)
      in
      s.seat_index, s.seat_name, cmdr, Decklist.total_cards s.deck)
  in
  let zedruu =
    Decklist.Pod.select pod ~commander:"Zedruu" () |> Or_error.ok_exn
  in
  let golbez = Decklist.Pod.select pod ~seat:3 () |> Or_error.ok_exn in
  print_s
    [%message
      "playgroup pod"
        (seat_summaries : (int * string * string * int) list)
        ~by_commander:zedruu.deck.name
        ~by_seat:golbez.deck.name];
  [%expect {|
    ("parsed txt decklist"
      (commanders ("Thrasios, Triton Hero" "Tymna the Weaver"))
      (mainboard (
        (1 "Sol Ring"      ())
        (1 "Arcane Signet" ())
        (1 "Custom Sprite" ("{1}{G} | Creature - Faerie | mana:G, draw:1"))
        (2 Forest ())))
      (sideboard ("Swords to Plowshares"))
      (total_cards 7))
    ("playgroup pod"
      (seat_summaries (
        (0 Seat_0 "Zedruu the Greathearted"   100)
        (1 Seat_1 "Liesa, Shroud of Dusk"     100)
        (2 Seat_2 "Ghyrson Starn, Kelermorph" 100)
        (3 Seat_3 "Golbez, Crystal Collector" 100)))
      (by_commander "Zedruu Group Hug & Politics")
      (by_seat      "Golbez Dimir Artifacts"))
    |}]
;;

let%expect_test "Catalog loads 6,026-card sexp, extracts traits, and audits all 400 playgroup pod cards" =
  let catalog =
    Catalog.load_sexp_file "../../catalogs/edh_staples.sexp" |> Or_error.ok_exn
  in
  let sol_ring = Catalog.find catalog "sol ring" |> Option.value_exn in
  let sol_traits = Catalog.Traits.of_entry sol_ring in
  let pod = Decklist.Pod.of_file "../../data/playgroup_pod.json" |> Or_error.ok_exn in
  let audit = Catalog.audit_pod catalog pod in
  let per_seat =
    List.map audit.seats ~f:(fun (seat, r) ->
      seat, r.deck_name, r.catalog_hits, r.total_cards, List.length r.missing_cards, List.length r.lands_without_mana)
  in
  print_s
    [%message
      "catalog & pod audit"
        ~catalog_size:(Catalog.size catalog : int)
        ~sol_ring_rock:(sol_traits.is_mana_rock : bool)
        ~sol_ring_mana:(sol_traits.max_mana_produced : int)
        ~sol_ring_roles:(sol_traits.roles : Catalog.Role.t list)
        ~pod_total_cards:(audit.total_cards : int)
        ~pod_total_hits:(audit.total_hits : int)
        ~pod_coverage_pct:(Float.round_decimal ~decimal_digits:1 (audit.overall_coverage_rate *. 100.0) : float)
        ~missing:(audit.all_missing_cards : string list)
        ~lands_without_mana:(audit.all_lands_without_mana : string list)
        (per_seat : (string * string * int * int * int * int) list)];
  [%expect {|
    ("catalog & pod audit"
      (catalog_size  6026)
      (sol_ring_rock true)
      (sol_ring_mana 2)
      (sol_ring_roles (Mana_producer Ramp))
      (pod_total_cards  400)
      (pod_total_hits   400)
      (pod_coverage_pct 100)
      (missing            ())
      (lands_without_mana ())
      (per_seat (
        (Seat_0 "Zedruu Group Hug & Politics"    100 100 0 0)
        (Seat_1 "Liesa Orzhov Life Manipulation" 100 100 0 0)
        (Seat_2 "Ghyrson Starn Izzet Pingers"    100 100 0 0)
        (Seat_3 "Golbez Dimir Artifacts"         100 100 0 0))))
    |}]
;;
