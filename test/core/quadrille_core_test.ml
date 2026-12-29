(** Comprehensive [ppx_expect] tests for [quadrille.core]:
    - Color & Color_identity normalization and round-trips (sexp, bin_io, yojson)
    - Mana_cost parsing (generic, WUBRG, {C}, {S}, {X}, hybrid, twobrid, C/color, Phyrexian)
    - Exact min-cost bipartite pip solver (anti-greedy tests for hybrid, twobrid, snow, Phyrexian, {C}, {X})
    - Card_metadata parsing (type lines, MDFC, Split, Adventure, Transform, Scryfall JSON, pod JSON)
    - Decklist parsing (Moxfield, Archidekt, MTGO, partners, inline specs, playgroup_pod.json)
    - Fast O(1) Catalog indexing, trait extraction, and 400-card pod coverage audit *)

open! Core
open Expect_test_helpers_core
open Quadrille_core

let edh_staples_path = "../../catalogs/edh_staples.sexp"
let edh_staples_catalog = lazy (Catalog.load_sexp_file edh_staples_path |> Or_error.ok_exn)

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

let%expect_test "A land with an Adventure keeps its empty front-face cost" =
  let card =
    Yojson.Safe.from_string
      {|
      { "name": "Land // Adventure", "layout": "adventure", "mana_cost": "{2}{B}",
        "card_faces": [
          { "name": "Land", "type_line": "Land", "mana_cost": "" },
          { "name": "Adventure", "type_line": "Sorcery — Adventure", "mana_cost": "{2}{B}" }
        ] }
      |}
    |> Card_metadata.of_scryfall_json
    |> Or_error.ok_exn
  in
  require_equal (module Mana_cost) Mana_cost.zero card.mana_cost;
  require_equal (module Int) 0 card.cmc;
  require_equal (module Int) 3 (Card_metadata.Face.mana_value (List.last_exn card.faces));
  [%expect {| |}]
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

let%expect_test "Catalog loads Commander snapshot, extracts traits, and audits all 400 playgroup pod cards" =
  let catalog = force edh_staples_catalog in
  let lookup name = Catalog.find catalog name |> Option.value_exn in
  let discovery = lookup "Discovery // Dispersal" in
  require_equal (module Int) 7 discovery.cmc;
  require_equal (module String) "{1}{U/B}" (Mana.Cost.to_string discovery.mana_cost);
  require_equal (module Int) 1 (lookup "Icehide Golem").mana_cost.snow;
  let reaper = lookup "Reaper of Night // Harvest Fear" in
  require_equal (module String) "{5}{B}{B}" (Mana.Cost.to_string reaper.mana_cost);
  let wastes = Catalog.Traits.of_entry (lookup "Snow-Covered Wastes") in
  require_equal (module Int) 1 wastes.max_mana_produced;
  let sheet = lookup "Ancestral Hot Dog Minotaur" in
  require (List.is_empty sheet.card_types && List.is_empty sheet.abilities);
  let sol_ring = lookup "sol ring" in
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
      (catalog_size  32654)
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

let check_catalog_abilities catalog expected names =
  let sorted = List.sort ~compare:Catalog.Ability.compare in
  List.iter names ~f:(fun name ->
    let actual = (Catalog.find catalog name |> Option.value_exn).abilities in
    if not (List.equal Catalog.Ability.equal (sorted expected) (sorted actual))
    then
      print_s
        [%message
          (name : string)
            (expected : Catalog.Ability.t list)
            (actual : Catalog.Ability.t list)])
;;

let%expect_test "Reviewed catalog abilities exclude all 38 confirmed false positives" =
  let catalog = force edh_staples_catalog in
  let check = check_catalog_abilities catalog in
  (* Energy, tickets, upkeep costs and changing another land's output produce no mana. *)
  check
    []
    [ "Aerialephant"
    ; "Aether Meltdown"
    ; "Ambassador Blorpityblorpboop"
    ; "Awaken the Ancient"
    ; "Demonic Tourist Laser"
    ; "Evil Presence"
    ; "Glassblower's Puzzleknot"
    ; "Harvest Mage"
    ; "Hexgold Slith"
    ; "Highspire Infusion"
    ; "Hightide Hermit"
    ; "Island of Wak-Wak"
    ; "Janjeet Sentry"
    ; "Phyrexian Midway Bamboozle"
    ; "Quarum Trench Gnomes"
    ; "Reservoir Walker"
    ; "Sage of Shaila's Claim"
    ; "Stiltstrider"
    ; "Thriving Skyclaw"
    ; "Tundra Kavu"
    ; "Voltaic Brawler"
    ; "Voltstorm Angel"
    ];
  (* Draw replacements and collecting evidence grant no extra draws. *)
  check
    []
    [ "Memory Vampire"
    ; "Parallel Thoughts"
    ; "Pavel Chekov, First Posting"
    ; "Tomorrow, Azami's Familiar"
    ];
  (* Power reduction, self-bounce and graveyard exile leave opposing permanents in play. *)
  check [] [ "Downsize"; "Ego Erasure"; "Guardians of Koilos"; "Ravenous Trap" ];
  check [ Interaction Removal ] [ "Cyclops Superconductor"; "Dynavolt Tower" ];
  check
    [ Interaction Protection ]
    [ "Chicken Troupe"
    ; "Consul's Shieldguard"
    ; "Escape Routes"
    ; "Halls of Mist"
    ; "Narrow Escape"
    ; "Sphinx of the Guildpact"
    ];
  [%expect {| |}]
;;

let%expect_test "Audit checks amounts, recipients and implicit effects in both catalog groups" =
  let catalog = force edh_staples_catalog in
  let check = check_catalog_abilities catalog in
  let mana produces amount = Catalog.Ability.Mana_producer { produces; amount } in
  let entry name = Catalog.find catalog name |> Option.value_exn in
  List.iter
    [ "Midgar, City of Mako"
    ; "Lindblum, Industrial Regency"
    ; "Ishgard, the Holy See"
    ; "Jidoor, Aristocratic Capital"
    ; "Zanarkand, Ancient Metropolis"
    ]
    ~f:(fun name -> require_equal (module Mana_cost) Mana_cost.zero (entry name).mana_cost);
  check [] [ "Imprisoned in the Moon"; "Minimus Containment" ];
  check [ mana Colorless 1; Interaction Removal ] [ "Moonsnare Prototype" ];
  check [ Interaction Removal ] [ "Nettlevine Blight" ];
  check [ Enters_tapped; Interaction Protection; mana Any_color 3 ] [ "Lotus Field" ];
  (* The simulator adds simultaneous outputs. Alternatives only supply one mana. *)
  check [ mana Colorless 2 ] [ "Ancient Tomb" ];
  check [ mana Colorless 3 ] [ "Thran Dynamo" ];
  check [ mana Colorless 1 ] [ "Shimmering Grotto"; "Hidden Grotto"; "Conduit Pylons" ];
  check [ mana Any_color 1 ] [ "Mana Reflection"; "Mirran Safehouse" ];
  check [ mana Any_color 2 ] [ "Nyxbloom Ancient"; "Virtue of Strength" ];
  check [ Enters_tapped; mana Colorless 2 ] [ "Untaidake, the Cloud Keeper" ];
  check
    [ Enters_tapped; Return_land_on_entry; mana (Fixed Green) 1; mana (Fixed Blue) 1 ]
    [ "Simic Growth Chamber" ];
  List.iter [ "Cavern of Souls"; "Talisman of Curiosity" ] ~f:(fun name ->
    require_equal (module Int) 1 (Catalog.Entry.max_mana_produced (entry name)));
  check [] [ "Dark Depths"; "Abundance"; "Eye for an Eye"; "Whirler Virtuoso" ];
  check [ Interaction Protection ] [ "Kruphix, God of Horizons"; "Vren, the Relentless" ];
  check [ Tutor { target = Creature; to_hand = true } ] [ "Eye of Ugin" ];
  check [ mana (Fixed Black) 1 ] [ "Bubbling Muck" ];
  check
    [ mana (Fixed Green) 1 ]
    [ "Ashaya, Soul of the Wild"
    ; "Yedora, Grave Gardener"
    ; "Jyoti, Moag Ancient"
    ; "Awaken the Woods"
    ; "Staff of Titania"
    ; "Jaheira, Friend of the Forest"
    ];
  check [ Card_draw 1 ] [ "Abundant Growth"; "Urban Utopia" ];
  check [ mana Any_color 1 ] [ "Gift of Paradise"; "Cryptolith Rite"; "A Realm Reborn" ];
  check [ mana Colorless 1 ] [ "Riftstone Portal"; "Nexos" ];
  check [] [ "Joiner Adept"; "Masked Bandits" ];
  check [ mana Any_color 1; Interaction Protection ] [ "Plaza of Heroes" ];
  check
    [ Interaction Protection ]
    [ "The Book of Exalted Deeds"; "Melira, the Living Cure"; "Sacred Ground" ];
  check
    [ Interaction Removal ]
    [ "Phyrexian Obliterator"; "Goblin Assassin"; "High Perfect Morcant"; "Land Equilibrium" ];
  check [ Interaction Board_wipe ] [ "Tide of War"; "Scrap Mastery" ];
  check [ mana (Fixed Red) 5 ] [ "Sozin's Comet" ];
  check [ mana (Fixed Red) 2 ] [ "Fire Nation Attacks" ];
  check [ mana Colorless 1; Interaction Removal ] [ "Dust Bowl" ];
  check [ Card_draw 1 ] [ "Wheel and Deal"; "Odric, Blood-Cursed"; "Six" ];
  check [ Enters_tapped; Card_draw 1 ] [ "Watcher for Tomorrow" ];
  check [ Card_draw 7 ] [ "Game Plan" ];
  check [ Card_draw 1; Interaction Removal ] [ "Chandra, Fire Artisan" ];
  check [ Card_draw 1 ] [ "Jace, Architect of Thought"; "The Royal Scions" ];
  check [ Interaction Removal ] [ "Submerge"; "Grim Poppet"; "Galvanic Discharge" ];
  check [ Interaction Removal ] [ "Crackle with Power"; "Jaya's Immolating Inferno" ];
  check [ Interaction Removal ] [ "Twisted Reflection" ];
  check [ Interaction Removal ] [ "Justice Strike"; "Kiku's Shadow"; "Repentance" ];
  check [ Interaction Removal ] [ "Circle of Flame"; "Crash Landing" ];
  check [ Interaction Removal ] [ "Moonlight Hunt"; "Grim Contest"; "Goblin Welder" ];
  check [ Interaction Removal ] [ "Overburden"; "Mana Breach"; "Blood Clock" ];
  check [ Interaction Removal ] [ "Eldrazi Ravager"; "Benalish Cavalry"; "Strategic Betrayal" ];
  check [ Interaction Removal ] [ "Bane of Bala Ged"; "Ulamog's Crusher" ];
  check [ Card_draw 4; Interaction Removal ] [ "Kozilek, Butcher of Truth" ];
  check [ mana Any_color 1 ] [ "Bloodroot Apothecary" ];
  check [] [ "Vengeful Tracker" ];
  check [ mana Any_color 2 ] [ "Golden Guardian" ];
  check [ Interaction Removal ] [ "Vampire Hexmage"; "Hex Parasite" ];
  check [ Interaction Board_wipe ] [ "Thief of Blood" ];
  check [ Interaction Protection; Interaction Counterspell ] [ "Time Stop"; "Mandate of Peace" ];
  check [ Interaction Protection ] [ "Malakir Rebirth"; "Feign Death"; "Eldrazi Displacer" ];
  check [] [ "Soulherder"; "Reassembling Skeleton" ];
  check [ Ramp { lands_fetched = 1; tapped = false; basic_only = false; to_hand = 0 } ]
    [ "Deep Space 9"; "Genesis Wave" ];
  check [ Interaction Board_wipe ] [ "Solar Blaze"; "Wave of Reckoning"; "The Akroan War" ];
  check [ Interaction Protection ] [ "Moat"; "Magus of the Moat"; "Ensnaring Bridge" ];
  check [] [ "Rats of Rath"; "Mogg Cannon" ];
  check
    [ Ramp { lands_fetched = 2; tapped = false; basic_only = true; to_hand = 0 } ]
    [ "Rampant Rejuvenator" ];
  check
    [ Ramp { lands_fetched = 1; tapped = true; basic_only = false; to_hand = 0 }
    ; Interaction Removal
    ]
    [ "Pir's Whim" ];
  check [ Interaction Board_wipe ]
    [ "Drag to the Bottom"
    ; "Black Sun's Zenith"
    ; "Pyrohemia"
    ; "Crypt Rats"
    ; "Massacre Wurm"
    ; "Elesh Norn, Grand Cenobite"
    ; "Stench of Decay"
    ];
  check [ Interaction Removal; Interaction Board_wipe ]
    [ "Cyclonic Rift"; "Bloodline Culling" ];
  require_equal (module Int) 1 (entry "Black Sun's Zenith").mana_cost.x_count;
  let awakening = Catalog.Traits.of_entry (entry "Animist's Awakening") in
  require (awakening.ramp_lands_fetched > 0);
  [%expect {| |}]
;;

let%expect_test "Mana parser rejects non-decimal, signed, empty {}, and same-color hybrid symbols" =
  let invalid =
    [ "{0x10}"; "{1_0}"; "{0b11}"; "{+1}"; "{-1}"; "{}"; "{W/W}"; "{U/U/P}" ]
  in
  List.iter invalid ~f:(fun raw ->
    let is_err = Or_error.is_error (Mana_cost.of_string raw) in
    print_s [%message raw (is_err : bool)]);
  [%expect {|
    ({0x10} (is_err true))
    ({1_0} (is_err true))
    ({0b11} (is_err true))
    ({+1} (is_err true))
    ({-1} (is_err true))
    ({} (is_err true))
    ({W/W} (is_err true))
    ({U/U/P} (is_err true))
    |}]
;;

let%expect_test "Solver edge cases: X overflow, remaining unit assertions, and polynomial twobrid/Phyrexian scaling" =
  let open Mana in
  (* 1. X overflow protection *)
  let xxr = Cost.of_string_exn "{X}{X}{R}" in
  let overflow_can_pay =
    Pool.can_pay ~x:Int.max_value (Pool.add (Fixed Red) Pool.empty) xxr
  in
  (* 2. Remaining unit assertion: Choice units are spent before Any_color *)
  let multi_pool =
    Pool.empty
    |> Pool.add ~amount:2 (Fixed White)
    |> Pool.add ~amount:2 Colorless
    |> Pool.add ~amount:2 Any_color
    |> Pool.add (Choice [ White; Blue; Red ])
    |> Pool.add (Choice [ Red; Green ])
  in
  let after_3rg = Pool.pay multi_pool (Cost.of_string_exn "{3}{R}{G}") in
  (* 3. Pathological twobrid + Phyrexian costs must solve instantaneously in poly-time *)
  let twenty_twobrid =
    String.concat (List.init 20 ~f:(fun _ -> "{2/U}")) |> Cost.of_string_exn
  in
  let pool_20 =
    Pool.empty |> Pool.add ~amount:10 (Fixed Blue) |> Pool.add ~amount:20 Colorless
  in
  let res_20 = Pool.pay_detailed pool_20 twenty_twobrid in
  let twelve_phy_four_tb =
    String.concat
      (List.init 12 ~f:(fun _ -> "{W/P}") @ List.init 4 ~f:(fun _ -> "{2/U}"))
    |> Cost.of_string_exn
  in
  let pool_phy_tb =
    Pool.empty |> Pool.add ~amount:4 (Fixed White) |> Pool.add ~amount:8 Colorless
  in
  let res_phy_tb =
    Pool.pay_detailed ~life_budget:24 pool_phy_tb twelve_phy_four_tb
  in
  print_s
    [%message
      "solver edge cases"
        (overflow_can_pay : bool)
        (after_3rg : Pool.t option)
        ~res_20_remaining_total:(Option.map res_20 ~f:(fun r -> Pool.total r.remaining) : int option)
        ~res_phy_tb:(Option.map res_phy_tb ~f:(fun r -> r.life_paid, Pool.total r.remaining) : (int * int) option)];
  [%expect {|
    ("solver edge cases"
      (overflow_can_pay false)
      (after_3rg ((
        (white     1)
        (blue      0)
        (black     0)
        (red       0)
        (green     0)
        (colorless 0)
        (any       2)
        (choices ()))))
      (res_20_remaining_total (0))
      (res_phy_tb ((16 0))))
    |}]
;;

let%expect_test "Property test: fast path matches full solver and full solver matches brute-force enumerator" =
  let open Mana in
  let rng = Random.State.make [| 2026; 3; 14159 |] in
  let colors_arr = Array.of_list Color.all in
  let rand_color () = colors_arr.(Random.State.int rng 5) in
  let rand_distinct_pair () =
    let a = rand_color () in
    let rec pick () =
      let b = rand_color () in
      if Color.equal a b then pick () else a, b
    in
    pick ()
  in
  let rand_choice () =
    let a, b = rand_distinct_pair () in
    if Random.State.bool rng
    then [ a; b ]
    else (
      let c = rand_color () in
      List.dedup_and_sort [ a; b; c ] ~compare:Color.compare)
  in
  (* Part A: 1,500 random differential tests of fast path vs pay_detailed_full *)
  let diff_mismatches = ref 0 in
  for _ = 1 to 1500 do
    let pool = ref Pool.empty in
    let n_units = Random.State.int rng 9 in
    for _ = 1 to n_units do
      let prod =
        match Random.State.int rng 5 with
        | 0 -> Production.Colorless
        | 1 | 2 -> Fixed (rand_color ())
        | 3 -> Choice (rand_choice ())
        | _ -> Any_color
      in
      pool := Pool.add prod !pool
    done;
    let cost =
      Cost.make
        ~generic:(Random.State.int rng 4)
        ~white:(Random.State.int rng 3)
        ~blue:(Random.State.int rng 3)
        ~black:(Random.State.int rng 3)
        ~red:(Random.State.int rng 3)
        ~green:(Random.State.int rng 3)
        ~colorless:(Random.State.int rng 2)
        ()
    in
    let fast = Pool.pay_detailed !pool cost in
    let full = Pool.pay_detailed_full !pool cost in
    let fast_can = Pool.can_pay !pool cost in
    if
      (not ([%equal: Pool.Payment_result.t option] fast full))
      || not (Bool.equal fast_can (Option.is_some full))
    then Int.incr diff_mismatches
  done;
  (* Part B: Brute-force enumerator over small pools & full special-pip costs *)
  let brute_best ~life_budget (units : (Production.t * bool) array) (cost : Cost.t) =
    let n = Array.length units in
    let used = Array.create ~len:n false in
    let can_pay_color (prod, _) c = Production.can_produce_color prod c in
    let can_pay_colorless (prod, _) =
      match prod with
      | Production.Colorless -> true
      | _ -> false
    in
    let fixed_pips =
      List.concat
        [ List.init cost.colorless ~f:(fun _ -> `Colorless)
        ; List.init cost.snow ~f:(fun _ -> `Snow)
        ; List.init cost.white ~f:(fun _ -> `Color Color.White)
        ; List.init cost.blue ~f:(fun _ -> `Color Color.Blue)
        ; List.init cost.black ~f:(fun _ -> `Color Color.Black)
        ; List.init cost.red ~f:(fun _ -> `Color Color.Red)
        ; List.init cost.green ~f:(fun _ -> `Color Color.Green)
        ; List.map cost.special_pips ~f:(function
            | Special_pip.Hybrid (a, b) -> `Hybrid (a, b)
            | Colorless_hybrid c -> `Colorless_hybrid c
            | Two_brid c -> `Two_brid c
            | Phyrexian c -> `Phyrexian c
            | Hybrid_phyrexian (a, b) -> `Hybrid_phyrexian (a, b))
        ]
    in
    let best = ref None in
    let consider life_paid rem_total =
      match !best with
      | None -> best := Some (life_paid, rem_total)
      | Some (bl, br) ->
        if life_paid < bl || (life_paid = bl && rem_total > br)
        then best := Some (life_paid, rem_total)
    in
    let rec dfs pips used_cnt gen_extra life_paid =
      if life_paid > life_budget || used_cnt + cost.generic + gen_extra > n
      then ()
      else (
        match pips with
        | [] ->
          let rem = n - used_cnt - cost.generic - gen_extra in
          consider life_paid rem
        | pip :: rest ->
          let try_units pred =
            for i = 0 to n - 1 do
              if (not used.(i)) && pred units.(i)
              then (
                used.(i) <- true;
                dfs rest (used_cnt + 1) gen_extra life_paid;
                used.(i) <- false)
            done
          in
          (match pip with
           | `Colorless -> try_units can_pay_colorless
           | `Snow -> try_units snd
           | `Color c -> try_units (fun u -> can_pay_color u c)
           | `Hybrid (a, b) ->
             try_units (fun u -> can_pay_color u a || can_pay_color u b)
           | `Colorless_hybrid c ->
             try_units (fun u -> can_pay_colorless u || can_pay_color u c)
           | `Two_brid c ->
             try_units (fun u -> can_pay_color u c);
             dfs rest used_cnt (gen_extra + 2) life_paid
           | `Phyrexian c ->
             try_units (fun u -> can_pay_color u c);
             if life_paid + 2 <= life_budget
             then dfs rest used_cnt gen_extra (life_paid + 2)
           | `Hybrid_phyrexian (a, b) ->
             try_units (fun u -> can_pay_color u a || can_pay_color u b);
             if life_paid + 2 <= life_budget
             then dfs rest used_cnt gen_extra (life_paid + 2)))
    in
    dfs fixed_pips 0 0 0;
    !best
  in
  let brute_mismatches = ref 0 in
  for _ = 1 to 500 do
    let n_units = Random.State.int rng 6 in
    let unit_list =
      List.init n_units ~f:(fun _ ->
        let prod =
          match Random.State.int rng 5 with
          | 0 -> Production.Colorless
          | 1 | 2 -> Fixed (rand_color ())
          | 3 -> Choice (rand_choice ())
          | _ -> Any_color
        in
        let is_snow = Random.State.int rng 4 = 0 in
        prod, is_snow)
    in
    let pool =
      List.fold unit_list ~init:Pool.empty ~f:(fun acc (prod, snow) ->
        Pool.add ~snow prod acc)
    in
    let n_special = Random.State.int rng 4 in
    let special_pips =
      List.init n_special ~f:(fun _ ->
        match Random.State.int rng 5 with
        | 0 ->
          let a, b = rand_distinct_pair () in
          Special_pip.Hybrid (a, b)
        | 1 -> Two_brid (rand_color ())
        | 2 -> Colorless_hybrid (rand_color ())
        | 3 -> Phyrexian (rand_color ())
        | _ ->
          let a, b = rand_distinct_pair () in
          Hybrid_phyrexian (a, b))
    in
    let cost =
      Cost.make
        ~generic:(Random.State.int rng 3)
        ~white:(Random.State.int rng 2)
        ~blue:(Random.State.int rng 2)
        ~colorless:(Random.State.int rng 2)
        ~snow:(Random.State.int rng 2)
        ~special_pips
        ()
    in
    let life_budget = Random.State.int rng 4 * 2 in
    let solver_res =
      Pool.pay_detailed ~life_budget pool cost
      |> Option.map ~f:(fun r -> r.life_paid, Pool.total r.remaining)
    in
    let brute_res = brute_best ~life_budget (Array.of_list unit_list) cost in
    if not ([%equal: (int * int) option] solver_res brute_res)
    then Int.incr brute_mismatches
  done;
  print_s
    [%message
      "solver property tests"
        ~fast_vs_full_mismatches:(!diff_mismatches : int)
        ~solver_vs_bruteforce_mismatches:(!brute_mismatches : int)];
  [%expect {|
    ("solver property tests"
      (fast_vs_full_mismatches         0)
      (solver_vs_bruteforce_mismatches 0))
    |}]
;;

let%expect_test "Card_metadata Transform face, of_pod_card_json mapping, and tight Type_line parsing" =
  let transform_json =
    Yojson.Safe.from_string
      {|
      {
        "name": "Delver of Secrets // Insectile Aberration",
        "layout": "transform",
        "cmc": 1.0,
        "type_line": "Creature — Human Wizard // Creature — Human Insect",
        "color_identity": ["U"],
        "keywords": ["Transform"],
        "legalities": {"commander": "legal"},
        "card_faces": [
          {
            "name": "Delver of Secrets",
            "mana_cost": "{U}",
            "type_line": "Creature — Human Wizard",
            "power": "1",
            "toughness": "1",
            "oracle_text": "At the beginning of your upkeep, look at the top card of your library."
          },
          {
            "name": "Insectile Aberration",
            "mana_cost": "",
            "type_line": "Creature — Human Insect",
            "power": "3",
            "toughness": "2",
            "keywords": ["Flying"],
            "oracle_text": "Flying"
          }
        ]
      }
      |}
  in
  let delver = Card_metadata.of_scryfall_json transform_json |> Or_error.ok_exn in
  let pod_cmdr_json =
    Yojson.Safe.from_string
      {|
      {
        "name": "Liesa, Shroud of Dusk",
        "mana_cost": {"generic": 2, "colored": ["W", "W", "B"]},
        "types": ["Creature"],
        "is_legendary": true,
        "color_identity": ["B", "W"],
        "oracle_text": "Flying, lifelink",
        "power": 5,
        "toughness": 5,
        "keywords": ["Flying", "Lifelink"]
      }
      |}
  in
  let pod_basic_json =
    Yojson.Safe.from_string
      {|
      {
        "name": "Snow-Covered Island",
        "mana_cost": {"generic": 0, "colored": []},
        "types": ["Land"],
        "is_legendary": false,
        "color_identity": ["U"],
        "oracle_text": "({T}: Add {U}.)",
        "power": null,
        "toughness": null,
        "keywords": []
      }
      |}
  in
  let liesa = Card_metadata.of_pod_card_json pod_cmdr_json |> Or_error.ok_exn in
  let snow_island = Card_metadata.of_pod_card_json pod_basic_json |> Or_error.ok_exn in
  let tl_tight = Card_metadata.Type_line.parse "Creature-Elf" in
  let tl_hyphen_sub = Card_metadata.Type_line.parse "Artifact Creature-Assembly-Worker" in
  let tl_bare_hyphen = Card_metadata.Type_line.parse "Assembly-Worker" in
  print_s
    [%message
      "transform, pod_json, and type_line"
        ~delver_is_transform:(Card_metadata.is_transform delver : bool)
        ~delver_front:(Option.map (Card_metadata.front_face delver) ~f:(fun f -> f.name, f.power, f.toughness) : (string * int option * int option) option)
        ~delver_back:(Option.map (Card_metadata.back_face delver) ~f:(fun f -> f.name, f.power, f.toughness, f.keywords) : (string * int option * int option * Card_metadata.Keyword.t list) option)
        ~liesa_cost:(Mana_cost.to_string liesa.mana_cost)
        ~liesa_ci:(Color_identity.to_string liesa.color_identity)
        ~liesa_cmdr:(Card_metadata.can_be_commander liesa : bool)
        ~liesa_kws:(liesa.keywords : Card_metadata.Keyword.t list)
        ~snow_island_supers:(snow_island.supertypes : Card_metadata.Supertype.t list)
        ~snow_island_subs:(snow_island.subtypes : string list)
        ~tl_tight:(tl_tight : Card_metadata.Type_line.t)
        ~tl_hyphen_sub:(tl_hyphen_sub : Card_metadata.Type_line.t)
        ~tl_bare_hyphen:(tl_bare_hyphen : Card_metadata.Type_line.t)];
  [%expect {|
    ("transform, pod_json, and type_line"
      (delver_is_transform true)
      (delver_front ((
        "Delver of Secrets"
        (1)
        (1))))
      (delver_back ((
        "Insectile Aberration"
        (3)
        (2)
        (Flying))))
      (liesa_cost {2}{W}{W}{B})
      (liesa_ci   WB)
      (liesa_cmdr true)
      (liesa_kws          (Flying Lifelink))
      (snow_island_supers (Basic  Snow))
      (snow_island_subs (Island))
      (tl_tight (
        (supertypes ())
        (card_types (Creature))
        (subtypes   (Elf))))
      (tl_hyphen_sub (
        (supertypes ())
        (card_types (Artifact Creature))
        (subtypes (Assembly-Worker))))
      (tl_bare_hyphen (
        (supertypes ())
        (card_types ())
        (subtypes   ()))))
    |}]
;;

let%expect_test "Decklist regressions: comment lookahead, mid-file Considering, bracket tags, collector nums, and negative Pod.select" =
  (* 1. '// deck notes:' must not trigger multi-commander stay-in-section *)
  let b_raw =
    {|
      Commander:
      1 Aesi, Tyrant of Gyre Strait
      1 Command Tower
      1 Exotic Orchard
      // deck notes: lands
      1 Forest
    |}
  in
  let b_dl = Decklist.of_string ~name:"DeckComment" b_raw |> Or_error.ok_exn in
  (* 2. Mid-file // Considering (1) followed by // Lands (2) resumes Mainboard *)
  let o_raw =
    {|
      // Commander (1)
      1 Aesi, Tyrant of Gyre Strait
      // Considering (1)
      1 Negate
      // Lands (2)
      2 Island
      // Ramp (1)
      1 Sol Ring
    |}
  in
  let o_dl = Decklist.of_string ~name:"MidConsidering" o_raw |> Or_error.ok_exn in
  (* 3. Bracket tags with {modifiers}, comma lists, non-digit collector nums, curly apostrophe *)
  let tags_raw =
    {|
      1x Aesi, Tyrant of Gyre Strait (cmr) 263 [Commander{top}]
      1 Arcane Signet (PLST) ELD-331
      1 Command Tower (CMM) 1b
      1 Rogue’s Passage (RTR) 245
      1x Counterspell (cmr) 63 [Maybeboard{noDeck}{noPrice},Interaction]
      1x Negate (znr) 71 [Sideboard{noDeck}]
    |}
  in
  let tags_dl = Decklist.of_string ~name:"TagsTest" tags_raw |> Or_error.ok_exn in
  (* 4. Pod.select negative and consistency checks *)
  let pod = Decklist.Pod.of_file "../../data/playgroup_pod.json" |> Or_error.ok_exn in
  let bad_seat = Decklist.Pod.select pod ~seat:9 () |> Or_error.is_error in
  let ambig_e = Decklist.Pod.select pod ~commander:"e" () in
  let ambig_has_msg =
    match ambig_e with
    | Error err -> String.is_substring (Error.to_string_hum err) ~substring:"Ambiguous"
    | Ok _ -> false
  in
  let orzhov_alone =
    Decklist.Pod.select pod ~commander:"Orzhov" () |> Or_error.ok_exn
  in
  let orzhov_with_seat =
    Decklist.Pod.select pod ~seat:1 ~commander:"Orzhov" () |> Or_error.ok_exn
  in
  let mismatch_both =
    Decklist.Pod.select pod ~seat:0 ~commander:"Liesa" () |> Or_error.is_error
  in
  print_s
    [%message
      "decklist & selector regressions"
        ~b_cmdrs:(List.map b_dl.commanders ~f:(fun e -> e.name) : string list)
        ~b_main:(List.map b_dl.mainboard ~f:(fun e -> e.name) : string list)
        ~o_cmdrs:(List.map o_dl.commanders ~f:(fun e -> e.name) : string list)
        ~o_main:(List.map o_dl.mainboard ~f:(fun e -> e.quantity, e.name) : (int * string) list)
        ~o_side:(List.map o_dl.sideboard ~f:(fun e -> e.name) : string list)
        ~tags_cmdrs:(List.map tags_dl.commanders ~f:(fun e -> e.name) : string list)
        ~tags_main:(List.map tags_dl.mainboard ~f:(fun e -> e.name) : string list)
        ~tags_side:(List.map tags_dl.sideboard ~f:(fun e -> e.name) : string list)
        (bad_seat : bool)
        (ambig_has_msg : bool)
        ~orzhov_consistent:(String.equal orzhov_alone.seat_name orzhov_with_seat.seat_name : bool)
        (mismatch_both : bool)];
  [%expect {|
    ("decklist & selector regressions"
      (b_cmdrs ("Aesi, Tyrant of Gyre Strait"))
      (b_main ("Command Tower" "Exotic Orchard" Forest))
      (o_cmdrs ("Aesi, Tyrant of Gyre Strait"))
      (o_main (
        (2 Island)
        (1 "Sol Ring")))
      (o_side     (Negate))
      (tags_cmdrs ("Aesi, Tyrant of Gyre Strait"))
      (tags_main ("Arcane Signet" "Command Tower" "Rogue's Passage"))
      (tags_side (Counterspell Negate))
      (bad_seat          true)
      (ambig_has_msg     true)
      (orzhov_consistent true)
      (mismatch_both     true))
    |}]
;;

let%expect_test "Catalog.infer_abilities_from_metadata and one-per-line Audit_report formatting" =
  let modal_creature text =
    sprintf
      {|{ "name": "Front // Back", "layout": "modal_dfc", "keywords": ["Haste"],
          "card_faces": [
            {"name":"Front", "type_line":"Creature", "oracle_text":%S},
            {"name":"Back", "type_line":"Creature", "oracle_text":"Haste\n{T}: Add {U}."}
          ] }|}
      text
    |> Yojson.Safe.from_string
    |> Card_metadata.of_scryfall_json
    |> Or_error.ok_exn
    |> Catalog.infer_abilities_from_metadata
  in
  require (List.is_empty (modal_creature "Flying"));
  require (List.equal Catalog.Ability.equal [ Haste ] (modal_creature "Flying, haste"));
  let mk ~name ~card_types ?(ci = "") ?(keywords = []) ~oracle_text () =
    let color_identity = Color_identity.of_string ci |> Or_error.ok_exn in
    Card_metadata.make ~name ~card_types ~color_identity ~keywords ~oracle_text ()
    |> Catalog.infer_abilities_from_metadata
  in
  List.iter
    [ "Glacial Fortress", "you control a Plains or an Island", true
    ; "Deserted Beach", "you control two or more other lands", true
    ; "Prairie Stream", "you control two or more basic lands", true
    ; "Seachrome Coast", "you control two or fewer other lands", false
    ; "Sea of Clouds", "you have two or more opponents", false
    ]
    ~f:(fun (name, condition, expected) ->
      let oracle_text = "This land enters tapped unless " ^ condition ^ "." in
      let abilities = mk ~name ~card_types:[ Land ] ~ci:"WU" ~oracle_text () in
      require_equal
        (module Bool)
        expected
        (List.mem abilities Enters_tapped ~equal:Catalog.Ability.equal));
  let tapped_dual =
    mk
      ~name:"Temple of Malice"
      ~card_types:[ Land ]
      ~ci:"BR"
      ~oracle_text:"Temple of Malice enters tapped. {T}: Add {B} or {R}."
      ()
  in
  let sol_rock =
    mk
      ~name:"Sol Ring"
      ~card_types:[ Artifact ]
      ~oracle_text:"{T}: Add {C}{C}."
      ()
  in
  let counter =
    mk
      ~name:"Counterspell"
      ~card_types:[ Instant ]
      ~ci:"U"
      ~oracle_text:"Counter target spell."
      ()
  in
  let ramp_spell =
    mk
      ~name:"Cultivate"
      ~card_types:[ Sorcery ]
      ~ci:"G"
      ~oracle_text:
        "Search your library for up to two basic land cards, reveal those cards, put one onto \
         the battlefield tapped and the other into your hand, then shuffle."
      ()
  in
  let haste_draw =
    mk
      ~name:"Quick Spark"
      ~card_types:[ Creature ]
      ~ci:"R"
      ~keywords:[ Haste ]
      ~oracle_text:"Haste. When Quick Spark enters, draw two cards."
      ()
  in
  print_s
    [%message
      "inferred abilities"
        (tapped_dual : Catalog.Ability.t list)
        (sol_rock : Catalog.Ability.t list)
        (counter : Catalog.Ability.t list)
        (ramp_spell : Catalog.Ability.t list)
        (haste_draw : Catalog.Ability.t list)];
  (* Verify one-per-line report formatting for names containing commas *)
  let mini_cat =
    Catalog.of_entries
      [ Catalog.Entry.make ~name:"Astarion, the Decadent" ~card_types:[ Creature ] () ]
  in
  let report =
    Catalog.audit_names
      ~deck_name:"CommaTest"
      mini_cat
      [ "Astarion, the Decadent"; "Liesa, Shroud of Dusk" ]
  in
  print_string (Catalog.Audit_report.to_string report);
  [%expect {|
    ("inferred abilities"
      (tapped_dual (
        (Mana_producer (produces (Choice (Black Red))) (amount 1)) Enters_tapped))
      (sol_rock ((
        Mana_producer
        (produces Colorless)
        (amount   2))))
      (counter ((Interaction Counterspell)))
      (ramp_spell ((
        Ramp
        (lands_fetched 2)
        (tapped        true)
        (basic_only    true)
        (to_hand       1))))
      (haste_draw ((Card_draw 2) Haste)))
    Deck: CommaTest
      Coverage:       1/2 cards (50.0%) | 1/2 unique
      Classified:     0/1 catalog hits have >=1 structured ability
      Role breakdown: Threat=1
      Missing (1):
        - Liesa, Shroud of Dusk
      Unclassified (1):
        - Astarion, the Decadent
    |}]
;;

let%expect_test "Decklist review2 regressions: free-text comment notes, sideboard scoping, and bracket-only headers" =
  let check ~name raw =
    let dl = Decklist.of_string ~name raw |> Or_error.ok_exn in
    let cmdr = Option.value_map (Decklist.commander dl) ~default:"NONE" ~f:(fun c -> c.name) in
    let side_cnt = List.sum (module Int) dl.sideboard ~f:(fun e -> e.quantity) in
    print_s
      [%message
        name
          (cmdr : string)
          ~total:(Decklist.total_cards dl : int)
          ~sideboard:(side_cnt : int)]
  in
  (* 1. '# Sideboard: none yet' must NOT open sideboard *)
  check
    ~name:"p16_sb_note_top"
    {|
# My deck
# Sideboard: none yet
1 Aesi, Tyrant of Gyre Strait *CMDR*
99 Forest
|};
  (* 1b. '// Maybeboard: Negate' must NOT open sideboard *)
  check
    ~name:"p22_maybe_note_cmdr_marker"
    {|
// Commander: Aesi, Tyrant of Gyre Strait
// Maybeboard: Negate
1 Aesi, Tyrant of Gyre Strait *CMDR*
99 Forest
|};
  (* 2. Mid-file '// Sideboard: see below' must NOT swallow remaining cards *)
  check
    ~name:"p23_sb_note_mid"
    {|
Commander:
1 Aesi, Tyrant of Gyre Strait

Deck:
// Lands (38)
38 Forest
// Sideboard: see below
61 Island
|};
  (* 2b. '// Considering: ...' free-text note before headers *)
  check
    ~name:"p21_considering_note_then_headers"
    {|
// Aesi ramp
// Considering: Rhystic Study, Mystic Remora

Commander:
1 Aesi, Tyrant of Gyre Strait

Deck:
99 Forest
|};
  (* 3a. Plain Sideboard: header followed by counted comment stays in sideboard *)
  check
    ~name:"p1_sb_plain_category"
    {|
Commander:
1 Aesi, Tyrant of Gyre Strait

Deck:
99 Forest

Sideboard:
// Counterspells (2)
1 Counterspell
1 Negate
|};
  (* 3b. Comment sideboard followed by free-text comment stays in sideboard *)
  check
    ~name:"p2_sb_comment_note"
    {|
// Commander (1)
1 Aesi, Tyrant of Gyre Strait
// Lands (99)
99 Island
// Sideboard (2)
// swap in vs. combo
1 Negate
1 Counterspell
|};
  (* 3c. Comment sideboard followed by counted category comment resumes mainboard *)
  check
    ~name:"p18_considering_blank"
    {|
Commander:
1 Aesi, Tyrant of Gyre Strait
// Lands (38)
38 Forest
// Considering (2)
1 Negate
1 Counterspell

// Ramp (61)
61 Island
|};
  (* 4. Bracket-only lines act as category/section headers, never 'Empty line' errors *)
  check
    ~name:"p4_bracket_header"
    {|
Commander: Aesi, Tyrant of Gyre Strait
[Lands]
99 Forest
|};
  check
    ~name:"bracket_section_switches"
    {|
[Commander]
1 Aesi, Tyrant of Gyre Strait
[Sideboard]
1 Negate
[Mainboard]
[Ramp]
99 Forest
|};
  [%expect {|
    (p16_sb_note_top
      (cmdr      "Aesi, Tyrant of Gyre Strait")
      (total     100)
      (sideboard 0))
    (p22_maybe_note_cmdr_marker
      (cmdr      "Aesi, Tyrant of Gyre Strait")
      (total     100)
      (sideboard 0))
    (p23_sb_note_mid
      (cmdr      "Aesi, Tyrant of Gyre Strait")
      (total     100)
      (sideboard 0))
    (p21_considering_note_then_headers
      (cmdr      "Aesi, Tyrant of Gyre Strait")
      (total     100)
      (sideboard 0))
    (p1_sb_plain_category
      (cmdr      "Aesi, Tyrant of Gyre Strait")
      (total     100)
      (sideboard 2))
    (p2_sb_comment_note
      (cmdr      "Aesi, Tyrant of Gyre Strait")
      (total     100)
      (sideboard 2))
    (p18_considering_blank
      (cmdr      "Aesi, Tyrant of Gyre Strait")
      (total     100)
      (sideboard 2))
    (p4_bracket_header
      (cmdr      "Aesi, Tyrant of Gyre Strait")
      (total     100)
      (sideboard 0))
    (bracket_section_switches
      (cmdr      "Aesi, Tyrant of Gyre Strait")
      (total     100)
      (sideboard 1))
    |}]
;;

let with_temp_catalog data f =
  let path = Stdlib.Filename.temp_file "quadrille_cat_" ".sexp" in
  Exn.protect
    ~finally:(fun () -> Stdlib.Sys.remove path)
    ~f:(fun () ->
      Out_channel.write_all path ~data;
      f path)
;;

let%test_unit "The shipped catalog matches a text parse, including overlays" =
  let shadowed = Catalog.Entry.make ~name:"SOL RING" ~card_types:[ Creature ] () in
  let retained =
    Catalog.Entry.make ~name:"Test Front // Test Back" ~card_types:[ Land ] ()
  in
  let base = Catalog.of_entries [ shadowed; retained ] in
  let load path = Catalog.load_sexp_file ~base path |> Or_error.ok_exn in
  let shipped = load edh_staples_path in
  (* One extra newline forces a text parse without changing the entries. *)
  let parsed = with_temp_catalog (In_channel.read_all edh_staples_path ^ "\n") load in
  assert (
    List.equal Catalog.Entry.equal (Catalog.all_entries shipped) (Catalog.all_entries parsed));
  let find t name = Catalog.find t name |> Option.value_exn in
  require_equal (module Catalog.Entry) retained (find shipped " test front ");
  require_equal (module Catalog.Entry) shadowed (find base "Sol Ring");
  assert (Catalog.Entry.is_artifact (find shipped "SOL RING"));
  assert (Catalog.size base = 2)
;;

let%test_unit "Same-length edits and malformed contents never use the shipped entries" =
  let source = In_channel.read_all edh_staples_path in
  let edited =
    String.substr_replace_first source ~pattern:"Reliquary Tower" ~with_:"Reliquary Power"
  in
  assert (String.length edited = String.length source);
  with_temp_catalog source (fun path ->
    let original = Catalog.load_sexp_file path |> Or_error.ok_exn in
    assert (Catalog.mem original "Reliquary Tower");
    Out_channel.write_all path ~data:edited;
    let cat = Catalog.load_sexp_file path |> Or_error.ok_exn in
    assert (Catalog.mem cat "Reliquary Power");
    assert (not (Catalog.mem cat "Reliquary Tower"));
    let broken = Bytes.of_string source in
    Bytes.set broken (String.rindex_exn source ')') '(';
    Out_channel.write_all path ~data:(Bytes.to_string broken);
    assert (Or_error.is_error (Catalog.load_sexp_file path)))
;;

let%test_unit "Catalog files preserve duplicate and front-face order and normalize subtypes" =
  let entry name power =
    Catalog.Entry.make ~name ~power ~card_types:[ Creature ] ~subtypes:[ "Time"; "Lord" ] ()
  in
  let data =
    [ entry "First // Back" 1; entry "First // Other" 2; entry "FIRST // BACK" 3 ]
    |> List.map ~f:(fun e -> Sexp.to_string (Catalog.Entry.sexp_of_t e))
    |> String.concat ~sep:"\n"
  in
  with_temp_catalog data (fun path ->
    let cat = Catalog.load_sexp_file path |> Or_error.ok_exn in
    let find name = Catalog.find cat name |> Option.value_exn in
    assert (Catalog.size cat = 2);
    require_equal (module Catalog.Entry) (find "First // Back") (find " first ");
    assert (Option.equal Int.equal (find "First").power (Some 3));
    assert (List.equal String.equal (find "First").subtypes [ "Time Lord" ]))
;;

let%test_unit "Catalog.load_sexp_file rejects invalid Parsexp escapes and preserves conversion error locations" =
  let valid_entry =
    Catalog.Entry.make ~name:"Valid Escape Probe" ~card_types:[ Creature ] ()
  in
  let valid_sexp = Sexp.to_string (Catalog.Entry.sexp_of_t valid_entry) in
  (* Baseline: valid complete serialized entry loads cleanly *)
  with_temp_catalog valid_sexp (fun path ->
    let cat = Catalog.load_sexp_file path |> Or_error.ok_exn in
    assert (Catalog.mem cat "Valid Escape Probe"));
  (* Inject malformed escapes into the otherwise valid complete record *)
  List.iter [ {|Test\xQZ|}; {|Test\12|} ] ~f:(fun bad_name ->
    let bad_sexp =
      String.substr_replace_first valid_sexp ~pattern:"Valid Escape Probe" ~with_:bad_name
    in
    assert (not (String.equal bad_sexp valid_sexp));
    with_temp_catalog bad_sexp (fun path ->
      assert (Or_error.is_error (Catalog.load_sexp_file path))));
  (* Syntactically valid sexp with invalid schema retains line/column diagnostic location *)
  let bad_conv = valid_sexp ^ "\n((name \"Broken Entry\") (card_types (NotACardType)))\n" in
  with_temp_catalog bad_conv (fun path ->
    match Catalog.load_sexp_file path with
    | Ok _ -> failwith "Expected conversion error"
    | Error err ->
      let msg = Error.to_string_hum err in
      assert (String.is_substring msg ~substring:":2:"))
;;

let%expect_test "Mana review2 regressions: Choice normalization, parser nits, and expanded property/differential tests" =
  let open Mana in
  (* 1. Exact duplicate-colour Choice counterexample from review *)
  let review_pool =
    Pool.empty
    |> Pool.add (Fixed Black)
    |> Pool.add (Choice [ Red; White ])
    |> Pool.add (Choice [ Green; White ])
    |> Pool.add (Choice [ Green; Green ])
    |> Pool.add (Choice [ Red; Black ])
    |> Pool.add (Choice [ Blue; Black ])
    |> Pool.add (Choice [ Blue; White; Green ])
    |> Pool.add (Choice [ Blue; Blue; Blue; Red ])
    |> Pool.add (Choice [ Black; Green ])
  in
  let review_cost = Cost.of_string_exn "{W}{U}{U}{U}{B}{R}{R}{G}" in
  let fast_rev = Pool.pay_detailed review_pool review_cost in
  let full_rev = Pool.pay_detailed_full review_pool review_cost in
  require_equal
    (module struct
      type t = Pool.Payment_result.t option [@@deriving sexp_of, equal]
    end)
    fast_rev
    full_rev;
  (* 2. Hand-built Hybrid (G, G) and Hybrid_phyrexian (G, G) round-trip cleanly *)
  let hh_str = Special_pip.to_string (Hybrid (Green, Green)) in
  let hhp_str = Special_pip.to_string (Hybrid_phyrexian (Green, Green)) in
  let hh_ok = Or_error.is_ok (Cost.of_string hh_str) in
  let hhp_ok = Or_error.is_ok (Cost.of_string hhp_str) in
  (* 3. Unbraced invalid numeric/hex/binary/mixed forms rejected *)
  let bad_unbraced = [ "0x10"; "0b11"; "1_0"; "2G1"; "1X"; "+1" ] in
  let bad_unbraced_all_err =
    List.for_all bad_unbraced ~f:(fun s -> Or_error.is_error (Cost.of_string s))
  in
  let valid_unbraced = [ "2UG"; "XRR"; "XX2G"; "0"; "WUBRG"; "3CC" ] in
  let valid_unbraced_all_ok =
    List.for_all valid_unbraced ~f:(fun s -> Or_error.is_ok (Cost.of_string s))
  in
  (* 4. Expanded fast-vs-full differential test: 10,000 cases, up to 14 units,
        including duplicate-colour choices, X values, and max_x agreement *)
  let rng = Random.State.make [| 99991; 271828; 314159 |] in
  let colors_arr = Array.of_list Color.all in
  let rand_color () = colors_arr.(Random.State.int rng 5) in
  let rand_raw_choice () =
    let len = Random.State.int rng 5 in
    List.init len ~f:(fun _ -> rand_color ())
  in
  let rand_distinct_pair () =
    let a = rand_color () in
    let rec pick () =
      let b = rand_color () in
      if Color.equal a b then pick () else a, b
    in
    pick ()
  in
  let diff_mismatches = ref 0 in
  let max_x_mismatches = ref 0 in
  for _ = 1 to 10_000 do
    let pool = ref Pool.empty in
    let n_units = Random.State.int rng 15 in
    for _ = 1 to n_units do
      let prod =
        match Random.State.int rng 5 with
        | 0 -> Production.Colorless
        | 1 | 2 -> Fixed (rand_color ())
        | 3 -> Choice (rand_raw_choice ())
        | _ -> Any_color
      in
      pool := Pool.add prod !pool
    done;
    let x_count = Random.State.int rng 3 in
    let cost =
      Cost.make
        ~generic:(Random.State.int rng 5)
        ~white:(Random.State.int rng 3)
        ~blue:(Random.State.int rng 3)
        ~black:(Random.State.int rng 3)
        ~red:(Random.State.int rng 3)
        ~green:(Random.State.int rng 3)
        ~colorless:(Random.State.int rng 2)
        ~x_count
        ()
    in
    let x = Random.State.int rng 5 in
    let fast = Pool.pay_detailed ~x !pool cost in
    let full = Pool.pay_detailed_full ~x !pool cost in
    let fast_can = Pool.can_pay ~x !pool cost in
    if
      (not ([%equal: Pool.Payment_result.t option] fast full))
      || not (Bool.equal fast_can (Option.is_some full))
    then Int.incr diff_mismatches;
    let mx = Pool.max_x !pool cost in
    let expected_mx =
      if Option.is_none (Pool.pay_detailed_full ~x:0 !pool cost)
      then None
      else if x_count = 0
      then Some 0
      else (
        let rec find_hi cur =
          if Option.is_some (Pool.pay_detailed_full ~x:(cur + 1) !pool cost)
          then find_hi (cur + 1)
          else cur
        in
        Some (find_hi 0))
    in
    if not ([%equal: int option] mx expected_mx) then Int.incr max_x_mismatches
  done;
  (* 5. Expanded brute-force property test: 2,500 cases, up to 7 units,
        duplicate-colour choices, snow, all special pips, and X *)
  let brute_best ~x ~life_budget (units : (Production.t * bool) array) (cost : Cost.t) =
    let n = Array.length units in
    let used = Array.create ~len:n false in
    let base_gen = cost.generic + (x * cost.x_count) in
    let can_pay_color (prod, _) c = Production.can_produce_color prod c in
    let can_pay_colorless (prod, _) =
      match prod with
      | Production.Colorless -> true
      | _ -> false
    in
    let fixed_pips =
      List.concat
        [ List.init cost.colorless ~f:(fun _ -> `Colorless)
        ; List.init cost.snow ~f:(fun _ -> `Snow)
        ; List.init cost.white ~f:(fun _ -> `Color Color.White)
        ; List.init cost.blue ~f:(fun _ -> `Color Color.Blue)
        ; List.init cost.black ~f:(fun _ -> `Color Color.Black)
        ; List.init cost.red ~f:(fun _ -> `Color Color.Red)
        ; List.init cost.green ~f:(fun _ -> `Color Color.Green)
        ; List.map cost.special_pips ~f:(function
            | Special_pip.Hybrid (a, b) -> `Hybrid (a, b)
            | Colorless_hybrid c -> `Colorless_hybrid c
            | Two_brid c -> `Two_brid c
            | Phyrexian c -> `Phyrexian c
            | Hybrid_phyrexian (a, b) -> `Hybrid_phyrexian (a, b))
        ]
    in
    let best = ref None in
    let consider life_paid rem_total =
      match !best with
      | None -> best := Some (life_paid, rem_total)
      | Some (bl, br) ->
        if life_paid < bl || (life_paid = bl && rem_total > br)
        then best := Some (life_paid, rem_total)
    in
    let rec dfs pips used_cnt gen_extra life_paid =
      if life_paid > life_budget || used_cnt + base_gen + gen_extra > n
      then ()
      else (
        match pips with
        | [] ->
          let rem = n - used_cnt - base_gen - gen_extra in
          consider life_paid rem
        | pip :: rest ->
          let try_units pred =
            for i = 0 to n - 1 do
              if (not used.(i)) && pred units.(i)
              then (
                used.(i) <- true;
                dfs rest (used_cnt + 1) gen_extra life_paid;
                used.(i) <- false)
            done
          in
          (match pip with
           | `Colorless -> try_units can_pay_colorless
           | `Snow -> try_units snd
           | `Color c -> try_units (fun u -> can_pay_color u c)
           | `Hybrid (a, b) ->
             try_units (fun u -> can_pay_color u a || can_pay_color u b)
           | `Colorless_hybrid c ->
             try_units (fun u -> can_pay_colorless u || can_pay_color u c)
           | `Two_brid c ->
             try_units (fun u -> can_pay_color u c);
             dfs rest used_cnt (gen_extra + 2) life_paid
           | `Phyrexian c ->
             try_units (fun u -> can_pay_color u c);
             if life_paid + 2 <= life_budget
             then dfs rest used_cnt gen_extra (life_paid + 2)
           | `Hybrid_phyrexian (a, b) ->
             try_units (fun u -> can_pay_color u a || can_pay_color u b);
             if life_paid + 2 <= life_budget
             then dfs rest used_cnt gen_extra (life_paid + 2)))
    in
    dfs fixed_pips 0 0 0;
    !best
  in
  let brute_mismatches = ref 0 in
  for _ = 1 to 2_500 do
    let n_units = Random.State.int rng 8 in
    let unit_list =
      List.init n_units ~f:(fun _ ->
        let raw_prod =
          match Random.State.int rng 5 with
          | 0 -> Production.Colorless
          | 1 | 2 -> Fixed (rand_color ())
          | 3 -> Choice (rand_raw_choice ())
          | _ -> Any_color
        in
        let is_snow = Random.State.int rng 4 = 0 in
        Production.normalize raw_prod, is_snow)
    in
    let pool =
      List.fold unit_list ~init:Pool.empty ~f:(fun acc (prod, snow) ->
        Pool.add ~snow prod acc)
    in
    let n_special = Random.State.int rng 4 in
    let special_pips =
      List.init n_special ~f:(fun _ ->
        match Random.State.int rng 5 with
        | 0 ->
          let a, b = rand_distinct_pair () in
          Special_pip.Hybrid (a, b)
        | 1 -> Two_brid (rand_color ())
        | 2 -> Colorless_hybrid (rand_color ())
        | 3 -> Phyrexian (rand_color ())
        | _ ->
          let a, b = rand_distinct_pair () in
          Hybrid_phyrexian (a, b))
    in
    let x_count = Random.State.int rng 3 in
    let x = Random.State.int rng 3 in
    let cost =
      Cost.make
        ~generic:(Random.State.int rng 3)
        ~white:(Random.State.int rng 2)
        ~blue:(Random.State.int rng 2)
        ~colorless:(Random.State.int rng 2)
        ~snow:(Random.State.int rng 2)
        ~x_count
        ~special_pips
        ()
    in
    let life_budget = Random.State.int rng 4 * 2 in
    let solver_res =
      Pool.pay_detailed ~x ~life_budget pool cost
      |> Option.map ~f:(fun r -> r.life_paid, Pool.total r.remaining)
    in
    let brute_res = brute_best ~x ~life_budget (Array.of_list unit_list) cost in
    if not ([%equal: (int * int) option] solver_res brute_res)
    then Int.incr brute_mismatches
  done;
  print_s
    [%message
      "mana review2 regressions"
        ~review_pool_green:(review_pool.green : int)
        (hh_str : string)
        (hhp_str : string)
        (hh_ok : bool)
        (hhp_ok : bool)
        (bad_unbraced_all_err : bool)
        (valid_unbraced_all_ok : bool)
        ~diff_10k_mismatches:(!diff_mismatches : int)
        ~max_x_10k_mismatches:(!max_x_mismatches : int)
        ~brute_2500_mismatches:(!brute_mismatches : int)];
  [%expect {|
    ("mana review2 regressions"
      (review_pool_green     1)
      (hh_str                {G})
      (hhp_str               {G/P})
      (hh_ok                 true)
      (hhp_ok                true)
      (bad_unbraced_all_err  true)
      (valid_unbraced_all_ok true)
      (diff_10k_mismatches   0)
      (max_x_10k_mismatches  0)
      (brute_2500_mismatches 0))
    |}]
;;

let%expect_test "Decklist table-driven regression suite (45 cases across all 3 review rounds, BOM, CRLF, and safety warnings)" =
  let cases =
    [ ( "r1_a_partner_header"
      , "Commander:\n1 Aesi\n1 Sol Ring\n\nDeck:\n98 Forest\n" )
    ; ( "r1_b_deck_comment"
      , "Commander:\n1 Aesi\n1 Command Tower\n1 Exotic Orchard\n// deck notes: lands (38)\n97 Forest\n"
      )
    ; ( "r1_c_inline_tight"
      , "Commander: Aesi\n1 Tight Elf # {G} | Creature-Elf | mana:G\n98 Forest\n" )
    ; ( "r1_d_sideboard_end"
      , "Commander:\n1 Aesi\nDeck:\n99 Forest\nSideboard:\n1 Counterspell\n1 Negate\n" )
    ; ( "r1_e_moxfield_collector"
      , "1 Aesi (CMR) 263 *F* *CMDR*\n1 Arcane Signet (PLST) ELD-331\n1 Command Tower (CMM) 1b\n1 Rogue\xe2\x80\x99s Passage (RTR) 245\n96 Forest (UNF) 239\n"
      )
    ; ( "r1_f_archidekt_tags"
      , "1x Aesi (cmr) 263 [Commander{top}]\n1x Sol Ring (c21) 263 [Ramp]\n1x Arcane Signet (eld) 331 *F* [Ramp,Artifact] ^Have,#37d67a^\n97x Forest (unf) 239 [Land]\n"
      )
    ; ( "r1_i_two_cmdr_star"
      , "1 Aesi *CMDR*\n1 Thrasios *CMDR*\n98 Forest\n" )
    ; ( "r1_m_partners_deck"
      , "Commander:\n1 Thrasios\n1 Tymna\n\nDeck:\n1 Sol Ring\n97 Plains\n" )
    ; ( "r1_n_archidekt_maybe"
      , "1x Aesi [Commander]\n1x Sol Ring [Ramp]\n1x Counterspell [Maybeboard{noDeck}{noPrice},Interaction]\n1x Negate [Sideboard{noDeck}]\n98x Island [Land]\n"
      )
    ; ( "r1_o_considering_mid"
      , "// Commander (1)\n1 Aesi\n// Considering (1)\n1 Negate\n// Lands (98)\n98 Island\n// Ramp (1)\n1 Sol Ring\n"
      )
    ; ( "r2_p1_sb_plain_category"
      , "Commander:\n1 Aesi\nDeck:\n99 Forest\nSideboard:\n// Counterspells (2)\n1 Counterspell\n1 Negate\n"
      )
    ; ( "r2_p2_sb_comment_note"
      , "// Commander (1)\n1 Aesi\n// Lands (99)\n99 Island\n// Sideboard (2)\n// swap in vs. combo\n1 Negate\n1 Counterspell\n"
      )
    ; ( "r2_p4_bracket_header"
      , "Commander: Aesi\n[Lands]\n99 Forest\n" )
    ; ( "r2_p7_maybe_then_deck"
      , "Commander:\n1 Aesi\nMaybeboard:\n1 Negate\nDeck:\n99 Island\n" )
    ; ( "r2_p13_sb_plain_note"
      , "Commander:\n1 Aesi\nDeck:\n99 Forest\nSideboard:\n1 Counterspell\n# just a note\n1 Negate\n"
      )
    ; ( "r2_p16_sb_note_top"
      , "# My deck\n# Sideboard: none yet\n1 Aesi *CMDR*\n99 Forest\n" )
    ; ( "r2_p18_considering_blank"
      , "Commander:\n1 Aesi\n// Lands (38)\n38 Forest\n// Considering (2)\n1 Negate\n1 Counterspell\n\n// Ramp (61)\n61 Island\n"
      )
    ; ( "r2_p20_sb_then_cmdr"
      , "Deck:\n99 Forest\nSideboard:\n1 Negate\nCommander:\n1 Aesi\n" )
    ; ( "r2_p21_considering_note"
      , "// Aesi ramp\n// Considering: Rhystic Study, Mystic Remora\nCommander:\n1 Aesi\nDeck:\n99 Forest\n"
      )
    ; ( "r2_p22_maybe_note_star"
      , "// Commander: Aesi\n// Maybeboard: Negate\n1 Aesi *CMDR*\n99 Forest\n" )
    ; ( "r2_p23_sb_note_mid"
      , "Commander:\n1 Aesi\nDeck:\n// Lands (38)\n38 Forest\n// Sideboard: see below\n61 Island\n"
      )
    ; ( "r3_1a_sb_then_inline_cmdr"
      , "Sideboard:\n1 Negate\n\nCommander: Aesi\n99 Forest\n" )
    ; ( "r3_1b_cmdr_hdr_then_inline_cmdr"
      , "Commander:\nCommander: Aesi\n99 Forest\n" )
    ; ( "r3_2a_plain_sb_comment_deck"
      , "Commander:\n1 Aesi\nDeck:\n99 Forest\nSideboard:\n// Deck:\n1 Negate\n1 Counterspell\n"
      )
    ; ( "r3_2b_plain_sb_comment_sb_cat"
      , "Commander:\n1 Aesi\nDeck:\n99 Forest\nSideboard:\n// Sideboard (2)\n// Counterspells (2)\n1 Negate\n1 Counterspell\n"
      )
    ; ( "r3_3a_bracket_mainboard_comma"
      , "Commander: Aesi\nSideboard:\n1 Negate\n[Mainboard,Ramp]\n99 Forest\n" )
    ; ( "r3_3b_bracket_mainboard_multi"
      , "Commander: Aesi\nSideboard:\n1 Negate\n[Mainboard] [Ramp]\n99 Forest\n" )
    ; ( "r3_3c_cmdr_bracket_lands_deck"
      , "Commander:\n1 Aesi\n[Lands]\n50 Forest\nDeck:\n49 Island\n" )
    ; ( "r3_3d_bracket_with_hash_comment"
      , "Commander: Aesi\n[Lands] # basic land base\n99 Forest\n" )
    ; ( "r3_4a_comment_cmdr_2_partners"
      , "// Commander (2)\n1 Thrasios\n1 Tymna\n\n// Lands (98)\n98 Forest\n" )
    ; ( "r3_4b_bracket_cmdr_maindeck"
      , "[Commander]\n1 Thrasios\n1 Tymna\n[Maindeck]\n98 Forest\n" )
    ; ( "r3_5a_utf8_bom_first_line"
      , "\xef\xbb\xbfCommander:\n1 Aesi\nDeck:\n99 Forest\n" )
    ; ( "r3_5b_bare_deck_and_considering"
      , "Commander\n1 Aesi\nDeck\n99 Forest\nConsidering\n1 Negate\n" )
    ; ( "r3_5c_double_space_comment_sb"
      , "// Commander (1)\n1 Aesi\n// Sideboard  (2)\n1 Negate\n1 Counterspell\n// Lands (99)\n99 Forest\n"
      )
    ; ( "r3_5d_year_2025_in_comment_sb"
      , "// Commander (1)\n1 Aesi\n// Lands (99)\n99 Forest\n// Sideboard (2)\n// updated for meta (2025)\n1 Negate\n1 Counterspell\n"
      )
    ; ( "r3_crlf_windows_endings"
      , "Commander:\r\n1 Aesi\r\n\r\nDeck:\r\n99 Forest\r\nSideboard:\r\n1 Negate\r\n" )
    ; ( "r3_bom_plus_crlf_inline_cmdr"
      , "\xef\xbb\xbfCommander: Aesi\r\n99 Forest\r\n" )
    ; ( "r3_blank_partners_no_deck_hdr"
      , "Commander:\n1 Thrasios\n1 Tymna\n\n98 Forest\n" )
    ; ( "r3_blank_single_cmdr_no_deck_hdr"
      , "Commander:\n1 Aesi\n\n99 Forest\n" )
    ; ( "r3_99_header"
      , "Commander:\n1 Aesi\n99:\n99 Forest\n" )
    ; ( "r3_cmdr_last_plain"
      , "Deck:\n99 Forest\nCommander:\n1 Aesi\n" )
    ; ( "r3_hash_comment_headers"
      , "# Commander\n1 Aesi\n# Deck\n99 Forest\n# Sideboard\n1 Negate\n" )
    ; ( "r3_warn_empty_mainboard"
      , "Commander: Aesi\nSideboard:\n2 Negate\n" )
    ; ( "r3_warn_sb_larger_than_mb"
      , "Commander: Aesi\nDeck:\n5 Forest\nSideboard:\n10 Negate\n" )
    ; ( "r3_warn_more_than_2_cmdrs"
      , "Commander:\n1 Aesi\n1 Thrasios\n1 Tymna\nDeck:\n97 Forest\n" )
    ]
  in
  List.iter cases ~f:(fun (label, raw) ->
    let dl = Decklist.of_string ~name:label raw |> Or_error.ok_exn in
    let cmdrs = List.map dl.commanders ~f:(fun e -> e.name) in
    let mb = Decklist.mainboard_count dl in
    let sb = List.sum (module Int) dl.sideboard ~f:(fun e -> e.quantity) in
    let warns = List.length dl.warnings in
    print_s [%sexp (label : string), (cmdrs : string list), (mb : int), (sb : int), (warns : int)]);
  [%expect {|
    (r1_a_partner_header (Aesi "Sol Ring") 98 0 0)
    (r1_b_deck_comment (Aesi) 99 0 0)
    (r1_c_inline_tight (Aesi) 99 0 0)
    (r1_d_sideboard_end (Aesi) 99 2 0)
    (r1_e_moxfield_collector (Aesi) 99 0 0)
    (r1_f_archidekt_tags (Aesi) 99 0 0)
    (r1_i_two_cmdr_star (Aesi Thrasios) 98 0 0)
    (r1_m_partners_deck (Thrasios Tymna) 98 0 0)
    (r1_n_archidekt_maybe (Aesi) 99 2 0)
    (r1_o_considering_mid (Aesi) 99 1 0)
    (r2_p1_sb_plain_category (Aesi) 99 2 0)
    (r2_p2_sb_comment_note (Aesi) 99 2 0)
    (r2_p4_bracket_header (Aesi) 99 0 0)
    (r2_p7_maybe_then_deck (Aesi) 99 1 0)
    (r2_p13_sb_plain_note (Aesi) 99 2 0)
    (r2_p16_sb_note_top (Aesi) 99 0 0)
    (r2_p18_considering_blank (Aesi) 99 2 0)
    (r2_p20_sb_then_cmdr (Aesi) 99 1 0)
    (r2_p21_considering_note (Aesi) 99 0 0)
    (r2_p22_maybe_note_star (Aesi) 99 0 0)
    (r2_p23_sb_note_mid (Aesi) 99 0 0)
    (r3_1a_sb_then_inline_cmdr (Aesi) 99 1 0)
    (r3_1b_cmdr_hdr_then_inline_cmdr (Aesi) 99 0 0)
    (r3_2a_plain_sb_comment_deck (Aesi) 99 2 0)
    (r3_2b_plain_sb_comment_sb_cat (Aesi) 99 2 0)
    (r3_3a_bracket_mainboard_comma (Aesi) 99 1 0)
    (r3_3b_bracket_mainboard_multi (Aesi) 99 1 0)
    (r3_3c_cmdr_bracket_lands_deck (Aesi) 99 0 0)
    (r3_3d_bracket_with_hash_comment (Aesi) 99 0 0)
    (r3_4a_comment_cmdr_2_partners (Thrasios Tymna) 98 0 0)
    (r3_4b_bracket_cmdr_maindeck (Thrasios Tymna) 98 0 0)
    (r3_5a_utf8_bom_first_line (Aesi) 99 0 0)
    (r3_5b_bare_deck_and_considering (Aesi) 99 1 0)
    (r3_5c_double_space_comment_sb (Aesi) 99 2 0)
    (r3_5d_year_2025_in_comment_sb (Aesi) 99 2 0)
    (r3_crlf_windows_endings (Aesi) 99 1 0)
    (r3_bom_plus_crlf_inline_cmdr (Aesi) 99 0 0)
    (r3_blank_partners_no_deck_hdr (Thrasios Tymna) 98 0 0)
    (r3_blank_single_cmdr_no_deck_hdr (Aesi) 99 0 0)
    (r3_99_header (Aesi) 99 0 0)
    (r3_cmdr_last_plain (Aesi) 99 0 0)
    (r3_hash_comment_headers (Aesi) 99 1 0)
    (r3_warn_empty_mainboard (Aesi) 0 2 2)
    (r3_warn_sb_larger_than_mb (Aesi) 5 10 1)
    (r3_warn_more_than_2_cmdrs (Aesi Thrasios Tymna) 97 0 1)
    |}]
;;

let%expect_test "Decklist grammar property test (6,000 generated multi-section decklists)" =
  let rng = Random.State.make [| 31415; 92653; 58979 |] in
  let pick arr = arr.(Random.State.int rng (Array.length arr)) in
  let free_notes =
    [| "// deck notes: ramp heavy"
     ; "# Sideboard: none yet"
     ; "// Maybeboard: Negate"
     ; "// Considering: Rhystic Study, Mystic Remora"
     ; "// Sideboard: see below"
     ; "// updated for meta (2025)"
     ; "// swap in vs. combo"
     ; "# just a comment"
    |]
  in
  let cat_comments =
    [| "// Lands (40)"; "// Ramp (15)"; "// Card Draw (12)"; "// Interaction (10)" |]
  in
  let bracket_cats =
    [| "[Lands]"; "[Ramp] # fast mana"; "[Interaction]"; "[Card Draw]" |]
  in
  let plain_main_hdrs = [| "Deck:"; "Deck"; "Mainboard:"; "Maindeck:"; "99:" |] in
  let bracket_main_hdrs =
    [| "[Deck]"; "[Mainboard]"; "[Maindeck]"; "[Mainboard,Ramp]"; "[Mainboard] [Ramp]" |]
  in
  let comment_main_hdrs = [| "// Deck"; "// Deck:"; "// Mainboard (98)"; "# Maindeck" |] in
  let plain_sb_hdrs =
    [| "Sideboard:"; "Sideboard"; "Maybeboard:"; "Maybeboard"; "Considering:"; "Considering" |]
  in
  let bracket_sb_hdrs = [| "[Sideboard]"; "[Maybeboard]"; "[Maybeboard{noDeck}]" |] in
  let comment_sb_hdrs =
    [| "// Sideboard (3)"; "// Sideboard  (3)"; "// Considering (3)"; "# Maybeboard" |]
  in
  let total_cases = 6_000 in
  let failures = ref 0 in
  for _ = 1 to total_cases do
    let lines = Queue.create () in
    let emit s = Queue.enqueue lines s in
    let maybe_blank () = if Random.State.bool rng then emit "" in
    let maybe_free_note () = if Random.State.int rng 3 = 0 then emit (pick free_notes) in
    let num_cmdrs = 1 + Random.State.int rng 2 in
    let exp_cmdrs = if num_cmdrs = 1 then [ "Aesi" ] else [ "Thrasios"; "Tymna" ] in
    let exp_mb = ref 0 in
    let exp_sb = ref 0 in
    let emit_main_cards n =
      exp_mb := !exp_mb + n;
      emit (sprintf "%d Forest" n)
    in
    let emit_sb_cards n =
      exp_sb := !exp_sb + n;
      emit (sprintf "%d Negate" n)
    in
    (* Optional top comments *)
    maybe_free_note ();
    (* Decide optional sideboard placement: 0=none, 1=before, 2=between, 3=after *)
    let sb_pos = Random.State.int rng 4 in
    (* Decide sideboard header style: `Plain, `Bracket, or `Comment *)
    let emit_sb_block ~followed_by_main =
      let style = Random.State.int rng 3 in
      let n_sb = 1 + Random.State.int rng 4 in
      (match style with
       | 0 ->
         emit (pick plain_sb_hdrs);
         (* Inside plain sideboard, even // Deck: and // Counterspells (2) stay sideboard *)
         if Random.State.bool rng then emit "// Deck:";
         if Random.State.bool rng then emit "// Counterspells (2)";
         maybe_free_note ();
         emit_sb_cards n_sb;
         maybe_blank ();
         if followed_by_main
         then
           emit
             (if Random.State.bool rng
              then pick plain_main_hdrs
              else pick bracket_main_hdrs)
       | 1 ->
         emit (pick bracket_sb_hdrs);
         maybe_free_note ();
         emit_sb_cards n_sb;
         maybe_blank ();
         if followed_by_main
         then
           emit
             (if Random.State.bool rng
              then pick plain_main_hdrs
              else pick bracket_main_hdrs)
       | _ ->
         emit (pick comment_sb_hdrs);
         maybe_free_note ();
         emit_sb_cards n_sb;
         maybe_blank ();
         if followed_by_main
         then (
           match Random.State.int rng 3 with
           | 0 -> emit (pick cat_comments)
           | 1 -> emit (pick plain_main_hdrs)
           | _ -> emit (pick bracket_main_hdrs)))
    in
    if sb_pos = 1 then emit_sb_block ~followed_by_main:true;
    (* Emit commander block *)
    let cmdr_style = Random.State.int rng 5 in
    (match cmdr_style, exp_cmdrs with
     | 0, [ c ] ->
       emit (sprintf "Commander: 1 %s" c);
       maybe_blank ()
     | 1, cs ->
       List.iter cs ~f:(fun c -> emit (sprintf "1 %s *CMDR*" c));
       maybe_blank ()
     | 2, cs ->
       emit (pick [| "Commander:"; "Commander"; "Commanders:" |]);
       List.iter cs ~f:(fun c -> emit (sprintf "1 %s" c));
       maybe_blank ();
       emit (pick plain_main_hdrs)
     | 3, cs ->
       emit (sprintf "// Commander (%d)" (List.length cs));
       List.iter cs ~f:(fun c -> emit (sprintf "1 %s" c));
       maybe_blank ();
       emit
         (if Random.State.bool rng then pick cat_comments else pick comment_main_hdrs)
     | _, cs ->
       emit (pick [| "[Commander]"; "[Commander{top}]" |]);
       List.iter cs ~f:(fun c -> emit (sprintf "1 %s" c));
       maybe_blank ();
       emit (pick bracket_main_hdrs));
    (* Mainboard part 1 *)
    maybe_free_note ();
    if Random.State.bool rng then emit (pick bracket_cats);
    emit_main_cards (20 + Random.State.int rng 30);
    maybe_free_note ();
    if sb_pos = 2 then emit_sb_block ~followed_by_main:true;
    (* Mainboard part 2 *)
    if Random.State.bool rng then emit (pick cat_comments);
    emit_main_cards (20 + Random.State.int rng 30);
    maybe_blank ();
    if sb_pos = 3 then emit_sb_block ~followed_by_main:false;
    let sep = if Random.State.bool rng then "\n" else "\r\n" in
    let bom = if Random.State.int rng 5 = 0 then "\xef\xbb\xbf" else "" in
    let text = bom ^ String.concat (Queue.to_list lines) ~sep in
    match Decklist.of_string ~name:"Gen" text with
    | Error _ -> Int.incr failures
    | Ok dl ->
      let got_cmdrs = List.map dl.commanders ~f:(fun e -> e.name) in
      let got_mb = Decklist.mainboard_count dl in
      let got_sb = List.sum (module Int) dl.sideboard ~f:(fun e -> e.quantity) in
      if
        (not ([%equal: string list] got_cmdrs exp_cmdrs))
        || not (Int.equal got_mb !exp_mb)
        || not (Int.equal got_sb !exp_sb)
      then Int.incr failures
  done;
  print_s
    [%message
      "decklist grammar property test"
        (total_cases : int)
        (failures : int ref)];
  [%expect {|
    ("decklist grammar property test"
      (total_cases 6000)
      (failures    0))
    |}]
;;

let%expect_test "Decklist: partner commanders listed as the last lines of the file" =
  let cases =
    [ "plain_no_trailing_newline", "Deck\n60 Forest\n38 Island\n\nCommander\n1 Tymna\n1 Thrasios"
    ; "plain_trailing_newline", "Deck:\n60 Forest\n38 Island\n\nCommander:\n1 Tymna\n1 Thrasios\n"
    ; ( "comment_header_after_sideboard"
      , "// Lands (98)\n60 Forest\n38 Island\n\n// Sideboard\n2 Negate\n\n# Commander\n1 Tymna\n1 Thrasios\n"
      )
    ; "single_commander_last", "Deck\n60 Forest\n39 Island\n\nCommander\n1 Aesi\n"
    ]
  in
  List.iter cases ~f:(fun (label, raw) ->
    let dl = Decklist.of_string ~name:label raw |> Or_error.ok_exn in
    let cmdrs = List.map dl.commanders ~f:(fun e -> e.name) in
    let mb = Decklist.mainboard_count dl in
    let sb = List.sum (module Int) dl.sideboard ~f:(fun e -> e.quantity) in
    print_s [%sexp (label : string), (cmdrs : string list), (mb : int), (sb : int)]);
  [%expect {|
    (plain_no_trailing_newline (Tymna Thrasios) 98 0)
    (plain_trailing_newline (Tymna Thrasios) 98 0)
    (comment_header_after_sideboard (Tymna Thrasios) 98 2)
    (single_commander_last (Aesi) 99 0)
    |}]
;;

let%expect_test "Bracket: official 59 Game Changers (Dec 14, 2026), categories, MLD, Extra Turns, and 2-card combos" =
  let gc_count = List.length Bracket.game_changers in
  let gc_unique =
    not (List.contains_dup Bracket.game_changers ~compare:String.Caseless.compare)
  in
  let category_counts =
    List.map Bracket.game_changers_by_category ~f:(fun (cat, cards) ->
      Bracket.Game_changer_category.to_string cat, List.length cards)
  in
  let category_total =
    List.sum (module Int) Bracket.game_changers_by_category ~f:(fun (_, cs) -> List.length cs)
  in
  let tier_table =
    List.map Bracket.Tier.all ~f:(fun tier ->
      ( Bracket.Tier.short_label tier
      , Bracket.Tier.name tier
      , Bracket.Tier.expected_turns tier
      , Bracket.Tier.max_game_changers tier
      , Bracket.Tier.max_permanent_fast_mana_game_changers tier ))
  in
  let added_gc_checks =
    List.map
      [ "Griselbrand"
      ; "Sylvan Primordial"
      ; "Entomb"
      ; "Demonic Consultation"
      ; "Tainted Pact"
      ; "Displacer Kitten"
      ; "Mana Drain"
      ; "Mox Opal"
      ; "Mox Amber"
      ; "Gemstone Caverns"
      ]
      ~f:(fun name ->
        ( name
        , Bracket.is_game_changer name
        , Option.map (Bracket.game_changer_category name) ~f:Bracket.Game_changer_category.to_string
        , Bracket.is_permanent_fast_mana_game_changer name ))
  in
  let removed_gc_checks =
    List.map
      [ "Biorhythm"
      ; "Coalition Victory"
      ; "Consecrated Sphinx"
      ; "Panoptic Mirror"
      ; "Sol Ring"
      ; "Deflecting Swat"
      ]
      ~f:(fun name -> name, Bracket.is_game_changer name)
  in
  let gc_checks =
    [ "Rhystic Study", Bracket.is_game_changer "Rhystic Study"
    ; "Farewell", Bracket.is_game_changer "Farewell"
    ; "Tergrid front face", Bracket.is_game_changer "Tergrid, God of Fright"
    ; "Tergrid DFC full", Bracket.is_game_changer "Tergrid, God of Fright // Tergrid's Lantern"
    ; "Ancient Tomb PFM", Bracket.is_permanent_fast_mana_game_changer "Ancient Tomb"
    ; "Rhystic Study PFM", Bracket.is_permanent_fast_mana_game_changer "Rhystic Study"
    ]
  in
  let mld_checks =
    [ "Armageddon", Bracket.is_mass_land_denial "Armageddon"
    ; "Blood Moon", Bracket.is_mass_land_denial "Blood Moon"
    ; "Winter Orb", Bracket.is_mass_land_denial "Winter Orb"
    ; "Strip Mine (single)", Bracket.is_mass_land_denial "Strip Mine"
    ; ( "From the Ashes (replaces with basics)"
      , Bracket.is_mass_land_denial
          ~oracle_text:
            "Destroy all nonbasic lands. For each land destroyed this way, its controller may \
             search their library for a basic land card and put it onto the battlefield."
          "From the Ashes" )
    ; ( "Custom oracle MLD"
      , Bracket.is_mass_land_denial
          ~oracle_text:"Destroy all lands. They can't be regenerated."
          "Custom Land Wipe" )
    ]
  in
  let et_checks =
    [ "Time Warp", Option.is_some (Bracket.classify_extra_turn "Time Warp")
    ; ( "Nexus of Fate repeatable"
      , Option.value_map
          (Bracket.classify_extra_turn "Nexus of Fate")
          ~default:false
          ~f:(fun h -> h.repeatable_or_loop) )
    ; ( "Trouble in Pairs (hate piece, not extra turn)"
      , Option.is_some
          (Bracket.classify_extra_turn
             ~oracle_text:
               "If an opponent would begin an extra turn, that player skips that turn instead."
             "Trouble in Pairs") )
    ]
  in
  let combos =
    Bracket.detect_combos
      [ "Thassa's Oracle"
      ; "Demonic Consultation"
      ; "Exquisite Blood"
      ; "Sanguine Bond"
      ; "Sol Ring"
      ]
  in
  print_s
    [%message
      "bracket registries"
        ~rules_version:Bracket.rules_version
        (gc_count : int)
        (gc_unique : bool)
        (category_total : int)
        (category_counts : (string * int) list)
        (tier_table : (string * string * string * int option * int option) list)
        (added_gc_checks : (string * bool * string option * bool) list)
        (removed_gc_checks : (string * bool) list)
        (gc_checks : (string * bool) list)
        (mld_checks : (string * bool) list)
        (et_checks : (string * bool) list)
        ~combos:(List.map combos ~f:Bracket.Combo_match.to_string : string list)];
  [%expect {|
    ("bracket registries"
      (rules_version
       "2026-12-14 (WotC Commander Brackets Update, 59 Game Changers)")
      (gc_count       59)
      (gc_unique      true)
      (category_total 59)
      (category_counts (
        (Disruption            17)
        (Tutors                15)
        ("Resource Advantage"  11)
        ("Permanent Fast Mana" 12)
        ("Combo Pieces"        4)))
      (tier_table (
        (B1 Exhibition    "9+ turns"  (0) (0))
        (B2 Battlecruiser "8+ turns"  (0) (0))
        (B3 Clash         "6-7 turns" (3) (0))
        (B4 High-Power    "5+ turns"  (6) (3))
        (B5 Unlimited "Any turn"
          ()
          ())))
      (added_gc_checks (
        (Griselbrand         true ("Resource Advantage") false)
        ("Sylvan Primordial" true ("Resource Advantage") false)
        (Entomb              true (Tutors)               false)
        ("Demonic Consultation" true (Tutors)         false)
        ("Tainted Pact"         true (Tutors)         false)
        ("Displacer Kitten"     true ("Combo Pieces") false)
        ("Mana Drain"       true ("Resource Advantage")  false)
        ("Mox Opal"         true ("Permanent Fast Mana") true)
        ("Mox Amber"        true ("Permanent Fast Mana") true)
        ("Gemstone Caverns" true ("Permanent Fast Mana") true)))
      (removed_gc_checks (
        (Biorhythm            false)
        ("Coalition Victory"  false)
        ("Consecrated Sphinx" false)
        ("Panoptic Mirror"    false)
        ("Sol Ring"           false)
        ("Deflecting Swat"    false)))
      (gc_checks (
        ("Rhystic Study"      true)
        (Farewell             true)
        ("Tergrid front face" true)
        ("Tergrid DFC full"   true)
        ("Ancient Tomb PFM"   true)
        ("Rhystic Study PFM"  false)))
      (mld_checks (
        (Armageddon                              true)
        ("Blood Moon"                            true)
        ("Winter Orb"                            true)
        ("Strip Mine (single)"                   false)
        ("From the Ashes (replaces with basics)" false)
        ("Custom oracle MLD"                     true)))
      (et_checks (
        ("Time Warp"                true)
        ("Nexus of Fate repeatable" true)
        ("Trouble in Pairs (hate piece, not extra turn)" false)))
      (combos (
        "Thassa's Oracle + Demonic Consultation [early: Instant library-exile win]"
        "Exquisite Blood + Sanguine Bond [late: Infinite life gain / life loss loop]")))
    |}]
;;

let%expect_test "Bracket: tier progression B1..B5, floor triggers, and serialization round-trips" =
  let mk_land ?(tapped = false) name =
    let abilities =
      Catalog.Ability.Mana_producer { produces = Any_color; amount = 1 }
      :: (if tapped then [ Catalog.Ability.Enters_tapped ] else [])
    in
    let entry = Catalog.Entry.make ~name ~card_types:[ Land ] ~abilities () in
    Bracket.Card_input.make ~name ~entry ()
  in
  let mk_spell ?(is_commander = false) ?(abilities = []) cmc name =
    let mana_cost = Mana_cost.of_generic_and_colors ~generic:cmc ~colored:[] in
    let entry =
      Catalog.Entry.make ~name ~mana_cost ~card_types:[ Creature ] ~abilities ()
    in
    Bracket.Card_input.make ~name ~is_commander ~entry ()
  in
  (* Bracket 1: slow theme deck, high CMC, tapped lands, no staples *)
  let b1_cards =
    mk_spell ~is_commander:true 6 "Chair Tribal General"
    :: List.init 38 ~f:(fun i -> mk_land ~tapped:(i < 18) (sprintf "Tapland %d" i))
    @ List.init 61 ~f:(fun i -> mk_spell 5 (sprintf "Chair %d" i))
  in
  let r1 = Bracket.evaluate_cards ~deck_name:"Chair Tribal" b1_cards in
  (* Bracket 2: straightforward core / precon curve, Sol Ring, basic ramp/draw/interaction *)
  let b2_cards =
    mk_spell ~is_commander:true 4 "Precon Commander"
    :: mk_spell
         ~abilities:[ Mana_producer { produces = Colorless; amount = 2 } ]
         1
         "Sol Ring"
    :: List.init 36 ~f:(fun i -> mk_land ~tapped:(i < 9) (sprintf "Land %d" i))
    @ List.init 8 ~f:(fun i ->
      mk_spell
        ~abilities:[ Ramp { lands_fetched = 1; tapped = true; basic_only = true; to_hand = 0 } ]
        3
        (sprintf "Ramp %d" i))
    @ List.init 7 ~f:(fun i ->
      mk_spell ~abilities:[ Card_draw 2 ] 3 (sprintf "Draw %d" i))
    @ List.init 7 ~f:(fun i ->
      mk_spell ~abilities:[ Interaction Removal ] 3 (sprintf "Removal %d" i))
    @ List.init 40 ~f:(fun i -> mk_spell 4 (sprintf "Creature %d" i))
  in
  let r2 = Bracket.evaluate_cards ~deck_name:"Battlecruiser Precon" b2_cards in
  (* Bracket 3 (Clash): 2 non-PFM Game Changers, no 2-card combos *)
  let b3_cards =
    mk_spell ~is_commander:true 4 "Clash Commander"
    :: mk_spell ~abilities:[ Card_draw 2 ] 3 "Rhystic Study"
    :: mk_spell ~abilities:[ Interaction Board_wipe ] 6 "Farewell"
    :: List.init 35 ~f:(fun i -> mk_land ~tapped:(i < 4) (sprintf "Land %d" i))
    @ List.init 62 ~f:(fun i -> mk_spell 3 (sprintf "Synergy %d" i))
  in
  let r3 = Bracket.evaluate_cards ~deck_name:"Clash Value" b3_cards in
  (* Bracket 4 (High-Power): 4 Game Changers (incl. 1 Permanent Fast Mana) + late 2-card combo, no MLD *)
  let b4_cards =
    mk_spell ~is_commander:true 3 "High-Power Commander"
    :: mk_spell 2 "Demonic Tutor"
    :: mk_spell 1 "Vampiric Tutor"
    :: mk_spell 3 "Rhystic Study"
    :: mk_land ~tapped:false "Ancient Tomb"
    :: mk_spell 5 "Exquisite Blood"
    :: mk_spell 5 "Sanguine Bond"
    :: List.init 33 ~f:(fun i -> mk_land ~tapped:false (sprintf "Dual %d" i))
    @ List.init 60 ~f:(fun i -> mk_spell 2 (sprintf "Goodstuff %d" i))
  in
  let r4 = Bracket.evaluate_cards ~deck_name:"High-Power Combo" b4_cards in
  (* Bracket 5: cEDH shell *)
  let cedh_staple_names =
    [ "Chrome Mox"
    ; "Mox Diamond"
    ; "Mana Vault"
    ; "Lotus Petal"
    ; "Lion's Eye Diamond"
    ; "Dark Ritual"
    ; "Ancient Tomb"
    ; "Sol Ring"
    ; "Force of Will"
    ; "Force of Negation"
    ; "Fierce Guardianship"
    ; "Pact of Negation"
    ; "Mental Misstep"
    ; "Demonic Tutor"
    ; "Vampiric Tutor"
    ; "Imperial Seal"
    ; "Mystical Tutor"
    ; "Enlightened Tutor"
    ; "Thassa's Oracle"
    ; "Demonic Consultation"
    ; "Tainted Pact"
    ; "Underworld Breach"
    ; "Brain Freeze"
    ; "Ad Nauseam"
    ; "Rhystic Study"
    ; "Mystic Remora"
    ; "Esper Sentinel"
    ; "Orcish Bowmasters"
    ; "Silence"
    ; "Flusterstorm"
    ; "Swan Song"
    ]
  in
  let b5_cards =
    mk_spell ~is_commander:true 3 "Tymna the Weaver"
    :: mk_spell ~is_commander:true 5 "Kraum, Ludevic's Opus"
    :: List.map cedh_staple_names ~f:(fun name ->
      let abilities =
        if String.is_substring name ~substring:"Tutor" || String.equal name "Imperial Seal"
        then [ Catalog.Ability.Tutor { target = Any; to_hand = true } ]
        else [ Catalog.Ability.Interaction Counterspell ]
      in
      mk_spell ~abilities 1 name)
    @ List.init 28 ~f:(fun i -> mk_land ~tapped:false (sprintf "Fetch %d" i))
    @ List.init 39 ~f:(fun i ->
      mk_spell ~abilities:[ Card_draw 1 ] 2 (sprintf "LowCurve %d" i))
  in
  let r5 = Bracket.evaluate_cards ~deck_name:"Blue Farm cEDH" b5_cards in
  (* Verify sexp, bin_io, and yojson round-trips *)
  let sexp_rt = Bracket.Report.sexp_of_t r5 |> Bracket.Report.t_of_sexp in
  require_equal (module Bracket.Report) r5 sexp_rt;
  let bin_rt =
    Bin_prot.Writer.to_string Bracket.Report.bin_writer_t r5
    |> Bin_prot.Reader.of_string Bracket.Report.bin_reader_t
  in
  require_equal (module Bracket.Report) r5 bin_rt;
  let json_rt = Bracket.Report.yojson_of_t r5 |> Bracket.Report.t_of_yojson in
  require_equal (module Bracket.Report) r5 json_rt;
  List.iter [ r1; r2; r3; r4; r5 ] ~f:(fun r ->
    print_s
      [%message
        r.deck_name
          ~min:(Bracket.Tier.short_label r.minimum_bracket)
          ~est:(Bracket.Tier.short_label r.estimated_bracket)
          ~gc:(List.length r.game_changers : int)
          ~pfm:(List.length r.permanent_fast_mana_game_changers : int)
          ~mld:(List.length r.mass_land_denial : int)
          ~combos:(List.length r.two_card_combos : int)]);
  [%expect {|
    ("Chair Tribal"
      (min    B1)
      (est    B1)
      (gc     0)
      (pfm    0)
      (mld    0)
      (combos 0))
    ("Battlecruiser Precon"
      (min    B1)
      (est    B2)
      (gc     0)
      (pfm    0)
      (mld    0)
      (combos 0))
    ("Clash Value"
      (min    B3)
      (est    B3)
      (gc     2)
      (pfm    0)
      (mld    0)
      (combos 0))
    ("High-Power Combo"
      (min    B4)
      (est    B4)
      (gc     4)
      (pfm    1)
      (mld    0)
      (combos 1))
    ("Blue Farm cEDH"
      (min    B5)
      (est    B5)
      (gc     19)
      (pfm    5)
      (mld    0)
      (combos 4))
    |}]
;;

let%expect_test "Bracket: Dec 14, 2026 floor thresholds (PFM GC, GC 4-6 / 7+, 2-card combos, MLD, rules reference)" =
  let floor_of names =
    let r = Bracket.evaluate_names names in
    ( Bracket.Tier.short_label r.minimum_bracket
    , Bracket.Tier.name r.minimum_bracket
    , List.length r.game_changers
    , List.length r.permanent_fast_mana_game_changers )
  in
  let cases =
    [ "3_non_pfm_gcs", floor_of [ "Rhystic Study"; "Farewell"; "Cyclonic Rift" ]
    ; ( "4_non_pfm_gcs"
      , floor_of [ "Rhystic Study"; "Farewell"; "Cyclonic Rift"; "Demonic Tutor" ] )
    ; ( "6_non_pfm_gcs"
      , floor_of
          [ "Rhystic Study"
          ; "Farewell"
          ; "Cyclonic Rift"
          ; "Demonic Tutor"
          ; "Vampiric Tutor"
          ; "Smothering Tithe"
          ] )
    ; ( "7_non_pfm_gcs"
      , floor_of
          [ "Rhystic Study"
          ; "Farewell"
          ; "Cyclonic Rift"
          ; "Demonic Tutor"
          ; "Vampiric Tutor"
          ; "Smothering Tithe"
          ; "The One Ring"
          ] )
    ; "1_pfm_ancient_tomb", floor_of [ "Ancient Tomb" ]
    ; "1_pfm_mox_opal", floor_of [ "Mox Opal" ]
    ; "3_pfm_gcs", floor_of [ "Ancient Tomb"; "Mox Opal"; "Mox Amber" ]
    ; "4_pfm_gcs", floor_of [ "Ancient Tomb"; "Mox Opal"; "Mox Amber"; "Gemstone Caverns" ]
    ; "late_2card_combo", floor_of [ "Exquisite Blood"; "Sanguine Bond" ]
    ; "early_2card_combo", floor_of [ "Heliod, Sun-Crowned"; "Walking Ballista" ]
    ; "mld_armageddon", floor_of [ "Armageddon" ]
    ]
  in
  let rules_ref = Bracket.format_rules_reference () in
  let rules_ref_checks =
    List.map
      [ "2026-12-14"
      ; "Battlecruiser"
      ; "Clash"
      ; "High-Power"
      ; "Unlimited"
      ; "Disruption (17)"
      ; "Tutors (15)"
      ; "Resource Advantage (11)"
      ; "Permanent Fast Mana (12)"
      ; "Combo Pieces (4)"
      ]
      ~f:(fun sub -> sub, String.is_substring rules_ref ~substring:sub)
  in
  print_s
    [%message
      "dec 14 floor thresholds"
        (cases : (string * (string * string * int * int)) list)
        (rules_ref_checks : (string * bool) list)];
  [%expect {|
    ("dec 14 floor thresholds"
      (cases (
        (3_non_pfm_gcs      (B3 Clash      3 0))
        (4_non_pfm_gcs      (B4 High-Power 4 0))
        (6_non_pfm_gcs      (B4 High-Power 6 0))
        (7_non_pfm_gcs      (B5 Unlimited  7 0))
        (1_pfm_ancient_tomb (B4 High-Power 1 1))
        (1_pfm_mox_opal     (B4 High-Power 1 1))
        (3_pfm_gcs          (B4 High-Power 3 3))
        (4_pfm_gcs          (B5 Unlimited  4 4))
        (late_2card_combo   (B4 High-Power 0 0))
        (early_2card_combo  (B4 High-Power 0 0))
        (mld_armageddon     (B5 Unlimited  0 0))))
      (rules_ref_checks (
        (2026-12-14                 true)
        (Battlecruiser              true)
        (Clash                      true)
        (High-Power                 true)
        (Unlimited                  true)
        ("Disruption (17)"          true)
        ("Tutors (15)"              true)
        ("Resource Advantage (11)"  true)
        ("Permanent Fast Mana (12)" true)
        ("Combo Pieces (4)"         true))))
    |}]
;;

let%expect_test "Bracket: real repo playgroup_pod.json evaluates cleanly across all 4 seats" =
  let catalog = force edh_staples_catalog in
  let pod = Decklist.Pod.of_file "../../data/playgroup_pod.json" |> Or_error.ok_exn in
  List.iter pod ~f:(fun seat ->
    let r = Bracket.evaluate_decklist ~catalog seat.deck in
    print_s
      [%message
        seat.seat_name
          ~est:(Bracket.Tier.short_label r.estimated_bracket)
          ~min:(Bracket.Tier.short_label r.minimum_bracket)
          ~gc:(List.length r.game_changers : int)
          ~pfm:(List.length r.permanent_fast_mana_game_changers : int)
          ~combos:(List.length r.two_card_combos : int)]);
  [%expect {|
    (Seat_0
      (est    B3)
      (min    B3)
      (gc     2)
      (pfm    0)
      (combos 0))
    (Seat_1
      (est    B4)
      (min    B4)
      (gc     2)
      (pfm    0)
      (combos 1))
    (Seat_2
      (est    B3)
      (min    B3)
      (gc     3)
      (pfm    0)
      (combos 0))
    (Seat_3
      (est    B4)
      (min    B4)
      (gc     2)
      (pfm    1)
      (combos 0))
    |}]
;;

let%expect_test "Bracket: edge cases (Panoptic Mirror, Emrakul, Beacon, empty/0-qty, no-catalog B5 guard, evaluate_names)" =
  let r_empty = Bracket.evaluate_cards [] in
  let r_zero_qty =
    Bracket.evaluate_cards
      [ { (Bracket.Card_input.make ~name:"Armageddon" ()) with quantity = 0 } ]
  in
  let r_panoptic_alone =
    Bracket.evaluate_names ~commanders:[ "Urza, Chief Artificer" ] [ "Panoptic Mirror" ]
  in
  let r_panoptic_loop =
    Bracket.evaluate_names
      ~commanders:[ "Urza, Chief Artificer" ]
      [ "Panoptic Mirror"; "Time Warp" ]
  in
  let r_single_et = Bracket.evaluate_names [ "Time Warp" ] in
  let r_three_et =
    Bracket.evaluate_names [ "Time Warp"; "Temporal Manipulation"; "Capture of Jingzhou" ]
  in
  let r_emrakul =
    Bracket.evaluate_cards
      [ Bracket.Card_input.make
          ~name:"Emrakul, the Promised End"
          ~oracle_text:
            "When you cast this spell, you gain control of target opponent during that \
             player's next turn. After that turn, that player takes an extra turn."
          ()
      ]
  in
  let r_beacon = Bracket.classify_extra_turn "Beacon of Tomorrows" in
  let r_override =
    Bracket.evaluate_cards
      [ Bracket.Card_input.make ~name:"Custom Staple" ~game_changer_override:true () ]
  in
  (* High-scoring name-only deck WITHOUT catalog must not vacuously pass cEDH CMC gate *)
  let r_no_catalog_staples =
    Bracket.evaluate_names
      ~commanders:[ "Tymna the Weaver"; "Kraum, Ludevic's Opus" ]
      [ "Chrome Mox"
      ; "Mox Diamond"
      ; "Mana Vault"
      ; "Lotus Petal"
      ; "Lion's Eye Diamond"
      ; "Dark Ritual"
      ; "Ancient Tomb"
      ; "Sol Ring"
      ; "Force of Will"
      ; "Force of Negation"
      ; "Fierce Guardianship"
      ; "Pact of Negation"
      ; "Mental Misstep"
      ; "Demonic Tutor"
      ; "Vampiric Tutor"
      ; "Imperial Seal"
      ; "Mystical Tutor"
      ; "Enlightened Tutor"
      ; "Thassa's Oracle"
      ; "Demonic Consultation"
      ; "Underworld Breach"
      ; "Brain Freeze"
      ; "Ad Nauseam"
      ; "Rhystic Study"
      ; "Orcish Bowmasters"
      ]
  in
  print_s
    [%message
      "bracket edge cases"
        ~empty_est:(Bracket.Tier.short_label r_empty.estimated_bracket)
        ~zero_qty_mld:(List.length r_zero_qty.mass_land_denial : int)
        ~panoptic_alone_min:(Bracket.Tier.short_label r_panoptic_alone.minimum_bracket)
        ~panoptic_alone_et:(List.length r_panoptic_alone.extra_turns : int)
        ~panoptic_alone_cmdrs:(r_panoptic_alone.commanders : string list)
        ~panoptic_loop_min:(Bracket.Tier.short_label r_panoptic_loop.minimum_bracket)
        ~panoptic_loop_chaining:(r_panoptic_loop.extra_turn_chaining : bool)
        ~single_et_min:(Bracket.Tier.short_label r_single_et.minimum_bracket)
        ~three_et_min:(Bracket.Tier.short_label r_three_et.minimum_bracket)
        ~emrakul_et:(List.length r_emrakul.extra_turns : int)
        ~beacon_repeatable:(Option.value_map r_beacon ~default:false ~f:(fun h -> h.repeatable_or_loop) : bool)
        ~override_gc:(r_override.game_changers : string list)
        ~override_min:(Bracket.Tier.short_label r_override.minimum_bracket)
        ~no_catalog_est:(Bracket.Tier.short_label r_no_catalog_staples.estimated_bracket)
        ~flare_not_free_inter:(Bracket.is_free_interaction "Flare of Cultivation" : bool)
        ~nether_void_not_mld:(Bracket.is_mass_land_denial "Nether Void" : bool)];
  [%expect {|
    ("bracket edge cases"
      (empty_est          B1)
      (zero_qty_mld       0)
      (panoptic_alone_min B1)
      (panoptic_alone_et  0)
      (panoptic_alone_cmdrs ("Urza, Chief Artificer"))
      (panoptic_loop_min      B4)
      (panoptic_loop_chaining true)
      (single_et_min          B2)
      (three_et_min           B4)
      (emrakul_et             0)
      (beacon_repeatable      true)
      (override_gc ("Custom Staple"))
      (override_min         B3)
      (no_catalog_est       B5)
      (flare_not_free_inter false)
      (nether_void_not_mld  false))
    |}]
;;

let%expect_test "Mana solver clamps negative Cost.t fields without OOB crash or mana minting" =
  let open Mana in
  let clamp_cost (c : Cost.t) =
    Cost.make
      ~generic:c.generic
      ~white:c.white
      ~blue:c.blue
      ~black:c.black
      ~red:c.red
      ~green:c.green
      ~colorless:c.colorless
      ~snow:c.snow
      ~x_count:c.x_count
      ~special_pips:c.special_pips
      ()
  in
  let check ~label ?(x = 0) ?(life_budget = 0) pool (raw_cost : Cost.t) =
    let clamped = clamp_cost raw_cost in
    let cmc = Cost.cmc raw_cost in
    let cmc_ref = Cost.cmc clamped in
    let mv = Cost.mana_value ~x raw_cost in
    let mv_ref = Cost.mana_value ~x clamped in
    let mv_pos_x = Cost.mana_value ~x:3 raw_cost in
    let mv_pos_x_ref = Cost.mana_value ~x:3 clamped in
    let cost_str = Cost.to_string raw_cost in
    let cost_str_ref = Cost.to_string clamped in
    require_equal (module Int) cmc cmc_ref;
    require_equal (module Int) mv mv_ref;
    require_equal (module Int) mv_pos_x mv_pos_x_ref;
    require_equal (module String) cost_str cost_str_ref;
    List.iter [ -2; 0; 2 ] ~f:(fun delta ->
      let added = Cost.add_generic raw_cost delta in
      let added_ref = Cost.add_generic clamped delta in
      require_equal (module Int) added.generic added_ref.generic;
      require_equal (module Cost) (clamp_cost added) added_ref;
      require_equal (module Int) (Cost.cmc added) (Cost.cmc added_ref);
      require_equal
        (module Int)
        (Cost.mana_value ~x added)
        (Cost.mana_value ~x added_ref);
      require_equal (module String) (Cost.to_string added) (Cost.to_string added_ref));
    let can = Pool.can_pay ~x ~life_budget pool raw_cost in
    let can_ref = Pool.can_pay ~x ~life_budget pool clamped in
    let paid = Pool.pay ~x ~life_budget pool raw_cost in
    let paid_ref = Pool.pay ~x ~life_budget pool clamped in
    let det = Pool.pay_detailed ~x ~life_budget pool raw_cost in
    let det_full = Pool.pay_detailed_full ~x ~life_budget pool raw_cost in
    let det_ref = Pool.pay_detailed ~x ~life_budget pool clamped in
    let mx = Pool.max_x ~life_budget pool raw_cost in
    let mx_ref = Pool.max_x ~life_budget pool clamped in
    require_equal (module Bool) can can_ref;
    require_equal (module Bool) can (Option.is_some det);
    require_equal (module struct type t = Pool.t option [@@deriving sexp_of, equal] end) paid paid_ref;
    require_equal
      (module struct type t = Pool.Payment_result.t option [@@deriving sexp_of, equal] end)
      det
      det_full;
    require_equal
      (module struct type t = Pool.Payment_result.t option [@@deriving sexp_of, equal] end)
      det
      det_ref;
    require_equal (module struct type t = int option [@@deriving sexp_of, equal] end) mx mx_ref;
    (* Guarantee zero mana minting *)
    Option.iter paid ~f:(fun rem ->
      require (Pool.total rem <= Pool.total pool);
      require (rem.white <= pool.white);
      require (rem.blue <= pool.blue);
      require (rem.black <= pool.black);
      require (rem.red <= pool.red);
      require (rem.green <= pool.green);
      require (rem.colorless <= pool.colorless);
      require (rem.any <= pool.any));
    print_s
      [%message
        label
          (cost_str : string)
          (cmc : int)
          (mv : int)
          (can : bool)
          ~remaining:(Option.map paid ~f:Pool.to_string : string option)
          ~life_paid:(Option.map det ~f:(fun r -> r.life_paid) : int option)
          ~max_x:(mx : int option)]
  in
  (* 1. { white = -1; blue = 2 } — previously OOB in pay_detailed_full and minted white mana *)
  let neg_w_uu = { Cost.zero with white = -1; blue = 2 } in
  check
    ~label:"neg_white_uu_exact"
    (Pool.empty |> Pool.add ~amount:2 (Fixed Blue))
    neg_w_uu;
  check
    ~label:"neg_white_uu_with_white"
    (Pool.empty |> Pool.add (Fixed White) |> Pool.add ~amount:2 (Fixed Blue))
    neg_w_uu;
  check
    ~label:"neg_white_uu_short"
    (Pool.empty |> Pool.add (Fixed Blue))
    neg_w_uu;
  (* 2. Negative white cancelling positive generic+blue spec_needed in can_pay *)
  check
    ~label:"neg_white_generic_short"
    (Pool.empty |> Pool.add (Fixed Blue))
    { Cost.zero with generic = 1; white = -1; blue = 1 };
  (* 3. All integer fields negative (generic, WUBRG, colorless, snow, x_count) *)
  let all_neg =
    { Cost.zero with
      generic = -3
    ; white = -1
    ; blue = -2
    ; black = -1
    ; red = -1
    ; green = -1
    ; colorless = -4
    ; snow = -2
    ; x_count = -2
    }
  in
  check
    ~label:"all_neg_nonempty"
    ~x:5
    (Pool.empty |> Pool.add (Fixed White) |> Pool.add Colorless)
    all_neg;
  check ~label:"all_neg_empty" ~x:5 Pool.empty all_neg;
  (* 4. Negative generic / colorless / snow / x_count with positive colored pips *)
  check
    ~label:"neg_misc_plain_rg"
    ~x:3
    (Pool.empty |> Pool.add (Fixed Red) |> Pool.add (Fixed Green) |> Pool.add Colorless)
    { Cost.zero with
      generic = -2
    ; colorless = -1
    ; snow = -1
    ; x_count = -1
    ; red = 1
    ; green = 1
    };
  (* 5. Negative fields combined with special pips (hybrid + Phyrexian) and positive x_count *)
  check
    ~label:"neg_with_special_pips_and_x"
    ~x:2
    ~life_budget:2
    (Pool.empty
     |> Pool.add (Fixed Blue)
     |> Pool.add (Fixed Red)
     |> Pool.add ~amount:2 Colorless)
    { Cost.zero with
      generic = -2
    ; white = -3
    ; colorless = -1
    ; snow = -2
    ; blue = 1
    ; x_count = 1
    ; special_pips = [ Hybrid (Red, Green); Phyrexian Black ]
    };
  (* 6. Negative x_count and black with Two_brid special pip *)
  check
    ~label:"neg_x_with_twobrid"
    ~x:10
    (Pool.empty |> Pool.add (Fixed White) |> Pool.add Colorless)
    { Cost.zero with
      black = -1
    ; snow = -1
    ; x_count = -2
    ; special_pips = [ Two_brid White ]
    };
  (* 7. Targeted negative-field cases for Cost.cmc, Cost.mana_value, Cost.to_string, Cost.add_generic *)
  check
    ~label:"neg_white_blue"
    (Pool.empty |> Pool.add (Fixed Blue))
    { Cost.zero with white = -1; blue = 1 };
  check ~label:"neg_white_only" Pool.empty { Cost.zero with white = -1 };
  check
    ~label:"neg_x_blue"
    ~x:4
    (Pool.empty |> Pool.add (Fixed Blue))
    { Cost.zero with x_count = -2; blue = 1 };
  let neg_generic = { Cost.zero with generic = -3 } in
  check ~label:"neg_generic_only" Pool.empty neg_generic;
  List.iter [ -2; 0; 2 ] ~f:(fun delta ->
    require_equal
      (module Cost)
      (Cost.add_generic neg_generic delta)
      (Cost.add_generic (clamp_cost neg_generic) delta));
  (* 8. Verify Pool.can_pay stays zero-heap-allocation on plain costs with negative fields *)
  let alloc_pool =
    Pool.empty
    |> Pool.add ~amount:2 (Fixed Blue)
    |> Pool.add (Choice [ White; Red ])
    |> Pool.add Colorless
  in
  let before = Gc.minor_words () in
  let ok1 = Pool.can_pay alloc_pool neg_w_uu in
  let ok2 = Pool.can_pay ~x:3 alloc_pool all_neg in
  let after = Gc.minor_words () in
  print_s
    [%message
      "can_pay zero alloc"
        (ok1 : bool)
        (ok2 : bool)
        ~minor_words:(after - before : int)];
  [%expect {|
    (neg_white_uu_exact
      (cost_str {U}{U})
      (cmc      2)
      (mv       2)
      (can      true)
      (remaining (0))
      (life_paid (0))
      (max_x     (0)))
    (neg_white_uu_with_white
      (cost_str {U}{U})
      (cmc      2)
      (mv       2)
      (can      true)
      (remaining (1W))
      (life_paid (0))
      (max_x     (0)))
    (neg_white_uu_short
      (cost_str {U}{U})
      (cmc      2)
      (mv       2)
      (can      false)
      (remaining ())
      (life_paid ())
      (max_x     ()))
    (neg_white_generic_short
      (cost_str {1}{U})
      (cmc      2)
      (mv       2)
      (can      false)
      (remaining ())
      (life_paid ())
      (max_x     ()))
    (all_neg_nonempty
      (cost_str {0})
      (cmc      0)
      (mv       0)
      (can      true)
      (remaining ("1W 1C"))
      (life_paid (0))
      (max_x     (0)))
    (all_neg_empty
      (cost_str {0})
      (cmc      0)
      (mv       0)
      (can      true)
      (remaining (0))
      (life_paid (0))
      (max_x     (0)))
    (neg_misc_plain_rg
      (cost_str {R}{G})
      (cmc      2)
      (mv       2)
      (can      true)
      (remaining (1C))
      (life_paid (0))
      (max_x     (0)))
    (neg_with_special_pips_and_x
      (cost_str {X}{U}{R/G}{B/P})
      (cmc      3)
      (mv       5)
      (can      true)
      (remaining (0))
      (life_paid (2))
      (max_x     (2)))
    (neg_x_with_twobrid
      (cost_str {2/W})
      (cmc      2)
      (mv       2)
      (can      true)
      (remaining (1C))
      (life_paid (0))
      (max_x     (0)))
    (neg_white_blue
      (cost_str {U})
      (cmc      1)
      (mv       1)
      (can      true)
      (remaining (0))
      (life_paid (0))
      (max_x     (0)))
    (neg_white_only
      (cost_str {0})
      (cmc      0)
      (mv       0)
      (can      true)
      (remaining (0))
      (life_paid (0))
      (max_x     (0)))
    (neg_x_blue
      (cost_str {U})
      (cmc      1)
      (mv       1)
      (can      true)
      (remaining (0))
      (life_paid (0))
      (max_x     (0)))
    (neg_generic_only
      (cost_str {0})
      (cmc      0)
      (mv       0)
      (can      true)
      (remaining (0))
      (life_paid (0))
      (max_x     (0)))
    ("can_pay zero alloc"
      (ok1         true)
      (ok2         true)
      (minor_words 0))
    |}]
;;

let%expect_test "Quickcheck property tests: December 14, 2026 Commander Brackets partition, hard floors, and monotonicity" =
  (* 1. Exact 59-card partition invariant across the 5 official categories *)
  let expected_counts =
    [ Bracket.Game_changer_category.Disruption, 17
    ; Tutors, 15
    ; Resource_advantage, 11
    ; Permanent_fast_mana, 12
    ; Combo_pieces, 4
    ]
  in
  let actual_counts =
    List.map Bracket.game_changers_by_category ~f:(fun (cat, cards) ->
      cat, List.length cards)
  in
  require_equal
    (module struct
      type t = (Bracket.Game_changer_category.t * int) list [@@deriving sexp_of, equal]
    end)
    expected_counts
    actual_counts;
  let all_cat_cards = List.concat_map Bracket.game_changers_by_category ~f:snd in
  let unique_cat_cards = List.dedup_and_sort all_cat_cards ~compare:String.compare in
  require_equal (module Int) (List.length all_cat_cards) 59;
  require_equal (module Int) (List.length unique_cat_cards) 59;
  require_equal
    (module struct
      type t = string list [@@deriving sexp_of, equal]
    end)
    unique_cat_cards
    Bracket.game_changers;
  List.iter Bracket.game_changers_by_category ~f:(fun (cat, cards) ->
    List.iter cards ~f:(fun card ->
      require (Bracket.is_game_changer card);
      require_equal
        (module struct
          type t = Bracket.Game_changer_category.t option [@@deriving sexp_of, equal]
        end)
        (Bracket.game_changer_category card)
        (Some cat);
      require_equal
        (module Bool)
        (Bracket.is_permanent_fast_mana_game_changer card)
        (Bracket.Game_changer_category.equal cat Permanent_fast_mana)));
  (* 2. Quickcheck generators over randomized Commander decks *)
  let pfm_pool =
    List.Assoc.find_exn
      Bracket.game_changers_by_category
      ~equal:Bracket.Game_changer_category.equal
      Permanent_fast_mana
  in
  let non_pfm_pool =
    List.concat_map Bracket.game_changers_by_category ~f:(fun (cat, cards) ->
      if Bracket.Game_changer_category.equal cat Permanent_fast_mana then [] else cards)
  in
  let basic_lands = [ "Plains"; "Island"; "Swamp"; "Mountain"; "Forest" ] in
  let filler_non_gcs =
    [ "Arcane Signet"
    ; "Beast Within"
    ; "Command Tower"
    ; "Counterspell"
    ; "Cultivate"
    ; "Eternal Witness"
    ; "Harmonize"
    ; "Kodama's Reach"
    ; "Lightning Greaves"
    ; "Llanowar Elves"
    ; "Mulldrifter"
    ; "Rampant Growth"
    ; "Sol Ring"
    ; "Solemn Simulacrum"
    ; "Swiftfoot Boots"
    ; "Swords to Plowshares"
    ]
  in
  let mld_pool =
    [ "Armageddon"
    ; "Back to Basics"
    ; "Blood Moon"
    ; "Obliterate"
    ; "Ruination"
    ; "Stasis"
    ; "Winter Orb"
    ]
  in
  let combo_pool =
    [ "Heliod, Sun-Crowned", "Walking Ballista"
    ; "Isochron Scepter", "Dramatic Reversal"
    ; "Kiki-Jiki, Mirror Breaker", "Zealous Conscripts"
    ; "Devoted Druid", "Vizier of Remedies"
    ; "Exquisite Blood", "Sanguine Bond"
    ; "Niv-Mizzet, Parun", "Curiosity"
    ; "Scurry Oak", "Ivy Lane Denizen"
    ]
  in
  List.iter filler_non_gcs ~f:(fun card ->
    require (not (Bracket.is_game_changer card));
    require (not (Bracket.is_permanent_fast_mana_game_changer card));
    require (Option.is_none (Bracket.game_changer_category card)));
  let gen_subset_from pool ~zero_weight ~max_k =
    let open Quickcheck.Generator.Let_syntax in
    let hi = Int.min max_k (List.length pool) in
    let%bind k =
      Quickcheck.Generator.weighted_union
        [ zero_weight, return 0; 1.0 -. zero_weight, Int.gen_incl 1 hi ]
    in
    let%map perm = List.gen_permutations pool in
    List.take perm k
  in
  let deck_gen =
    let open Quickcheck.Generator.Let_syntax in
    let%bind n_basics = Int.gen_incl 1 5 in
    let%bind basics = List.gen_with_length n_basics (Quickcheck.Generator.of_list basic_lands) in
    let%bind fillers = gen_subset_from filler_non_gcs ~zero_weight:0.15 ~max_k:10 in
    let%bind non_pfm_gcs = gen_subset_from non_pfm_pool ~zero_weight:0.35 ~max_k:9 in
    let%bind pfm_gcs = gen_subset_from pfm_pool ~zero_weight:0.45 ~max_k:5 in
    let%bind opt_mld =
      Quickcheck.Generator.weighted_union
        [ 0.7, return None
        ; 0.3, Quickcheck.Generator.map (Quickcheck.Generator.of_list mld_pool) ~f:Option.some
        ]
    in
    let%bind opt_combo =
      Quickcheck.Generator.weighted_union
        [ 0.65, return None
        ; ( 0.35
          , Quickcheck.Generator.map (Quickcheck.Generator.of_list combo_pool) ~f:Option.some
          )
        ]
    in
    let%bind add_gc = Quickcheck.Generator.of_list non_pfm_pool in
    let%bind add_pfm = Quickcheck.Generator.of_list pfm_pool in
    let%bind add_mld = Quickcheck.Generator.of_list mld_pool in
    let%map add_combo = Quickcheck.Generator.of_list combo_pool in
    basics, fillers, non_pfm_gcs, pfm_gcs, opt_mld, opt_combo, add_gc, add_pfm, add_mld, add_combo
  in
  let trials_run = ref 0 in
  let saw_zero_gc = ref false in
  let saw_1_3_gc = ref false in
  let saw_4_6_gc = ref false in
  let saw_7plus_gc = ref false in
  let saw_1_3_pfm = ref false in
  let saw_4plus_pfm = ref false in
  let saw_combo = ref false in
  let saw_mld = ref false in
  Quickcheck.test
    ~seed:(`Deterministic "quadrille-commander-brackets-dec14-2026")
    ~trials:200
    deck_gen
    ~f:(fun
         ( basics
         , fillers
         , non_pfm_gcs
         , pfm_gcs
         , opt_mld
         , opt_combo
         , add_gc
         , add_pfm
         , add_mld
         , (add_c1, add_c2) ) ->
      incr trials_run;
      let mld_list = Option.to_list opt_mld in
      let combo_list =
        match opt_combo with
        | None -> []
        | Some (a, b) -> [ a; b ]
      in
      let names = basics @ fillers @ non_pfm_gcs @ pfm_gcs @ mld_list @ combo_list in
      let r = Bracket.evaluate_names ~commanders:[ "Atraxa, Praetors' Voice" ] names in
      let min_int = Bracket.Tier.to_int r.minimum_bracket in
      let est_int = Bracket.Tier.to_int r.estimated_bracket in
      let gc_count = List.length r.game_changers in
      let pfm_count = List.length r.permanent_fast_mana_game_changers in
      let has_mld = not (List.is_empty r.mass_land_denial) in
      let has_combo = not (List.is_empty r.two_card_combos) in
      (* Estimated bracket can never be below minimum hard floor *)
      assert (min_int <= est_int);
      (* PFM GCs are always a subset of all GCs and match exact predicate *)
      assert (pfm_count <= gc_count);
      List.iter r.game_changers ~f:(fun c ->
        assert (
          Bool.equal
            (Bracket.is_permanent_fast_mana_game_changer c)
            ([%equal: Bracket.Game_changer_category.t option]
               (Bracket.game_changer_category c)
               (Some Permanent_fast_mana))));
      (* Exact Dec 14, 2026 hard-floor laws *)
      if gc_count = 0 && (not has_mld) && (not has_combo) && not r.extra_turn_chaining
      then (
        saw_zero_gc := true;
        assert (min_int <= Bracket.Tier.to_int Bracket_2));
      if gc_count >= 1 && gc_count <= 3
      then (
        saw_1_3_gc := true;
        assert (min_int >= Bracket.Tier.to_int Bracket_3));
      if gc_count >= 4 && gc_count <= 6
      then (
        saw_4_6_gc := true;
        assert (min_int >= Bracket.Tier.to_int Bracket_4));
      if gc_count >= 7
      then (
        saw_7plus_gc := true;
        assert (min_int = Bracket.Tier.to_int Bracket_5));
      if pfm_count >= 1 && pfm_count <= 3
      then (
        saw_1_3_pfm := true;
        assert (min_int >= Bracket.Tier.to_int Bracket_4));
      if pfm_count >= 4
      then (
        saw_4plus_pfm := true;
        assert (min_int = Bracket.Tier.to_int Bracket_5));
      if has_combo
      then (
        saw_combo := true;
        assert (min_int >= Bracket.Tier.to_int Bracket_4));
      if has_mld
      then (
        saw_mld := true;
        assert (min_int = Bracket.Tier.to_int Bracket_5));
      (* Monotonicity: adding any GC, PFM GC, MLD card, or 2-card combo never lowers minimum_bracket *)
      let check_monotone extra =
        let r' =
          Bracket.evaluate_names
            ~commanders:[ "Atraxa, Praetors' Voice" ]
            (names @ extra)
        in
        assert (Bracket.Tier.to_int r'.minimum_bracket >= min_int)
      in
      check_monotone [ add_gc ];
      check_monotone [ add_pfm ];
      check_monotone [ add_mld ];
      check_monotone [ add_c1; add_c2 ]);
  print_s
    [%message
      "bracket quickcheck"
        ~trials:(!trials_run : int)
        ~saw_zero_gc:(!saw_zero_gc : bool)
        ~saw_1_3_gc:(!saw_1_3_gc : bool)
        ~saw_4_6_gc:(!saw_4_6_gc : bool)
        ~saw_7plus_gc:(!saw_7plus_gc : bool)
        ~saw_1_3_pfm:(!saw_1_3_pfm : bool)
        ~saw_4plus_pfm:(!saw_4plus_pfm : bool)
        ~saw_combo:(!saw_combo : bool)
        ~saw_mld:(!saw_mld : bool)];
  [%expect {|
    ("bracket quickcheck"
      (trials        200)
      (saw_zero_gc   true)
      (saw_1_3_gc    true)
      (saw_4_6_gc    true)
      (saw_7plus_gc  true)
      (saw_1_3_pfm   true)
      (saw_4plus_pfm true)
      (saw_combo     true)
      (saw_mld       true))
    |}]
;;

let%test_unit "Repeated generic mana symbols cannot wrap into a smaller cost" =
  let limit = Int.max_value in
  let cost = Mana_cost.of_string_exn (sprintf "{%d}{1}" (limit - 1)) in
  [%test_eq: int] limit cost.generic;
  List.iter
    [ sprintf "{%d}{1}" limit; sprintf "{%d}{%d}{2}" limit limit ]
    ~f:(fun raw -> assert (Or_error.is_error (Mana_cost.of_string raw)))
;;
