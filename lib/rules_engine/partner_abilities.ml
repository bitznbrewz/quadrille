open! Core
open Quadrille_protocol

(* Catalog entries have no rules text. These are the front-face partner abilities of
   Commander-legal legendary cards in the catalog audit snapshot (SHA-256 fbb0f744…). A
   card supplied with text always uses that text instead. *)
let catalog = function
  | "Abby, Merciless Soldier" -> [ "Partner—Survivors" ]
  | "Abdel Adrian, Gorion's Ward" -> [ "Choose a Background" ]
  | "Ace, Fearless Rebel" -> [ "Doctor's companion" ]
  | "Adric, Mathematical Genius" -> [ "Doctor's companion" ]
  | "Akiri, Line-Slinger" -> [ "Partner" ]
  | "Akroma, Vision of Ixidor" -> [ "Partner" ]
  | "Alena, Kessig Trapper" -> [ "Partner" ]
  | "Alharu, Solemn Ritualist" -> [ "Partner" ]
  | "Alisaie Leveilleur" -> [ "Partner with Alphinaud Leveilleur" ]
  | "Alora, Merry Thief" -> [ "Choose a Background" ]
  | "Alphinaud Leveilleur" -> [ "Partner with Alisaie Leveilleur" ]
  | "Amber Gristle O'Maul" -> [ "Choose a Background" ]
  | "Amy Pond" -> [ "Doctor's companion"; "Partner with Rory Williams" ]
  | "Anara, Wolvid Familiar" -> [ "Partner" ]
  | "April O'Neil, Live on the Scene" -> [ "Partner—Character select" ]
  | "Ardenn, Intrepid Archaeologist" -> [ "Partner" ]
  | "Armix, Filigree Thrasher" -> [ "Partner" ]
  | "Atreus, Impulsive Son" -> [ "Partner—Father & son" ]
  | "Baeloth Barrityl, Entertainer" -> [ "Choose a Background" ]
  | "Barbara Wright" -> [ "Doctor's companion" ]
  | "Bebop, Skull & Crossbones" -> [ "Partner with Rocksteady, Mutant Marauder" ]
  | "Bill Potts" -> [ "Doctor's companion" ]
  | "Bjorna, Nightfall Alchemist" -> [ "Partner—Friends forever" ]
  | "Blue, Loyal Raptor" -> [ "Partner with Owen Grady, Raptor Trainer" ]
  | "Brallin, Skyshark Rider" -> [ "Partner with Shabraz, the Skyshark" ]
  | "Breeches, Brazen Plunderer" -> [ "Partner" ]
  | "Brinelin, the Moon Kraken" -> [ "Partner" ]
  | "Bruse Tarl, Boorish Herder" -> [ "Partner" ]
  | "Burakos, Party Leader" -> [ "Choose a Background" ]
  | "Cazur, Ruthless Stalker" -> [ "Partner with Ukkima, Stalking Shadow" ]
  | "Cecily, Haunted Mage" -> [ "Partner—Friends forever" ]
  | "Clara Oswald" -> [ "Doctor's companion" ]
  | "Dan Lewis" -> [ "Doctor's companion" ]
  | "Dargo, the Shipwrecker" -> [ "Partner" ]
  | "Donatello, the Brains" -> [ "Partner—Character select" ]
  | "Donna Noble" -> [ "Doctor's companion" ]
  | "Durnan of the Yawning Portal" -> [ "Choose a Background" ]
  | "Eligeth, Crossroads Augur" -> [ "Partner" ]
  | "Ellie, Brick Master" -> [ "Partner—Survivors" ]
  | "Ellie, Vengeful Hunter" -> [ "Partner—Survivors" ]
  | "Ellyn Harbreeze, Busybody" -> [ "Choose a Background" ]
  | "Elmar, Ulvenwald Informant" -> [ "Partner—Friends forever" ]
  | "Erinis, Gloom Stalker" -> [ "Choose a Background" ]
  | "Esior, Wardwing Familiar" -> [ "Partner" ]
  | "Evie Frye" -> [ "Partner with Jacob Frye" ]
  | "Faceless One" -> [ "Choose a Background" ]
  | "Falthis, Shadowcat Familiar" -> [ "Partner" ]
  | "Francisco, Fowl Marauder" -> [ "Partner" ]
  | "Frodo, Adventurous Hobbit" -> [ "Partner with Sam, Loyal Attendant" ]
  | "Gale, Waterdeep Prodigy" -> [ "Choose a Background" ]
  | "Ganax, Astral Hunter" -> [ "Choose a Background" ]
  | "Ghost of Ramirez DePietro" -> [ "Partner" ]
  | "Gilanra, Caller of Wirewood" -> [ "Partner" ]
  | "Glacian, Powerstone Engineer" -> [ "Partner" ]
  | "Gorm the Great" -> [ "Partner with Virtus the Veiled" ]
  | "Graham O'Brien" -> [ "Doctor's companion" ]
  | "Gut, True Soul Zealot" -> [ "Choose a Background" ]
  | "Halana, Kessig Ranger" -> [ "Partner" ]
  | "Haldan, Avid Arcanist" -> [ "Partner with Pako, Arcane Retriever" ]
  | "Halsin, Emerald Archdruid" -> [ "Choose a Background" ]
  | "Hargilde, Kindly Runechanter" -> [ "Partner—Friends forever" ]
  | "Ian Chesterton" -> [ "Doctor's companion" ]
  | "Ich-Tekik, Salvage Splicer" -> [ "Partner" ]
  | "Ikra Shidiqi, the Usurper" -> [ "Partner" ]
  | "Imoen, Mystic Trickster" -> [ "Choose a Background" ]
  | "Ishai, Ojutai Dragonspeaker" -> [ "Partner" ]
  | "Jacob Frye" -> [ "Partner with Evie Frye" ]
  | "Jaheira, Friend of the Forest" -> [ "Choose a Background" ]
  | "Jamie McCrimmon" -> [ "Doctor's companion" ]
  | "Jenny Flint" -> [ "Partner with Madame Vastra" ]
  | "Jeska, Thrice Reborn" -> [ "Partner" ]
  | "Jo Grant" -> [ "Doctor's companion" ]
  | "Joel, Resolute Survivor" -> [ "Partner—Survivors" ]
  | "K-9, Mark I" -> [ "Doctor's companion" ]
  | "Kamahl, Heart of Krosa" -> [ "Partner" ]
  | "Kamber, the Plunderer" -> [ "Partner with Laurine, the Diversion" ]
  | "Karlach, Fury of Avernus" -> [ "Choose a Background" ]
  | "Kediss, Emberclaw Familiar" -> [ "Partner" ]
  | "Keleth, Sunmane Familiar" -> [ "Partner" ]
  | "Keskit, the Flesh Sculptor" -> [ "Partner" ]
  | "Khorvath Brightflame" -> [ "Partner with Sylvia Brightspear" ]
  | "Kodama of the East Tree" -> [ "Partner" ]
  | "Krark, the Thumbless" -> [ "Partner" ]
  | "Kratos, Stoic Father" -> [ "Partner—Father & son" ]
  | "Kraum, Ludevic's Opus" -> [ "Partner" ]
  | "Krav, the Unredeemed" -> [ "Partner with Regna, the Redeemer" ]
  | "Kydele, Chosen of Kruphix" -> [ "Partner" ]
  | "Lae'zel, Vlaakith's Champion" -> [ "Choose a Background" ]
  | "Laurine, the Diversion" -> [ "Partner with Kamber, the Plunderer" ]
  | "Leela, Sevateem Warrior" -> [ "Doctor's companion" ]
  | "Leonardo, the Balance" -> [ "Partner—Character select" ]
  | "Livaan, Cultist of Tiamat" -> [ "Choose a Background" ]
  | "Livio, Oathsworn Sentinel" -> [ "Partner" ]
  | "Ludevic, Necro-Alchemist" -> [ "Partner" ]
  | "Lulu, Loyal Hollyphant" -> [ "Choose a Background" ]
  | "Madame Vastra" -> [ "Partner with Jenny Flint" ]
  | "Malcolm, Keen-Eyed Navigator" -> [ "Partner" ]
  | "Martha Jones" -> [ "Doctor's companion" ]
  | "Merry, Warden of Isengard" -> [ "Partner with Pippin, Warden of Isengard" ]
  | "Miara, Thorn of the Glade" -> [ "Partner" ]
  | "Michelangelo, the Heart" -> [ "Partner—Character select" ]
  | "Nadier, Agent of the Duskenel" -> [ "Partner" ]
  | "Nardole, Resourceful Cyborg" -> [ "Doctor's companion" ]
  | "Nikara, Lair Scavenger" -> [ "Partner with Yannik, Scavenging Sentinel" ]
  | "Numa, Joraga Chieftain" -> [ "Partner" ]
  | "Nyssa of Traken" -> [ "Doctor's companion" ]
  | "Okaun, Eye of Chaos" -> [ "Partner with Zndrsplt, Eye of Wisdom" ]
  | "Othelm, Sigardian Outcast" -> [ "Partner—Friends forever" ]
  | "Owen Grady, Raptor Trainer" -> [ "Partner with Blue, Loyal Raptor" ]
  | "Pako, Arcane Retriever" -> [ "Partner with Haldan, Avid Arcanist" ]
  | "Peri Brown" -> [ "Doctor's companion" ]
  | "Pippin, Warden of Isengard" -> [ "Partner with Merry, Warden of Isengard" ]
  | "Pir, Imaginative Rascal" -> [ "Partner with Toothy, Imaginary Friend" ]
  | "Prava of the Steel Legion" -> [ "Partner" ]
  | "Radiant, Serra Archangel" -> [ "Partner" ]
  | "Raphael, the Muscle" -> [ "Partner—Character select" ]
  | "Rasaad yn Bashir" -> [ "Choose a Background" ]
  | "Ravos, Soultender" -> [ "Partner" ]
  | "Rebbec, Architect of Ascension" -> [ "Partner" ]
  | "Regna, the Redeemer" -> [ "Partner with Krav, the Unredeemed" ]
  | "Renari, Merchant of Marvels" -> [ "Choose a Background" ]
  | "Reyhan, Last of the Abzan" -> [ "Partner" ]
  | "Rhoda, Geist Avenger" -> [ "Partner with Timin, Youthful Geist" ]
  | "Rocksteady, Mutant Marauder" -> [ "Partner with Bebop, Skull & Crossbones" ]
  | "Rograkh, Son of Rohgahh" -> [ "Partner" ]
  | "Romana II" -> [ "Doctor's companion" ]
  | "Rory Williams" -> [ "Partner with Amy Pond" ]
  | "Rose Noble" -> [ "Doctor's companion" ]
  | "Rose Tyler" -> [ "Doctor's companion" ]
  | "Rowan Kenrith" -> [ "Partner with Will Kenrith" ]
  | "Ryan Sinclair" -> [ "Doctor's companion" ]
  | "Safana, Calimport Cutthroat" -> [ "Choose a Background" ]
  | "Sakashima of a Thousand Faces" -> [ "Partner" ]
  | "Sam, Loyal Attendant" -> [ "Partner with Frodo, Adventurous Hobbit" ]
  | "Sarah Jane Smith" -> [ "Doctor's companion" ]
  | "Sarevok, Deathbringer" -> [ "Choose a Background" ]
  | "Sengir, the Dark Baron" -> [ "Partner" ]
  | "Shabraz, the Skyshark" -> [ "Partner with Brallin, Skyshark Rider" ]
  | "Shadowheart, Dark Justiciar" -> [ "Choose a Background" ]
  | "Siani, Eye of the Storm" -> [ "Partner" ]
  | "Sidar Kondo of Jamuraa" -> [ "Partner" ]
  | "Silas Renn, Seeker Adept" -> [ "Partner" ]
  | "Silvar, Devourer of the Free" -> [ "Partner with Trynn, Champion of Freedom" ]
  | "Sivriss, Nightmare Speaker" -> [ "Choose a Background" ]
  | "Skanos Dragonheart" -> [ "Choose a Background" ]
  | "Slurrk, All-Ingesting" -> [ "Partner" ]
  | "Sophina, Spearsage Deserter" -> [ "Partner—Friends forever" ]
  | "Splinter, the Mentor" -> [ "Partner—Character select" ]
  | "Susan Foreman" -> [ "Doctor's companion" ]
  | "Sylvia Brightspear" -> [ "Partner with Khorvath Brightflame" ]
  | "Tana, the Bloodsower" -> [ "Partner" ]
  | "Tegan Jovanka" -> [ "Doctor's companion" ]
  | "Tevesh Szat, Doom of Fools" -> [ "Partner" ]
  | "The Prismatic Piper" -> [ "Partner" ]
  | "Thrasios, Triton Hero" -> [ "Partner" ]
  | "Timin, Youthful Geist" -> [ "Partner with Rhoda, Geist Avenger" ]
  | "Toggo, Goblin Weaponsmith" -> [ "Partner" ]
  | "Toothy, Imaginary Friend" -> [ "Partner with Pir, Imaginative Rascal" ]
  | "Tormod, the Desecrator" -> [ "Partner" ]
  | "Trynn, Champion of Freedom" -> [ "Partner with Silvar, Devourer of the Free" ]
  | "Tymna the Weaver" -> [ "Partner" ]
  | "Ukkima, Stalking Shadow" -> [ "Partner with Cazur, Ruthless Stalker" ]
  | "Vhal, Candlekeep Researcher" -> [ "Choose a Background" ]
  | "Vial Smasher the Fierce" -> [ "Partner" ]
  | "Viconia, Drow Apostate" -> [ "Choose a Background" ]
  | "Virtus the Veiled" -> [ "Partner with Gorm the Great" ]
  | "Vislor Turlough" -> [ "Doctor's companion" ]
  | "Volo, Itinerant Scholar" -> [ "Choose a Background" ]
  | "Wernog, Rider's Chaplain" -> [ "Partner—Friends forever" ]
  | "Will Kenrith" -> [ "Partner with Rowan Kenrith" ]
  | "Wilson, Refined Grizzly" -> [ "Choose a Background" ]
  | "Wyll, Blade of Frontiers" -> [ "Choose a Background" ]
  | "Yannik, Scavenging Sentinel" -> [ "Partner with Nikara, Lair Scavenger" ]
  | "Yasmin Khan" -> [ "Doctor's companion" ]
  | "Yoshimaru, Ever Faithful" -> [ "Partner" ]
  | "Zellix, Sanity Flayer" -> [ "Choose a Background" ]
  | "Zndrsplt, Eye of Wisdom" -> [ "Partner with Okaun, Eye of Chaos" ]
  | _ -> []
;;

let partner_with_table =
  let entries =
    [ "Alisaie Leveilleur", "Alphinaud Leveilleur"
    ; "Alphinaud Leveilleur", "Alisaie Leveilleur"
    ; "Amy Pond", "Rory Williams"
    ; "Bebop, Skull & Crossbones", "Rocksteady, Mutant Marauder"
    ; "Blue, Loyal Raptor", "Owen Grady, Raptor Trainer"
    ; "Brallin, Skyshark Rider", "Shabraz, the Skyshark"
    ; "Cazur, Ruthless Stalker", "Ukkima, Stalking Shadow"
    ; "Evie Frye", "Jacob Frye"
    ; "Frodo, Adventurous Hobbit", "Sam, Loyal Attendant"
    ; "Gorm the Great", "Virtus the Veiled"
    ; "Haldan, Avid Arcanist", "Pako, Arcane Retriever"
    ; "Jacob Frye", "Evie Frye"
    ; "Jenny Flint", "Madame Vastra"
    ; "Kamber, the Plunderer", "Laurine, the Diversion"
    ; "Khorvath Brightflame", "Sylvia Brightspear"
    ; "Krav, the Unredeemed", "Regna, the Redeemer"
    ; "Laurine, the Diversion", "Kamber, the Plunderer"
    ; "Madame Vastra", "Jenny Flint"
    ; "Merry, Warden of Isengard", "Pippin, Warden of Isengard"
    ; "Nikara, Lair Scavenger", "Yannik, Scavenging Sentinel"
    ; "Okaun, Eye of Chaos", "Zndrsplt, Eye of Wisdom"
    ; "Owen Grady, Raptor Trainer", "Blue, Loyal Raptor"
    ; "Pako, Arcane Retriever", "Haldan, Avid Arcanist"
    ; "Pippin, Warden of Isengard", "Merry, Warden of Isengard"
    ; "Pir, Imaginative Rascal", "Toothy, Imaginary Friend"
    ; "Regna, the Redeemer", "Krav, the Unredeemed"
    ; "Rhoda, Geist Avenger", "Timin, Youthful Geist"
    ; "Rocksteady, Mutant Marauder", "Bebop, Skull & Crossbones"
    ; "Rory Williams", "Amy Pond"
    ; "Rowan Kenrith", "Will Kenrith"
    ; "Sam, Loyal Attendant", "Frodo, Adventurous Hobbit"
    ; "Shabraz, the Skyshark", "Brallin, Skyshark Rider"
    ; "Silvar, Devourer of the Free", "Trynn, Champion of Freedom"
    ; "Sylvia Brightspear", "Khorvath Brightflame"
    ; "Timin, Youthful Geist", "Rhoda, Geist Avenger"
    ; "Toothy, Imaginary Friend", "Pir, Imaginative Rascal"
    ; "Trynn, Champion of Freedom", "Silvar, Devourer of the Free"
    ; "Ukkima, Stalking Shadow", "Cazur, Ruthless Stalker"
    ; "Virtus the Veiled", "Gorm the Great"
    ; "Will Kenrith", "Rowan Kenrith"
    ; "Yannik, Scavenging Sentinel", "Nikara, Lair Scavenger"
    ; "Zndrsplt, Eye of Wisdom", "Okaun, Eye of Chaos"
    ]
  in
  let tbl = String.Table.create ~size:(List.length entries * 2) () in
  List.iter entries ~f:(fun (k, v) -> Hashtbl.add_exn tbl ~key:k ~data:v);
  tbl
;;

let curly_apostrophe_pattern = String.Search_pattern.create "\xe2\x80\x99"
let partner_with_pattern = String.Search_pattern.create "Partner with "

let is_whitespace_char = function
  | ' ' | '\t' | '\n' | '\r' | '\x0b' | '\x0c' -> true
  | _ -> false
;;

let is_whitespace_only s =
  let len = String.length s in
  let rec loop i =
    if i >= len
    then true
    else if is_whitespace_char (String.unsafe_get s i)
    then loop (i + 1)
    else false
  in
  loop 0
;;

let front name =
  let len = String.length name in
  if len = 0
  then name
  else if not (String.contains name '/')
  then
    if is_whitespace_char (String.unsafe_get name 0)
       || is_whitespace_char (String.unsafe_get name (len - 1))
    then String.strip name
    else name
  else Quadrille_core.Card_metadata.front_face_name name |> String.strip
;;

let abilities (card : Card.Oracle_card.t) =
  if is_whitespace_only card.oracle_text
  then catalog (front card.name)
  else
    String.split_lines card.oracle_text
    |> List.take_while ~f:(fun s -> not (String.equal (String.strip s) "//"))
    |> List.map ~f:(fun line ->
      let stripped = String.take_while line ~f:(Char.( <> ) '(') |> String.strip in
      if String.contains stripped '\xe2'
      then String.Search_pattern.replace_all curly_apostrophe_pattern ~in_:stripped ~with_:"'"
      else stripped)
;;

let partner_with (card : Card.Oracle_card.t) =
  let text = card.oracle_text in
  let len = String.length text in
  if len = 0 || is_whitespace_only text
  then Hashtbl.find partner_with_table (front card.name)
  else if len < 13 || not (String.Search_pattern.matches partner_with_pattern text)
  then None
  else List.find_map (abilities card) ~f:(String.chop_prefix ~prefix:"Partner with ")
;;

let compatible (a : Card.Oracle_card.t) ~subtypes_a (b : Card.Oracle_card.t) ~subtypes_b =
  let has lines s = List.mem lines s ~equal:String.Caseless.equal in
  let a_lines = abilities a
  and b_lines = abilities b in
  let creature = Card.Oracle_card.is_creature in
  let doctor card subtypes =
    creature card
    && Quadrille_core.Card_metadata.Type_line.normalize_subtypes subtypes
       |> List.sort ~compare:String.compare
       |> List.equal String.equal [ "Doctor"; "Time Lord" ]
  in
  let background (card : Card.Oracle_card.t) subtypes =
    List.mem card.types Enchantment ~equal:Card.Card_type.equal
    && has subtypes "Background"
  in
  let pairs lines card other subtypes =
    (has lines "Choose a Background" && creature card && background other subtypes)
    || (has lines "Doctor's companion" && creature card && doctor other subtypes)
  in
  a.is_legendary
  && b.is_legendary
  && (not (String.Caseless.equal (front a.name) (front b.name)))
  && (pairs a_lines a b subtypes_b
      || pairs b_lines b a subtypes_a
      || (has a_lines ("Partner with " ^ front b.name)
          && has b_lines ("Partner with " ^ front a.name))
      || List.exists a_lines ~f:(fun line ->
        (String.Caseless.equal line "Partner" || String.is_prefix line ~prefix:"Partner—")
        && has b_lines line))
;;
