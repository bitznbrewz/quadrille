(** Canonical Magic: The Gathering card metadata supporting multi-face cards
    (MDFC, Split, Adventure, Transform), type-line parsing, keywords, Oracle
    text, Scryfall JSON, and Quadrille pod JSON. *)

open! Core

module Supertype : sig
  type t =
    | Basic
    | Legendary
    | Snow
    | World
    | Ongoing
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  val to_string : t -> string
  val of_string_opt : string -> t option
end

module Card_type : sig
  type t =
    | Land
    | Creature
    | Artifact
    | Enchantment
    | Instant
    | Sorcery
    | Planeswalker
    | Battle
    | Kindred
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  val to_string : t -> string
  val of_string_opt : string -> t option
  val is_permanent : t -> bool
end

module Keyword : sig
  type t =
    | Flying
    | First_strike
    | Double_strike
    | Deathtouch
    | Trample
    | Lifelink
    | Vigilance
    | Haste
    | Reach
    | Flash
    | Indestructible
    | Hexproof
    | Shroud
    | Menace
    | Defender
    | Ward
    | Other of string
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val of_string : string -> t
  val to_string : t -> string
end

module Layout : sig
  type t =
    | Normal
    | Split
    | Flip
    | Transform
    | Modal_dfc
    | Adventure
    | Meld
    | Class
    | Saga
    | Prototype
    | Room
    | Other of string
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val of_string : string -> t
  val to_string : t -> string
end

module Legality : sig
  type t =
    | Legal
    | Not_legal
    | Banned
    | Restricted
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  val of_string_opt : string -> t option
  val to_string : t -> string
  val is_legal : t -> bool
end

module Type_line : sig
  type t =
    { supertypes : Supertype.t list
    ; card_types : Card_type.t list
    ; subtypes : string list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val normalize_subtypes : string list -> string list

  (** Parse a single face type line (supports UTF-8 em-dash [—], en-dash [–],
      and ASCII [ - ] subtype separators). *)
  val parse : string -> t

  (** Parse a potentially multi-face type line separated by ["//"]. *)
  val parse_faces : string -> t list

  val to_string : t -> string
end

module Face : sig
  type t =
    { name : string
    ; mana_cost : Mana.Cost.t
    ; supertypes : Supertype.t list
    ; card_types : Card_type.t list
    ; subtypes : string list
    ; oracle_text : string
    ; power : int option
    ; toughness : int option
    ; loyalty : int option
    ; keywords : Keyword.t list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val is_land : t -> bool
  val is_creature : t -> bool
  val is_permanent : t -> bool
  val mana_value : t -> int
end

type t =
  { name : string
  ; layout : Layout.t
  ; mana_cost : Mana.Cost.t
  ; cmc : int
  ; color_identity : Color_identity.t
  ; supertypes : Supertype.t list
  ; card_types : Card_type.t list
  ; subtypes : string list
  ; power : int option
  ; toughness : int option
  ; loyalty : int option
  ; keywords : Keyword.t list
  ; oracle_text : string
  ; faces : Face.t list
  ; commander_legality : Legality.t
  }
[@@deriving sexp, bin_io, compare, equal, hash, yojson]

val make
  :  name:string
  -> ?layout:Layout.t
  -> ?mana_cost:Mana.Cost.t
  -> ?cmc:int
  -> ?color_identity:Color_identity.t
  -> ?supertypes:Supertype.t list
  -> card_types:Card_type.t list
  -> ?subtypes:string list
  -> ?power:int
  -> ?toughness:int
  -> ?loyalty:int
  -> ?keywords:Keyword.t list
  -> ?oracle_text:string
  -> ?faces:Face.t list
  -> ?commander_legality:Legality.t
  -> unit
  -> t

(** Extract the front-face name before ["//"], stripped. *)
val front_face_name : string -> string

(** Split a potentially multi-face card name into individual face names. *)
val split_face_names : string -> string list

(** Case-insensitive match checking either full card name or front-face name. *)
val names_match : string -> string -> bool

(** Extract mana color symbols from Oracle text while ignoring parenthesized
    reminder text (e.g. Extort's [{W/B}] reminder does not alter color identity). *)
val oracle_mana_colors : string -> Color.t list

(** Recover missing printed metadata when importing a protocol card. *)
val basic_land_info : string -> (Supertype.t list * string list) option
val is_basic_land_name : string -> bool

(** Colors granted by basic land subtypes, including on nonbasic lands (CR 903.5d). *)
val basic_land_type_colors : string list -> Color.t list

val is_land : t -> bool
val is_basic_land : t -> bool
val is_legendary : t -> bool
val is_creature : t -> bool
val is_artifact : t -> bool
val is_enchantment : t -> bool
val is_instant : t -> bool
val is_sorcery : t -> bool
val is_planeswalker : t -> bool
val is_battle : t -> bool
val is_permanent : t -> bool
val is_instant_speed : t -> bool
val is_mdfc : t -> bool
val is_split : t -> bool
val is_adventure : t -> bool
val is_transform : t -> bool
val is_double_faced : t -> bool
val front_face : t -> Face.t option
val back_face : t -> Face.t option

(** True if the front face is a Land or if this is an MDFC with a Land back face. *)
val can_be_played_as_land : t -> bool

val is_commander_legal : t -> bool

(** Front-face commander permission (CR 903.3a) or Grist's off-battlefield
    creature ability (CR 113.6c). *)
val has_commander_ability : name:string -> oracle_text:string -> bool

(** Commander eligibility under CR 903.3 and 903.3a. Format legality is separate. *)
val can_be_commander : t -> bool

val colors : t -> Color.t list
val effective_color_identity : t -> Color_identity.t

(** Parse a standard Scryfall card JSON object (including [card_faces] for
    MDFCs, splits, adventures, and transforming DFCs). *)
val of_scryfall_json : Yojson.Safe.t -> t Or_error.t

(** Parse a Quadrille pod JSON card object (from [data/playgroup_pod.json]). *)
val of_pod_card_json : Yojson.Safe.t -> t Or_error.t

val to_string : t -> string
