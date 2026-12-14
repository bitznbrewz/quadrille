(** Canonical MTG mana production, mana costs (generic, WUBRG, colorless [{C}],
    snow [{S}], variable [{X}], hybrid, twobrid, colorless-hybrid, and Phyrexian),
    and an exact min-cost bipartite pip solver for mana pools. *)

open! Core

module Production : sig
  type t =
    | Fixed of Color.t
    | Colorless
    | Any_color
    | Choice of Color.t list
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val normalize : t -> t @@ portable
  val colors : t -> Color.t list @@ portable
  val can_produce_color : t -> Color.t -> bool @@ portable
  val to_string : t -> string
  val of_string_opt : string -> t option
end

module Special_pip : sig
  type t =
    | Hybrid of Color.t * Color.t
    | Two_brid of Color.t
    | Colorless_hybrid of Color.t
    | Phyrexian of Color.t
    | Hybrid_phyrexian of Color.t * Color.t
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val cmc : t -> int @@ portable
  val colors : t -> Color.t list @@ portable
  val is_phyrexian : t -> bool @@ portable
  val to_string : t -> string
end

module Cost : sig
  type t =
    { generic : int
    ; white : int
    ; blue : int
    ; black : int
    ; red : int
    ; green : int
    ; colorless : int
    ; snow : int
    ; x_count : int
    ; special_pips : Special_pip.t list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val zero : t

  val make
    :  ?generic:int
    -> ?white:int
    -> ?blue:int
    -> ?black:int
    -> ?red:int
    -> ?green:int
    -> ?colorless:int
    -> ?snow:int
    -> ?x_count:int
    -> ?special_pips:Special_pip.t list
    -> unit
    -> t

  val of_generic_and_colors : generic:int -> colored:Color.t list -> t @@ portable
  val add_generic : t -> int -> t @@ portable

  (** Base mana value (CMC) with [X = 0], per CR 202.3e. *)
  val cmc : t -> int @@ portable

  (** Mana value with an explicit value of [X] (defaults to [0]). *)
  val mana_value : ?x:int -> t -> int @@ portable

  val has_x : t -> bool @@ portable
  val has_phyrexian : t -> bool @@ portable
  val phyrexian_count : t -> int @@ portable

  (** Distinct colors present in this cost in canonical WUBRG order. *)
  val colors : t -> Color.t list @@ portable

  val color_identity : t -> Color_identity.t
  val to_string : t -> string

  (** Parse both braced MTG costs (e.g. ["{2}{W/U}{B/P}{C}{S}{X}"]) and compact
      unbraced costs (e.g. ["2UG"]). *)
  val of_string : string -> t Or_error.t

  val of_string_exn : string -> t
end

module Pool : sig
  (** Mana pool state. Declared [private] so external callers construct pools
      exclusively via [empty], [add], and [merge], guaranteeing normalized
      [Choice] invariants between the fast path and full solver. *)
  type t = private
    { white : int
    ; blue : int
    ; black : int
    ; red : int
    ; green : int
    ; colorless : int
    ; any : int
    ; choices : Color.t list list
    ; snow_units : Production.t list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  module Payment_result : sig
    type pool := t

    type t =
      { remaining : pool
      ; life_paid : int
      ; x_value : int
      }
    [@@deriving sexp, bin_io, compare, equal, yojson]
  end

  val empty : t
  val total : t -> int @@ portable
  val snow_count : t -> int @@ portable

  (** Add [amount] (default 1) units of mana to the pool. Set [~snow:true] for
      mana produced by a snow permanent (which can pay [{S}] as well as its
      regular color/colorless/generic requirements). *)
  val add : ?amount:int -> ?snow:bool -> Production.t -> t -> t @@ portable

  val merge : t -> t -> t @@ portable

  (** Exact bipartite pip solver (min-cost max-flow over specific pips, then
      generic mana consumption), with a zero-allocation fast path for plain
      (non-snow, non-special-pip) costs that produces the exact same remaining
      pool as the full solver.

      Tie-breaking / flexibility policy:
      - Among valid payments, minimizes life paid for Phyrexian pips first,
        maximizes remaining total mana second (preferring [{c}] over [{2}] for
        twobrid pips), and minimizes unit flexibility cost third:
        [Colorless] (1) < [Fixed] (2) < [Choice] (20 + len) < [Any_color] (100),
        with snow units carrying +1000 cost so snow mana is preserved unless
        needed.
      - Because [Choice] units are strictly cheaper to spend than [Any_color],
        this solver intentionally spends dual/choice mana before [Any_color]
        mana (preserving maximum future flexibility, unlike the legacy goldfish
        [match_deficits] heuristic).
      - [life_budget] defaults to [0] (mana-only); pass [~life_budget:n] to
        allow paying up to [n] life for Phyrexian pips.
      - [x] defaults to [0]. *)
  val pay_detailed
    :  ?x:int
    -> ?life_budget:int
    -> t
    -> Cost.t
    -> Payment_result.t option
    @@ portable

  (** Unoptimized reference entry point that always executes the full min-cost
      max-flow solver (exposed for differential testing against the fast path). *)
  val pay_detailed_full
    :  ?x:int
    -> ?life_budget:int
    -> t
    -> Cost.t
    -> Payment_result.t option
    @@ portable

  (** Convenience wrapper returning only the remaining mana pool. *)
  val pay : ?x:int -> ?life_budget:int -> t -> Cost.t -> t option @@ portable

  val can_pay : ?x:int -> ?life_budget:int -> t -> Cost.t -> bool @@ portable

  (** Return the largest non-negative [X] that can be paid for a cost containing
      [{X}] (or [Some 0] if the cost has no [{X}] and is payable), or [None] if
      unpayable even at [X = 0]. *)
  val max_x : ?life_budget:int -> t -> Cost.t -> int option @@ portable

  val to_string : t -> string
end
