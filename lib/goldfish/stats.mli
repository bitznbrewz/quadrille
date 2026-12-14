(** Summary statistics, percentile calculations, sexp serialization, and report
    formatting. *)

open! Core

module Distribution : sig
  type t =
    { count : int
    ; mean : float
    ; std_dev : float
    ; min : float
    ; p10 : float
    ; p25 : float
    ; median : float
    ; p75 : float
    ; p90 : float
    ; max : float
    }
  [@@deriving sexp, compare, equal]

  val empty : t
  val of_floats : float list -> t
  val of_ints : int list -> t
  val to_string : t -> string
end

module Turn_snapshot : sig
  type t =
    { turn : int
    ; lands : int
    ; mana_available : int
    ; mana_spent : int
    ; mana_held_interaction : int
    ; cards_in_hand : int
    ; permanents : int
    ; commander_in_play : bool
    }
  [@@deriving sexp, compare, equal]
end

module Game_record : sig
  type t =
    { seed : int
    ; mulligans_taken : int
    ; opening_hand_size : int
    ; kept_opening_seven : bool
    ; kept_at_seven_cards : bool
    ; commander_cast_turn : int option
    ; turns : Turn_snapshot.t array
    ; goals_reached : (string * int option) list
    }
  [@@deriving sexp, compare, equal]
end

module Turn_summary : sig
  type t =
    { turn : int
    ; lands : Distribution.t
    ; mana_available : Distribution.t
    ; mana_spent : Distribution.t
    ; cards_in_hand : Distribution.t
    ; commander_out_rate : float
    ; interaction_held_rate : float
    }
  [@@deriving sexp, compare, equal]
end

module Goal_summary : sig
  type t =
    { goal_name : string
    ; reached_count : int
    ; reached_rate : float
    ; turn_reached : Distribution.t
    ; reached_by_turn : float array
    }
  [@@deriving sexp, compare, equal]
end

module Simulation_summary : sig
  type t =
    { deck_name : string
    ; commander_name : string
    ; strategy_name : string
    ; num_games : int
    ; turn_limit : int
    ; base_seed : int
    ; keep_opening_seven_rate : float
    ; keep_seven_cards_rate : float
    ; mulligans : Distribution.t
    ; opening_hand_size : Distribution.t
    ; commander_cast_count : int
    ; commander_cast_rate : float
    ; commander_cast_turn : Distribution.t
    ; by_turn : Turn_summary.t array
    ; goals : Goal_summary.t list
    }
  [@@deriving sexp, compare, equal]
end

(** Aggregate per-game records into a [Simulation_summary.t]. *)
val summarize
  :  deck_name:string
  -> commander_name:string
  -> strategy_name:string
  -> turn_limit:int
  -> base_seed:int
  -> goal_names:string list
  -> Game_record.t array
  -> Simulation_summary.t

(** Format a single simulation summary as a human-readable ASCII report. *)
val format_summary : Simulation_summary.t -> string

(** Format a side-by-side head-to-head comparison of two simulation summaries. *)
val format_comparison : Simulation_summary.t -> Simulation_summary.t -> string
