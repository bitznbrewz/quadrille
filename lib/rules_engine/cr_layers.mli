open! Core
open Quadrille_protocol
open Cr_types

(** CR 613 Continuous Effects Layer System (Layers 1–7) with timestamp
    and CR 613.8 dependency ordering. *)

module Layer : sig
  type t =
    | L1_copy
    | L2_control
    | L3_text
    | L4_type
    | L5_color
    | L6_ability
    | L7a_cda
    | L7b_set_pt
    | L7c_modify_pt
    | L7d_switch_pt
  [@@deriving sexp, compare, equal, enumerate]

  val to_int : t -> int
  val bit : t -> int
end

module Modification : sig
  type t =
    | Copy_oracle of Card.Oracle_card.t
    | Copy_face of Printed_characteristics.t
    | Set_controller of Seat.t
    | Override_name of string
    | Add_legendary
    | Remove_legendary
    | Add_type of Card.Card_type.t
    | Add_subtype of Subtype.t
    | Set_types_and_subtypes of
        { types : Card.Card_type.t list
        ; subtypes : Subtype.t list
        }
    | Become_basic_land of Basic_land_type.t
    | Add_basic_land_type of Basic_land_type.t
    | Set_colors of Card.Color.t list
    | Add_color of Card.Color.t
    | Remove_all_abilities
    | Add_keyword of Cr_keyword.t
    | Grant_ability of Granted_ability.t
    | Cant_attack_seat of Seat.t
    | Restrict of Restriction.t
    | Cant_block
    | Set_cda_pt of int * int
    | Set_base_pt of int * int
    | Set_base_stat of [ `Power | `Toughness ] * int
    | Modify_pt of int * int
    | Switch_pt
  [@@deriving sexp, compare, equal]

  val layer : t -> Layer.t
end

module Continuous_effect : sig
  type t =
    { id : Effect_id.t
    ; source_id : Ids.Card_instance_id.t option
    ; source_controller : Seat.t
    ; timestamp : Timestamp.t
    ; duration : Duration.t
    ; filter : Object_filter.t
    ; modification : Modification.t
    ; from_static_ability : bool
        (** If [true], suppressed in later layers if [source_id] lost all abilities
            in an earlier layer (e.g., Layer 6 [Dress Down] suppresses Layer 7 static
            abilities, but does NOT undo Layer 4 [Magus of the Moon]). *)
    }
  [@@deriving sexp, compare, equal]
end

(** Context passed to the pure layer evaluator for dynamic values (life totals,
    hand sizes, artifact counts, active player for turn-dependent abilities). *)
module Eval_context : sig
  type t =
    { active_seat : Seat.t
    ; world : Eval_filter.world
    ; extra_defs : Cr_card_dsl.Card_def.t String.Map.t
    }
end

(** Start with the copiable face. The engine applies zone-specific CDAs
    and stack choices to this projection outside the battlefield. *)
val outside_battlefield
  :  extra_defs:Cr_card_dsl.Card_def.t String.Map.t
  -> Cr_object.t
  -> Evaluated_characteristics.t

(** Match an effect against the supplied characteristics. The lookup
    for an attachment source should include only present objects. *)
val matches_filter
  :  world:Eval_filter.world
  -> eff:Continuous_effect.t
  -> find_source:(Ids.Card_instance_id.t -> Cr_object.t option)
  -> target_obj:Cr_object.t
  -> target_eval:Evaluated_characteristics.t
  -> bool

(** Record which static grants apply at the moment of phasing. A later
    static effect cannot acquire an absent object (CR 702.26b,d). *)
val static_control_grants
  :  ctx:Eval_context.t
  -> Cr_object.t
  -> active_effects:Continuous_effect.t list
  -> find_source:(Ids.Card_instance_id.t -> Cr_object.t option)
  -> Int.Set.t

(** Resolve surviving control grants without making a phased-out object
    visible to other effects, targeting, or triggers. *)
val phased_controller
  :  ?static_grants:Int.Set.t
  -> Cr_object.t
  -> active_effects:Continuous_effect.t list
  -> Seat.t

(** Evaluates all battlefield objects through Layers 1–7 in strict CR 613 order,
    respecting timestamps and CR 613.8 dependencies. *)
val evaluate_battlefield
  :  ctx:Eval_context.t
  -> objects:Cr_object.t list
  -> active_effects:Continuous_effect.t list
  -> static_layer_mask:(obj:Cr_object.t -> def:Cr_card_dsl.Card_def.t -> int)
  -> static_effects_for_layer:(
       ctx:Eval_context.t
       -> obj:Cr_object.t
       -> def:Cr_card_dsl.Card_def.t
       -> source:Evaluated_characteristics.t
       -> layer:Layer.t
       -> Continuous_effect.t list)
  -> Evaluated_characteristics.t Ids.Card_instance_id.Map.t
