(** Core card model with types, subtypes, mana cost, CMC, and tagged abilities.
    Delegates directly to [Quadrille_core.Card_metadata] and
    [Quadrille_core.Catalog]. *)

module Card_type = Quadrille_core.Card_metadata.Card_type
module Supertype = Quadrille_core.Card_metadata.Supertype
module Tutor_target = Quadrille_core.Catalog.Tutor_target
module Interaction_kind = Quadrille_core.Catalog.Interaction_kind
module Ability = Quadrille_core.Catalog.Ability

include Quadrille_core.Catalog.Entry

let front_face_name name =
  let s = Core.String.strip name in
  match Core.String.substr_index s ~pattern:"//" with
  | None -> s
  | Some idx -> Core.String.strip (Core.String.prefix s idx)
;;

let names_match a b =
  let a = Core.String.strip a in
  let b = Core.String.strip b in
  if Core.String.is_empty a || Core.String.is_empty b
  then false
  else
    Core.String.Caseless.equal a b
    || Core.String.Caseless.equal (front_face_name a) (front_face_name b)
;;

let returns_land_on_entry (card : t) =
  Core.List.exists card.abilities ~f:(function
    | Return_land_on_entry -> true
    | _ -> false)
;;
