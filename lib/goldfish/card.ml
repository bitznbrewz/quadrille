(** Core card model with types, subtypes, mana cost, CMC, and tagged abilities.
    Delegates directly to [Quadrille_core.Card_metadata] and
    [Quadrille_core.Catalog]. *)

module Card_type = Quadrille_core.Card_metadata.Card_type
module Supertype = Quadrille_core.Card_metadata.Supertype
module Tutor_target = Quadrille_core.Catalog.Tutor_target
module Interaction_kind = Quadrille_core.Catalog.Interaction_kind
module Ability = Quadrille_core.Catalog.Ability

include Quadrille_core.Catalog.Entry

let front_face_name = Quadrille_core.Card_metadata.front_face_name
let names_match = Quadrille_core.Card_metadata.names_match
