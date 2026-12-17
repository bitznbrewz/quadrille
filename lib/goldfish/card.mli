(** Core card model with types, subtypes, mana cost, CMC, and tagged abilities. Delegates
    directly to [Quadrille_core.Card_metadata] and [Quadrille_core.Catalog]. *)

module Card_type = Quadrille_core.Card_metadata.Card_type
module Supertype = Quadrille_core.Card_metadata.Supertype
module Tutor_target = Quadrille_core.Catalog.Tutor_target
module Interaction_kind = Quadrille_core.Catalog.Interaction_kind
module Ability = Quadrille_core.Catalog.Ability

include module type of struct
  include Quadrille_core.Catalog.Entry
end

(** Extract the front-face name before ["//"], stripped. *)
val front_face_name : string -> string @@ portable

(** Case-insensitive match checking either full card name or front-face name. *)
val names_match : string -> string -> bool @@ portable

val returns_land_on_entry : t -> bool @@ portable
