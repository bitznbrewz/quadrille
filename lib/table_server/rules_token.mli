(** Player-facing characteristics of a native token. Permanent spell copies use the
    ordinary card reference, preserving their real faces. *)
val card_ref
  :  Quadrille_rules.Cr_types.Evaluated_characteristics.t
  -> Quadrille_table.Card_ref.t option
