(** Mana colors, spell mana costs, mana production, and mana pools.
    Delegates directly to [Quadrille_core.Color] and [Quadrille_core.Mana]. *)

module Color = Quadrille_core.Color
module Production = Quadrille_core.Mana.Production
module Special_pip = Quadrille_core.Mana.Special_pip
module Cost = Quadrille_core.Mana.Cost
module Pool = Quadrille_core.Mana.Pool
