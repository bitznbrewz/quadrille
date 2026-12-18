(** Observe the start of a priority round on a mandatory trigger (CR 104.4b, 733.4).
    Return the public loop identifier only after repeated rounds without progress toward a
    stopping condition. *)
val observe : Cr_engine_state.t -> int option

(** Track progress toward a bound using the actual operands from resolution. A condition
    on one trigger can stop the entire recurring sequence. *)
val observe_condition
  :  Cr_engine_state.t
  -> source_id:Quadrille_protocol.Ids.Card_instance_id.t
  -> Cr_types.Static_condition.t
  -> left:int
  -> right:int
  -> unit
