(** Printed basic supertype and land types in the bundled catalog. Consulted only when
    importing an Oracle record that lacks type-line metadata. *)
val find : string -> (bool * string list) option
