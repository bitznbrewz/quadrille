(** Acceptable representations in preference order for a precompressed asset. An empty
    list means that even the original file is unacceptable. *)
val preferences : Cohttp.Header.t -> [ `Br | `Gzip | `Identity ] list
