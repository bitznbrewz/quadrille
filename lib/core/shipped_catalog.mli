(** Return the build-time [bin_io] entries for matching contents only. On a miss the
    channel stays at its original position for the S-expression parser. *)
val find : In_channel.t -> string option
