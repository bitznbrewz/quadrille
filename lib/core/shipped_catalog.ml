open! Core

let find ic =
  (* Opening /dev/stdin can inherit a nonzero offset from a redirected file. *)
  match In_channel.pos ic, In_channel.length ic with
  | exception Sys_error _ -> None (* Non-seekable input. *)
  | 0L, length when Int64.equal length Shipped_catalog_data.source_length ->
    let module Digest = Stdlib.Digest.BLAKE256 in
    if Digest.equal (Digest.channel ic (-1)) Shipped_catalog_data.source_digest
    then Some Shipped_catalog_data.entries
    else (
      In_channel.seek ic 0L;
      None)
  | _ -> None
;;
