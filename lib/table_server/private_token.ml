open! Core

type t = string

let digest token = Cryptokit.hash_string (Cryptokit.Hash.sha256 ()) token

let of_string token =
  if String.length token = 64 && String.for_all token ~f:Char.is_hex_digit
  then Ok (digest token)
  else Or_error.error_string "Expected a 64-digit hexadecimal token"
;;

let load path =
  Or_error.try_with_join (fun () ->
    In_channel.with_file path ~f:(fun input ->
      let stat = Core_unix.fstat (Core_unix.descr_of_in_channel input) in
      if (not (Poly.equal stat.st_kind Core_unix.S_REG))
         || stat.st_uid <> Core_unix.geteuid ()
         || stat.st_perm land 0o077 <> 0
      then
        Or_error.error_string
          "Token must be a private file owned by the server user (chmod 600)"
      else if Int64.(stat.st_size > 66L)
      then Or_error.error_string "Token file is too large"
      else of_string (String.strip (In_channel.input_all input))))
;;

let authorizes expected headers =
  match Cohttp.Header.get_multi headers "authorization" with
  | [ header ] ->
    (match String.lsplit2 header ~on:' ' with
     | Some (scheme, token) when String.Caseless.equal scheme "bearer" ->
       String.length token = 64 && Cryptokit.string_equal expected (digest token)
     | _ -> false)
  | _ -> false
;;
