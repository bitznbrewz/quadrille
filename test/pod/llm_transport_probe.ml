open! Core
open Async

(* Invoked only by the loopback TLS fixture. No keys or endpoints from the user's
   environment are used. *)
let () =
  let argv = Sys.get_argv () in
  let host = if String.equal argv.(1) "ip" then "127.0.0.1" else "localhost" in
  let port = Int.of_string argv.(2) in
  let result =
    Thread_safe.block_on_async_exn (fun () ->
      Quadrille_pod.Llm_http.post_json
        ~host
        ~port
        ~api_key:(String.make 32 'q')
        ~path:"/v1/chat/completions"
        ~body_json:(`Assoc [ "model", `String "test" ])
        ~timeout:(Time_ns.Span.of_sec 5.)
        ())
  in
  match result with
  | Ok _ -> Stdlib.print_endline "ok"
  | Error message -> Stdlib.print_endline message
;;
