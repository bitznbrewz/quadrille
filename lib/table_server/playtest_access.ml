open! Core

type t =
  { invite : Private_token.t
  ; origin : string
  ; mutable sessions : (string * Time_ns.t) list
  }

let load ~allowed_origins path =
  match allowed_origins with
  | [ origin ]
    when String.Caseless.is_prefix origin ~prefix:"https://"
         && String.length origin > 8
         && String.for_all (String.drop_prefix origin 8) ~f:(fun c ->
           Char.is_alphanum c || String.mem ".-:" c) ->
    let open Or_error.Let_syntax in
    let%map invite = Private_token.load path in
    { invite; origin; sessions = [] }
  | _ ->
    Or_error.error_string
      "Set exactly one HTTPS -allowed-origin for a playtest (no trailing slash)"
;;

let cookie_name = "__Host-QuadrillePlaytest"

let random_hex () =
  Cryptokit.Random.string Cryptokit.Random.secure_rng 32
  |> Cryptokit.transform_string (Cryptokit.Hexa.encode ())
;;

let digest s = Cryptokit.hash_string (Cryptokit.Hash.sha256 ()) s

(* Opaque per-browser sessions. Neither the invite nor the cookie is persisted by the room
   manager. Restarting Table revokes every session. *)
let create_session t =
  let secret = random_hex () in
  let expires = Time_ns.add (Time_ns.now ()) (Time_ns.Span.of_sec 86400.) in
  t.sessions <- (digest secret, expires) :: List.take t.sessions 127;
  cookie_name ^ "=" ^ secret ^ "; Path=/; HttpOnly; Secure; SameSite=Lax; Max-Age=86400"
;;

let member t headers =
  let tokens =
    Cohttp.Header.get_multi headers "cookie"
    |> List.concat_map ~f:(String.split ~on:';')
    |> List.filter_map ~f:(fun cookie ->
      String.chop_prefix (String.strip cookie) ~prefix:(cookie_name ^ "="))
  in
  match tokens with
  | [ token ] when String.length token = 64 ->
    let current = Time_ns.now ()
    and supplied = digest token in
    List.exists t.sessions ~f:(fun (saved, expires) ->
      Time_ns.(current < expires) && Cryptokit.string_equal saved supplied)
  | _ -> false
;;

(* The invite is a fragment, never a URL query or server log field. Drop it from browser
   history before exchanging it for an HttpOnly cookie. *)
let invitation_page nonce =
  String.concat
    [ {|<!doctype html><html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Quadrille · Private playtest</title>
<style>
*{box-sizing:border-box}body{margin:0;min-height:100dvh;display:grid;place-items:center;background:radial-gradient(ellipse at 50% 25%,#234757,#07141d 77%);color:#efead9;font:16px/1.5 system-ui}
main{width:min(92%,26rem);padding:2rem;background:#0c1d26ed;border:1px solid #ae9161;border-radius:1rem;box-shadow:0 1rem 4rem #0006}
strong{color:#ffd696;letter-spacing:.17em;font-size:.75rem}h1{font:2rem Georgia,serif;margin:.6em 0}
input,button{width:100%;padding:.8rem 1rem;border-radius:.5rem;font:inherit}input{background:#071922;border:1px solid #54727a;color:#fff;margin:.4rem 0 1rem}
button{border:0;background:linear-gradient(#ffe1a3,#e3ac56);font-weight:650;color:#2f200f;cursor:pointer}
</style></head><body><main><strong>◇ QUADRILLE</strong><h1>Private playtest</h1>
<p id="note" role="status">Open the invitation from your host, or paste it below.</p>
<form><label>Invitation link or code<input autocomplete="off" type="password" required maxlength="512"></label>
<button>Join table</button></form></main><script nonce="|}
    ; nonce
    ; {|">
const fragment=location.hash.slice(1),form=document.querySelector('form'),input=document.querySelector('input'),note=document.querySelector('#note');
history.replaceState(null,'',location.pathname+location.search);
async function join(raw){
  const token=raw.trim().split('#').pop();
  input.value='';
  let room=new URLSearchParams(location.search).get('room');
  if(raw.includes('#')){try{room=new URL(raw).searchParams.get('room')||room}catch{}}
  if(!/^[0-9a-f]{64}$/i.test(token)){note.textContent='Paste the full invitation link or code.';return}
  note.textContent='Opening the table…';
  try{
    const response=await fetch('/join',{method:'POST',headers:{Authorization:'Bearer '+token},redirect:'error'});
    if(response.ok){location.replace('/'+(room?'?room='+encodeURIComponent(room):''));return}
    note.textContent='That invitation did not work. Ask your host for the current link.';
  }catch{note.textContent='Could not contact the table. Please try again.'}
}
form.addEventListener('submit',event=>{event.preventDefault();join(input.value)});
if(fragment)join(fragment);
</script></body></html>|}
    ]
;;

let check t request =
  let headers = Cohttp.Request.headers request in
  let path = Uri.path (Cohttp.Request.uri request) in
  let meth = Cohttp.Request.meth request in
  let websocket =
    Cohttp.Header.mem headers "sec-websocket-key" || Cohttp.Header.mem headers "upgrade"
  in
  let origin_ok =
    List.equal
      String.Caseless.equal
      (Cohttp.Header.get_multi headers "origin")
      [ t.origin ]
  in
  let host_ok =
    match Cohttp.Header.get_multi headers "host" with
    | [ host ] -> String.Caseless.equal ("https://" ^ host) t.origin
    | _ -> false
  in
  let respond ?(extra = []) status body =
    let headers =
      Cohttp.Header.of_list
        ([ "cache-control", "private, no-store"
         ; "referrer-policy", "no-referrer"
         ; "x-content-type-options", "nosniff"
         ; "x-robots-tag", "noindex, nofollow"
         ]
         @ extra)
    in
    `Respond (Cohttp_async.Server.respond_string ~headers ~status body)
  in
  if (not host_ok) || (websocket && not origin_ok)
  then respond `Forbidden "Request rejected"
  else if String.equal path "/join" && Poly.equal meth `POST && not websocket
  then
    if origin_ok && Private_token.authorizes t.invite headers
    then respond ~extra:[ "set-cookie", create_session t ] `OK "Joined"
    else respond `Forbidden "Invitation required"
  else if (not (String.equal path "/join")) && member t headers
  then `Allow
  else if (not websocket)
          && Poly.equal meth `GET
          && (String.equal path "/join" || String.equal path "/")
  then (
    let nonce = random_hex () in
    let policy =
      "default-src 'none'; style-src 'unsafe-inline'; connect-src 'self'; script-src \
       'nonce-"
      ^ nonce
      ^ "'; frame-ancestors 'none'; base-uri 'none'; form-action 'none'"
    in
    respond
      ~extra:
        [ "content-type", "text/html; charset=utf-8"; "content-security-policy", policy ]
      `OK
      (invitation_page nonce))
  else respond `Forbidden "Invitation required"
;;
