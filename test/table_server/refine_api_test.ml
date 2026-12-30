open! Core

module Owner_token = Quadrille_table_server.Refine_api.Owner_token

let test_token = String.make 64 'a'
let owner_header = "authorization", "Bearer " ^ test_token

let http_req ~meth ~port ~path ?(headers = []) ?body () =
  let open Async in
  let uri = Uri.of_string (sprintf "http://127.0.0.1:%d%s" port path) in
  let hdrs = Cohttp.Header.of_list (("content-type", "application/json") :: headers) in
  let body = Option.map body ~f:Cohttp_async.Body.of_string in
  let%bind resp, resp_body =
    match meth with
    | `GET -> Cohttp_async.Client.get ~headers:hdrs uri
    | `DELETE -> Cohttp_async.Client.delete ~headers:hdrs uri
    | `POST -> Cohttp_async.Client.post ~headers:hdrs ?body uri
  in
  let%map raw = Cohttp_async.Body.to_string resp_body in
  let code = Cohttp.Response.status resp |> Cohttp.Code.code_of_status in
  let headers = Cohttp.Response.headers resp in
  assert (Option.equal String.equal
            (Cohttp.Header.get headers "cache-control")
            (Some "private, no-store"));
  if code = 401 then assert (Cohttp.Header.mem headers "www-authenticate");
  assert (not (String.is_substring raw ~substring:test_token));
  code, Yojson.Safe.from_string raw
;;

let owner_req ~meth ~port ~path ?(headers = []) ?body () =
  http_req ~meth ~port ~path ~headers:(owner_header :: headers) ?body ()
;;

let%test_unit "refinement credentials must be private and well formed" =
  let path = Filename_unix.temp_file "quadrille_test_token_" "" in
  Exn.protect ~finally:(fun () -> Core_unix.unlink path) ~f:(fun () ->
    List.iter [ ""; " "; "short"; String.make 64 'z'; test_token ^ "x" ] ~f:(fun contents ->
      Out_channel.write_all path ~data:contents;
      assert (Result.is_error (Owner_token.load path)));
    Out_channel.write_all path ~data:(test_token ^ "\n");
    Core_unix.chmod path ~perm:0o600;
    assert (Result.is_ok (Owner_token.load path));
    Core_unix.chmod path ~perm:0o644;
    assert (Result.is_error (Owner_token.load path)))
;;

let%test_unit "refinement defaults closed even with a supplied bearer and no Origin" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let data_dir = Filename_unix.temp_dir "quadrille_disabled_" "" in
    let%bind server =
      Quadrille_table_server.start ~port:0 ~static_dir:data_dir ~data_dir ~presets:[] ()
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        let port = Quadrille_table_server.listening_port server in
        let path = "/api/refine/sessions" in
        let%bind code, _ = http_req ~meth:`GET ~port ~path () in
        assert (code = 403);
        let%bind code, _ = owner_req ~meth:`GET ~port ~path:(path ^ "?summary=1") () in
        assert (code = 403);
        let%bind code, _ = owner_req ~meth:`POST ~port ~path ~body:"{}" () in
        assert (code = 403);
        let%map code, _ = owner_req ~meth:`POST ~port ~path:(path ^ "/test/run") () in
        assert (code = 403)))
;;

let check_workbench_list ~port ~store_dir ?eligible expected =
  let open Async in
  let open Yojson.Safe.Util in
  let get path =
    let%map code, response = owner_req ~meth:`GET ~port ~path () in
    assert (code = 200);
    response
  in
  let files () =
    if not (Stdlib.Sys.file_exists store_dir)
    then None
    else
      Sys_unix.ls_dir store_dir
      |> List.sort ~compare:String.compare
      |> List.map ~f:(fun file -> file, (Core_unix.stat (Filename.concat store_dir file)).st_mtime)
      |> Option.some
  in
  let before = files () in
  let path = "/api/refine/sessions" in
  let%bind compact = get (path ^ "?summary=1") in
  let%bind full = get path in
  let%map explicit_full = get (path ^ "?summary=0") in
  assert (Poly.equal (files ()) before);
  assert (Yojson.Safe.equal explicit_full full);
  assert (not (List.mem (keys full) "active_session" ~equal:String.equal));
  assert (Yojson.Safe.equal (member "sessions" full) (`List expected));
  let eligible = Option.value eligible ~default:expected in
  let summary session =
    `Assoc
      (List.map [ "id"; "deck_name"; "target_bracket"; "current_version" ] ~f:(fun key ->
         key, member key session))
  in
  let defaults = List.Assoc.remove (to_assoc full) "sessions" ~equal:String.equal in
  assert (
    Yojson.Safe.equal
      compact
      (`Assoc
         (("sessions", `List (List.map eligible ~f:summary))
          :: ("active_session", Option.value (List.hd eligible) ~default:`Null)
          :: defaults)))
;;

let%expect_test "Slice 3: Table Server /api/refine HTTP end-to-end lifecycle & origin protection" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let tmp_dir = Filename_unix.temp_dir "quadrille_refine_api_test_" "" in
    let deck_text = In_channel.read_all "../../decks/prosper_rakdos_treasure.txt" in
    let sample_pod_deck = snd (List.hd_exn Quadrille_rules.Sample_decks.default_pod) in
    let test_presets : Quadrille_table_server.Bot_decks.Preset.t list =
      [ { id = "txt-prosper"
        ; name = "Prosper Preset"
        ; commander = "Prosper, Tome-Bound"
        ; source_label = "decks/prosper_rakdos_treasure.txt"
        ; primer = ""
        ; kind = `Text_deck deck_text
        }
      ; { id = "pod-sample"
        ; name = sample_pod_deck.name
        ; commander = sample_pod_deck.commander.name
        ; source_label = "sample"
        ; primer = sample_pod_deck.primer
        ; kind = `Pod_deck sample_pod_deck
        }
      ]
    in
    Monitor.protect
      ~finally:(fun () ->
        ignore (Sys_unix.command (sprintf "rm -rf %s" (Filename.quote tmp_dir)) : int);
        return ())
      (fun () ->
        let%bind srv =
          Quadrille_table_server.start
            ~host:"127.0.0.1"
            ~port:0
            ~static_dir:tmp_dir
            ~data_dir:tmp_dir
            ~allowed_origins:[ "https://table.example.com" ]
            ~refine_token:(Owner_token.of_string test_token |> Or_error.ok_exn)
            ~presets:test_presets
            ()
        in
        let port = Quadrille_table_server.listening_port srv in
        Monitor.protect
          ~finally:(fun () -> Quadrille_table_server.close srv)
          (fun () ->
            let open Yojson.Safe.Util in
            let list_path = "/api/refine/sessions" in
            let store_dir = Filename.concat tmp_dir "refine" in
            let check_list = check_workbench_list ~port ~store_dir in
            let saved = list_path ^ "/prosper_api_test" in
            let public_origin = "origin", "https://table.example.com" in
            let%bind () =
              Deferred.List.iter
                [ [ public_origin ]
                ; [ public_origin
                  ; "x-forwarded-for", "127.0.0.1"
                  ; "x-forwarded-proto", "https"
                  ; "cf-access-authenticated-user-email", "guest@example.com"
                  ; "cookie", "seat=guest"
                  ]
                ; [ "authorization", "Bearer " ^ String.make 64 'b' ]
                ; [ "authorization", "Basic " ^ test_token ]
                ; [ owner_header; owner_header ]
                ; [ "sec-websocket-key", "ignored"; "upgrade", "websocket" ]
                ]
                ~how:`Sequential
                ~f:(fun headers ->
                  let%map code, _ = http_req ~meth:`GET ~port ~path:list_path ~headers () in
                  assert (code = 401))
            in
            let%bind code, _ =
              owner_req ~meth:`GET ~port ~path:list_path ~headers:[ public_origin ] ()
            in
            assert (code = 200);
            let%bind code, _ =
              owner_req ~meth:`GET ~port ~path:list_path ~headers:[ "origin", "https://evil.example" ] ()
            in
            assert (code = 403);
            let%bind code, _ =
              owner_req ~meth:`GET ~port ~path:(list_path ^ "?summary=1")
                ~headers:[ "origin", "https://evil.example" ] ()
            in
            assert (code = 403);
            let%bind () = check_list [] in
            (* 1. Initial empty sessions list + sparky host hidden when override disabled *)
            let%bind c1, j1 = owner_req ~meth:`GET ~port ~path:"/api/refine/sessions" () in
            printf
              "list_init: code=%d count=%d host_hidden=%b\n"
              c1
              (j1 |> member "sessions" |> to_list |> List.length)
              (String.is_empty (j1 |> member "sparky_default_host" |> to_string));
            (* 2. Cross-origin POST is rejected with 403 *)
            let%bind c_csrf, _ =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions"
                ~headers:[ "origin", "https://evil.example" ]
                ~body:{|{"deck_text":"Commander:\n1 Sol Ring\n"}|}
                ()
            in
            (* Non-object JSON body returns 400 cleanly *)
            let%bind c_nonobj, _ =
              owner_req ~meth:`POST ~port ~path:"/api/refine/sessions" ~body:"[]" ()
            in
            (* Oversized body (>512 KiB) returns 413 *)
            let huge_body =
              sprintf "{\"deck_text\":\"%s\"}" (String.make (520 * 1024) 'a')
            in
            let%bind c_huge, _ =
              owner_req ~meth:`POST ~port ~path:"/api/refine/sessions" ~body:huge_body ()
            in
            (* Path traversal percent-encoded ID returns 400 *)
            let%bind c_trav, _ =
              owner_req ~meth:`GET ~port ~path:"/api/refine/sessions/..%2Fetc" ()
            in
            printf
              "guards: csrf=%d non_obj=%d oversized=%d traversal=%d\n"
              c_csrf
              c_nonobj
              c_huge
              c_trav;
            (* 3. Create sessions from BOTH `Text_deck and `Pod_deck presets *)
            let%bind c_txt_preset, txt =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions"
                ~body:{|{"id":"from_txt_preset","preset_id":"txt-prosper","target_bracket":2}|}
                ()
            in
            let%bind c_pod_preset, pod =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions"
                ~body:{|{"id":"from_pod_preset","preset_id":"pod-sample","target_bracket":3}|}
                ()
            in
            (* Duplicate explicit ID returns 409 Conflict *)
            let%bind c_dup, _ =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions"
                ~body:{|{"id":"from_txt_preset","preset_id":"txt-prosper","target_bracket":2}|}
                ()
            in
            printf
              "presets: txt=%d pod=%d dup_conflict=%d\n"
              c_txt_preset
              c_pod_preset
              c_dup;
            (* 4. Create session from pasted deck targeting Bracket 2 *)
            let create_body =
              `Assoc
                [ "id", `String "prosper_api_test"
                ; "deck_name", `String "Prosper API Test"
                ; "deck_text", `String deck_text
                ; "target_bracket", `Int 2
                ; "locked_cards", `List [ `String "Jeska's Will" ]
                ]
              |> Yojson.Safe.to_string
            in
            let%bind c2, j2 =
              owner_req ~meth:`POST ~port ~path:"/api/refine/sessions" ~body:create_body ()
            in
            let rev0 = j2 |> member "revisions" |> index 0 in
            (* The index must validate whole files, including non-selected histories.
               Atomic-save leftovers, malformed JSON and broken revisions stay out. *)
            let write file data = Out_channel.write_all (Filename.concat store_dir file) ~data in
            write "truncated.json" "{";
            write "ignored.json.tmp" (Yojson.Safe.to_string j2);
            List.iter [ "bad", [ `Null ]; "empty", [] ] ~f:(fun (id, revisions) ->
              let fields = to_assoc j2 in
              let fields = List.Assoc.add fields "id" (`String id) ~equal:String.equal in
              let fields = List.Assoc.add fields "revisions" (`List revisions) ~equal:String.equal in
              write (id ^ ".json") (Yojson.Safe.to_string (`Assoc fields)));
            let%bind () = check_list [ pod; txt; j2 ] in
            printf
              "create: code=%d v=%d has_s0=%b\n"
              c2
              (j2 |> member "current_version" |> to_int)
              (not (Poly.equal (rev0 |> member "stage_0") `Null));
            (* Exercise every route without Origin or a credential, against an
               existing session. No request may reach the store or stage runner. *)
            let%bind () =
              Deferred.List.iter
                [ `GET, "/api/refine"
                ; `GET, list_path
                ; `GET, list_path ^ "?summary=1"
                ; `POST, list_path
                ; `GET, saved
                ; `DELETE, saved
                ; `POST, saved ^ "/config"
                ; `POST, saved ^ "/run"
                ; `POST, saved ^ "/propose"
                ; `POST, saved ^ "/proposals"
                ; `POST, saved ^ "/apply"
                ; `POST, saved ^ "/unknown"
                ]
                ~how:`Sequential
                ~f:(fun (meth, path) ->
                  let%map code, body =
                    http_req ~meth ~port ~path ~body:{|{"stage":1,"num_games":50}|} ()
                  in
                  assert (code = 401);
                  assert (Poly.equal (member "sessions" body) `Null);
                  assert (Poly.equal (member "active_session" body) `Null))
            in
            let%bind code, unchanged = owner_req ~meth:`GET ~port ~path:saved () in
            assert (code = 200 && Poly.equal j2 unchanged);
            (* Even if the static directory accidentally includes server state. *)
            let%bind _, static_body =
              Cohttp_async.Client.get
                (Uri.of_string (sprintf "http://127.0.0.1:%d/refine/prosper_api_test.json" port))
            in
            let%bind static_body = Cohttp_async.Body.to_string static_body in
            assert (not (String.is_substring static_body ~substring:"prosper_api_test"));
            (* 4b. Config update + forbidden spark_host override *)
            let%bind c_cfg, j_cfg =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions/prosper_api_test/config"
                ~headers:[ public_origin ]
                ~body:{|{"target_bracket":2,"locked_cards":["Jeska's Will","Sol Ring"]}|}
                ()
            in
            let%bind c_ssrf, _ =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions/prosper_api_test/propose"
                ~body:{|{"with_llm":true,"spark_host":"10.0.0.1"}|}
                ()
            in
            printf
              "config_code=%d locks=%d spark_override_forbidden=%d\n"
              c_cfg
              (j_cfg |> member "locked_cards" |> to_list |> List.length)
              c_ssrf;
            (* 5. Run Stage 1 Goldfish *)
            let%bind c3, j3 =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions/prosper_api_test/run"
                ~body:{|{"stage":1,"num_games":50}|}
                ()
            in
            let rev0_s1 = j3 |> member "revisions" |> index 0 |> member "stage_1" in
            printf "stage1: code=%d games=%d\n" c3 (rev0_s1 |> member "num_games" |> to_int);
            (* 6. Propose swaps *)
            let%bind c4, j4 =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions/prosper_api_test/propose"
                ~body:{|{"max_swaps":3,"evaluate_deltas":false}|}
                ()
            in
            let props = j4 |> member "session" |> member "revisions" |> index 0 |> member "proposals" |> to_list in
            printf "propose: code=%d proposals_gt0=%b\n" c4 (List.length props > 0);
            (* 7. Add invalid off-color custom swap -> 400 *)
            let%bind c_bad, _ =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions/prosper_api_test/proposals"
                ~body:{|{"cut":"Demonic Tutor","add":"Island","reason":"illegal blue","evaluate_delta":false}|}
                ()
            in
            printf "bad_custom_swap_code=%d\n" c_bad;
            (* 8. Apply first proposal -> creates v1 with Stage 0 auto-run *)
            let first_id = List.hd_exn props |> member "id" |> to_string in
            let apply_body =
              `Assoc [ "proposal_ids", `List [ `String first_id ] ] |> Yojson.Safe.to_string
            in
            let%bind c5, j5 =
              owner_req
                ~meth:`POST
                ~port
                ~path:"/api/refine/sessions/prosper_api_test/apply"
                ~body:apply_body
                ()
            in
            let v_after = j5 |> member "current_version" |> to_int in
            let%bind () = check_list [ pod; txt; j5 ] in
            let rev1 = j5 |> member "revisions" |> index 1 in
            printf
              "apply: code=%d v=%d rev1_has_s0=%b\n"
              c5
              v_after
              (not (Poly.equal (rev1 |> member "stage_0") `Null));
            (* 9. Cross-origin DELETE rejected with 403; valid DELETE -> 200, then GET -> 404 *)
            let%bind c_del_csrf, _ =
              owner_req
                ~meth:`DELETE
                ~port
                ~path:"/api/refine/sessions/prosper_api_test"
                ~headers:[ "origin", "https://evil.example" ]
                ()
            in
            let%bind c6, _ =
              owner_req ~meth:`DELETE ~port ~path:"/api/refine/sessions/prosper_api_test" ()
            in
            (* A CLI write outside the server must also be visible on the next read. *)
            Core_unix.unlink (Filename.concat store_dir "from_pod_preset.json");
            let edited =
              `Assoc (List.Assoc.add (to_assoc txt) "deck_name" (`String "Edited") ~equal:String.equal)
            in
            write "from_txt_preset.json" (Yojson.Safe.to_string edited);
            let%bind () = check_list [ edited ] in
            (* Only the legacy list includes renamed or non-addressable files. *)
            write "z.json" (Yojson.Safe.to_string pod);
            let bad_ids =
              List.map [ ""; " a "; "a.b"; String.make 81 'b' ] ~f:(fun id ->
                let fields = List.Assoc.add (to_assoc txt) "id" (`String id) ~equal:String.equal in
                write (id ^ ".json") (Yojson.Safe.to_string (`Assoc fields));
                `Assoc fields)
            in
            let%bind () = check_list ~eligible:[ edited ] (bad_ids @ [ pod; edited ]) in
            (* A copy sharing the same ID must never mask the canonical deck. *)
            let canonical =
              `Assoc (List.Assoc.add (to_assoc pod) "deck_name" (`String "Canonical") ~equal:String.equal)
            in
            let file = "from_pod_preset.json" in
            let path = list_path ^ "/from_pod_preset" in
            write file (Yojson.Safe.to_string canonical);
            (* A non-finite score, including overflow during float decoding,
               must not make the whole index unreadable in the browser. *)
            let replace obj key value =
              `Assoc (List.Assoc.add (to_assoc obj) key value ~equal:String.equal)
            in
            let%bind () =
              Deferred.List.iter
                [ `Float Float.nan; `Intlit (String.make 310 '9') ]
                ~how:`Sequential
                ~f:(fun score ->
                  let stage = member "stage_0" rev0 in
                  let bracket = replace (member "bracket" stage) "power_score" score in
                  let rev = replace rev0 "stage_0" (replace stage "bracket" bracket) in
                  let broken = replace (replace j2 "id" (`String "a")) "revisions" (`List [ rev ]) in
                  write "a.json" (Yojson.Safe.to_string broken);
                  let%map code, index =
                    owner_req ~meth:`GET ~port ~path:(list_path ^ "?summary=1") ()
                  in
                  assert (code = 200);
                  assert (Yojson.Safe.equal (member "active_session" index) canonical);
                  assert (List.length (member "sessions" index |> to_list) = 2))
            in
            Core_unix.unlink (Filename.concat store_dir "a.json");
            let%bind _, detail = owner_req ~meth:`GET ~port ~path () in
            assert (Yojson.Safe.equal detail canonical);
            (* Refuse a replacement with another ID on select, edit and delete.
               Neither the replacement nor its namesake may be changed. *)
            write file (Yojson.Safe.to_string edited);
            let%bind code, _ = owner_req ~meth:`GET ~port ~path () in
            assert (code = 404);
            let%bind code, _ =
              owner_req ~meth:`POST ~port ~path:(path ^ "/config") ~body:{|{"target_bracket":4}|} ()
            in
            assert (code = 404);
            let%bind code, _ = owner_req ~meth:`DELETE ~port ~path () in
            assert (code = 404);
            let%bind () = check_list ~eligible:[ edited ] (bad_ids @ [ pod; edited; edited ]) in
            Core_unix.unlink (Filename.concat store_dir "from_txt_preset.json");
            let%bind () = check_list ~eligible:[] (bad_ids @ [ pod; edited ]) in
            let%map c7, _ =
              owner_req ~meth:`GET ~port ~path:"/api/refine/sessions/prosper_api_test" ()
            in
            printf
              "delete_csrf=%d delete_code=%d get_after_delete_code=%d\n"
              c_del_csrf
              c6
              c7)));
  [%expect
    {|
    list_init: code=200 count=0 host_hidden=true
    guards: csrf=403 non_obj=400 oversized=413 traversal=400
    presets: txt=201 pod=201 dup_conflict=409
    create: code=201 v=0 has_s0=true
    config_code=200 locks=2 spark_override_forbidden=403
    stage1: code=200 games=50
    propose: code=200 proposals_gt0=true
    bad_custom_swap_code=400
    apply: code=200 v=1 rev1_has_s0=true
    delete_csrf=403 delete_code=200 get_after_delete_code=404
    |}]
;;

let%expect_test "Refine_api strips server api_key and allow_lan_http on same-host \
                 different-port overrides"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let secret = "top-secret-refine-bearer-key-987654" in
    let decoy_saw_request = ref false in
    let got_auth_header = ref None in
    let%bind decoy_server =
      Cohttp_async.Server.create
        ~on_handler_error:`Ignore
        (Tcp.Where_to_listen.of_port 0)
        (fun ~body:_ _sock req ->
          decoy_saw_request := true;
          got_auth_header := Cohttp.Header.get (Cohttp.Request.headers req) "authorization";
          Cohttp_async.Server.respond_string {|{"choices":[]}|})
    in
    let decoy_port = Cohttp_async.Server.listening_on decoy_server in
    let data_dir = Filename_unix.temp_dir "quadrille_refine_port_cred_test" "" in
    let token_str = String.make 64 'b' in
    let owner_token = Owner_token.of_string token_str |> Or_error.ok_exn in
    let sparky_config =
      Quadrille_table_server.Bot_seat.Sparky_config.default
        ~host:"127.0.0.1"
        ~port:(decoy_port + 1)
        ~api_key:secret
        ~allow_lan_http:true
        ()
    in
    let presets = Quadrille_table_server.Bot_decks.load_presets () in
    let preset_id = (List.hd_exn presets).id in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:data_dir
        ~data_dir
        ~refine_token:owner_token
        ~sparky_config
        ~allow_spark_host_override:true
        ~presets
        ()
    in
    Monitor.protect
      ~finally:(fun () ->
        let%bind () = Quadrille_table_server.close server in
        Cohttp_async.Server.close decoy_server)
      (fun () ->
        let port = Quadrille_table_server.listening_port server in
        let hdrs = [ "authorization", "Bearer " ^ token_str ] in
        let%bind c_create, _ =
          http_req
            ~meth:`POST
            ~port
            ~path:"/api/refine/sessions"
            ~headers:hdrs
            ~body:
              (sprintf
                 {|{"id":"port_cred_test","preset_id":%S,"target_bracket":3}|}
                 preset_id)
            ()
        in
        let%map c_prop, _j_prop =
          http_req
            ~meth:`POST
            ~port
            ~path:"/api/refine/sessions/port_cred_test/propose"
            ~headers:hdrs
            ~body:
              (sprintf
                 {|{"max_swaps":1,"evaluate_deltas":false,"with_llm":true,"spark_host":"127.0.0.1","spark_port":%d}|}
                 decoy_port)
            ()
        in
        printf
          "create_code=%d propose_code=%d decoy_saw_request=%b decoy_saw_auth=%b\n"
          c_create
          c_prop
          !decoy_saw_request
          (Option.is_some !got_auth_header)));
  [%expect {| create_code=201 propose_code=200 decoy_saw_request=true decoy_saw_auth=false |}]
;;
