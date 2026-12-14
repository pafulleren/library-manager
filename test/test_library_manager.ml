open Library_manager

let temp_db () =
  let path = Filename.temp_file "library-manager-test" ".db" in
  Sys.remove path;
  path

(* Migrations ------------------------------------------------------------ *)

let count_tables =
  let open Caqti_request.Infix in
  (Caqti_type.unit ->! Caqti_type.int)
    "SELECT COUNT(*) FROM sqlite_master WHERE type = 'table' AND name IN \
     ('users', 'books', 'authors', 'book_authors', 'book_files')"

let foreign_keys_enabled =
  let open Caqti_request.Infix in
  (Caqti_type.unit ->! Caqti_type.int) "PRAGMA foreign_keys"

let test_migrations_apply () =
  let path = temp_db () in
  let applied, tables, fk =
    Lwt_main.run
      (Db.with_connection path (fun ((module C : Caqti_lwt.CONNECTION) as db) ->
           let open Lwt.Syntax in
           let* applied = Migrations.run db in
           let* tables = Db.or_fail (C.find count_tables ()) in
           let* fk = Db.or_fail (C.find foreign_keys_enabled ()) in
           Lwt.return (applied, tables, fk)))
  in
  Alcotest.(check (list int))
    "all migrations applied"
    (List.map fst Migrations.all)
    applied;
  Alcotest.(check int) "core tables exist" 5 tables;
  Alcotest.(check int) "foreign keys on" 1 fk

let test_migrations_idempotent () =
  let path = temp_db () in
  let run () = Lwt_main.run (Db.with_connection path Migrations.run) in
  ignore (run ());
  Alcotest.(check (list int)) "second run applies nothing" [] (run ())

(* HTTP ------------------------------------------------------------------ *)

let assets = function
  | "index.html" -> Some "<!doctype html><title>test</title>"
  | "frontend.js" -> Some "console.log(1)"
  | "app.css" -> Some "body{}"
  | _ -> None

let app_with_db () =
  let database_path = temp_db () in
  Lwt_main.run (Db.with_connection database_path Migrations.run) |> ignore;
  ( Web.app ~assets ~secret:"test-secret-test-secret-test-sec" ~database_path,
    database_path )

let app () = fst (app_with_db ())

let get ?(headers = []) app target =
  Dream.test app (Dream.request ~method_:`GET ~target ~headers "")

let body response = Lwt_main.run (Dream.body response)
let header response name = Dream.header response name

let status =
  Alcotest.testable
    (fun fmt s -> Format.pp_print_string fmt (Dream.status_to_string s))
    ( = )

let test_health () =
  let response = get (app ()) "/api/health" in
  Alcotest.check status "200" `OK (Dream.status response);
  let json = Yojson.Safe.from_string (body response) in
  let field name = Yojson.Safe.Util.(member name json |> to_string) in
  Alcotest.(check string) "status" "ok" (field "status");
  Alcotest.(check string) "db" "ok" (field "db");
  Alcotest.(check string) "version" App.version (field "version")

let test_unknown_api_is_json_404 () =
  let response = get (app ()) "/api/nope" in
  Alcotest.check status "404" `Not_Found (Dream.status response);
  Alcotest.(check (option string))
    "json" (Some "application/json") (header response "Content-Type")

let test_serves_assets () =
  let response = get (app ()) "/frontend.js" in
  Alcotest.check status "200" `OK (Dream.status response);
  Alcotest.(check string) "body" "console.log(1)" (body response);
  Alcotest.(check (option string))
    "mime" (Some "application/javascript") (header response "Content-Type")

let test_spa_fallback () =
  let app = app () in
  List.iter
    (fun target ->
      let response = get app target in
      Alcotest.check status target `OK (Dream.status response);
      Alcotest.(check string)
        target "<!doctype html><title>test</title>" (body response))
    [ "/"; "/books"; "/books/42/edit" ]

let test_missing_file_is_404 () =
  let response = get (app ()) "/missing.js" in
  Alcotest.check status "404" `Not_Found (Dream.status response)

let test_path_traversal_rejected () =
  let response = get (app ()) "/../secret" in
  Alcotest.check status "404" `Not_Found (Dream.status response)

let test_etag_revalidation () =
  let app = app () in
  let first = get app "/app.css" in
  match header first "ETag" with
  | None -> Alcotest.fail "no ETag"
  | Some tag ->
      let second = get ~headers:[ ("If-None-Match", tag) ] app "/app.css" in
      Alcotest.check status "304" `Not_Modified (Dream.status second)

let test_head_requests () =
  let app = app () in
  List.iter
    (fun target ->
      let response =
        Dream.test app (Dream.request ~method_:`HEAD ~target "")
      in
      Alcotest.check status target `OK (Dream.status response);
      Alcotest.(check string) (target ^ " empty body") "" (body response))
    [ "/"; "/books"; "/frontend.js"; "/api/health" ]

let test_security_headers () =
  let app = app () in
  List.iter
    (fun target ->
      let response = get app target in
      match header response "Content-Security-Policy" with
      | None -> Alcotest.failf "no CSP on %s" target
      | Some csp ->
          let has s =
            let re = Str.regexp_string s in
            try
              ignore (Str.search_forward re csp 0);
              true
            with Not_found -> false
          in
          Alcotest.(check bool) "script-src self only" true (has "script-src 'self';");
          Alcotest.(check bool) "no unsafe-eval" false (has "unsafe-eval");
          Alcotest.(check (option string))
            "nosniff" (Some "nosniff")
            (header response "X-Content-Type-Options"))
    [ "/"; "/api/health"; "/api/nope" ]

(* Accounts and sessions ------------------------------------------------- *)

let () = Auth.bcrypt_cost := 4

let request ?(cookie = None) ?(content_type = "application/json") ~method_ app
    target body =
  let headers =
    (match cookie with Some c -> [ ("Cookie", c) ] | None -> [])
    @ if body = "" then [] else [ ("Content-Type", content_type) ]
  in
  Dream.test app (Dream.request ~method_ ~target ~headers body)

let post ?cookie ?content_type app target body =
  request ?cookie ?content_type ~method_:`POST app target body

let get_as ?cookie app target = request ?cookie ~method_:`GET app target ""

(* "lm_session=abc; Max-Age=..." -> Some "lm_session=abc" *)
let session_cookie response =
  Dream.headers response "Set-Cookie"
  |> List.find_map (fun h ->
         let pair = List.hd (String.split_on_char ';' h) in
         match String.index_opt pair '=' with
         | Some i
           when String.ends_with ~suffix:Auth.cookie_name (String.sub pair 0 i)
                && i < String.length pair - 1 ->
             Some pair
         | _ -> None)

let credentials ?(username = "admin") ?(password = "correct horse") () =
  Printf.sprintf {|{"username":%S,"password":%S}|} username password

let json_body response = Yojson.Safe.from_string (body response)

let member path response =
  List.fold_left
    (fun json key -> Yojson.Safe.Util.member key json)
    (json_body response) path

let setup app =
  let response = post app "/api/setup" (credentials ()) in
  Alcotest.check status "setup 201" `Created (Dream.status response);
  match session_cookie response with
  | Some c -> c
  | None -> Alcotest.fail "setup didn't set a session cookie"

let test_setup_flow () =
  let app = app () in
  let needed () =
    Yojson.Safe.Util.to_bool (member [ "needed" ] (get app "/api/setup"))
  in
  Alcotest.(check bool) "setup needed on a fresh install" true (needed ());
  let cookie = setup app in
  Alcotest.(check bool) "setup no longer needed" false (needed ());
  let me = get_as ~cookie:(Some cookie) app "/api/me" in
  Alcotest.check status "me with session" `OK (Dream.status me);
  Alcotest.(check string)
    "username" "admin"
    (Yojson.Safe.Util.to_string (member [ "user"; "username" ] me));
  let again = post app "/api/setup" (credentials ~username:"intruder" ()) in
  Alcotest.check status "second setup refused" `Conflict (Dream.status again)

let test_setup_validation () =
  let app = app () in
  let check name ~username ~password field =
    let response = post app "/api/setup" (credentials ~username ~password ()) in
    Alcotest.(check int) (name ^ ": 422") 422 (Dream.status_to_int (Dream.status response));
    Alcotest.(check string)
      (name ^ ": field") field
      (Yojson.Safe.Util.to_string (member [ "field" ] response))
  in
  check "empty username" ~username:"  " ~password:"long enough" "username";
  check "short password" ~username:"admin" ~password:"short" "password";
  check "password over 72 bytes" ~username:"admin"
    ~password:(String.make 73 'x') "password";
  let needed = member [ "needed" ] (get app "/api/setup") in
  Alcotest.(check bool) "nothing was created" true (Yojson.Safe.Util.to_bool needed)

let test_login_logout () =
  let app = app () in
  let _ = setup app in
  let wrong = post app "/api/login" (credentials ~password:"wrong password" ()) in
  Alcotest.check status "wrong password" `Unauthorized (Dream.status wrong);
  let unknown = post app "/api/login" (credentials ~username:"nobody" ()) in
  Alcotest.check status "unknown user" `Unauthorized (Dream.status unknown);
  Alcotest.(check string)
    "same message for unknown user and wrong password"
    (body wrong) (body unknown);
  let ok = post app "/api/login" (credentials ()) in
  Alcotest.check status "login" `OK (Dream.status ok);
  let cookie = session_cookie ok in
  Alcotest.check status "me after login" `OK
    (Dream.status (get_as ~cookie app "/api/me"));
  let out = post ~cookie app "/api/logout" "{}" in
  Alcotest.check status "logout" `No_Content (Dream.status out);
  Alcotest.check status "old cookie is revoked" `Unauthorized
    (Dream.status (get_as ~cookie app "/api/me"))

let test_session_endpoint () =
  let app = app () in
  let session ?cookie () =
    let r = get_as ?cookie app "/api/session" in
    Alcotest.check status "always 200" `OK (Dream.status r);
    ( Yojson.Safe.Util.(member "user" (json_body r)),
      Yojson.Safe.Util.(to_bool (member "setup_needed" (json_body r))) )
  in
  let user, needed = session () in
  Alcotest.(check bool) "fresh: no user" true (user = `Null);
  Alcotest.(check bool) "fresh: setup needed" true needed;
  let cookie = setup app in
  let user, needed = session () in
  Alcotest.(check bool) "signed out: no user" true (user = `Null);
  Alcotest.(check bool) "signed out: setup done" false needed;
  let user, _ = session ~cookie:(Some cookie) () in
  Alcotest.(check string)
    "signed in: user" "admin"
    Yojson.Safe.Util.(to_string (member "username" user))

let test_me_requires_session () =
  let app = app () in
  Alcotest.check status "no cookie" `Unauthorized
    (Dream.status (get_as app "/api/me"));
  Alcotest.check status "garbage cookie" `Unauthorized
    (Dream.status (get_as ~cookie:(Some "lm_session=garbage") app "/api/me"))

let test_secrets_are_hashed () =
  let app, path = app_with_db () in
  let cookie = setup app in
  let token =
    String.sub cookie (String.index cookie '=' + 1)
      (String.length cookie - String.index cookie '=' - 1)
  in
  let open Caqti_request.Infix in
  let q_hash = (Caqti_type.unit ->! Caqti_type.string) "SELECT password_hash FROM users" in
  let q_tokens =
    (Caqti_type.unit ->* Caqti_type.string) "SELECT token_hash FROM sessions"
  in
  let password_hash, tokens =
    Lwt_main.run
      (Db.with_connection path (fun (module C : Caqti_lwt.CONNECTION) ->
           let open Lwt.Syntax in
           let* h = Db.or_fail (C.find q_hash ()) in
           let* t = Db.or_fail (C.collect_list q_tokens ()) in
           Lwt.return (h, t)))
  in
  Alcotest.(check bool) "bcrypt hash" true (String.starts_with ~prefix:"$2" password_hash);
  Alcotest.(check bool)
    "cookie value isn't stored" false
    (List.exists (fun t -> String.equal t token) tokens || String.length token = 0)

let test_login_throttling () =
  Throttle.clear ();
  let now = ref 1_000_000. in
  Throttle.clock := (fun () -> !now);
  Fun.protect
    ~finally:(fun () ->
      Throttle.clock := Unix.gettimeofday;
      Throttle.clear ())
    (fun () ->
      let app = app () in
      let _ = setup app in
      for i = 1 to Throttle.max_failures do
        let r = post app "/api/login" (credentials ~password:"wrong password" ()) in
        Alcotest.check status (Printf.sprintf "failure %d" i) `Unauthorized
          (Dream.status r)
      done;
      let locked = post app "/api/login" (credentials ()) in
      Alcotest.check status "locked out, even with the right password"
        `Too_Many_Requests (Dream.status locked);
      Alcotest.(check bool)
        "Retry-After" true
        (Option.is_some (header locked "Retry-After"));
      now := !now +. Throttle.window +. 1.;
      let ok = post app "/api/login" (credentials ()) in
      Alcotest.check status "allowed again after the window" `OK (Dream.status ok))

let test_post_requires_json () =
  let app = app () in
  let r =
    post ~content_type:"application/x-www-form-urlencoded" app "/api/login"
      "username=admin&password=x"
  in
  Alcotest.check status "form post refused" `Unsupported_Media_Type (Dream.status r);
  let r = post ~content_type:"text/plain" app "/api/setup" (credentials ()) in
  Alcotest.check status "text/plain refused" `Unsupported_Media_Type (Dream.status r);
  let needed = member [ "needed" ] (get app "/api/setup") in
  Alcotest.(check bool) "no account was created" true (Yojson.Safe.Util.to_bool needed)

let test_session_cookie_flags () =
  let app = app () in
  let response = post app "/api/setup" (credentials ()) in
  let set_cookie =
    Dream.headers response "Set-Cookie"
    |> List.find (fun h ->
           try
             ignore (Str.search_forward (Str.regexp_string Auth.cookie_name) h 0);
             true
           with Not_found -> false)
    |> String.lowercase_ascii
  in
  let has s =
    try
      ignore (Str.search_forward (Str.regexp_string s) set_cookie 0);
      true
    with Not_found -> false
  in
  Alcotest.(check bool) "HttpOnly" true (has "httponly");
  Alcotest.(check bool) "SameSite=Lax" true (has "samesite=lax")

let () =
  Alcotest.run "library-manager"
    [
      ( "migrations",
        [
          Alcotest.test_case "apply" `Quick test_migrations_apply;
          Alcotest.test_case "idempotent" `Quick test_migrations_idempotent;
        ] );
      ( "http",
        [
          Alcotest.test_case "health" `Quick test_health;
          Alcotest.test_case "unknown api route" `Quick test_unknown_api_is_json_404;
          Alcotest.test_case "assets" `Quick test_serves_assets;
          Alcotest.test_case "spa fallback" `Quick test_spa_fallback;
          Alcotest.test_case "missing file" `Quick test_missing_file_is_404;
          Alcotest.test_case "path traversal" `Quick test_path_traversal_rejected;
          Alcotest.test_case "etag" `Quick test_etag_revalidation;
          Alcotest.test_case "head requests" `Quick test_head_requests;
          Alcotest.test_case "security headers" `Quick test_security_headers;
        ] );
      ( "accounts",
        [
          Alcotest.test_case "first-run setup" `Quick test_setup_flow;
          Alcotest.test_case "setup validation" `Quick test_setup_validation;
          Alcotest.test_case "login and logout" `Quick test_login_logout;
          Alcotest.test_case "me requires a session" `Quick test_me_requires_session;
          Alcotest.test_case "session endpoint" `Quick test_session_endpoint;
          Alcotest.test_case "secrets are hashed" `Quick test_secrets_are_hashed;
          Alcotest.test_case "login throttling" `Quick test_login_throttling;
          Alcotest.test_case "POST requires JSON" `Quick test_post_requires_json;
          Alcotest.test_case "session cookie flags" `Quick test_session_cookie_flags;
        ] );
      ("naming", Test_naming.tests);
      ("epub", Test_epub.tests);
      ("library", Test_library.tests);
      ("lookup", Test_lookup.tests);
      ("catalogue_api", Test_catalogue_api.tests);
    ]
