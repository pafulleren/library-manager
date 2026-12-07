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

let app () =
  let database_path = temp_db () in
  Lwt_main.run (Db.with_connection database_path Migrations.run) |> ignore;
  Web.app ~assets ~secret:"test-secret-test-secret-test-sec" ~database_path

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
    ]
