(* HTTP tests for the catalogue, browsing, scan, upload, events and naming APIs. *)

open Library_manager

let status =
  Alcotest.testable
    (fun fmt s -> Format.pp_print_string fmt (Dream.status_to_string s))
    ( = )

let body r = Lwt_main.run (Dream.body r)
let json_body r = Yojson.Safe.from_string (body r)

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

type api_env = {
  env : Test_library.env;
  app : Dream.handler;
  cookie : string;
}

let with_api_env f =
  Test_library.with_env @@ fun env ->
  let app =
    Web.app ~library_dir:env.library_dir ~covers_dir:env.covers_dir
      ~assets:(fun _ -> None)
      ~secret:"test-secret-test-secret-test-sec"
      ~database_path:env.db_path
  in
  let setup_resp =
    Dream.test app
      (Dream.request ~method_:`POST ~target:"/api/setup"
         ~headers:[ ("Content-Type", "application/json") ]
         {|{"username":"admin","password":"correct horse"}|})
  in
  let cookie = Option.get (session_cookie setup_resp) in
  f { env; app; cookie }

let req ?(headers = []) ?(auth = true) ~method_ t target payload =
  let h =
    (if auth then [ ("Cookie", t.cookie) ] else [])
    @ (if payload <> "" && not (List.mem_assoc "Content-Type" headers) then
         [ ("Content-Type", "application/json") ]
       else [])
    @ headers
  in
  Dream.test t.app (Dream.request ~method_ ~target ~headers:h payload)

let get ?auth ?headers t target = req ?auth ?headers ~method_:`GET t target ""
let post ?auth ?headers t target payload = req ?auth ?headers ~method_:`POST t target payload
let patch ?auth ?headers t target payload = req ?auth ?headers ~method_:`PATCH t target payload
let put ?auth ?headers t target payload = req ?auth ?headers ~method_:`PUT t target payload
let delete ?auth ?headers t target = req ?auth ?headers ~method_:`DELETE t target ""

(* Tests ------------------------------------------------------------------ *)

let test_requires_auth () =
  with_api_env @@ fun t ->
  List.iter
    (fun target ->
      let r = get ~auth:false t target in
      Alcotest.check status (target ^ " 401") `Unauthorized (Dream.status r))
    [ "/api/books"; "/api/dashboard"; "/api/authors"; "/api/library/scan"; "/api/settings/naming" ];
  let r_up = post ~auth:false t "/api/books/upload" "" in
  Alcotest.check status "upload 401" `Unauthorized (Dream.status r_up)

let test_scan_browse_and_search () =
  with_api_env @@ fun t ->
  let epub1 =
    Test_library.make_epub ~uid:"u1" ~author:"James S. A. Corey" "Leviathan Wakes"
  in
  let epub2 =
    Test_library.make_epub ~uid:"u2" ~author:"Frank Herbert" ~series:(Some "Dune") "Dune"
  in
  Test_library.write_file
    (Filename.concat t.env.library_dir "Corey/The Expanse/01 - Leviathan Wakes.epub")
    epub1;
  Test_library.write_file
    (Filename.concat t.env.library_dir "Herbert/Dune/01 - Dune.epub")
    epub2;
  Test_library.mkdir_p (Filename.concat t.env.library_dir "Sci-Fi");
  Unix.symlink "../Corey/The Expanse"
    (Filename.concat t.env.library_dir "Sci-Fi/The Expanse");

  let r_scan = post t "/api/library/scan" "{}" in
  Alcotest.check status "scan 200" `OK (Dream.status r_scan);
  let open Yojson.Safe.Util in
  let j = json_body r_scan in
  Alcotest.(check bool) "not skipped" false (j |> member "skipped" |> to_bool);
  Alcotest.(check int) "added 2" 2 (j |> member "report" |> member "added" |> to_int);

  (* Books search & collection filter *)
  let j_q = json_body (get t "/api/books?q=leviathan") in
  Alcotest.(check int) "search total 1" 1 (j_q |> member "total" |> to_int);
  let j_col = json_body (get t "/api/books?collection=Sci-Fi") in
  Alcotest.(check int) "collection filter 1" 1 (j_col |> member "total" |> to_int);

  (* Authors, series, collections *)
  let j_authors = json_body (get t "/api/authors") in
  Alcotest.(check int) "2 authors" 2 (j_authors |> member "authors" |> to_list |> List.length);
  let j_series = json_body (get t "/api/series") in
  Alcotest.(check int) "1 series (Dune)" 1 (j_series |> member "series" |> to_list |> List.length);
  let j_cols = json_body (get t "/api/collections") in
  Alcotest.(check int) "1 collection (Sci-Fi)" 1
    (j_cols |> member "collections" |> to_list |> List.length);

  (* Folders listing *)
  let j_root = json_body (get t "/api/folders") in
  Alcotest.(check int) "3 root folders" 3 (j_root |> member "folders" |> to_list |> List.length);
  let j_exp = json_body (get t "/api/folders?path=Corey/The%20Expanse") in
  Alcotest.(check int) "1 book in folder" 1 (j_exp |> member "books" |> to_list |> List.length);
  let r_bad = get t "/api/folders?path=../etc" in
  Alcotest.check status "rejects traversal" `Bad_Request (Dream.status r_bad);

  (* Dashboard shows missing_series for Leviathan Wakes *)
  let j_dash = json_body (get t "/api/dashboard") in
  let ms = j_dash |> member "needs_attention" |> member "missing_series" |> to_list in
  Alcotest.(check int) "1 book missing series" 1 (List.length ms)

let test_book_detail_edit_series_and_delete () =
  with_api_env @@ fun t ->
  let book_path = Filename.concat t.env.library_dir "Corey/The Expanse/03 - Abaddon's Gate.epub" in
  Test_library.write_file book_path (Test_library.make_epub ~uid:"u3" "Abaddon's Gate");
  ignore (post t "/api/library/scan" "{}");

  let open Yojson.Safe.Util in
  let books = json_body (get t "/api/books") |> member "books" |> to_list in
  let id = List.hd books |> member "id" |> to_int in

  (* Detail includes series_suggestion *)
  let d = json_body (get t (Printf.sprintf "/api/books/%d" id)) in
  Alcotest.(check string) "suggested series" "The Expanse"
    (d |> member "series_suggestion" |> member "series" |> to_string);
  Alcotest.(check (float 0.)) "suggested index" 3.
    (d |> member "series_suggestion" |> member "index" |> to_float);

  (* Accept folder suggestion *)
  let d2 = json_body (post t (Printf.sprintf "/api/books/%d/series/from-folder" id) "{}") in
  Alcotest.(check string) "series applied" "The Expanse" (d2 |> member "series" |> to_string);
  let overrides = d2 |> member "overrides" |> to_list |> List.map to_string in
  Alcotest.(check bool) "series in overrides" true (List.mem "series" overrides);

  (* PATCH metadata *)
  let d3 =
    json_body
      (patch t (Printf.sprintf "/api/books/%d" id)
         {|{"publisher":"Custom Press","authors":["Daniel Abraham","Ty Franck"]}|})
  in
  Alcotest.(check string) "publisher updated" "Custom Press" (d3 |> member "publisher" |> to_string);
  Alcotest.(check (list string)) "authors updated" [ "Daniel Abraham"; "Ty Franck" ]
    (d3 |> member "authors" |> to_list |> List.map to_string);

  (* Cover & ETag *)
  let r_cov = get t (Printf.sprintf "/api/books/%d/cover" id) in
  Alcotest.check status "cover 200" `OK (Dream.status r_cov);
  Alcotest.(check string) "cover bytes" "JPEGDATA" (body r_cov);
  let etag = Option.get (Dream.header r_cov "ETag") in
  let r_cov2 = get ~headers:[ ("If-None-Match", etag) ] t (Printf.sprintf "/api/books/%d/cover" id) in
  Alcotest.check status "cover 304" `Not_Modified (Dream.status r_cov2);

  (* Download file, then delete on disk -> 404 file_missing *)
  let file_id = d |> member "files" |> to_list |> List.hd |> member "id" |> to_int in
  let r_dl = get t (Printf.sprintf "/api/books/%d/files/%d" id file_id) in
  Alcotest.check status "download 200" `OK (Dream.status r_dl);
  Alcotest.(check (option string)) "epub mime" (Some "application/epub+zip")
    (Dream.header r_dl "Content-Type");
  Alcotest.(check (option string)) "accept-ranges bytes" (Some "bytes")
    (Dream.header r_dl "Accept-Ranges");
  let dl_body = body r_dl in

  (* HTTP Range request (206 Partial Content) + HEAD + 416 *)
  let r_head =
    Dream.test t.app
      (Dream.request ~method_:`HEAD
         ~target:(Printf.sprintf "/api/books/%d/files/%d" id file_id)
         ~headers:[ ("Cookie", t.cookie) ] "")
  in
  Alcotest.check status "HEAD 200" `OK (Dream.status r_head);
  Alcotest.(check (option string)) "HEAD content-length"
    (Some (string_of_int (String.length dl_body)))
    (Dream.header r_head "Content-Length");

  let r_range =
    get ~headers:[ ("Range", "bytes=0-3") ] t
      (Printf.sprintf "/api/books/%d/files/%d" id file_id)
  in
  Alcotest.check status "range 206" `Partial_Content (Dream.status r_range);
  Alcotest.(check string) "range 4 bytes" (String.sub dl_body 0 4) (body r_range);
  Alcotest.(check (option string)) "content-range"
    (Some (Printf.sprintf "bytes 0-3/%d" (String.length dl_body)))
    (Dream.header r_range "Content-Range");

  let r_oob =
    get ~headers:[ ("Range", "bytes=9999999-99999999") ] t
      (Printf.sprintf "/api/books/%d/files/%d" id file_id)
  in
  Alcotest.check status "out-of-bounds 416" `Range_Not_Satisfiable (Dream.status r_oob);

  (* Delete book from catalogue -> file untouched on disk, added to excluded *)
  let r_del = delete t (Printf.sprintf "/api/books/%d" id) in
  Alcotest.check status "delete 204" `No_Content (Dream.status r_del);
  Alcotest.(check bool) "file still on disk" true (Sys.file_exists book_path);
  let excl = json_body (get t "/api/library/excluded") |> member "excluded" |> to_list in
  Alcotest.(check int) "1 excluded" 1 (List.length excl);
  let sha = List.hd excl |> member "sha256" |> to_string in

  (* Rescan skips excluded; restoring allows re-import *)
  let r_skip = json_body (post t "/api/library/scan" "{}") in
  Alcotest.(check int) "skipped 1" 1
    (r_skip |> member "report" |> member "skipped_excluded" |> to_int);
  let r_rest = delete t (Printf.sprintf "/api/library/excluded/%s" sha) in
  Alcotest.check status "restore 204" `No_Content (Dream.status r_rest);
  let r_re = json_body (post t "/api/library/scan" "{}") in
  Alcotest.(check int) "re-imported 1" 1 (r_re |> member "report" |> member "added" |> to_int)

let test_upload_and_dedup () =
  with_api_env @@ fun t ->
  let epub = Test_library.make_epub ~uid:"up1" ~author:"Ursula K. Le Guin" "Earthsea" in
  let boundary = "----lmtestboundary" in
  let multipart_body =
    Printf.sprintf
      "--%s\r\nContent-Disposition: form-data; name=\"file\"; filename=\"earthsea.epub\"\r\nContent-Type: application/epub+zip\r\n\r\n%s\r\n--%s--\r\n"
      boundary epub boundary
  in
  let ct = "multipart/form-data; boundary=" ^ boundary in

  (* Without X-Requested-With -> 403 *)
  let r_no_hdr = post ~headers:[ ("Content-Type", ct) ] t "/api/books/upload" multipart_body in
  Alcotest.check status "requires X-Requested-With" `Forbidden (Dream.status r_no_hdr);

  (* Valid upload -> 201 *)
  let headers = [ ("Content-Type", ct); ("X-Requested-With", "library-manager") ] in
  let r_ok = post ~headers t "/api/books/upload" multipart_body in
  Alcotest.check status "upload 201" `Created (Dream.status r_ok);
  let open Yojson.Safe.Util in
  let j = json_body r_ok in
  let book_id = j |> member "id" |> to_int in
  Alcotest.(check string) "title" "Earthsea" (j |> member "title" |> to_string);
  let expected_path = Filename.concat t.env.library_dir "Ursula K. Le Guin/Earthsea.epub" in
  Alcotest.(check bool) "written to Author/Title.epub" true (Sys.file_exists expected_path);

  (* Uploading same file again -> 409 already_in_library with book_id *)
  let r_dup = post ~headers t "/api/books/upload" multipart_body in
  Alcotest.check status "duplicate 409" `Conflict (Dream.status r_dup);
  let j_dup = json_body r_dup in
  Alcotest.(check int) "returns existing book_id" book_id (j_dup |> member "book_id" |> to_int)

let test_events_and_naming_settings () =
  with_api_env @@ fun t ->
  Test_library.write_file
    (Filename.concat t.env.library_dir "Author/Series/Title [4].epub")
    (Test_library.make_epub ~uid:"ev1" "Title");
  ignore (post t "/api/library/scan" "{}");

  let open Yojson.Safe.Util in
  let j_ev = json_body (get t "/api/events?unseen=1") in
  Alcotest.(check bool) "has unseen events" true ((j_ev |> member "unseen_count" |> to_int) >= 1);
  let r_seen = post t "/api/events/seen" "{}" in
  Alcotest.check status "seen 204" `No_Content (Dream.status r_seen);
  let j_ev2 = json_body (get t "/api/events?unseen=1") in
  Alcotest.(check int) "0 unseen after mark" 0 (j_ev2 |> member "unseen_count" |> to_int);

  (* Naming settings: invalid pattern -> 422 with list/index/position *)
  let r_bad =
    put t "/api/settings/naming"
      {|{"folder_patterns":["{series}"],"file_patterns":["{index"]}|}
  in
  Alcotest.(check int) "invalid pattern 422" 422 (Dream.status_to_int (Dream.status r_bad));
  let j_bad = json_body r_bad in
  Alcotest.(check string) "bad list" "file_patterns" (j_bad |> member "list" |> to_string);
  Alcotest.(check int) "bad index" 0 (j_bad |> member "index" |> to_int);

  (* Preview with custom pattern matches Title [4] *)
  let j_prev =
    json_body
      (post t "/api/settings/naming/preview"
         {|{"folder_patterns":["{series}"],"file_patterns":["{title} [{index}]"]}|})
  in
  Alcotest.(check int) "matched 1" 1 (j_prev |> member "matched" |> to_int);
  let sample = j_prev |> member "samples" |> to_list |> List.hd in
  Alcotest.(check (float 0.)) "sample index 4" 4.
    (sample |> member "suggestion" |> member "index" |> to_float);

  (* Save custom pattern and bulk apply *)
  let r_save =
    put t "/api/settings/naming"
      {|{"folder_patterns":["{series}"],"file_patterns":["{title} [{index}]"]}|}
  in
  Alcotest.check status "save 200" `OK (Dream.status r_save);
  let j_bulk = json_body (post t "/api/series/from-folders" "{}") in
  Alcotest.(check int) "bulk updated 1" 1 (j_bulk |> member "updated" |> to_int);

  (* Library settings: genres_dir *)
  let j_lib0 = json_body (get t "/api/settings/library") in
  Alcotest.(check string) "default genres_dir empty" "" (j_lib0 |> member "genres_dir" |> to_string);
  let r_lib_bad = put t "/api/settings/library" {|{"genres_dir":"../outside"}|} in
  Alcotest.(check int) "traversal rejected 422" 422 (Dream.status_to_int (Dream.status r_lib_bad));
  let r_lib_abs = put t "/api/settings/library" {|{"genres_dir":"/etc"}|} in
  Alcotest.(check int) "absolute rejected 422" 422 (Dream.status_to_int (Dream.status r_lib_abs));
  let r_lib_ok = put t "/api/settings/library" {|{"genres_dir":"Genres/"}|} in
  Alcotest.check status "save genres_dir 200" `OK (Dream.status r_lib_ok);
  Alcotest.(check string) "normalised genres_dir" "Genres"
    (json_body r_lib_ok |> member "genres_dir" |> to_string);
  let j_lib1 = json_body (get t "/api/settings/library") in
  Alcotest.(check string) "persisted genres_dir" "Genres" (j_lib1 |> member "genres_dir" |> to_string);
  Alcotest.(check bool) "hardcover initially false" false
    (j_lib1 |> member "hardcover_configured" |> to_bool);

  (* Hardcover token: write-only, never echoed, preserved when updating genres_dir *)
  let r_tok = put t "/api/settings/library" {|{"hardcover_token":"secret_token_123"}|} in
  Alcotest.check status "save token 200" `OK (Dream.status r_tok);
  let tok_body = body r_tok in
  Alcotest.(check bool) "token not echoed" false (String.contains tok_body '3' && String.length tok_body > 0 && (try ignore (Str.search_forward (Str.regexp_string "secret_token_123") tok_body 0); true with Not_found -> false));
  let j_tok = Yojson.Safe.from_string tok_body in
  Alcotest.(check bool) "hardcover configured" true (j_tok |> member "hardcover_configured" |> to_bool);
  Alcotest.(check string) "hardcover source settings" "settings"
    (j_tok |> member "hardcover_source" |> to_string);
  let j_after_genres =
    json_body (put t "/api/settings/library" {|{"genres_dir":"MyGenres"}|})
  in
  Alcotest.(check bool) "token preserved on genres update" true
    (j_after_genres |> member "hardcover_configured" |> to_bool);

  (* Create metadata-only book and enrich it *)
  let r_create =
    post t "/api/books"
      {|{"title":"Dune","authors":["Frank Herbert"],"series":"Dune Chronicles","series_index":1,"isbn13":"9780441172719","source":"hardcover"}|}
  in
  Alcotest.check status "create 201" `Created (Dream.status r_create);
  let j_created = json_body r_create in
  let new_id = j_created |> member "id" |> to_int in
  Alcotest.(check string) "created title" "Dune" (j_created |> member "title" |> to_string);
  Alcotest.(check (list string)) "created files empty" []
    (j_created |> member "files" |> to_list |> List.map to_string);

  let r_enrich =
    post t (Printf.sprintf "/api/books/%d/enrich" new_id)
      {|{"title":"Dune (Deluxe)","authors":["Frank Herbert"],"description":"Expanded blurb.","page_count":688,"source":"hardcover"}|}
  in
  Alcotest.check status "enrich 200" `OK (Dream.status r_enrich);
  let j_enriched = json_body r_enrich in
  Alcotest.(check string) "enriched title" "Dune (Deluxe)"
    (j_enriched |> member "title" |> to_string);
  Alcotest.(check string) "enriched description" "Expanded blurb."
    (j_enriched |> member "description" |> to_string);
  Alcotest.(check int) "enriched pages" 688 (j_enriched |> member "page_count" |> to_int);

  (* Reading progress + Continue reading on dashboard *)
  let j_p0 = json_body (get t (Printf.sprintf "/api/books/%d/progress" new_id)) in
  Alcotest.(check bool) "initial progress null" true (j_p0 |> member "progress" = `Null);
  let r_p1 =
    put t (Printf.sprintf "/api/books/%d/progress" new_id)
      {|{"cfi":"epubcfi(/6/4!/4/2/1:0)","fraction":0.35,"chapter":"Chapter 3"}|}
  in
  Alcotest.check status "save progress 200" `OK (Dream.status r_p1);
  let j_p1 = json_body r_p1 |> member "progress" in
  Alcotest.(check string) "cfi saved" "epubcfi(/6/4!/4/2/1:0)" (j_p1 |> member "cfi" |> to_string);
  Alcotest.(check string) "chapter saved" "Chapter 3" (j_p1 |> member "chapter" |> to_string);
  let j_dash = json_body (get t "/api/dashboard") in
  let cr = j_dash |> member "continue_reading" |> to_list in
  Alcotest.(check int) "1 book in continue_reading" 1 (List.length cr);
  Alcotest.(check int) "continue_reading book id" new_id
    (List.hd cr |> member "book" |> member "id" |> to_int);
  (* Finishing book (>= 0.99) removes it from continue_reading *)
  ignore
    (put t (Printf.sprintf "/api/books/%d/progress" new_id)
       {|{"cfi":"epubcfi(/6/99!/4/2)","fraction":1.0}|});
  let cr2 = json_body (get t "/api/dashboard") |> member "continue_reading" |> to_list in
  Alcotest.(check int) "finished book leaves continue_reading" 0 (List.length cr2);

  (* Online backup export contains library.db without active sessions *)
  let r_bak = get t "/api/backup" in
  Alcotest.check status "backup 200" `OK (Dream.status r_bak);
  Alcotest.(check (option string)) "backup mime" (Some "application/zip")
    (Dream.header r_bak "Content-Type");
  let zip =
    match Zipc.of_binary_string (body r_bak) with
    | Ok z -> z
    | Error e -> Alcotest.fail ("invalid backup zip: " ^ e)
  in
  let db_member =
    match Zipc.find "library.db" zip with
    | Some m -> m
    | None -> Alcotest.fail "library.db missing from backup"
  in
  let db_bytes =
    match Zipc.Member.kind db_member with
    | Zipc.Member.File f -> (
        match Zipc.File.to_binary_string f with
        | Ok s -> s
        | Error e -> Alcotest.fail e)
    | _ -> Alcotest.fail "library.db is not a file"
  in
  Alcotest.(check bool) "sqlite header" true
    (String.starts_with ~prefix:"SQLite format 3\000" db_bytes)

let tests =
  [
    Alcotest.test_case "requires auth" `Quick test_requires_auth;
    Alcotest.test_case "scan, browse and search" `Quick test_scan_browse_and_search;
    Alcotest.test_case "detail, edit, series, cover, download, delete" `Quick
      test_book_detail_edit_series_and_delete;
    Alcotest.test_case "upload and dedup" `Quick test_upload_and_dedup;
    Alcotest.test_case "events and naming settings" `Quick test_events_and_naming_settings;
  ]
