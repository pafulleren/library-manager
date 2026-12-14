open Library_manager

let ok_resp ?(headers = []) body =
  Lwt.return (Ok { Lookup.status = 200; headers; body })

let test_normalise_isbn () =
  Alcotest.(check (option string)) "isbn-13 with dashes" (Some "9780441172719")
    (Lookup.normalise_isbn "978-0-441-17271-9");
  Alcotest.(check (option string)) "isbn-10 with x" (Some "044117271X")
    (Lookup.normalise_isbn "0-441-17271-x");
  Alcotest.(check (option string)) "non-isbn title" None (Lookup.normalise_isbn "Dune");
  Alcotest.(check (option string)) "bad 13-digit" None (Lookup.normalise_isbn "1234567890123")

let test_hardcover_isbn_and_series () =
  let seen_auth = ref "" in
  let fetcher : Lookup.fetcher =
    {
      get = (fun ~headers:_ _ -> Lwt.return (Error "unexpected get"));
      post_json =
        (fun ~headers ~body:_ url ->
          Alcotest.(check string) "endpoint" Lookup.hardcover_endpoint url;
          seen_auth := Option.value (List.assoc_opt "Authorization" headers) ~default:"";
          ok_resp
            {|{"data":{"editions":[{"title":"Dune","subtitle":null,"pages":688,"release_date":"1965-08-01","isbn_13":"9780441172719","isbn_10":"0441172717","publisher":{"name":"Ace"},"language":{"code2":"en"},"image":{"url":"https://assets.hardcover.app/dune.jpg"},"book":{"title":"Dune","subtitle":null,"description":"Desert planet.","pages":688,"release_date":"1965-08-01","cached_contributors":[{"author":{"name":"Frank Herbert"},"contribution":null}],"image":{"url":"https://assets.hardcover.app/dune-work.jpg"},"book_series":[{"position":1,"series":{"name":"Dune Chronicles"}}]}}]}}|});
    }
  in
  let res =
    Lwt_main.run (Lookup.lookup ~fetcher ~hardcover_token:(Some "hc_pat_abc") "978-0-441-17271-9")
  in
  Alcotest.(check string) "bearer prefix added" "Bearer hc_pat_abc" !seen_auth;
  match res with
  | Error e -> Alcotest.fail e
  | Ok r ->
      Alcotest.(check string) "provider" "hardcover" r.provider;
      Alcotest.(check int) "1 result" 1 (List.length r.results);
      let c = List.hd r.results in
      Alcotest.(check string) "title" "Dune" c.title;
      Alcotest.(check (list string)) "authors" [ "Frank Herbert" ] c.authors;
      Alcotest.(check (option string)) "series" (Some "Dune Chronicles") c.series;
      Alcotest.(check (option (float 0.))) "series_index" (Some 1.) c.series_index;
      Alcotest.(check (option int)) "pages" (Some 688) c.page_count;
      Alcotest.(check (option string)) "cover" (Some "https://assets.hardcover.app/dune.jpg")
        c.cover_url

let test_openlibrary_isbn_and_fallback () =
  let fetcher : Lookup.fetcher =
    {
      post_json =
        (fun ~headers:_ ~body:_ _ ->
          Lwt.return (Ok { Lookup.status = 401; headers = []; body = "{}" }));
      get =
        (fun ~headers:_ url ->
          if url = "https://openlibrary.org/isbn/9780441172719.json" then
            ok_resp
              {|{"title":"Dune","publishers":["Ace"],"publish_date":"1990","number_of_pages":535,"isbn_13":["9780441172719"],"languages":[{"key":"/languages/eng"}],"covers":[12345],"works":[{"key":"/works/OL1W"}],"authors":[{"key":"/authors/OL1A"}]}|}
          else if url = "https://openlibrary.org/works/OL1W.json" then
            ok_resp {|{"description":{"value":"Arrakis story."}}|}
          else if url = "https://openlibrary.org/authors/OL1A.json" then
            ok_resp {|{"name":"Frank Herbert"}|}
          else Lwt.return (Error ("unexpected url: " ^ url)));
    }
  in
  (* Hardcover 401 -> falls back to Open Library with warning *)
  let res =
    Lwt_main.run (Lookup.lookup ~fetcher ~hardcover_token:(Some "bad_token") "9780441172719")
  in
  match res with
  | Error e -> Alcotest.fail e
  | Ok r ->
      Alcotest.(check string) "provider" "openlibrary" r.provider;
      Alcotest.(check bool) "warning set" true (Option.is_some r.warning);
      Alcotest.(check int) "1 result" 1 (List.length r.results);
      let c = List.hd r.results in
      Alcotest.(check string) "title" "Dune" c.title;
      Alcotest.(check (list string)) "authors" [ "Frank Herbert" ] c.authors;
      Alcotest.(check (option string)) "description" (Some "Arrakis story.") c.description;
      Alcotest.(check (option string)) "language" (Some "en") c.language;
      Alcotest.(check (option string)) "cover"
        (Some "https://covers.openlibrary.org/b/id/12345-L.jpg") c.cover_url

let test_openlibrary_search () =
  let fetcher : Lookup.fetcher =
    {
      post_json = (fun ~headers:_ ~body:_ _ -> Lwt.return (Error "unexpected post"));
      get =
        (fun ~headers:_ _ ->
          ok_resp
            {|{"docs":[{"title":"The Left Hand of Darkness","author_name":["Ursula K. Le Guin"],"first_publish_year":1969,"isbn":["9780441478125"],"publisher":["Ace"],"number_of_pages_median":304,"cover_i":999,"language":["eng"]}]}|});
    }
  in
  let res = Lwt_main.run (Lookup.lookup ~fetcher ~hardcover_token:None "Left Hand of Darkness") in
  match res with
  | Error e -> Alcotest.fail e
  | Ok r ->
      Alcotest.(check string) "provider" "openlibrary" r.provider;
      Alcotest.(check int) "1 result" 1 (List.length r.results);
      let c = List.hd r.results in
      Alcotest.(check string) "title" "The Left Hand of Darkness" c.title;
      Alcotest.(check (list string)) "authors" [ "Ursula K. Le Guin" ] c.authors;
      Alcotest.(check (option string)) "published" (Some "1969") c.published

let test_cover_ssrf_and_download () =
  Alcotest.(check bool) "allows hardcover" true
    (Lookup.is_allowed_cover_url "https://assets.hardcover.app/books/1.jpg");
  Alcotest.(check bool) "allows openlibrary" true
    (Lookup.is_allowed_cover_url "https://covers.openlibrary.org/b/id/123-L.jpg");
  Alcotest.(check bool) "rejects http" false
    (Lookup.is_allowed_cover_url "http://covers.openlibrary.org/b/id/123-L.jpg");
  Alcotest.(check bool) "rejects localhost" false
    (Lookup.is_allowed_cover_url "https://127.0.0.1/secret.png");
  Alcotest.(check bool) "rejects arbitrary host" false
    (Lookup.is_allowed_cover_url "https://evil.example.com/cover.jpg");

  let png_bytes = "\x89PNG\r\n\x1a\nfake-png-body" in
  let fetcher : Lookup.fetcher =
    {
      post_json = (fun ~headers:_ ~body:_ _ -> Lwt.return (Error "unexpected"));
      get = (fun ~headers:_ _ -> ok_resp ~headers:[ ("content-type", "image/png") ] png_bytes);
    }
  in
  let cov =
    Lwt_main.run (Lookup.download_cover ~fetcher "https://assets.hardcover.app/cover.png")
  in
  Alcotest.(check (option (pair string string))) "downloaded png" (Some (".png", png_bytes)) cov;
  let blocked = Lwt_main.run (Lookup.download_cover ~fetcher "https://127.0.0.1/cover.png") in
  Alcotest.(check (option (pair string string))) "blocked url" None blocked

let test_hardcover_search () =
  let seen_body = ref "" in
  let fetcher : Lookup.fetcher =
    {
      get = (fun ~headers:_ _ -> Lwt.return (Error "unexpected get"));
      post_json =
        (fun ~headers:_ ~body _ ->
          seen_body := body;
          ok_resp
            {|{"data":{"search":{"results":{"hits":[{"document":{"title":"Oathbringer","author_names":["Brandon Sanderson"],"description":"Book three.","release_year":2017,"pages":1243,"isbns":["9780765326379"],"image":{"url":"https://assets.hardcover.app/oath.jpg"},"featured_series":{"position":3,"series":{"name":"The Stormlight Archive"}}}}]}}}}|});
    }
  in
  let res = Lwt_main.run (Lookup.lookup ~fetcher ~hardcover_token:(Some "hc_pat_abc") "Oathbringer") in
  Alcotest.(check bool) "uses search query, not _ilike" false
    (try
       ignore (Str.search_forward (Str.regexp_string "_ilike") !seen_body 0);
       true
     with Not_found -> false);
  match res with
  | Error e -> Alcotest.fail e
  | Ok r ->
      Alcotest.(check string) "provider" "hardcover" r.provider;
      Alcotest.(check int) "1 result" 1 (List.length r.results);
      let c = List.hd r.results in
      Alcotest.(check string) "title" "Oathbringer" c.title;
      Alcotest.(check (list string)) "authors" [ "Brandon Sanderson" ] c.authors;
      Alcotest.(check (option string)) "series" (Some "The Stormlight Archive") c.series;
      Alcotest.(check (option (float 0.))) "series_index" (Some 3.) c.series_index;
      Alcotest.(check (option string)) "isbn13" (Some "9780765326379") c.isbn13

let tests =
  [
    Alcotest.test_case "normalise ISBN" `Quick test_normalise_isbn;
    Alcotest.test_case "Hardcover ISBN and series" `Quick test_hardcover_isbn_and_series;
    Alcotest.test_case "Hardcover search" `Quick test_hardcover_search;
    Alcotest.test_case "Open Library ISBN and fallback" `Quick test_openlibrary_isbn_and_fallback;
    Alcotest.test_case "Open Library search" `Quick test_openlibrary_search;
    Alcotest.test_case "cover SSRF allowlist and download" `Quick test_cover_ssrf_and_download;
  ]
