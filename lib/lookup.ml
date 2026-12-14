(* External metadata lookup: Hardcover (GraphQL) primary + Open Library fallback.

   Network I/O is abstracted behind [fetcher] so tests run deterministically
   without hitting external services. *)

open Lwt.Syntax

type candidate = {
  title : string;
  subtitle : string option;
  authors : string list;
  description : string option;
  publisher : string option;
  published : string option;
  language : string option;
  isbn13 : string option;
  page_count : int option;
  series : string option;
  series_index : float option;
  cover_url : string option;
  source : string;
}

type lookup_result = {
  results : candidate list;
  provider : string;
  warning : string option;
}

type http_response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type fetcher = {
  get : headers:(string * string) list -> string -> (http_response, string) result Lwt.t;
  post_json :
    headers:(string * string) list -> body:string -> string -> (http_response, string) result Lwt.t;
}

(* Helpers ---------------------------------------------------------------- *)

let opt_nonempty = function
  | Some s ->
      let t = String.trim s in
      if t = "" then None else Some t
  | None -> None

let normalise_isbn raw =
  let b = Buffer.create 16 in
  String.iter
    (fun c ->
      match c with
      | '0' .. '9' -> Buffer.add_char b c
      | 'x' | 'X' -> Buffer.add_char b 'X'
      | _ -> ())
    raw;
  let s = Buffer.contents b in
  let n = String.length s in
  if n = 13 then
    let all_digits =
      String.for_all (function '0' .. '9' -> true | _ -> false) s
    in
    if all_digits && (String.starts_with ~prefix:"978" s || String.starts_with ~prefix:"979" s)
    then Some s
    else None
  else if n = 10 then
    let first9 =
      let ok = ref true in
      for i = 0 to 8 do
        if s.[i] < '0' || s.[i] > '9' then ok := false
      done;
      !ok
    in
    let last = s.[9] in
    if first9 && ((last >= '0' && last <= '9') || last = 'X') then Some s else None
  else None

let json_str = function `String s -> opt_nonempty (Some s) | _ -> None

let json_int = function
  | `Int i -> Some i
  | `Float f -> Some (int_of_float f)
  | _ -> None

let json_float = function
  | `Float f -> Some f
  | `Int i -> Some (float_of_int i)
  | _ -> None

let member_opt key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let first_some xs = List.find_map Fun.id xs

(* JSON serialization for API --------------------------------------------- *)

let opt_str_json = function Some s -> `String s | None -> `Null
let opt_int_json = function Some i -> `Int i | None -> `Null
let opt_float_json = function Some f -> `Float f | None -> `Null

let candidate_to_json (c : candidate) : Yojson.Safe.t =
  `Assoc
    [
      ("title", `String c.title);
      ("subtitle", opt_str_json c.subtitle);
      ("authors", `List (List.map (fun a -> `String a) c.authors));
      ("description", opt_str_json c.description);
      ("publisher", opt_str_json c.publisher);
      ("published", opt_str_json c.published);
      ("language", opt_str_json c.language);
      ("isbn13", opt_str_json c.isbn13);
      ("page_count", opt_int_json c.page_count);
      ("series", opt_str_json c.series);
      ("series_index", opt_float_json c.series_index);
      ("cover_url", opt_str_json c.cover_url);
      ("source", `String c.source);
    ]

let candidate_of_fields (fields : (string * Yojson.Safe.t) list) : (candidate, string) result =
  let get k = List.assoc_opt k fields in
  let opt_s k = Option.bind (get k) json_str in
  let opt_i k = Option.bind (get k) json_int in
  let opt_f k = Option.bind (get k) json_float in
  match opt_s "title" with
  | None -> Error "Title is required"
  | Some title ->
      let authors =
        match get "authors" with
        | Some (`List items) -> List.filter_map json_str items
        | _ -> []
      in
      Ok
        {
          title;
          subtitle = opt_s "subtitle";
          authors;
          description = opt_s "description";
          publisher = opt_s "publisher";
          published = opt_s "published";
          language = opt_s "language";
          isbn13 = opt_s "isbn13";
          page_count = opt_i "page_count";
          series = opt_s "series";
          series_index = opt_f "series_index";
          cover_url = opt_s "cover_url";
          source = Option.value (opt_s "source") ~default:"manual";
        }

(* Cohttp fetcher --------------------------------------------------------- *)

let user_agent = Printf.sprintf "%s/%s" App.name Version.v
let max_response_bytes = 10 * 1024 * 1024
let request_timeout_s = 15.0

let header_assoc hdrs =
  Cohttp.Header.to_list hdrs
  |> List.map (fun (k, v) -> (String.lowercase_ascii k, v))

let read_body_limited body =
  let stream = Cohttp_lwt.Body.to_stream body in
  let buf = Buffer.create 4096 in
  let rec loop () =
    let* chunk = Lwt_stream.get stream in
    match chunk with
    | None -> Lwt.return (Ok (Buffer.contents buf))
    | Some s ->
        if Buffer.length buf + String.length s > max_response_bytes then
          Lwt.return (Error "Response exceeded size limit")
        else (
          Buffer.add_string buf s;
          loop ())
  in
  loop ()

let with_timeout fn =
  Lwt.catch
    (fun () -> Lwt_unix.with_timeout request_timeout_s fn)
    (function
      | Lwt_unix.Timeout -> Lwt.return (Error "Request timed out")
      | exn -> Lwt.return (Error (Printexc.to_string exn)))

let rec cohttp_get ~redirects ~headers url =
  with_timeout (fun () ->
      let uri = Uri.of_string url in
      let hdrs =
        Cohttp.Header.of_list (("User-Agent", user_agent) :: headers)
      in
      let* resp, body = Cohttp_lwt_unix.Client.get ~headers:hdrs uri in
      let code = Cohttp.Code.code_of_status (Cohttp.Response.status resp) in
      let resp_headers = header_assoc (Cohttp.Response.headers resp) in
      if (code = 301 || code = 302 || code = 303 || code = 307 || code = 308) && redirects > 0 then
        let* () = Cohttp_lwt.Body.drain_body body in
        match List.assoc_opt "location" resp_headers with
        | Some loc ->
            let next_uri = Uri.resolve "" uri (Uri.of_string loc) in
            cohttp_get ~redirects:(redirects - 1) ~headers (Uri.to_string next_uri)
        | None -> Lwt.return (Ok { status = code; headers = resp_headers; body = "" })
      else
        let* body_res = read_body_limited body in
        match body_res with
        | Error e -> Lwt.return (Error e)
        | Ok body_str -> Lwt.return (Ok { status = code; headers = resp_headers; body = body_str }))

let cohttp_post_json ~headers ~body url =
  with_timeout (fun () ->
      let uri = Uri.of_string url in
      let hdrs =
        Cohttp.Header.of_list
          (("User-Agent", user_agent) :: ("Content-Type", "application/json") :: headers)
      in
      let* resp, resp_body =
        Cohttp_lwt_unix.Client.post ~headers:hdrs ~body:(Cohttp_lwt.Body.of_string body) uri
      in
      let code = Cohttp.Code.code_of_status (Cohttp.Response.status resp) in
      let resp_headers = header_assoc (Cohttp.Response.headers resp) in
      let* body_res = read_body_limited resp_body in
      match body_res with
      | Error e -> Lwt.return (Error e)
      | Ok body_str -> Lwt.return (Ok { status = code; headers = resp_headers; body = body_str }))

let default_fetcher : fetcher =
  {
    get = (fun ~headers url -> cohttp_get ~redirects:5 ~headers url);
    post_json = cohttp_post_json;
  }

(* Hardcover provider ----------------------------------------------------- *)

let hardcover_endpoint = "https://api.hardcover.app/v1/graphql"

let hardcover_auth_header token =
  let t = String.trim token in
  if String.length t >= 7 && String.lowercase_ascii (String.sub t 0 7) = "bearer " then t
  else "Bearer " ^ t

let hardcover_isbn_query =
  {|query LookupByIsbn($isbn: String!) {
  editions(where: { _or: [{ isbn_13: { _eq: $isbn } }, { isbn_10: { _eq: $isbn } }] }, limit: 5) {
    title
    subtitle
    pages
    release_date
    isbn_13
    isbn_10
    publisher { name }
    language { code2 }
    image { url }
    book {
      title
      subtitle
      description
      pages
      release_date
      cached_contributors
      image { url }
      book_series {
        position
        series { name }
      }
    }
  }
}|}

let hardcover_search_query =
  {|query SearchBooks($query: String!) {
  search(query: $query, query_type: "Book", per_page: 8, page: 1) {
    results
  }
}|}

let parse_hc_contributors json =
  let items = match json with Some (`List xs) -> xs | _ -> [] in
  let extract_name item =
    first_some
      [
        Option.bind (member_opt "author" item) (fun a -> Option.bind (member_opt "name" a) json_str);
        Option.bind (member_opt "name" item) json_str;
      ]
  in
  let primary =
    List.filter_map
      (fun item ->
        let role = Option.bind (member_opt "contribution" item) json_str in
        match role with
        | None | Some "Author" | Some "author" -> extract_name item
        | Some _ -> None)
      items
  in
  if primary <> [] then primary else List.filter_map extract_name items

let parse_hc_series book_json =
  match member_opt "book_series" book_json with
  | Some (`List (first :: _)) ->
      let name =
        Option.bind (member_opt "series" first) (fun s -> Option.bind (member_opt "name" s) json_str)
      in
      let pos = Option.bind (member_opt "position" first) json_float in
      (name, pos)
  | _ -> (None, None)

let hc_image_url obj =
  Option.bind (member_opt "image" obj) (fun img -> Option.bind (member_opt "url" img) json_str)

let hc_publisher_name obj =
  Option.bind (member_opt "publisher" obj) (fun p -> Option.bind (member_opt "name" p) json_str)

let hc_language_code obj =
  Option.bind (member_opt "language" obj) (fun l -> Option.bind (member_opt "code2" l) json_str)

let candidate_of_hc_edition ed =
  let book = Option.value (member_opt "book" ed) ~default:`Null in
  let title =
    first_some
      [
        Option.bind (member_opt "title" ed) json_str;
        Option.bind (member_opt "title" book) json_str;
      ]
  in
  match title with
  | None -> None
  | Some title ->
      let series, series_index = parse_hc_series book in
      let isbn13 =
        first_some
          [
            Option.bind (member_opt "isbn_13" ed) json_str;
            Option.bind (member_opt "isbn_10" ed) json_str;
          ]
      in
      Some
        {
          title;
          subtitle =
            first_some
              [
                Option.bind (member_opt "subtitle" ed) json_str;
                Option.bind (member_opt "subtitle" book) json_str;
              ];
          authors = parse_hc_contributors (member_opt "cached_contributors" book);
          description = Option.bind (member_opt "description" book) json_str;
          publisher = hc_publisher_name ed;
          published =
            first_some
              [
                Option.bind (member_opt "release_date" ed) json_str;
                Option.bind (member_opt "release_date" book) json_str;
              ];
          language = hc_language_code ed;
          isbn13;
          page_count =
            first_some
              [
                Option.bind (member_opt "pages" ed) json_int;
                Option.bind (member_opt "pages" book) json_int;
              ];
          series;
          series_index;
          cover_url = first_some [ hc_image_url ed; hc_image_url book ];
          source = "hardcover";
        }

let candidate_of_hc_search_doc doc =
  match Option.bind (member_opt "title" doc) json_str with
  | None -> None
  | Some title ->
      let authors =
        match member_opt "author_names" doc with
        | Some (`List xs) -> List.filter_map json_str xs
        | _ -> parse_hc_contributors (member_opt "contributions" doc)
      in
      let series, series_index =
        match member_opt "featured_series" doc with
        | Some (`Assoc _ as fs) ->
            let name =
              first_some
                [
                  Option.bind (member_opt "series" fs) (fun s ->
                      Option.bind (member_opt "name" s) json_str);
                  Option.bind (member_opt "series_name" fs) json_str;
                ]
            in
            let pos = Option.bind (member_opt "position" fs) json_float in
            (name, pos)
        | _ -> (
            match member_opt "series_names" doc with
            | Some (`List (first :: _)) -> (json_str first, None)
            | _ -> (None, None))
      in
      let isbn13 =
        match member_opt "isbns" doc with
        | Some (`List xs) ->
            let strs = List.filter_map json_str xs in
            first_some
              [
                List.find_opt (fun s -> String.length s = 13) strs;
                List.nth_opt strs 0;
              ]
        | _ -> None
      in
      let published =
        first_some
          [
            Option.bind (member_opt "release_date" doc) json_str;
            Option.map string_of_int (Option.bind (member_opt "release_year" doc) json_int);
          ]
      in
      let cover_url =
        first_some
          [
            hc_image_url doc;
            Option.bind (member_opt "image" doc) json_str;
          ]
      in
      Some
        {
          title;
          subtitle = Option.bind (member_opt "subtitle" doc) json_str;
          authors;
          description = Option.bind (member_opt "description" doc) json_str;
          publisher = None;
          published;
          language = None;
          isbn13;
          page_count = Option.bind (member_opt "pages" doc) json_int;
          series;
          series_index;
          cover_url;
          source = "hardcover";
        }

let parse_hc_search_results results_json =
  let parsed =
    match results_json with
    | `String s -> ( try Yojson.Safe.from_string s with _ -> `Null)
    | other -> other
  in
  let hits =
    match member_opt "hits" parsed with
    | Some (`List xs) -> xs
    | _ -> []
  in
  List.filter_map
    (fun hit ->
      match member_opt "document" hit with
      | Some doc -> candidate_of_hc_search_doc doc
      | None -> candidate_of_hc_search_doc hit)
    hits

let lookup_hardcover ~fetcher ~token ~query =
  let payload =
    match normalise_isbn query with
    | Some isbn ->
        `Assoc
          [
            ("query", `String hardcover_isbn_query);
            ("variables", `Assoc [ ("isbn", `String isbn) ]);
          ]
    | None ->
        `Assoc
          [
            ("query", `String hardcover_search_query);
            ("variables", `Assoc [ ("query", `String (String.trim query)) ]);
          ]
  in
  let headers = [ ("Authorization", hardcover_auth_header token) ] in
  let* resp =
    fetcher.post_json ~headers ~body:(Yojson.Safe.to_string payload) hardcover_endpoint
  in
  match resp with
  | Error msg -> Lwt.return (Error ("Hardcover request failed: " ^ msg))
  | Ok { status = 401 | 403; _ } ->
      Lwt.return (Error "Hardcover API token was rejected (check Settings)")
  | Ok { status = 429; _ } -> Lwt.return (Error "Hardcover rate limit reached")
  | Ok { status; _ } when status < 200 || status >= 300 ->
      Lwt.return (Error (Printf.sprintf "Hardcover returned HTTP %d" status))
  | Ok { body; _ } -> (
      match Yojson.Safe.from_string body with
      | exception _ -> Lwt.return (Error "Invalid JSON from Hardcover")
      | json -> (
          match member_opt "errors" json with
          | Some (`List (_ :: _)) ->
              Lwt.return (Error "Hardcover returned a GraphQL error")
          | _ -> (
              match member_opt "data" json with
              | Some data -> (
                  match member_opt "editions" data with
                  | Some (`List eds) ->
                      Lwt.return (Ok (List.filter_map candidate_of_hc_edition eds))
                  | _ -> (
                      match member_opt "search" data with
                      | Some search_obj -> (
                          match member_opt "results" search_obj with
                          | Some results_json ->
                              Lwt.return (Ok (parse_hc_search_results results_json))
                          | None -> Lwt.return (Ok []))
                      | None -> Lwt.return (Ok [])))
              | None -> Lwt.return (Ok []))))

(* Open Library provider -------------------------------------------------- *)

let ol_description json =
  match member_opt "description" json with
  | Some (`String s) -> opt_nonempty (Some s)
  | Some (`Assoc _ as obj) -> Option.bind (member_opt "value" obj) json_str
  | _ -> None

let ol_first_string_in_list key json =
  match member_opt key json with
  | Some (`List items) -> List.find_map json_str items
  | _ -> None

let ol_language_of_key s =
  let code = Filename.basename s in
  match code with
  | "eng" -> Some "en"
  | "fra" | "fre" -> Some "fr"
  | "deu" | "ger" -> Some "de"
  | "spa" -> Some "es"
  | "jpn" -> Some "ja"
  | "ita" -> Some "it"
  | "por" -> Some "pt"
  | "rus" -> Some "ru"
  | "zho" | "chi" -> Some "zh"
  | c when String.length c >= 2 -> Some c
  | _ -> None

let ol_fetch_json ~fetcher url =
  let* resp = fetcher.get ~headers:[] url in
  match resp with
  | Ok { status; body; _ } when status >= 200 && status < 300 -> (
      match Yojson.Safe.from_string body with
      | json -> Lwt.return (Some json)
      | exception _ -> Lwt.return None)
  | _ -> Lwt.return None

let lookup_ol_isbn ~fetcher isbn =
  let url = Printf.sprintf "https://openlibrary.org/isbn/%s.json" isbn in
  let* resp = fetcher.get ~headers:[] url in
  match resp with
  | Error msg -> Lwt.return (Error ("Open Library request failed: " ^ msg))
  | Ok { status = 404; _ } -> Lwt.return (Ok [])
  | Ok { status; _ } when status < 200 || status >= 300 ->
      Lwt.return (Error (Printf.sprintf "Open Library returned HTTP %d" status))
  | Ok { body; _ } -> (
      match Yojson.Safe.from_string body with
      | exception _ -> Lwt.return (Error "Invalid JSON from Open Library")
      | ed -> (
          match Option.bind (member_opt "title" ed) json_str with
          | None -> Lwt.return (Ok [])
          | Some title ->
              let work_key =
                match member_opt "works" ed with
                | Some (`List (w :: _)) -> Option.bind (member_opt "key" w) json_str
                | _ -> None
              in
              let* work =
                match work_key with
                | Some k -> ol_fetch_json ~fetcher ("https://openlibrary.org" ^ k ^ ".json")
                | None -> Lwt.return None
              in
              let author_keys =
                let from_ed =
                  match member_opt "authors" ed with
                  | Some (`List xs) ->
                      List.filter_map (fun a -> Option.bind (member_opt "key" a) json_str) xs
                  | _ -> []
                in
                if from_ed <> [] then from_ed
                else
                  match Option.bind work (member_opt "authors") with
                  | Some (`List xs) ->
                      List.filter_map
                        (fun a ->
                          Option.bind (member_opt "author" a) (fun inner ->
                              Option.bind (member_opt "key" inner) json_str))
                        xs
                  | _ -> []
              in
              let* authors =
                let keys = List.filteri (fun i _ -> i < 4) author_keys in
                Lwt_list.filter_map_s
                  (fun k ->
                    let+ aj = ol_fetch_json ~fetcher ("https://openlibrary.org" ^ k ^ ".json") in
                    Option.bind aj (fun j -> Option.bind (member_opt "name" j) json_str))
                  keys
              in
              let description =
                first_some [ ol_description ed; Option.bind work ol_description ]
              in
              let language =
                match member_opt "languages" ed with
                | Some (`List (l :: _)) ->
                    Option.bind (Option.bind (member_opt "key" l) json_str) ol_language_of_key
                | _ -> None
              in
              let cover_url =
                match member_opt "covers" ed with
                | Some (`List (first :: _)) -> (
                    match json_int first with
                    | Some id when id > 0 ->
                        Some (Printf.sprintf "https://covers.openlibrary.org/b/id/%d-L.jpg" id)
                    | _ ->
                        Some
                          (Printf.sprintf
                             "https://covers.openlibrary.org/b/isbn/%s-L.jpg?default=false" isbn))
                | _ ->
                    Some
                      (Printf.sprintf "https://covers.openlibrary.org/b/isbn/%s-L.jpg?default=false"
                         isbn)
              in
              let isbn13 =
                first_some
                  [
                    ol_first_string_in_list "isbn_13" ed;
                    ol_first_string_in_list "isbn_10" ed;
                    Some isbn;
                  ]
              in
              Lwt.return
                (Ok
                   [
                     {
                       title;
                       subtitle = Option.bind (member_opt "subtitle" ed) json_str;
                       authors;
                       description;
                       publisher = ol_first_string_in_list "publishers" ed;
                       published = Option.bind (member_opt "publish_date" ed) json_str;
                       language;
                       isbn13;
                       page_count = Option.bind (member_opt "number_of_pages" ed) json_int;
                       series = None;
                       series_index = None;
                       cover_url;
                       source = "openlibrary";
                     };
                   ])))

let lookup_ol_search ~fetcher query =
  let url =
    Printf.sprintf
      "https://openlibrary.org/search.json?q=%s&limit=8&fields=title,subtitle,author_name,first_publish_year,isbn,publisher,number_of_pages_median,cover_i,language"
      (Uri.pct_encode (String.trim query))
  in
  let* resp = fetcher.get ~headers:[] url in
  match resp with
  | Error msg -> Lwt.return (Error ("Open Library request failed: " ^ msg))
  | Ok { status; _ } when status < 200 || status >= 300 ->
      Lwt.return (Error (Printf.sprintf "Open Library returned HTTP %d" status))
  | Ok { body; _ } -> (
      match Yojson.Safe.from_string body with
      | exception _ -> Lwt.return (Error "Invalid JSON from Open Library")
      | json ->
          let docs =
            match member_opt "docs" json with Some (`List xs) -> xs | _ -> []
          in
          let to_cand doc =
            match Option.bind (member_opt "title" doc) json_str with
            | None -> None
            | Some title ->
                let authors =
                  match member_opt "author_name" doc with
                  | Some (`List xs) -> List.filter_map json_str xs
                  | _ -> []
                in
                let isbn13 =
                  match member_opt "isbn" doc with
                  | Some (`List xs) ->
                      let strs = List.filter_map json_str xs in
                      first_some
                        [
                          List.find_opt (fun s -> String.length s = 13) strs;
                          List.nth_opt strs 0;
                        ]
                  | _ -> None
                in
                let published =
                  Option.map string_of_int
                    (Option.bind (member_opt "first_publish_year" doc) json_int)
                in
                let cover_url =
                  Option.map
                    (fun id -> Printf.sprintf "https://covers.openlibrary.org/b/id/%d-L.jpg" id)
                    (Option.bind (member_opt "cover_i" doc) json_int)
                in
                let language =
                  Option.bind (ol_first_string_in_list "language" doc) ol_language_of_key
                in
                Some
                  {
                    title;
                    subtitle = Option.bind (member_opt "subtitle" doc) json_str;
                    authors;
                    description = None;
                    publisher = ol_first_string_in_list "publisher" doc;
                    published;
                    language;
                    isbn13;
                    page_count = Option.bind (member_opt "number_of_pages_median" doc) json_int;
                    series = None;
                    series_index = None;
                    cover_url;
                    source = "openlibrary";
                  }
          in
          Lwt.return (Ok (List.filter_map to_cand docs)))

let lookup_openlibrary ~fetcher ~query =
  match normalise_isbn query with
  | Some isbn -> lookup_ol_isbn ~fetcher isbn
  | None -> lookup_ol_search ~fetcher query

(* Combined lookup -------------------------------------------------------- *)

let lookup ?(fetcher = default_fetcher) ~hardcover_token query =
  let q = String.trim query in
  if q = "" then Lwt.return (Error "Enter an ISBN, title, or author to search")
  else
    match opt_nonempty hardcover_token with
    | None -> (
        let+ res = lookup_openlibrary ~fetcher ~query:q in
        match res with
        | Ok results -> Ok { results; provider = "openlibrary"; warning = None }
        | Error e -> Error e)
    | Some token -> (
        let* hc = lookup_hardcover ~fetcher ~token ~query:q in
        match hc with
        | Ok (_ :: _ as results) ->
            Lwt.return (Ok { results; provider = "hardcover"; warning = None })
        | Ok [] -> (
            let+ ol = lookup_openlibrary ~fetcher ~query:q in
            match ol with
            | Ok results -> Ok { results; provider = "openlibrary"; warning = None }
            | Error _ -> Ok { results = []; provider = "hardcover"; warning = None })
        | Error hc_err -> (
            let+ ol = lookup_openlibrary ~fetcher ~query:q in
            match ol with
            | Ok results ->
                Ok
                  {
                    results;
                    provider = "openlibrary";
                    warning = Some (hc_err ^ " — fell back to Open Library");
                  }
            | Error _ -> Error hc_err))

(* Cover download (SSRF-safe) --------------------------------------------- *)

let is_allowed_cover_url url =
  let uri = Uri.of_string url in
  match (Uri.scheme uri, Uri.host uri) with
  | Some "https", Some host ->
      let h = String.lowercase_ascii host in
      h = "assets.hardcover.app"
      || h = "hardcover.app"
      || h = "covers.openlibrary.org"
      || h = "archive.org"
      || String.ends_with ~suffix:".hardcover.app" h
      || String.ends_with ~suffix:".archive.org" h
  | _ -> false

let ext_of_cover ~content_type bytes =
  let ct = Option.value content_type ~default:"" |> String.lowercase_ascii in
  let has_prefix p =
    String.length bytes >= String.length p && String.sub bytes 0 (String.length p) = p
  in
  if has_prefix "\x89PNG\r\n\x1a\n" || String.starts_with ~prefix:"image/png" ct then Some ".png"
  else if has_prefix "\xff\xd8\xff" || String.starts_with ~prefix:"image/jpeg" ct then Some ".jpg"
  else if
    (has_prefix "RIFF" && String.length bytes >= 12 && String.sub bytes 8 4 = "WEBP")
    || String.starts_with ~prefix:"image/webp" ct
  then Some ".webp"
  else if has_prefix "GIF8" || String.starts_with ~prefix:"image/gif" ct then Some ".gif"
  else None

let download_cover ?(fetcher = default_fetcher) url =
  if not (is_allowed_cover_url url) then Lwt.return None
  else
    let* resp = fetcher.get ~headers:[] url in
    match resp with
    | Ok { status; headers; body } when status >= 200 && status < 300 && String.length body > 0 -> (
        let ct = List.assoc_opt "content-type" headers in
        match ext_of_cover ~content_type:ct body with
        | Some ext -> Lwt.return (Some (ext, body))
        | None -> Lwt.return None)
    | _ -> Lwt.return None
