(* HTTP handlers for the catalogue, browsing, scanning, events, uploads and
   naming settings. All routes sit behind Account_api.require_user. *)

open Lwt.Syntax

type ctx = {
  library_dir : string;
  covers_dir : string;
  database_path : string;
  coordinator : Library.Coordinator.t;
  staleness_seconds : int;
  hardcover_token : string option;
  fetcher : Lookup.fetcher;
}

let int_param request name =
  match int_of_string_opt (Dream.param request name) with
  | Some id when id > 0 -> Some id
  | _ -> None

let int_query request name ~default =
  match Dream.query request name with
  | Some s -> Option.value (int_of_string_opt s) ~default
  | None -> default

let report_to_json (r : Library.report) =
  `Assoc
    [
      ("added", `Int r.added);
      ("moved", `Int r.moved);
      ("changed", `Int r.changed);
      ("duplicates", `Int r.duplicates);
      ("missing", `Int r.missing);
      ("relinked", `Int r.relinked);
      ("skipped_excluded", `Int r.skipped_excluded);
      ("broken_links", `List (List.map (fun s -> `String s) r.broken_links));
      ( "errors",
        `List
          (List.map
             (fun (p, msg) -> `Assoc [ ("path", `String p); ("error", `String msg) ])
             r.errors) );
    ]

(* Books ------------------------------------------------------------------ *)

let list_books request =
  let q = Option.value (Dream.query request "q") ~default:"" in
  let sort = Option.value (Dream.query request "sort") ~default:"title" in
  let page = int_query request "page" ~default:1 in
  let per_page = int_query request "per_page" ~default:50 in
  let author = Dream.query request "author" in
  let series = Dream.query request "series" in
  let collection = Dream.query request "collection" in
  let* books, total, page, per_page =
    Dream.sql request (fun db ->
        Books.list_books db ~q ~sort ~page ~per_page ?author ?series ?collection ())
  in
  Http.json
    (`Assoc
       [
         ("books", `List (List.map Books.summary_to_json books));
         ("total", `Int total);
         ("page", `Int page);
         ("per_page", `Int per_page);
       ])

let get_book request =
  match int_param request "id" with
  | None -> Http.error ~status:`Bad_Request "Invalid book id"
  | Some id -> (
      let* detail = Dream.sql request (fun db -> Books.get_book db id) in
      match detail with
      | None -> Http.error ~status:`Not_Found "Book not found"
      | Some d -> Http.json (Books.detail_to_json d))

let patch_book request =
  match int_param request "id" with
  | None -> Http.error ~status:`Bad_Request "Invalid book id"
  | Some id -> (
      Http.with_object request @@ fun fields ->
      let* updated = Dream.sql request (fun db -> Books.update_book db id fields) in
      match updated with
      | None -> Http.error ~status:`Not_Found "Book not found"
      | Some d -> Http.json (Books.detail_to_json d))

let delete_book request =
  match int_param request "id" with
  | None -> Http.error ~status:`Bad_Request "Invalid book id"
  | Some id -> (
      let* deleted = Dream.sql request (fun db -> Books.delete_book db id) in
      if deleted then Dream.empty `No_Content
      else Http.error ~status:`Not_Found "Book not found")

let apply_series_from_folder request =
  match int_param request "id" with
  | None -> Http.error ~status:`Bad_Request "Invalid book id"
  | Some id -> (
      let* res = Dream.sql request (fun db -> Books.apply_series_from_folder db id) in
      match res with
      | Ok d -> Http.json (Books.detail_to_json d)
      | Error `Not_found -> Http.error ~status:`Not_Found "Book not found"
      | Error `No_suggestion ->
          Http.error ~status:`Bad_Request "No series suggestion available for this book")

let apply_all_series_from_folders request =
  let* updated = Dream.sql request Books.apply_all_series_from_folders in
  Http.json (`Assoc [ ("updated", `Int updated) ])

(* Cover & file download -------------------------------------------------- *)

let get_cover ctx request =
  match int_param request "id" with
  | None -> Dream.empty `Bad_Request
  | Some id -> (
      let* cover = Dream.sql request (fun db -> Books.get_book_cover db id) in
      match cover with
      | None -> Dream.empty `Not_Found
      | Some rel ->
          let full = Filename.concat ctx.covers_dir rel in
          if not (Sys.file_exists full) then Dream.empty `Not_Found
          else
            let bytes = In_channel.with_open_bin full In_channel.input_all in
            let tag = "\"" ^ Digest.to_hex (Digest.string bytes) ^ "\"" in
            let headers =
              [
                ("Content-Type", Magic_mime.lookup rel);
                ("Cache-Control", "no-cache");
                ("ETag", tag);
              ]
            in
            match Dream.header request "If-None-Match" with
            | Some t when t = tag -> Dream.empty ~headers `Not_Modified
            | _ -> Dream.respond ~headers bytes)

let sanitise_header_filename name =
  String.map
    (fun c -> if c = '"' || c = '\\' || c = '\r' || c = '\n' then '_' else c)
    name

let parse_byte_range ~total header =
  let h = String.trim header in
  if not (String.starts_with ~prefix:"bytes=" h) then Error `Ignore
  else
    let spec = String.sub h 6 (String.length h - 6) |> String.trim in
    if String.contains spec ',' then Error `Ignore
    else
      match String.split_on_char '-' spec with
      | [ s; e ] -> (
          let s = String.trim s and e = String.trim e in
          if s = "" then
            match int_of_string_opt e with
            | Some suffix when suffix > 0 ->
                let start = max 0 (total - suffix) in
                Ok (start, total - 1)
            | _ -> Error `Unsatisfiable
          else
            match int_of_string_opt s with
            | Some start when start >= 0 && start < total -> (
                if e = "" then Ok (start, total - 1)
                else
                  match int_of_string_opt e with
                  | Some stop when stop >= start -> Ok (start, min stop (total - 1))
                  | _ -> Error `Unsatisfiable)
            | _ -> Error `Unsatisfiable)
      | _ -> Error `Ignore

let read_file_slice path ~start ~len =
  In_channel.with_open_bin path (fun ic ->
      In_channel.seek ic (Int64.of_int start);
      let buf = Bytes.create len in
      let rec fill off rem =
        if rem <= 0 then ()
        else
          let n = In_channel.input ic buf off rem in
          if n = 0 then () else fill (off + n) (rem - n)
      in
      fill 0 len;
      Bytes.unsafe_to_string buf)

let download_file ctx request =
  match (int_param request "id", int_param request "file_id") with
  | Some book_id, Some file_id -> (
      let* row = Dream.sql request (fun db -> Books.get_file db ~book_id ~file_id) in
      match row with
      | None -> Http.error ~status:`Not_Found "File not found"
      | Some (rel_path, _format, _missing_since) ->
          let full = Filename.concat ctx.library_dir rel_path in
          if not (Sys.file_exists full) then
            let* () = Dream.sql request (fun db -> Books.mark_file_missing db file_id) in
            Http.error ~status:`Not_Found "file_missing"
          else
            let total = (Unix.stat full).Unix.st_size in
            let fname = sanitise_header_filename (Filename.basename rel_path) in
            let base_headers =
              [
                ("Content-Type", "application/epub+zip");
                ("Content-Disposition", Printf.sprintf "attachment; filename=\"%s\"" fname);
                ("Accept-Ranges", "bytes");
              ]
            in
            if Dream.method_ request = `HEAD then
              Dream.respond
                ~headers:(("Content-Length", string_of_int total) :: base_headers)
                ""
            else
              match Dream.header request "Range" with
              | Some rng when total > 0 -> (
                  match parse_byte_range ~total rng with
                  | Ok (start, stop) ->
                      let len = stop - start + 1 in
                      let slice = read_file_slice full ~start ~len in
                      let headers =
                        ("Content-Range", Printf.sprintf "bytes %d-%d/%d" start stop total)
                        :: ("Content-Length", string_of_int len)
                        :: base_headers
                      in
                      Dream.respond ~status:`Partial_Content ~headers slice
                  | Error `Unsatisfiable ->
                      Dream.empty ~headers:[ ("Content-Range", Printf.sprintf "bytes */%d" total) ]
                        `Range_Not_Satisfiable
                  | Error `Ignore ->
                      let bytes = In_channel.with_open_bin full In_channel.input_all in
                      Dream.respond ~headers:base_headers bytes)
              | _ ->
                  let bytes = In_channel.with_open_bin full In_channel.input_all in
                  Dream.respond ~headers:base_headers bytes)
  | _ -> Http.error ~status:`Bad_Request "Invalid book or file id"

let download_backup ctx request =
  let* bytes = Dream.sql request (fun db -> Books.export_backup db ~covers_dir:ctx.covers_dir) in
  Dream.respond
    ~headers:
      [
        ("Content-Type", "application/zip");
        ("Content-Disposition", {|attachment; filename="library-manager-backup.zip"|});
        ("Cache-Control", "no-store");
      ]
    bytes

(* Upload ----------------------------------------------------------------- *)

let max_upload_bytes = 200 * 1024 * 1024

let upload_book ctx request =
  (* CSRF defence for multipart uploads (which aren't covered by Http.json_only):
     require a custom header so cross-site forms can't forge an upload. *)
  match Dream.header request "X-Requested-With" with
  | None -> Http.error ~status:`Forbidden "Missing X-Requested-With header"
  | Some _ -> (
      let* form = Dream.multipart ~csrf:false request in
      match form with
      | `Ok parts -> (
          let file_part =
            List.find_map
              (fun (field_name, items) ->
                if field_name = "file" then
                  match items with (fname, data) :: _ -> Some (fname, data) | [] -> None
                else None)
              parts
          in
          match file_part with
          | None -> Http.error ~status:`Bad_Request "Missing file field"
          | Some (_, bytes) when String.length bytes = 0 ->
              Http.error ~status:`Bad_Request "Empty file"
          | Some (_, bytes) when String.length bytes > max_upload_bytes ->
              Http.error ~status:`Payload_Too_Large "File exceeds 200 MB limit"
          | Some (fname, bytes) -> (
              let filename = Option.value fname ~default:"upload.epub" in
              let* res =
                Dream.sql request (fun db ->
                    Books.upload_epub db ~library_dir:ctx.library_dir
                      ~covers_dir:ctx.covers_dir ~filename bytes)
              in
              match res with
              | Ok detail -> Http.json ~status:`Created (Books.detail_to_json detail)
              | Error (Books.Already_in_library book_id) ->
                  Http.error ~status:`Conflict
                    ~extra:[ ("book_id", `Int book_id) ]
                    "already_in_library"
              | Error (Books.Excluded sha) ->
                  Http.error ~status:`Conflict
                    ~extra:[ ("sha256", `String sha) ]
                    "excluded"
              | Error (Books.Invalid_epub msg) ->
                  Http.error ~code:422 ("Invalid EPUB: " ^ msg)))
      | _ -> Http.error ~status:`Bad_Request "Expected multipart/form-data")

(* Browsing & Dashboard --------------------------------------------------- *)

let list_authors request =
  let* items = Dream.sql request Books.list_authors in
  Http.json
    (`Assoc
       [
         ( "authors",
           `List
             (List.map
                (fun (a : Books.author_item) ->
                  `Assoc
                    [
                      ("id", `Int a.author_id);
                      ("name", `String a.name);
                      ("sort_name", `String a.sort_name);
                      ("book_count", `Int a.book_count);
                    ])
                items) );
       ])

let list_series request =
  let* items = Dream.sql request Books.list_series in
  Http.json
    (`Assoc
       [
         ( "series",
           `List
             (List.map
                (fun (s : Books.series_item) ->
                  `Assoc [ ("name", `String s.series_name); ("book_count", `Int s.book_count) ])
                items) );
       ])

let list_collections request =
  let* items = Dream.sql request Books.list_collections in
  Http.json
    (`Assoc
       [
         ( "collections",
           `List
             (List.map
                (fun (c : Books.collection_item) ->
                  `Assoc
                    [
                      ("id", `Int c.collection_id);
                      ("name", `String c.name);
                      ("source", `String c.source);
                      ("book_count", `Int c.book_count);
                    ])
                items) );
       ])

let list_folder ctx request =
  let path = Option.value (Dream.query request "path") ~default:"" in
  let* res =
    Dream.sql request (fun db -> Books.list_folder db ~library_dir:ctx.library_dir ~path)
  in
  match res with
  | Error `Invalid_path -> Http.error ~status:`Bad_Request "Invalid folder path"
  | Error `Not_found -> Http.error ~status:`Not_Found "Folder not found"
  | Ok listing ->
      Http.json
        (`Assoc
           [
             ("path", `String listing.path);
             ("parent", Books.opt_str listing.parent);
             ( "folders",
               `List
                 (List.map
                    (fun (f : Books.folder_entry) ->
                      `Assoc
                        [
                          ("name", `String f.entry_name);
                          ("path", `String f.entry_path);
                          ("is_symlink", `Bool f.is_symlink);
                        ])
                    listing.folders) );
             ("books", `List (List.map Books.summary_to_json listing.books));
           ])

let current_user_id request =
  match Auth.current_user request with
  | Some u -> u.id
  | None -> 0

let get_progress request =
  match int_param request "id" with
  | None -> Http.error ~status:`Bad_Request "Invalid book id"
  | Some book_id ->
      let user_id = current_user_id request in
      let* prog = Dream.sql request (fun db -> Books.get_progress db ~user_id ~book_id) in
      Http.json
        (`Assoc
           [ ("progress", match prog with Some p -> Books.progress_to_json p | None -> `Null) ])

let put_progress request =
  match int_param request "id" with
  | None -> Http.error ~status:`Bad_Request "Invalid book id"
  | Some book_id ->
      Http.with_object request @@ fun fields ->
      let cfi = Http.string_field fields "cfi" in
      if cfi = "" then Http.error ~code:422 ~extra:[ ("field", `String "cfi") ] "cfi is required"
      else
        let fraction =
          match List.assoc_opt "fraction" fields with
          | Some (`Float f) -> f
          | Some (`Int i) -> float_of_int i
          | _ -> 0.0
        in
        let chapter =
          match List.assoc_opt "chapter" fields with
          | Some (`String s) when String.trim s <> "" -> Some (String.trim s)
          | _ -> None
        in
        let user_id = current_user_id request in
        let* res =
          Dream.sql request (fun db ->
              Books.save_progress db ~user_id ~book_id ~cfi ~fraction ~chapter)
        in
        match res with
        | None -> Http.error ~status:`Not_Found "Book not found"
        | Some p -> Http.json (`Assoc [ ("progress", Books.progress_to_json p) ])

let dashboard request =
  let user_id = current_user_id request in
  let* continue_reading, recently_added, missing_books, missing_series, changed_events, unseen_count =
    Dream.sql request (fun db -> Books.dashboard db ~user_id)
  in
  Http.json
    (`Assoc
       [
         ( "continue_reading",
           `List
             (List.map
                (fun (b, p) ->
                  `Assoc
                    [
                      ("book", Books.summary_to_json b);
                      ("progress", Books.progress_to_json p);
                    ])
                continue_reading) );
         ("recently_added", `List (List.map Books.summary_to_json recently_added));
         ( "needs_attention",
           `Assoc
             [
               ("missing_books", `List (List.map Books.summary_to_json missing_books));
               ( "missing_series",
                 `List
                   (List.map
                      (fun (b, s) ->
                        `Assoc
                          [
                            ("book", Books.summary_to_json b);
                            ("suggestion", Books.suggestion_to_json s);
                          ])
                      missing_series) );
               ("changed_events", `List (List.map Books.event_to_json changed_events));
               ("unseen_events", `Int unseen_count);
             ] );
       ])

(* Scan, events, excluded ------------------------------------------------- *)

let scan_status ctx _request =
  let state, last_report = Library.Coordinator.status ctx.coordinator in
  let status, folder =
    match state with
    | Library.Coordinator.Idle -> ("idle", `Null)
    | Library.Coordinator.Running { folder; _ } -> ("running", `String folder)
  in
  Http.json
    (`Assoc
       [
         ("status", `String status);
         ("folder", folder);
         ("last_report", match last_report with Some r -> report_to_json r | None -> `Null);
       ])

let trigger_scan ctx request =
  Http.with_object request @@ fun fields ->
  let folder = Http.string_field fields "folder" in
  let if_stale =
    match List.assoc_opt "if_stale" fields with Some (`Bool b) -> b | _ -> false
  in
  match try Ok (Library.normalise_folder folder) with Invalid_argument _ -> Error () with
  | Error () -> Http.error ~status:`Bad_Request "Invalid folder path"
  | Ok folder ->
      let with_db f = Db.with_connection ctx.database_path f in
      let* res =
        Library.Coordinator.run ctx.coordinator ~with_db ~library_dir:ctx.library_dir
          ~covers_dir:ctx.covers_dir ~folder ~if_stale
          ~staleness_seconds:ctx.staleness_seconds ()
      in
      (match res with
      | None -> Http.json (`Assoc [ ("skipped", `Bool true); ("report", `Null) ])
      | Some r -> Http.json (`Assoc [ ("skipped", `Bool false); ("report", report_to_json r) ]))

let list_events request =
  let unseen =
    match Dream.query request "unseen" with Some ("1" | "true") -> true | _ -> false
  in
  let limit = int_query request "limit" ~default:50 |> max 1 |> min 200 in
  let* events, unseen_count =
    Dream.sql request (fun db -> Books.list_events db ~unseen ~limit ())
  in
  Http.json
    (`Assoc
       [
         ("events", `List (List.map Books.event_to_json events));
         ("unseen_count", `Int unseen_count);
       ])

let mark_events_seen request =
  Http.with_object request @@ fun fields ->
  let ids =
    match List.assoc_opt "ids" fields with
    | Some (`List items) ->
        Some (List.filter_map (function `Int i -> Some i | _ -> None) items)
    | _ -> None
  in
  let* () = Dream.sql request (fun db -> Books.mark_events_seen db ids) in
  Dream.empty `No_Content

let list_excluded request =
  let* items = Dream.sql request Books.list_excluded in
  Http.json
    (`Assoc
       [
         ( "excluded",
           `List
             (List.map
                (fun (e : Books.excluded_item) ->
                  `Assoc
                    [
                      ("sha256", `String e.sha256);
                      ("path", `String e.path);
                      ("title", Books.opt_str e.title);
                      ("excluded_at", `String e.excluded_at);
                    ])
                items) );
       ])

let restore_excluded request =
  let sha = Dream.param request "sha256" in
  let* () = Dream.sql request (fun db -> Books.restore_excluded db sha) in
  Dream.empty `No_Content

(* Library settings ------------------------------------------------------- *)

let library_settings_json ~genres_dir ~hardcover_source =
  `Assoc
    [
      ("genres_dir", `String genres_dir);
      ("hardcover_configured", `Bool (hardcover_source <> "none"));
      ("hardcover_source", `String hardcover_source);
    ]

let get_library_settings ctx request =
  let* genres_dir = Dream.sql request Books.get_genres_dir in
  let* _, hardcover_source =
    Dream.sql request (Books.get_hardcover_token ~env_token:ctx.hardcover_token)
  in
  Http.json (library_settings_json ~genres_dir ~hardcover_source)

let put_library_settings ctx request =
  Http.with_object request @@ fun fields ->
  let* genres_res =
    match List.assoc_opt "genres_dir" fields with
    | Some (`String raw) -> Dream.sql request (fun db -> Books.save_genres_dir db raw)
    | _ ->
        let+ cur = Dream.sql request Books.get_genres_dir in
        Ok cur
  in
  match genres_res with
  | Error msg -> Http.error ~code:422 ~extra:[ ("field", `String "genres_dir") ] msg
  | Ok genres_dir ->
      let* () =
        match List.assoc_opt "hardcover_token" fields with
        | Some (`String raw) -> Dream.sql request (fun db -> Books.save_hardcover_token db raw)
        | Some `Null -> Dream.sql request (fun db -> Books.save_hardcover_token db "")
        | _ -> Lwt.return_unit
      in
      let* _, hardcover_source =
        Dream.sql request (Books.get_hardcover_token ~env_token:ctx.hardcover_token)
      in
      Http.json (library_settings_json ~genres_dir ~hardcover_source)

(* Metadata lookup, create & enrich --------------------------------------- *)

let lookup_books ctx request =
  Http.with_object request @@ fun fields ->
  let query = Http.string_field fields "query" in
  let* token, _ =
    Dream.sql request (Books.get_hardcover_token ~env_token:ctx.hardcover_token)
  in
  let* res = Lookup.lookup ~fetcher:ctx.fetcher ~hardcover_token:token query in
  match res with
  | Error msg -> Http.error ~status:`Bad_Request msg
  | Ok r ->
      Http.json
        (`Assoc
           [
             ("results", `List (List.map Lookup.candidate_to_json r.results));
             ("provider", `String r.provider);
             ("warning", Books.opt_str r.warning);
           ])

let lookup_cover ctx request =
  match Dream.query request "url" with
  | None -> Dream.empty `Bad_Request
  | Some url -> (
      let* res = Lookup.download_cover ~fetcher:ctx.fetcher url in
      match res with
      | None -> Dream.empty `Not_Found
      | Some (ext, bytes) ->
          let headers =
            [
              ("Content-Type", Magic_mime.lookup ("cover" ^ ext));
              ("Cache-Control", "private, max-age=3600");
            ]
          in
          Dream.respond ~headers bytes)

let fetch_candidate_cover ctx (c : Lookup.candidate) =
  match c.cover_url with
  | Some url -> Lookup.download_cover ~fetcher:ctx.fetcher url
  | None -> Lwt.return None

let create_book ctx request =
  Http.with_object request @@ fun fields ->
  match Lookup.candidate_of_fields fields with
  | Error msg -> Http.error ~code:422 ~extra:[ ("field", `String "title") ] msg
  | Ok cand ->
      let* cover = fetch_candidate_cover ctx cand in
      let* detail =
        Dream.sql request (fun db ->
            Books.create_book_from_candidate db ~covers_dir:ctx.covers_dir ~cover cand)
      in
      Http.json ~status:`Created (Books.detail_to_json detail)

let enrich_book ctx request =
  match int_param request "id" with
  | None -> Http.error ~status:`Bad_Request "Invalid book id"
  | Some book_id -> (
      Http.with_object request @@ fun fields ->
      match Lookup.candidate_of_fields fields with
      | Error msg -> Http.error ~code:422 ~extra:[ ("field", `String "title") ] msg
      | Ok cand -> (
          let* cover = fetch_candidate_cover ctx cand in
          let* res =
            Dream.sql request (fun db ->
                Books.enrich_book_from_candidate db ~covers_dir:ctx.covers_dir ~cover ~book_id cand)
          in
          match res with
          | None -> Http.error ~status:`Not_Found "Book not found"
          | Some detail -> Http.json (Books.detail_to_json detail)))

(* Naming settings -------------------------------------------------------- *)

let patterns_of_fields fields =
  let get_list k =
    match List.assoc_opt k fields with
    | Some (`List items) ->
        Some (List.filter_map (function `String s -> Some s | _ -> None) items)
    | _ -> None
  in
  match (get_list "folder_patterns", get_list "file_patterns") with
  | Some folder_patterns, Some file_patterns -> Ok { Books.folder_patterns; file_patterns }
  | _ -> Error "Expected folder_patterns and file_patterns arrays"

let pattern_error_response (e : Books.pattern_error) =
  Http.error ~code:422
    ~extra:
      [
        ("list", `String e.list_name);
        ("index", `Int e.index);
        ("position", `Int e.position);
      ]
    e.message

let get_naming_settings request =
  let* p = Dream.sql request Books.get_naming_patterns in
  Http.json
    (`Assoc
       [
         ("folder_patterns", `List (List.map (fun s -> `String s) p.folder_patterns));
         ("file_patterns", `List (List.map (fun s -> `String s) p.file_patterns));
       ])

let put_naming_settings request =
  Http.with_object request @@ fun fields ->
  match patterns_of_fields fields with
  | Error msg -> Http.error ~status:`Bad_Request msg
  | Ok p -> (
      let* res = Dream.sql request (fun db -> Books.save_naming_patterns db p) in
      match res with
      | Error e -> pattern_error_response e
      | Ok saved ->
          Http.json
            (`Assoc
               [
                 ("folder_patterns", `List (List.map (fun s -> `String s) saved.folder_patterns));
                 ("file_patterns", `List (List.map (fun s -> `String s) saved.file_patterns));
               ]))

let preview_naming_settings request =
  Http.with_object request @@ fun fields ->
  match patterns_of_fields fields with
  | Error msg -> Http.error ~status:`Bad_Request msg
  | Ok p -> (
      let* res = Dream.sql request (fun db -> Books.preview_naming_patterns db p) in
      match res with
      | Error e -> pattern_error_response e
      | Ok preview ->
          Http.json
            (`Assoc
               [
                 ("total_without_series", `Int preview.total_without_series);
                 ("matched", `Int preview.matched);
                 ( "samples",
                   `List
                     (List.map
                        (fun (s : Books.preview_sample) ->
                          `Assoc
                            [
                              ("book_id", `Int s.book_id);
                              ("title", `String s.title);
                              ("path", `String s.path);
                              ("suggestion", Books.suggestion_to_json s.suggestion);
                            ])
                        preview.samples) );
               ]))
