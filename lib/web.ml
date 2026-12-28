(* HTTP layer: middleware stack, API routes and the embedded single-page app. *)

open Lwt.Syntax

(* Looks up an embedded frontend asset by its path relative to the dist
   directory, e.g. "index.html" or "frontend.js". *)
type assets = string -> string option

(* Book content (EPUB chapters) is rendered on our own origin, so scripts must
   never run from anything but our own files. See the reader notes in the
   implementation plan. *)
let content_security_policy =
  String.concat "; "
    [
      "default-src 'self'";
      "script-src 'self'";
      "object-src 'none'";
      "base-uri 'none'";
      "frame-ancestors 'none'";
      "form-action 'self'";
      "img-src 'self' blob: data:";
      "style-src 'self' 'unsafe-inline' blob:";
      "font-src 'self' blob: data:";
      "frame-src 'self' blob:";
      "connect-src 'self' blob:";
    ]

let security_headers : Dream.middleware =
 fun inner request ->
  let+ response = inner request in
  Dream.set_header response "Content-Security-Policy" content_security_policy;
  Dream.set_header response "X-Content-Type-Options" "nosniff";
  Dream.set_header response "Referrer-Policy" "same-origin";
  response

let json = Http.json
let json_error status message = Http.error ~status message

(* API ------------------------------------------------------------------- *)

let health request =
  let* db_ok =
    Lwt.catch (fun () -> Dream.sql request Db.ping) (fun _ -> Lwt.return false)
  in
  json
    ~status:(if db_ok then `OK else `Service_Unavailable)
    (`Assoc
       [
         ("status", `String (if db_ok then "ok" else "degraded"));
         ("version", `String App.version);
         ("db", `String (if db_ok then "ok" else "unavailable"));
       ])

(* Frontend -------------------------------------------------------------- *)

let etags : (string, string) Hashtbl.t = Hashtbl.create 16

let etag key content =
  match Hashtbl.find_opt etags key with
  | Some tag -> tag
  | None ->
      let tag = "\"" ^ Digest.to_hex (Digest.string content) ^ "\"" in
      Hashtbl.replace etags key tag;
      tag

let mime_of_asset key =
  if String.ends_with ~suffix:".webmanifest" key then "application/manifest+json"
  else Magic_mime.lookup key

let serve_asset request key content =
  let tag = etag key content in
  let headers =
    [
      ("Content-Type", mime_of_asset key);
      (* Asset names aren't content-hashed, so always revalidate. *)
      ("Cache-Control", "no-cache");
      ("ETag", tag);
    ]
  in
  match Dream.header request "If-None-Match" with
  | Some t when t = tag -> Dream.empty ~headers `Not_Modified
  | _ -> Dream.respond ~headers content

(* Splits a request target into path segments, rejecting anything that tries
   to escape the asset root. *)
let segments target =
  let path =
    match String.index_opt target '?' with
    | Some i -> String.sub target 0 i
    | None -> target
  in
  let parts = String.split_on_char '/' path |> List.filter (( <> ) "") in
  if List.exists (fun p -> p = ".." || p = ".") parts then None else Some parts

let looks_like_file segment = String.contains segment '.'

let frontend ~(assets : assets) request =
  let index () =
    match assets "index.html" with
    | Some content -> serve_asset request "index.html" content
    | None -> Dream.empty `Not_Found
  in
  match segments (Dream.target request) with
  | None -> Dream.empty `Not_Found
  | Some [] -> index ()
  | Some parts -> (
      let key = String.concat "/" parts in
      match assets key with
      | Some content -> serve_asset request key content
      | None ->
          (* Unknown paths without a file extension are client-side routes. *)
          let last = List.nth parts (List.length parts - 1) in
          if looks_like_file last then Dream.empty `Not_Found else index ())

(* Application ----------------------------------------------------------- *)

let router ~assets ~(ctx : Catalogue_api.ctx) =
  (* HEAD is GET without a body (curl -I, health checks, link checkers). *)
  let head handler request =
    let+ response = handler request in
    Dream.set_body response "";
    response
  in
  Dream.router
    [
      (* Multipart upload sits outside Http.json_only; protected by
         require_user + X-Requested-With header. *)
      Dream.scope "/api" [ Account_api.require_user ]
        [ Dream.post "/books/upload" (Catalogue_api.upload_book ctx) ];
      Dream.scope "/api" [ Http.json_only ]
        [
          Dream.get "/health" health;
          Dream.head "/health" (head health);
          Dream.get "/session" Account_api.session;
          Dream.get "/setup" Account_api.setup_status;
          Dream.post "/setup" Account_api.setup;
          Dream.post "/login" Account_api.login;
          Dream.post "/logout" Account_api.logout;
          (* Everything below needs a signed-in user. *)
          Dream.scope "/" [ Account_api.require_user ]
            [
              Dream.get "/me" Account_api.me;
              Dream.get "/dashboard" Catalogue_api.dashboard;
              Dream.get "/books" Catalogue_api.list_books;
              Dream.post "/books" (Catalogue_api.create_book ctx);
              Dream.get "/books/:id" Catalogue_api.get_book;
              Dream.patch "/books/:id" Catalogue_api.patch_book;
              Dream.delete "/books/:id" Catalogue_api.delete_book;
              Dream.post "/books/:id/enrich" (Catalogue_api.enrich_book ctx);
              Dream.get "/books/:id/progress" Catalogue_api.get_progress;
              Dream.put "/books/:id/progress" Catalogue_api.put_progress;
              Dream.post "/books/:id/series/from-folder"
                Catalogue_api.apply_series_from_folder;
              Dream.get "/books/:id/cover" (Catalogue_api.get_cover ctx);
              Dream.get "/books/:id/files/:file_id" (Catalogue_api.download_file ctx);
              Dream.head "/books/:id/files/:file_id" (Catalogue_api.download_file ctx);
              Dream.post "/lookup" (Catalogue_api.lookup_books ctx);
              Dream.get "/lookup/cover" (Catalogue_api.lookup_cover ctx);
              Dream.post "/series/from-folders"
                Catalogue_api.apply_all_series_from_folders;
              Dream.get "/authors" Catalogue_api.list_authors;
              Dream.get "/series" Catalogue_api.list_series;
              Dream.get "/collections" Catalogue_api.list_collections;
              Dream.get "/folders" (Catalogue_api.list_folder ctx);
              Dream.get "/library/scan" (Catalogue_api.scan_status ctx);
              Dream.post "/library/scan" (Catalogue_api.trigger_scan ctx);
              Dream.get "/library/excluded" Catalogue_api.list_excluded;
              Dream.delete "/library/excluded/:sha256" Catalogue_api.restore_excluded;
              Dream.get "/events" Catalogue_api.list_events;
              Dream.post "/events/seen" Catalogue_api.mark_events_seen;
              Dream.get "/settings/library" (Catalogue_api.get_library_settings ctx);
              Dream.put "/settings/library" (Catalogue_api.put_library_settings ctx);
              Dream.get "/settings/naming" Catalogue_api.get_naming_settings;
              Dream.put "/settings/naming" Catalogue_api.put_naming_settings;
              Dream.post "/settings/naming/preview" Catalogue_api.preview_naming_settings;
              Dream.get "/backup" (Catalogue_api.download_backup ctx);
            ];
          Dream.any "/**" (fun _ -> json_error `Not_Found "not found");
        ];
      Dream.get "/**" (frontend ~assets);
      Dream.head "/**" (head (frontend ~assets));
    ]

let app ?(library_dir = "") ?(covers_dir = "") ?coordinator ?(staleness_seconds = 120)
    ?hardcover_token ?(fetcher = Lookup.default_fetcher) ~assets ~secret ~database_path =
  let coordinator =
    match coordinator with Some c -> c | None -> Library.Coordinator.create ()
  in
  let ctx : Catalogue_api.ctx =
    { library_dir; covers_dir; database_path; coordinator; staleness_seconds; hardcover_token; fetcher }
  in
  Dream.logger @@ security_headers @@ Dream.set_secret secret
  @@ Dream.sql_pool ~post_connect:Db.configure
       (Uri.to_string (Db.uri database_path))
  @@ Auth.load_user @@ router ~assets ~ctx
