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

let json ?(status = `OK) value =
  Dream.json ~status (Yojson.Safe.to_string value)

let json_error status message =
  json ~status (`Assoc [ ("error", `String message) ])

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

let serve_asset request key content =
  let tag = etag key content in
  let headers =
    [
      ("Content-Type", Magic_mime.lookup key);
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

let router ~assets =
  (* HEAD is GET without a body (curl -I, health checks, link checkers). *)
  let head handler request =
    let+ response = handler request in
    Dream.set_body response "";
    response
  in
  Dream.router
    [
      Dream.scope "/api" []
        [
          Dream.get "/health" health;
          Dream.head "/health" (head health);
          Dream.any "/**" (fun _ -> json_error `Not_Found "not found");
        ];
      Dream.get "/**" (frontend ~assets);
      Dream.head "/**" (head (frontend ~assets));
    ]

let app ~assets ~secret ~database_path =
  Dream.logger @@ security_headers @@ Dream.set_secret secret
  @@ Dream.cookie_sessions
  @@ Dream.sql_pool ~post_connect:Db.configure
       (Uri.to_string (Db.uri database_path))
  @@ router ~assets
