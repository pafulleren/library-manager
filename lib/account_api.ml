(* /api/setup, /api/login, /api/logout, /api/me *)

open Lwt.Syntax

let user_json (user : Auth.user) = `Assoc [ ("username", `String user.username) ]

let field_error (e : Auth.field_error) =
  Http.error ~code:422 ~extra:[ ("field", `String e.field) ] e.message

(* Starts a session for [user] and responds with the user. *)
let sign_in ?(status = `OK) request user =
  let* token = Dream.sql request (fun db -> Auth.create_session db user) in
  let* response = Http.json ~status (`Assoc [ ("user", user_json user) ]) in
  Auth.set_session_cookie response request token;
  Lwt.return response

let setup_status request =
  let* count = Dream.sql request Auth.user_count in
  Http.json (`Assoc [ ("needed", `Bool (count = 0)) ])

(* Everything the app needs at startup, in one request that always succeeds:
   who is signed in (if anyone) and whether first-run setup is still needed.
   Avoids a 401 on every page load for signed-out visitors. *)
let session request =
  let* setup_needed =
    match Auth.current_user request with
    | Some _ -> Lwt.return false
    | None -> Lwt.map (fun n -> n = 0) (Dream.sql request Auth.user_count)
  in
  Http.json
    (`Assoc
       [
         ( "user",
           match Auth.current_user request with
           | Some user -> user_json user
           | None -> `Null );
         ("setup_needed", `Bool setup_needed);
       ])

let setup request =
  Http.with_object request @@ fun fields ->
  let username = Http.string_field fields "username" in
  let password = Http.string_field fields "password" in
  let* result =
    Dream.sql request (fun db -> Auth.create_first_user db ~username ~password)
  in
  match result with
  | Ok user -> sign_in ~status:`Created request user
  | Error Auth.Already_set_up -> Http.error ~status:`Conflict "Setup is already complete"
  | Error (Auth.Invalid e) -> field_error e

let login request =
  let key = Throttle.client_key request in
  match Throttle.retry_after key with
  | Some seconds ->
      Http.json ~status:`Too_Many_Requests
        ~headers:[ ("Retry-After", string_of_int seconds) ]
        (`Assoc
           [
             ("error", `String "Too many failed attempts. Try again later.");
             ("retry_after", `Int seconds);
           ])
  | None -> (
      Http.with_object request @@ fun fields ->
      let username = Http.string_field fields "username" in
      let password = Http.string_field fields "password" in
      let* user =
        Dream.sql request (fun db -> Auth.authenticate db ~username ~password)
      in
      match user with
      | Some user ->
          Throttle.reset key;
          sign_in request user
      | None ->
          Throttle.record_failure key;
          Http.error ~status:`Unauthorized "Incorrect username or password")

let logout request =
  let* () =
    match Auth.session_token request with
    | Some token -> Dream.sql request (fun db -> Auth.delete_session db token)
    | None -> Lwt.return_unit
  in
  let* response = Dream.empty `No_Content in
  Auth.clear_session_cookie response request;
  Lwt.return response

let me request =
  match Auth.current_user request with
  | Some user -> Http.json (`Assoc [ ("user", user_json user) ])
  | None -> Http.error ~status:`Unauthorized "Not signed in"

(* Wraps routes that need a signed-in user. *)
let require_user : Dream.middleware =
 fun inner request ->
  match Auth.current_user request with
  | Some _ -> inner request
  | None -> Http.error ~status:`Unauthorized "Not signed in"
