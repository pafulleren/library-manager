(* Accounts, passwords and login sessions.

   Sessions are rows in the [sessions] table, keyed by the SHA-256 of a random
   token that lives in an HttpOnly, SameSite=Lax cookie. Unlike stateless
   cookie sessions, logging out (or deleting a user) really revokes them. *)

open Lwt.Syntax
open Caqti_request.Infix

type user = { id : int; username : string }

let cookie_name = "lm_session"
let session_days = 30

(* bcrypt work factor. Lowered by the tests to keep them fast. *)
let bcrypt_cost = ref 12

(* Validation ------------------------------------------------------------- *)

type field_error = { field : string; message : string }

let validate_username username =
  let username = String.trim username in
  if username = "" then Error { field = "username"; message = "Enter a username" }
  else if String.length username > 64 then
    Error { field = "username"; message = "Use at most 64 characters" }
  else Ok username

let validate_password password =
  if String.length password < 8 then
    Error { field = "password"; message = "Use at least 8 characters" }
  else if String.length password > 72 then
    (* bcrypt silently ignores everything past 72 bytes. *)
    Error { field = "password"; message = "Use at most 72 bytes" }
  else Ok password

(* Passwords -------------------------------------------------------------- *)

(* bcrypt is deliberately slow; run it off the main thread so other requests
   aren't blocked while it works. *)
let hash_password password =
  let cost = !bcrypt_cost in
  Lwt_preemptive.detach
    (fun () -> Bcrypt.string_of_hash (Bcrypt.hash ~count:cost password))
    ()

let verify_password password hash =
  Lwt_preemptive.detach
    (fun () ->
      try Bcrypt.verify password (Bcrypt.hash_of_string hash) with _ -> false)
    ()

(* Verified against when the username doesn't exist, so that response times
   don't reveal which usernames are valid. *)
let dummy_hash = lazy (hash_password "not-a-real-password")

(* Queries ---------------------------------------------------------------- *)

module Q = struct
  open Caqti_type

  let count_users = (unit ->! int) "SELECT COUNT(*) FROM users"

  let insert_user =
    (t2 string string ->! int)
      "INSERT INTO users (username, password_hash) VALUES (?, ?) RETURNING id"

  let find_credentials =
    (string ->? t3 int string string)
      "SELECT id, username, password_hash FROM users WHERE username = ?"

  let insert_session =
    (t3 string int string ->. unit)
      "INSERT INTO sessions (token_hash, user_id, expires_at) \
       VALUES (?, ?, datetime('now', ?))"

  let find_session_user =
    (string ->? t2 int string)
      "SELECT u.id, u.username FROM sessions s JOIN users u ON u.id = s.user_id \
       WHERE s.token_hash = ? AND s.expires_at > datetime('now')"

  let delete_session = (string ->. unit) "DELETE FROM sessions WHERE token_hash = ?"

  let delete_expired_sessions =
    (unit ->. unit) "DELETE FROM sessions WHERE expires_at <= datetime('now')"
end

let ok = Db.or_fail

let user_count (module C : Caqti_lwt.CONNECTION) = ok (C.find Q.count_users ())

type setup_error = Already_set_up | Invalid of field_error

(* Creates the first account. Fails once any account exists. Runs in a
   transaction so concurrent setup requests can't both succeed. *)
let create_first_user ((module C : Caqti_lwt.CONNECTION) as db) ~username
    ~password =
  match (validate_username username, validate_password password) with
  | Error e, _ | _, Error e -> Lwt.return (Error (Invalid e))
  | Ok username, Ok password ->
      let* hash = hash_password password in
      let* () = ok (C.start ()) in
      Lwt.catch
        (fun () ->
          let* count = user_count db in
          if count > 0 then
            let* () = ok (C.rollback ()) in
            Lwt.return (Error Already_set_up)
          else
            let* id = ok (C.find Q.insert_user (username, hash)) in
            let* () = ok (C.commit ()) in
            Lwt.return (Ok { id; username }))
        (fun exn ->
          let* _ = C.rollback () in
          Lwt.fail exn)

let authenticate (module C : Caqti_lwt.CONNECTION) ~username ~password =
  let* row = ok (C.find_opt Q.find_credentials (String.trim username)) in
  match row with
  | Some (id, username, hash) ->
      let+ valid = verify_password password hash in
      if valid then Some { id; username } else None
  | None ->
      let* dummy = Lazy.force dummy_hash in
      let+ _ = verify_password password dummy in
      None

(* Sessions --------------------------------------------------------------- *)

let hash_token token = Digestif.SHA256.(to_hex (digest_string token))

let create_session (module C : Caqti_lwt.CONNECTION) user =
  let token = Dream.to_base64url (Dream.random 32) in
  let* () = ok (C.exec Q.delete_expired_sessions ()) in
  let* () =
    ok
      (C.exec Q.insert_session
         (hash_token token, user.id, Printf.sprintf "+%d days" session_days))
  in
  Lwt.return token

let find_session (module C : Caqti_lwt.CONNECTION) token =
  let+ row = ok (C.find_opt Q.find_session_user (hash_token token)) in
  Option.map (fun (id, username) -> { id; username }) row

let delete_session (module C : Caqti_lwt.CONNECTION) token =
  ok (C.exec Q.delete_session (hash_token token))

(* HTTP glue -------------------------------------------------------------- *)

let user_field : user Dream.field = Dream.new_field ~name:"user" ()
let current_user request = Dream.field request user_field

let session_token request =
  match Dream.cookie request cookie_name with
  | Some token when token <> "" -> Some token
  | _ -> None

let set_session_cookie response request token =
  Dream.set_cookie response request cookie_name token
    ~max_age:(float_of_int (session_days * 86400))
    ~http_only:true ~same_site:(Some `Lax)

let clear_session_cookie response request =
  Dream.set_cookie response request cookie_name "" ~max_age:0. ~http_only:true
    ~same_site:(Some `Lax)

(* Looks up the session cookie (if any) and attaches the user to the request. *)
let load_user : Dream.middleware =
 fun inner request ->
  let* () =
    match session_token request with
    | None -> Lwt.return_unit
    | Some token -> (
        let+ user = Dream.sql request (fun db -> find_session db token) in
        match user with
        | Some user -> Dream.set_field request user_field user
        | None -> ())
  in
  inner request
