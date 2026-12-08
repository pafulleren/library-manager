(* Small helpers shared by the JSON API handlers. *)

open Lwt.Syntax

let json ?(status = `OK) ?code ?(headers = []) value =
  match code with
  | Some code -> Dream.json ~code ~headers (Yojson.Safe.to_string value)
  | None -> Dream.json ~status ~headers (Yojson.Safe.to_string value)

let error ?status ?code ?(extra = []) message =
  json ?status ?code (`Assoc (("error", `String message) :: extra))

(* Reads a JSON object body. Responds 400 if it isn't one. *)
let read_object request =
  let+ body = Dream.body request in
  match Yojson.Safe.from_string body with
  | `Assoc fields -> Ok fields
  | _ | (exception Yojson.Json_error _) -> Error ()

let string_field fields name =
  match List.assoc_opt name fields with Some (`String s) -> s | _ -> ""

let with_object request f =
  let* body = read_object request in
  match body with
  | Ok fields -> f fields
  | Error () -> error ~status:`Bad_Request "Expected a JSON object"

(* CSRF defence for the API, together with SameSite=Lax session cookies:
   a cross-site page can only send a POST without a CORS preflight if it uses
   a "simple" content type (form data, plain text). Requiring
   application/json on POSTs rules those out. PUT/PATCH/DELETE always need a
   preflight, which we never grant. *)
let json_only : Dream.middleware =
 fun inner request ->
  match Dream.method_ request with
  | `POST -> (
      match Dream.header request "Content-Type" with
      | Some ct
        when String.length ct >= 16
             && String.lowercase_ascii (String.sub ct 0 16) = "application/json"
        ->
          inner request
      | _ -> error ~status:`Unsupported_Media_Type "Expected application/json")
  | _ -> inner request
