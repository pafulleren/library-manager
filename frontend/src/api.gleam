//// Typed client for the server API.

import gleam/dynamic/decode
import gleam/http/response.{type Response}
import gleam/json
import gleam/option.{type Option, None, Some}
import gleam/result
import lustre/effect.{type Effect}
import rsvp

// ERRORS ----------------------------------------------------------------------

pub type ApiError {
  /// 401: not signed in, or wrong credentials on login.
  Unauthorized(message: String)
  /// 422: a form field was rejected.
  Invalid(field: String, message: String)
  /// 429: locked out after too many failed attempts.
  TooManyAttempts(message: String, retry_after: Int)
  /// Any other error response from the server.
  Failed(status: Int, message: String)
  /// The server couldn't be reached or sent something unexpected.
  Unreachable
}

type ErrorBody {
  ErrorBody(error: String, field: Option(String), retry_after: Option(Int))
}

fn error_body_decoder() -> decode.Decoder(ErrorBody) {
  use error <- decode.field("error", decode.string)
  use field <- decode.optional_field("field", None, decode.optional(decode.string))
  use retry_after <- decode.optional_field(
    "retry_after",
    None,
    decode.optional(decode.int),
  )
  decode.success(ErrorBody(error:, field:, retry_after:))
}

pub fn error_from_response(response: Response(String)) -> ApiError {
  let body =
    json.parse(response.body, error_body_decoder())
    |> result.unwrap(ErrorBody("Something went wrong", None, None))
  case response.status, body {
    401, ErrorBody(error:, ..) -> Unauthorized(error)
    422, ErrorBody(error:, field: Some(field), ..) -> Invalid(field, error)
    429, ErrorBody(error:, retry_after:, ..) ->
      TooManyAttempts(error, option.unwrap(retry_after, 60))
    status, ErrorBody(error:, ..) -> Failed(status, error)
  }
}

fn from_rsvp(error: rsvp.Error(String)) -> ApiError {
  case error {
    rsvp.HttpError(response) -> error_from_response(response)
    _ -> Unreachable
  }
}

pub fn message(error: ApiError) -> String {
  case error {
    Unauthorized(message) -> message
    Invalid(_, message) -> message
    TooManyAttempts(message, _) -> message
    Failed(_, message) -> message
    Unreachable -> "Can't reach the server. Check your connection."
  }
}

fn expect(
  decoder: decode.Decoder(a),
  handler: fn(Result(a, ApiError)) -> msg,
) -> rsvp.Handler(String, msg) {
  rsvp.expect_json(decoder, fn(r) { handler(result.map_error(r, from_rsvp)) })
}

fn expect_nothing(
  handler: fn(Result(Nil, ApiError)) -> msg,
) -> rsvp.Handler(String, msg) {
  rsvp.expect_ok_response(fn(r) {
    handler(r |> result.replace(Nil) |> result.map_error(from_rsvp))
  })
}

// HEALTH ----------------------------------------------------------------------

pub type Health {
  Health(status: String, version: String, db: String)
}

pub fn health_decoder() -> decode.Decoder(Health) {
  use status <- decode.field("status", decode.string)
  use version <- decode.field("version", decode.string)
  use db <- decode.field("db", decode.string)
  decode.success(Health(status:, version:, db:))
}

pub fn get_health(
  handler: fn(Result(Health, rsvp.Error(String))) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/health", rsvp.expect_json(health_decoder(), handler))
}

// ACCOUNTS --------------------------------------------------------------------

pub type User {
  User(username: String)
}

pub fn user_decoder() -> decode.Decoder(User) {
  use username <- decode.field("username", decode.string)
  decode.success(User(username:))
}

fn wrapped_user_decoder() -> decode.Decoder(User) {
  use user <- decode.field("user", user_decoder())
  decode.success(user)
}

pub fn setup_needed_decoder() -> decode.Decoder(Bool) {
  use needed <- decode.field("needed", decode.bool)
  decode.success(needed)
}

pub type SessionInfo {
  SessionInfo(user: Option(User), setup_needed: Bool)
}

pub fn session_decoder() -> decode.Decoder(SessionInfo) {
  use user <- decode.field("user", decode.optional(user_decoder()))
  use setup_needed <- decode.field("setup_needed", decode.bool)
  decode.success(SessionInfo(user:, setup_needed:))
}

/// Who's signed in (if anyone) and whether first-run setup is needed.
pub fn get_session(
  handler: fn(Result(SessionInfo, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/session", expect(session_decoder(), handler))
}

pub fn get_me(handler: fn(Result(User, ApiError)) -> msg) -> Effect(msg) {
  rsvp.get("/api/me", expect(wrapped_user_decoder(), handler))
}

pub fn get_setup_needed(
  handler: fn(Result(Bool, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/setup", expect(setup_needed_decoder(), handler))
}

fn credentials(username: String, password: String) -> json.Json {
  json.object([
    #("username", json.string(username)),
    #("password", json.string(password)),
  ])
}

pub fn setup(
  username: String,
  password: String,
  handler: fn(Result(User, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.post(
    "/api/setup",
    credentials(username, password),
    expect(wrapped_user_decoder(), handler),
  )
}

pub fn login(
  username: String,
  password: String,
  handler: fn(Result(User, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.post(
    "/api/login",
    credentials(username, password),
    expect(wrapped_user_decoder(), handler),
  )
}

pub fn logout(handler: fn(Result(Nil, ApiError)) -> msg) -> Effect(msg) {
  rsvp.post("/api/logout", json.object([]), expect_nothing(handler))
}
