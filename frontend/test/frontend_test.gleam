import api
import gleam/http/response
import gleam/json
import gleam/uri
import gleeunit
import pages/auth
import route

pub fn main() -> Nil {
  gleeunit.main()
}

fn parse(path: String) -> route.Route {
  let assert Ok(u) = uri.parse("http://localhost" <> path)
  route.from_uri(u)
}

pub fn route_from_uri_test() {
  assert parse("/") == route.Library
  assert parse("/add") == route.Add
  assert parse("/settings") == route.Settings
  assert parse("/settings/") == route.Settings
  assert parse("/nope") == route.NotFound
}

pub fn route_round_trip_test() {
  let routes = [route.Library, route.Add, route.Settings]
  let assert True = {
    routes
    |> list_all(fn(r) { parse(route.to_path(r)) == r })
  }
}

pub fn health_decoder_test() {
  let body = "{\"status\":\"ok\",\"version\":\"1.2.3\",\"db\":\"ok\"}"
  assert json.parse(body, api.health_decoder())
    == Ok(api.Health(status: "ok", version: "1.2.3", db: "ok"))
}

pub fn health_decoder_rejects_missing_fields_test() {
  let assert Error(_) = json.parse("{\"status\":\"ok\"}", api.health_decoder())
}

fn list_all(items: List(a), pred: fn(a) -> Bool) -> Bool {
  case items {
    [] -> True
    [x, ..rest] -> pred(x) && list_all(rest, pred)
  }
}

// Accounts ---------------------------------------------------------------------

fn form(username: String, password: String, confirm: String) -> auth.Form {
  auth.Form(..auth.empty(), username:, password:, confirm:)
}

pub fn setup_validation_test() {
  assert auth.validate(auth.Setup, form("admin", "long enough", "long enough"))
    == []
  assert auth.validate(auth.Setup, form("", "long enough", "long enough"))
    == [#("username", "Enter a username")]
  assert auth.validate(auth.Setup, form("admin", "short", "short"))
    == [#("password", "Use at least 8 characters")]
  assert auth.validate(auth.Setup, form("admin", "long enough", "different"))
    == [#("confirm", "Passwords don't match")]
}

pub fn password_limit_is_in_bytes_test() {
  // 24 three-byte characters = 72 bytes: allowed. One more: too long.
  let ok = repeat("€", 24)
  let too_long = repeat("€", 25)
  assert auth.validate(auth.Setup, form("admin", ok, ok)) == []
  assert auth.validate(auth.Setup, form("admin", too_long, too_long))
    == [#("password", "Use at most 72 bytes")]
}

pub fn sign_in_validation_test() {
  assert auth.validate(auth.SignIn, form("admin", "x", "")) == []
  assert auth.validate(auth.SignIn, form("admin", "", ""))
    == [#("password", "Enter your password")]
}

fn error_response(status: Int, body: String) -> api.ApiError {
  response.new(status)
  |> response.set_body(body)
  |> api.error_from_response
}

pub fn api_error_mapping_test() {
  assert error_response(401, "{\"error\":\"Incorrect username or password\"}")
    == api.Unauthorized("Incorrect username or password")
  assert error_response(
      422,
      "{\"error\":\"Use at least 8 characters\",\"field\":\"password\"}",
    )
    == api.Invalid("password", "Use at least 8 characters")
  assert error_response(429, "{\"error\":\"Slow down\",\"retry_after\":42}")
    == api.TooManyAttempts("Slow down", 42)
  assert error_response(409, "{\"error\":\"Setup is already complete\"}")
    == api.Failed(409, "Setup is already complete")
  // Non-JSON error bodies (e.g. from a reverse proxy) still map to something.
  assert error_response(502, "<html>Bad Gateway</html>")
    == api.Failed(502, "Something went wrong")
}

fn repeat(s: String, n: Int) -> String {
  case n {
    0 -> ""
    _ -> s <> repeat(s, n - 1)
  }
}
