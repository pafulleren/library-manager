import api
import gleam/http/response
import gleam/json
import gleam/option.{None, Some}
import gleam/uri
import gleeunit
import pages/auth
import route
import ui/book_card

pub fn main() -> Nil {
  gleeunit.main()
}

fn parse(path: String) -> route.Route {
  let assert Ok(u) = uri.parse("http://localhost" <> path)
  route.from_uri(u)
}

pub fn route_from_uri_test() {
  assert parse("/") == route.Home
  assert parse("/browse") == route.Browse(route.Books)
  assert parse("/authors") == route.Browse(route.Authors(None))
  assert parse("/authors/Ursula%20K.%20Le%20Guin")
    == route.Browse(route.Authors(Some("Ursula K. Le Guin")))
  assert parse("/series/Earthsea")
    == route.Browse(route.Series(Some("Earthsea")))
  assert parse("/collections/Fantasy")
    == route.Browse(route.Collections(Some("Fantasy")))
  assert parse("/folders") == route.Browse(route.Folders(""))
  assert parse("/folders/Fantasy/Earthsea")
    == route.Browse(route.Folders("Fantasy/Earthsea"))
  assert parse("/books/42") == route.Book(42)
  assert parse("/books/42/read") == route.ReadBook(42)
  assert parse("/books/42/edit") == route.EditBook(42)
  assert parse("/books/abc") == route.NotFound
  assert parse("/add") == route.Add
  assert parse("/settings") == route.Settings
  assert parse("/settings/") == route.Settings
  assert parse("/nope") == route.NotFound
}

pub fn route_round_trip_test() {
  let routes = [
    route.Home,
    route.Browse(route.Books),
    route.Browse(route.Authors(None)),
    route.Browse(route.Authors(Some("Frank Herbert"))),
    route.Browse(route.Series(Some("Dune"))),
    route.Browse(route.Collections(Some("Sci-Fi"))),
    route.Browse(route.Folders("")),
    route.Browse(route.Folders("Sci-Fi/Dune")),
    route.Book(7),
    route.ReadBook(7),
    route.EditBook(7),
    route.Add,
    route.Settings,
  ]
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

pub fn series_badge_formatting_test() {
  assert book_card.format_series_badge(Some(1.0), None, None, 1) == Some("#1")
  assert book_card.format_series_badge(Some(8.5), None, None, 1)
    == Some("#8.5")
  assert book_card.format_series_badge(Some(1.0), Some(3.0), None, 1)
    == Some("Omnibus · #1–3")
  assert book_card.format_series_badge(Some(8.0), None, Some(1), 2)
    == Some("#8 · Part 1 of 2")
  assert book_card.format_series_badge(Some(8.0), None, Some(1), 1)
    == Some("#8 · Part 1")
  assert book_card.format_series_badge(None, None, None, 0) == None
}

pub fn suggestion_formatting_test() {
  assert book_card.format_suggestion(api.SeriesSuggestion(
      series: Some("Dune"),
      index: Some(1.0),
      index_end: Some(3.0),
      part: None,
      pattern: None,
    ))
    == "Dune #1–3"
  assert book_card.format_suggestion(api.SeriesSuggestion(
      series: Some("Monogatari"),
      index: Some(8.0),
      index_end: None,
      part: Some(2),
      pattern: None,
    ))
    == "Monogatari #8 Part 2"
}

pub fn book_summary_decoder_test() {
  let body =
    "{\"id\":1,\"title\":\"Dune\",\"sort_title\":\"dune\",\"authors\":[\"Frank Herbert\"],\"series\":\"Dune\",\"series_index\":1,\"series_index_end\":null,\"series_part\":null,\"series_part_total\":0,\"has_cover\":true,\"missing\":false,\"collections\":[\"Sci-Fi\"],\"added_at\":\"2026-01-01T00:00:00Z\"}"
  let assert Ok(b) = json.parse(body, api.book_summary_decoder())
  assert b.id == 1
  assert b.title == "Dune"
  assert b.series == Some("Dune")
  assert b.series_index == Some(1.0)
  assert b.collections == ["Sci-Fi"]
}

pub fn lookup_candidate_decoder_test() {
  let body =
    "{\"title\":\"Dune\",\"subtitle\":null,\"authors\":[\"Frank Herbert\"],\"description\":\"Arrakis\",\"publisher\":\"Ace\",\"published\":\"1965\",\"language\":\"en\",\"isbn13\":\"9780441172719\",\"page_count\":688,\"series\":\"Dune Chronicles\",\"series_index\":1,\"cover_url\":\"https://assets.hardcover.app/dune.jpg\",\"source\":\"hardcover\"}"
  let assert Ok(c) = json.parse(body, api.lookup_candidate_decoder())
  assert c.title == "Dune"
  assert c.authors == ["Frank Herbert"]
  assert c.series == Some("Dune Chronicles")
  assert c.series_index == Some(1.0)
  assert c.source == "hardcover"
}

pub fn reading_progress_decoder_test() {
  let body =
    "{\"cfi\":\"epubcfi(/6/4!/4/2)\",\"fraction\":0.42,\"chapter\":\"Chapter 2\",\"updated_at\":\"2026-01-01T00:00:00Z\"}"
  let assert Ok(p) = json.parse(body, api.reading_progress_decoder())
  assert p.cfi == "epubcfi(/6/4!/4/2)"
  assert p.fraction == 0.42
  assert p.chapter == Some("Chapter 2")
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
