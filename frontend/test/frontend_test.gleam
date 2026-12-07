import api
import gleam/json
import gleam/uri
import gleeunit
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
