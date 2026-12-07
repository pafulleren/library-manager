import api
import gleam/option.{type Option, None, Some}
import gleam/uri
import lustre
import lustre/attribute
import lustre/effect.{type Effect}
import lustre/element.{type Element}
import lustre/element/html
import m3e/icon
import modem
import route.{type Route}
import rsvp
import ui/scaffold

pub fn main() -> Nil {
  register_components()
  let app = lustre.application(init, update, view)
  let assert Ok(_) = lustre.start(app, "#app", Nil)
  Nil
}

@external(javascript, "./m3e_ffi.mjs", "register")
fn register_components() -> Nil

// MODEL -----------------------------------------------------------------------

type Model {
  Model(route: Route, health: Option(Result(api.Health, Nil)))
}

fn init(_: Nil) -> #(Model, Effect(Msg)) {
  let route = case modem.initial_uri() {
    Ok(uri) -> route.from_uri(uri)
    Error(_) -> route.Library
  }
  #(
    Model(route:, health: None),
    effect.batch([
      modem.init(fn(uri) { RouteChanged(route.from_uri(uri)) }),
      api.get_health(ApiReturnedHealth),
    ]),
  )
}

// UPDATE ----------------------------------------------------------------------

type Msg {
  RouteChanged(Route)
  UserNavigated(Route)
  ApiReturnedHealth(Result(api.Health, rsvp.Error(String)))
}

fn update(model: Model, msg: Msg) -> #(Model, Effect(Msg)) {
  case msg {
    RouteChanged(route) -> #(Model(..model, route:), effect.none())
    UserNavigated(route) -> #(
      Model(..model, route:),
      modem.push(route.to_path(route), None, None),
    )
    ApiReturnedHealth(Ok(health)) -> #(
      Model(..model, health: Some(Ok(health))),
      effect.none(),
    )
    ApiReturnedHealth(Error(_)) -> #(
      Model(..model, health: Some(Error(Nil))),
      effect.none(),
    )
  }
}

// VIEW ------------------------------------------------------------------------

const destinations = [
  scaffold.Destination(route.Library, "library_books", "Library"),
  scaffold.Destination(route.Add, "add", "Add"),
  scaffold.Destination(route.Settings, "settings", "Settings"),
]

fn view(model: Model) -> Element(Msg) {
  scaffold.view(
    title: route.title(model.route),
    destinations:,
    current: model.route,
    on_navigate: UserNavigated,
    trailing: [view_health(model.health)],
    content: [view_page(model)],
  )
}

fn view_health(health: Option(Result(api.Health, Nil))) -> Element(Msg) {
  let #(class, label, icon_name) = case health {
    None -> #("health pending", "Connecting…", "cloud")
    Some(Ok(api.Health(status: "ok", version:, ..))) -> #(
      "health ok",
      "v" <> version,
      "cloud_done",
    )
    Some(_) -> #("health error", "Server unavailable", "cloud_off")
  }
  html.span([attribute.class(class), attribute.title(label)], [
    icon.new() |> icon.name(icon_name) |> icon.render([]),
    html.span([attribute.class("health-label")], [element.text(label)]),
  ])
}

fn view_page(model: Model) -> Element(Msg) {
  let #(icon_name, heading, text) = case model.route {
    route.Library -> #(
      "library_books",
      "Your library is empty",
      "Books you add will show up here.",
    )
    route.Add -> #(
      "add",
      "Add books",
      "Uploading, scanning and adding by ISBN are coming soon.",
    )
    route.Settings -> #("settings", "Settings", "Nothing to configure yet.")
    route.NotFound -> #(
      "error",
      "Page not found",
      "There's nothing at " <> current_path() <> ".",
    )
  }
  html.div([attribute.class("empty-state")], [
    icon.new() |> icon.name(icon_name) |> icon.render([attribute.class("empty-icon")]),
    html.h2([], [element.text(heading)]),
    html.p([], [element.text(text)]),
  ])
}

fn current_path() -> String {
  case modem.initial_uri() {
    Ok(uri) -> uri.path
    Error(_) -> uri.empty.path
  }
}
