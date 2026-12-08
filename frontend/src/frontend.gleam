import api
import gleam/option.{type Option, None, Some}
import gleam/uri
import lustre
import lustre/attribute
import lustre/effect.{type Effect}
import lustre/element.{type Element}
import lustre/element/html
import lustre/event
import m3e/button
import m3e/button_variant
import m3e/icon
import modem
import pages/auth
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

pub type Session {
  /// Asking the server who we are.
  Checking
  /// No account exists yet: show first-run setup.
  NeedsSetup(auth.Form)
  SignedOut(auth.Form)
  SignedIn(api.User)
  /// The server couldn't be reached while checking the session.
  Offline
}

type Model {
  Model(
    route: Route,
    session: Session,
    health: Option(Result(api.Health, Nil)),
  )
}

fn init(_: Nil) -> #(Model, Effect(Msg)) {
  let route = case modem.initial_uri() {
    Ok(uri) -> route.from_uri(uri)
    Error(_) -> route.Library
  }
  #(
    Model(route:, session: Checking, health: None),
    effect.batch([
      modem.init(fn(uri) { RouteChanged(route.from_uri(uri)) }),
      api.get_session(ApiReturnedSession),
    ]),
  )
}

// UPDATE ----------------------------------------------------------------------

type Msg {
  RouteChanged(Route)
  UserNavigated(Route)
  ApiReturnedHealth(Result(api.Health, rsvp.Error(String)))
  ApiReturnedSession(Result(api.SessionInfo, api.ApiError))
  UserTypedUsername(String)
  UserTypedPassword(String)
  UserTypedConfirm(String)
  UserSubmittedAuth
  ApiReturnedAuth(Result(api.User, api.ApiError))
  UserClickedRetry
  UserClickedSignOut
  ApiReturnedSignOut(Result(Nil, api.ApiError))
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

    // Session check at startup.
    ApiReturnedSession(Ok(api.SessionInfo(user: Some(user), ..))) ->
      signed_in(model, user)
    ApiReturnedSession(Ok(api.SessionInfo(user: None, setup_needed: True))) -> #(
      Model(..model, session: NeedsSetup(auth.empty())),
      effect.none(),
    )
    ApiReturnedSession(Ok(api.SessionInfo(user: None, setup_needed: False))) -> #(
      Model(..model, session: SignedOut(auth.empty())),
      effect.none(),
    )
    ApiReturnedSession(Error(_)) -> #(
      Model(..model, session: Offline),
      effect.none(),
    )
    UserClickedRetry -> #(
      Model(..model, session: Checking),
      api.get_session(ApiReturnedSession),
    )

    // Setup / sign-in form.
    UserTypedUsername(username) ->
      edit_form(model, fn(f) { auth.Form(..f, username:) })
    UserTypedPassword(password) ->
      edit_form(model, fn(f) { auth.Form(..f, password:) })
    UserTypedConfirm(confirm) ->
      edit_form(model, fn(f) { auth.Form(..f, confirm:) })
    UserSubmittedAuth -> submit(model)
    ApiReturnedAuth(Ok(user)) -> signed_in(model, user)
    ApiReturnedAuth(Error(error)) -> auth_failed(model, error)

    UserClickedSignOut -> #(model, api.logout(ApiReturnedSignOut))
    ApiReturnedSignOut(_) -> #(
      Model(..model, session: SignedOut(auth.empty()), health: None),
      effect.none(),
    )
  }
}

fn signed_in(model: Model, user: api.User) -> #(Model, Effect(Msg)) {
  #(Model(..model, session: SignedIn(user)), api.get_health(ApiReturnedHealth))
}

fn edit_form(model: Model, f: fn(auth.Form) -> auth.Form) -> #(Model, Effect(Msg)) {
  let session = case model.session {
    NeedsSetup(form) -> NeedsSetup(f(form))
    SignedOut(form) -> SignedOut(f(form))
    other -> other
  }
  #(Model(..model, session:), effect.none())
}

fn submit(model: Model) -> #(Model, Effect(Msg)) {
  case model.session {
    NeedsSetup(form) -> submit_form(model, auth.Setup, form, NeedsSetup)
    SignedOut(form) -> submit_form(model, auth.SignIn, form, SignedOut)
    _ -> #(model, effect.none())
  }
}

fn submit_form(
  model: Model,
  mode: auth.Mode,
  form: auth.Form,
  wrap: fn(auth.Form) -> Session,
) -> #(Model, Effect(Msg)) {
  case form.submitting, auth.validate(mode, form) {
    True, _ -> #(model, effect.none())
    False, [_, ..] as field_errors -> #(
      Model(..model, session: wrap(auth.Form(..form, field_errors:, error: None))),
      effect.none(),
    )
    False, [] -> {
      let form = auth.Form(..form, field_errors: [], error: None, submitting: True)
      let request = case mode {
        auth.Setup -> api.setup(form.username, form.password, ApiReturnedAuth)
        auth.SignIn -> api.login(form.username, form.password, ApiReturnedAuth)
      }
      #(Model(..model, session: wrap(form)), request)
    }
  }
}

fn auth_failed(model: Model, error: api.ApiError) -> #(Model, Effect(Msg)) {
  let fail = fn(form: auth.Form) {
    let form = auth.Form(..form, submitting: False)
    case error {
      api.Invalid(field, message) ->
        auth.Form(..form, field_errors: [#(field, message)], error: None)
      _ -> auth.Form(..form, error: Some(api.message(error)), password: "")
    }
  }
  case model.session, error {
    // Someone else finished setup in the meantime.
    NeedsSetup(_), api.Failed(409, _) -> #(
      Model(..model, session: SignedOut(auth.empty())),
      effect.none(),
    )
    NeedsSetup(form), _ -> #(
      Model(..model, session: NeedsSetup(fail(form))),
      effect.none(),
    )
    SignedOut(form), _ -> #(
      Model(..model, session: SignedOut(fail(form))),
      effect.none(),
    )
    _, _ -> #(model, effect.none())
  }
}

// VIEW ------------------------------------------------------------------------

const destinations = [
  scaffold.Destination(route.Library, "library_books", "Library"),
  scaffold.Destination(route.Add, "add", "Add"),
  scaffold.Destination(route.Settings, "settings", "Settings"),
]

fn auth_handlers() -> auth.Handlers(Msg) {
  auth.Handlers(
    on_username: UserTypedUsername,
    on_password: UserTypedPassword,
    on_confirm: UserTypedConfirm,
    on_submit: UserSubmittedAuth,
  )
}

fn view(model: Model) -> Element(Msg) {
  case model.session {
    Checking -> scaffold.themed([html.div([attribute.class("splash")], [])])
    Offline -> scaffold.themed([view_offline()])
    NeedsSetup(form) ->
      scaffold.themed([auth.view(auth.Setup, form, auth_handlers())])
    SignedOut(form) ->
      scaffold.themed([auth.view(auth.SignIn, form, auth_handlers())])
    SignedIn(user) ->
      scaffold.view(
        title: route.title(model.route),
        destinations:,
        current: model.route,
        on_navigate: UserNavigated,
        trailing: [view_health(model.health)],
        content: [view_page(model, user)],
      )
  }
}

fn view_offline() -> Element(Msg) {
  html.div([attribute.class("empty-state")], [
    icon.new() |> icon.name("cloud_off") |> icon.render([attribute.class("empty-icon")]),
    html.h2([], [element.text("Can't reach the server")]),
    html.p([], [element.text("Check that it's running, then try again.")]),
    button.new()
      |> button.variant(button_variant.Tonal)
      |> button.render([event.on_click(UserClickedRetry)], [element.text("Retry")]),
  ])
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

fn view_page(model: Model, user: api.User) -> Element(Msg) {
  case model.route {
    route.Settings -> view_settings(user)
    route.Library ->
      empty_state(
        "library_books",
        "Your library is empty",
        "Books you add will show up here.",
      )
    route.Add ->
      empty_state(
        "add",
        "Add books",
        "Uploading, scanning and adding by ISBN are coming soon.",
      )
    route.NotFound ->
      empty_state(
        "error",
        "Page not found",
        "There's nothing at " <> current_path() <> ".",
      )
  }
}

fn view_settings(user: api.User) -> Element(Msg) {
  html.section([attribute.class("settings")], [
    html.h2([], [element.text("Account")]),
    html.div([attribute.class("settings-row")], [
      icon.new() |> icon.name("person") |> icon.render([]),
      html.span([attribute.class("settings-label")], [
        element.text("Signed in as "),
        html.strong([], [element.text(user.username)]),
      ]),
      button.new()
        |> button.variant(button_variant.Outlined)
        |> button.render([event.on_click(UserClickedSignOut)], [
          icon.new()
            |> icon.name("logout")
            |> icon.render([button.slot(button.Icon)]),
          element.text("Sign out"),
        ]),
    ]),
  ])
}

fn empty_state(icon_name: String, heading: String, text: String) -> Element(Msg) {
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
