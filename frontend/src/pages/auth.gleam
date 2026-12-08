//// First-run setup and sign-in screens.

import gleam/list
import gleam/option.{type Option, None, Some}
import lustre/attribute
import lustre/element.{type Element}
import lustre/element/html
import lustre/event
import m3e/button
import m3e/button_variant
import m3e/card
import m3e/card_variant
import m3e/form_field
import m3e/form_field_variant
import m3e/icon

pub type Mode {
  Setup
  SignIn
}

pub type Form {
  Form(
    username: String,
    password: String,
    confirm: String,
    /// Message shown above the button (wrong password, lockout, network).
    error: Option(String),
    /// Per-field messages, keyed by field name.
    field_errors: List(#(String, String)),
    submitting: Bool,
  )
}

pub fn empty() -> Form {
  Form(
    username: "",
    password: "",
    confirm: "",
    error: None,
    field_errors: [],
    submitting: False,
  )
}

/// Client-side checks, mirroring the server's rules so users get instant
/// feedback. The server validates again.
pub fn validate(mode: Mode, form: Form) -> List(#(String, String)) {
  let errors = []
  let errors = case form.username {
    "" -> [#("username", "Enter a username"), ..errors]
    _ -> errors
  }
  let errors = case mode {
    Setup ->
      case string_byte_length(form.password) {
        n if n < 8 -> [#("password", "Use at least 8 characters"), ..errors]
        n if n > 72 -> [#("password", "Use at most 72 bytes"), ..errors]
        _ ->
          case form.confirm == form.password {
            True -> errors
            False -> [#("confirm", "Passwords don't match"), ..errors]
          }
      }
    SignIn ->
      case form.password {
        "" -> [#("password", "Enter your password"), ..errors]
        _ -> errors
      }
  }
  list.reverse(errors)
}

@external(javascript, "../auth_ffi.mjs", "byte_length")
fn string_byte_length(s: String) -> Int

pub type Handlers(msg) {
  Handlers(
    on_username: fn(String) -> msg,
    on_password: fn(String) -> msg,
    on_confirm: fn(String) -> msg,
    on_submit: msg,
  )
}

pub fn view(mode: Mode, form: Form, handlers: Handlers(msg)) -> Element(msg) {
  let #(title, intro, action) = case mode {
    Setup -> #(
      "Welcome",
      "Create the administrator account to get started.",
      "Create account",
    )
    SignIn -> #("Sign in", "Sign in to your library.", "Sign in")
  }
  let new_password = case mode {
    Setup -> "new-password"
    SignIn -> "current-password"
  }

  html.div([attribute.class("auth-page")], [
    card.new()
    |> card.variant(card_variant.Outlined)
    |> card.render([attribute.class("auth-card")], [
      html.form(
        [
          card.slot(card.Content),
          attribute.class("auth-form"),
          attribute.novalidate(True),
          event.on_submit(fn(_) { handlers.on_submit }),
        ],
        list.flatten([
          [
            html.div([attribute.class("auth-header")], [
              icon.new()
                |> icon.name(case mode {
                  Setup -> "account_circle"
                  SignIn -> "lock"
                })
                |> icon.render([attribute.class("auth-icon")]),
              html.h1([], [element.text(title)]),
              html.p([], [element.text(intro)]),
            ]),
            field(
              form,
              name: "username",
              label: "Username",
              value: form.username,
              input_type: "text",
              autocomplete: "username",
              on_input: handlers.on_username,
              disabled: form.submitting,
            ),
            field(
              form,
              name: "password",
              label: "Password",
              value: form.password,
              input_type: "password",
              autocomplete: new_password,
              on_input: handlers.on_password,
              disabled: form.submitting,
            ),
          ],
          case mode {
            Setup -> [
              field(
                form,
                name: "confirm",
                label: "Confirm password",
                value: form.confirm,
                input_type: "password",
                autocomplete: "new-password",
                on_input: handlers.on_confirm,
                disabled: form.submitting,
              ),
            ]
            SignIn -> []
          },
          case form.error {
            Some(message) -> [
              html.p([attribute.class("auth-error"), attribute.role("alert")], [
                element.text(message),
              ]),
            ]
            None -> []
          },
          [
            // Lustre builds `new FormData(form, event.submitter)` for every
            // submit event, which throws when the submitter is a custom
            // element such as <m3e-button>. So the M3E button is a plain
            // button that dispatches the submit message itself, and Enter-to-
            // submit goes through this visually hidden native submit button.
            html.button(
              [
                attribute.type_("submit"),
                attribute.class("visually-hidden"),
                attribute.tabindex(-1),
                attribute.aria_hidden(True),
              ],
              [element.text(action)],
            ),
            button.new()
            |> button.variant(button_variant.Filled)
            |> button.disabled(case form.submitting {
              True -> button.IsDisabled
              False -> button.IsNotDisabled
            })
            |> button.render(
              [
                attribute.class("auth-submit"),
                event.on_click(handlers.on_submit),
              ],
              [element.text(action)],
            ),
          ],
        ]),
      ),
    ]),
  ])
}

fn field(
  form: Form,
  name name: String,
  label label: String,
  value value: String,
  input_type input_type: String,
  autocomplete autocomplete: String,
  on_input on_input: fn(String) -> msg,
  disabled disabled: Bool,
) -> Element(msg) {
  let error = list.key_find(form.field_errors, name)
  form_field.new()
  |> form_field.variant(form_field_variant.Outlined)
  |> form_field.error(case error {
    Ok(_) -> form_field.IsError
    Error(_) -> form_field.IsNotError
  })
  |> form_field.render([attribute.class("auth-field")], [
    html.label([form_field.slot(form_field.Label), attribute.for("f-" <> name)], [
      element.text(label),
    ]),
    html.input([
      attribute.id("f-" <> name),
      attribute.name(name),
      attribute.type_(input_type),
      attribute.autocomplete(autocomplete),
      attribute.value(value),
      attribute.disabled(disabled),
      event.on_input(on_input),
    ]),
    case error {
      Ok(message) ->
        html.span([form_field.slot(form_field.Error)], [element.text(message)])
      Error(_) -> element.none()
    },
  ])
}
