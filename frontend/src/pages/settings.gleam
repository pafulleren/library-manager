//// Settings page: account, naming patterns (with live preview), removed books.

import api.{type ExcludedItem, type NamingPatterns, type NamingPreview, type User}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string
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
import ui/book_card

pub type State {
  State(
    genres_dir: String,
    hardcover_configured: Bool,
    hardcover_source: String,
    hardcover_token_input: String,
    library_error: Option(String),
    saving_library: Bool,
    folder_text: String,
    file_text: String,
    preview: Option(NamingPreview),
    error: Option(String),
    saving: Bool,
    excluded: List(ExcludedItem),
  )
}

pub fn empty() -> State {
  State(
    genres_dir: "",
    hardcover_configured: False,
    hardcover_source: "none",
    hardcover_token_input: "",
    library_error: None,
    saving_library: False,
    folder_text: "",
    file_text: "",
    preview: None,
    error: None,
    saving: False,
    excluded: [],
  )
}

pub fn from_library_settings(
  state: State,
  s: api.LibrarySettings,
) -> State {
  State(
    ..state,
    genres_dir: s.genres_dir,
    hardcover_configured: s.hardcover_configured,
    hardcover_source: s.hardcover_source,
    library_error: None,
  )
}

pub fn from_patterns(state: State, p: NamingPatterns) -> State {
  State(
    ..state,
    folder_text: string.join(p.folder_patterns, "\n"),
    file_text: string.join(p.file_patterns, "\n"),
    error: None,
  )
}

pub fn to_patterns(state: State) -> NamingPatterns {
  let lines = fn(s) {
    string.split(s, "\n")
    |> list.map(string.trim)
    |> list.filter(fn(l) { l != "" })
  }
  api.NamingPatterns(
    folder_patterns: lines(state.folder_text),
    file_patterns: lines(state.file_text),
  )
}

pub type Handlers(msg) {
  Handlers(
    on_sign_out: msg,
    on_open_android_settings: msg,
    on_genres_dir: fn(String) -> msg,
    on_save_library: msg,
    on_hardcover_token: fn(String) -> msg,
    on_save_hardcover_token: msg,
    on_clear_hardcover_token: msg,
    on_folder_text: fn(String) -> msg,
    on_file_text: fn(String) -> msg,
    on_preview: msg,
    on_save_naming: msg,
    on_restore_excluded: fn(String) -> msg,
  )
}

pub fn view(
  user: User,
  state: State,
  is_android: Bool,
  h: Handlers(msg),
) -> Element(msg) {
  html.div([attribute.class("page-stack settings")], [
    case is_android {
      True ->
        html.section([attribute.class("section")], [
          html.h2([], [element.text("Android app")]),
          html.p([attribute.class("muted")], [
            element.text(
              "Choose your library folder, toggle LAN access, or export/import a data backup.",
            ),
          ]),
          html.div([attribute.class("row")], [
            button.new()
              |> button.variant(button_variant.Tonal)
              |> button.render([event.on_click(h.on_open_android_settings)], [
                icon.new()
                  |> icon.name("folder_open")
                  |> icon.render([button.slot(button.Icon)]),
                element.text("Storage & server settings"),
              ]),
          ]),
        ])
      False -> element.none()
    },
    html.section([attribute.class("section")], [
      html.h2([], [element.text("Account")]),
      html.div([attribute.class("settings-row")], [
        icon.new() |> icon.name("person") |> icon.render([]),
        html.span([attribute.class("settings-label")], [
          element.text("Signed in as "),
          html.strong([], [element.text(user.username)]),
        ]),
        button.new()
          |> button.variant(button_variant.Outlined)
          |> button.render([event.on_click(h.on_sign_out)], [
            icon.new()
              |> icon.name("logout")
              |> icon.render([button.slot(button.Icon)]),
            element.text("Sign out"),
          ]),
      ]),
    ]),
    html.section([attribute.class("section")], [
      html.h2([], [element.text("Library")]),
      html.p([attribute.class("muted")], [
        element.text(
          "Relative subfolder inside your library containing genre folders (e.g. \"Genres\" for Genres/Fantasy/<series>). Leave empty to use top-level symlinked folders.",
        ),
      ]),
      html.div([attribute.class("row")], [
        form_field.new()
          |> form_field.variant(form_field_variant.Outlined)
          |> form_field.render([attribute.class("search-field")], [
            html.label([form_field.slot(form_field.Label)], [
              element.text("Genres directory"),
            ]),
            html.input([
              attribute.value(state.genres_dir),
              attribute.placeholder("e.g. Genres"),
              attribute.disabled(state.saving_library),
              event.on_input(h.on_genres_dir),
            ]),
          ]),
        button.new()
          |> button.variant(button_variant.Filled)
          |> button.disabled(case state.saving_library {
            True -> button.IsDisabled
            False -> button.IsNotDisabled
          })
          |> button.render([event.on_click(h.on_save_library)], [
            element.text("Save"),
          ]),
      ]),
      case state.library_error {
        Some(err) ->
          html.p([attribute.class("auth-error"), attribute.role("alert")], [
            element.text(err),
          ])
        None -> element.none()
      },
      html.h3([], [element.text("Metadata lookup (Hardcover)")]),
      html.p([attribute.class("muted")], [
        element.text(case state.hardcover_source {
          "settings" ->
            "Hardcover API token is configured in Settings (Open Library is used as fallback)."
          "env" ->
            "Hardcover API token is configured via LIBRARY_MANAGER_HARDCOVER_TOKEN (Open Library is used as fallback)."
          _ ->
            "No Hardcover API token set — using Open Library. Add a token from hardcover.app/account/api for richer series metadata and covers."
        }),
      ]),
      html.div([attribute.class("row")], [
        form_field.new()
          |> form_field.variant(form_field_variant.Outlined)
          |> form_field.render([attribute.class("search-field")], [
            html.label([form_field.slot(form_field.Label)], [
              element.text(case state.hardcover_configured {
                True -> "Replace Hardcover API token"
                False -> "Hardcover API token"
              }),
            ]),
            html.input([
              attribute.type_("password"),
              attribute.value(state.hardcover_token_input),
              attribute.placeholder("Paste token from hardcover.app/account/api"),
              attribute.disabled(state.saving_library),
              event.on_input(h.on_hardcover_token),
            ]),
          ]),
        button.new()
          |> button.variant(button_variant.Tonal)
          |> button.disabled(case
            state.saving_library || string.trim(state.hardcover_token_input) == ""
          {
            True -> button.IsDisabled
            False -> button.IsNotDisabled
          })
          |> button.render([event.on_click(h.on_save_hardcover_token)], [
            element.text("Save token"),
          ]),
        case state.hardcover_source == "settings" {
          True ->
            button.new()
            |> button.variant(button_variant.Text)
            |> button.disabled(case state.saving_library {
              True -> button.IsDisabled
              False -> button.IsNotDisabled
            })
            |> button.render([event.on_click(h.on_clear_hardcover_token)], [
              element.text("Clear"),
            ])
          False -> element.none()
        },
      ]),
    ]),
    html.section([attribute.class("section")], [
      html.h2([], [element.text("Naming patterns")]),
      html.p([attribute.class("muted")], [
        element.text(
          "One pattern per line; first match wins. Placeholders: {series}, {index} (supports ranges like 1-3), {part}, {title}, {*}.",
        ),
      ]),
      html.div([attribute.class("naming-grid")], [
        html.label([attribute.class("naming-col")], [
          html.span([], [element.text("Folder patterns (parent folder)")]),
          html.textarea(
            [
              attribute.class("pattern-textarea"),
              attribute.rows(5),
              event.on_input(h.on_folder_text),
            ],
            state.folder_text,
          ),
        ]),
        html.label([attribute.class("naming-col")], [
          html.span([], [element.text("File patterns (filename or title)")]),
          html.textarea(
            [
              attribute.class("pattern-textarea"),
              attribute.rows(8),
              event.on_input(h.on_file_text),
            ],
            state.file_text,
          ),
        ]),
      ]),
      case state.error {
        Some(err) ->
          html.p([attribute.class("auth-error"), attribute.role("alert")], [
            element.text(err),
          ])
        None -> element.none()
      },
      html.div([attribute.class("row")], [
        button.new()
          |> button.variant(button_variant.Tonal)
          |> button.render([event.on_click(h.on_preview)], [
            element.text("Preview matches"),
          ]),
        button.new()
          |> button.variant(button_variant.Filled)
          |> button.disabled(case state.saving {
            True -> button.IsDisabled
            False -> button.IsNotDisabled
          })
          |> button.render([event.on_click(h.on_save_naming)], [
            element.text("Save patterns"),
          ]),
      ]),
      case state.preview {
        Some(prev) ->
          card.new()
          |> card.variant(card_variant.Outlined)
          |> card.render([attribute.class("preview-card")], [
            html.div([card.slot(card.Content), attribute.class("preview-body")], [
              html.p([], [
                element.text(
                  "Matches "
                  <> int.to_string(prev.matched)
                  <> " of "
                  <> int.to_string(prev.total_without_series)
                  <> " book(s) without series info.",
                ),
              ]),
              html.ul(
                [attribute.class("compact-list")],
                list.map(prev.samples, fn(s) {
                  html.li([], [
                    html.code([], [element.text(s.path)]),
                    html.span([], [
                      element.text(" → " <> book_card.format_suggestion(s.suggestion)),
                    ]),
                  ])
                }),
              ),
            ]),
          ])
        None -> element.none()
      },
    ]),
    html.section([attribute.class("section")], [
      html.h2([], [element.text("Data backup")]),
      html.p([attribute.class("muted")], [
        element.text(
          "Download a zip snapshot of your database (metadata, settings, reading progress) and cached covers. Login sessions are excluded.",
        ),
      ]),
      html.div([attribute.class("row")], [
        html.a(
          [attribute.class("download-link"), attribute.href("/api/backup")],
          [
            icon.new() |> icon.name("download") |> icon.render([]),
            element.text("Download backup (.zip)"),
          ],
        ),
      ]),
    ]),
    html.section([attribute.class("section")], [
      html.h2([], [element.text("Removed books")]),
      case state.excluded {
        [] ->
          html.p([attribute.class("muted")], [
            element.text("Books you remove from the catalogue appear here so scans skip them."),
          ])
        items ->
          html.div(
            [attribute.class("file-list")],
            list.map(items, fn(item) {
              html.div([attribute.class("file-row")], [
                html.span([attribute.class("file-path")], [
                  element.text(option.unwrap(item.title, item.path)),
                ]),
                button.new()
                  |> button.variant(button_variant.Text)
                  |> button.render(
                    [event.on_click(h.on_restore_excluded(item.sha256))],
                    [
                      icon.new()
                        |> icon.name("restore_from_trash")
                        |> icon.render([button.slot(button.Icon)]),
                      element.text("Restore"),
                    ],
                  ),
              ])
            }),
          )
      },
    ]),
  ])
}
