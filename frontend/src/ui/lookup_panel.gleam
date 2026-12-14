//// Reusable ISBN / title metadata lookup panel used on both Add and Book detail.

import api.{type LookupCandidate}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string
import gleam/uri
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
    query: String,
    searching: Bool,
    applying: Bool,
    results: Option(List(LookupCandidate)),
    warning: Option(String),
    error: Option(String),
  )
}

pub fn empty() -> State {
  State(
    query: "",
    searching: False,
    applying: False,
    results: None,
    warning: None,
    error: None,
  )
}

pub fn with_query(query: String) -> State {
  State(..empty(), query:)
}

pub type Handlers(msg) {
  Handlers(
    on_query: fn(String) -> msg,
    on_search: msg,
    on_select: fn(LookupCandidate) -> msg,
  )
}

pub fn view(
  state: State,
  action_label: String,
  h: Handlers(msg),
) -> Element(msg) {
  html.div([attribute.class("lookup-panel")], [
    html.form(
      [
        attribute.class("row"),
        event.on_submit(fn(_) { h.on_search }),
      ],
      [
        form_field.new()
          |> form_field.variant(form_field_variant.Outlined)
          |> form_field.render([attribute.class("search-field")], [
            html.label([form_field.slot(form_field.Label)], [
              element.text("ISBN, title, or author"),
            ]),
            icon.new()
              |> icon.name("search")
              |> icon.render([form_field.slot(form_field.Prefix)]),
            html.input([
              attribute.value(state.query),
              attribute.placeholder("e.g. 9780441172719 or Dune"),
              attribute.disabled(state.searching || state.applying),
              event.on_input(h.on_query),
            ]),
          ]),
        html.button(
          [attribute.type_("submit"), attribute.class("visually-hidden")],
          [element.text("Search")],
        ),
        button.new()
          |> button.variant(button_variant.Filled)
          |> button.disabled(case state.searching || state.applying {
            True -> button.IsDisabled
            False -> button.IsNotDisabled
          })
          |> button.render([event.on_click(h.on_search)], [
            icon.new()
              |> icon.name("search")
              |> icon.render([button.slot(button.Icon)]),
            element.text(case state.searching {
              True -> "Searching…"
              False -> "Search"
            }),
          ]),
      ],
    ),
    case state.warning {
      Some(w) ->
        html.div([attribute.class("banner banner-info")], [
          html.span([], [element.text(w)]),
        ])
      None -> element.none()
    },
    case state.error {
      Some(err) ->
        html.p([attribute.class("auth-error"), attribute.role("alert")], [
          element.text(err),
        ])
      None -> element.none()
    },
    case state.results {
      None -> element.none()
      Some([]) ->
        html.p([attribute.class("muted")], [
          element.text("No matching books found."),
        ])
      Some(items) ->
        html.div(
          [attribute.class("lookup-results")],
          list.map(items, fn(c) {
            view_candidate(c, action_label, state.applying, h.on_select)
          }),
        )
    },
  ])
}

fn view_candidate(
  c: LookupCandidate,
  action_label: String,
  applying: Bool,
  on_select: fn(LookupCandidate) -> msg,
) -> Element(msg) {
  let source_label = case c.source {
    "hardcover" -> "Hardcover"
    "openlibrary" -> "Open Library"
    other -> other
  }
  let meta_parts =
    [
      c.publisher,
      c.published,
      c.isbn13,
    ]
    |> list.filter_map(fn(opt) {
      case opt {
        Some(v) -> Ok(v)
        None -> Error(Nil)
      }
    })
  card.new()
  |> card.variant(card_variant.Outlined)
  |> card.render([attribute.class("lookup-item")], [
    html.div([card.slot(card.Content), attribute.class("lookup-item-inner")], [
      html.div([attribute.class("lookup-thumb")], [
        case c.cover_url {
          Some(url) ->
            html.img([
              attribute.src("/api/lookup/cover?url=" <> uri.percent_encode(url)),
              attribute.alt(c.title),
              attribute.attribute("loading", "lazy"),
            ])
          None ->
            html.div([attribute.class("book-cover-placeholder")], [
              icon.new() |> icon.name("book") |> icon.render([]),
            ])
        },
      ]),
      html.div([attribute.class("lookup-info")], [
        html.div([attribute.class("lookup-head")], [
          html.strong([], [element.text(c.title)]),
          html.span([attribute.class("badge")], [element.text(source_label)]),
        ]),
        case c.authors {
          [] -> element.none()
          xs ->
            html.div([attribute.class("muted")], [
              element.text(string.join(xs, ", ")),
            ])
        },
        case c.series, c.series_index {
          Some(s), Some(idx) ->
            html.div([attribute.class("book-series")], [
              element.text(s <> " · #" <> book_card.format_number(idx)),
            ])
          Some(s), None ->
            html.div([attribute.class("book-series")], [element.text(s)])
          _, _ -> element.none()
        },
        case meta_parts {
          [] -> element.none()
          xs ->
            html.div([attribute.class("muted")], [
              element.text(string.join(xs, " · ")),
            ])
        },
        case c.description {
          Some(desc) ->
            html.p([attribute.class("lookup-desc")], [element.text(desc)])
          None -> element.none()
        },
        html.div([attribute.class("row")], [
          button.new()
            |> button.variant(button_variant.Tonal)
            |> button.disabled(case applying {
              True -> button.IsDisabled
              False -> button.IsNotDisabled
            })
            |> button.render([event.on_click(on_select(c))], [
              element.text(action_label),
            ]),
        ]),
      ]),
    ]),
  ])
}
