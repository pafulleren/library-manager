//// Dashboard (home page): recently added books and "Needs attention".

import api.{
  type ContinueReadingItem, type Dashboard, type LibraryEvent,
  type MissingSeriesItem,
}
import gleam/float
import gleam/int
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
import m3e/icon
import ui/book_card

pub type Handlers(msg) {
  Handlers(
    on_open_book: fn(Int) -> msg,
    on_read_book: fn(Int) -> msg,
    on_apply_all_series: msg,
    on_open_browse: msg,
    on_open_add: msg,
    on_open_events: msg,
  )
}

pub fn view(
  dashboard: Option(Dashboard),
  applying_series: Bool,
  h: Handlers(msg),
) -> Element(msg) {
  case dashboard {
    None ->
      html.div([attribute.class("empty-state")], [
        html.p([], [element.text("Loading dashboard…")]),
      ])
    Some(d) -> {
      let has_attention =
        d.missing_books != []
        || d.missing_series != []
        || d.changed_events != []
      html.div([attribute.class("page-stack")], [
        case d.continue_reading {
          [] -> element.none()
          items -> view_continue_reading(items, h)
        },
        case has_attention {
          True -> view_attention(d, applying_series, h)
          False -> element.none()
        },
        html.section([attribute.class("section")], [
          html.div([attribute.class("section-header")], [
            html.h2([], [element.text("Recently added")]),
            button.new()
              |> button.variant(button_variant.Text)
              |> button.render([event.on_click(h.on_open_browse)], [
                element.text("Browse library"),
              ]),
          ]),
          case d.recently_added {
            [] ->
              html.div([attribute.class("empty-state")], [
                icon.new()
                  |> icon.name("library_books")
                  |> icon.render([attribute.class("empty-icon")]),
                html.h2([], [element.text("Your library is empty")]),
                html.p([], [
                  element.text("Upload an EPUB or scan your library folder to get started."),
                ]),
                html.div([attribute.class("row")], [
                  button.new()
                    |> button.variant(button_variant.Filled)
                    |> button.render([event.on_click(h.on_open_add)], [
                      icon.new()
                        |> icon.name("upload")
                        |> icon.render([button.slot(button.Icon)]),
                      element.text("Add books"),
                    ]),
                  button.new()
                    |> button.variant(button_variant.Tonal)
                    |> button.render([event.on_click(h.on_open_browse)], [
                      element.text("Open Browse"),
                    ]),
                ]),
              ])
            books ->
              html.div(
                [attribute.class("book-grid")],
                list.map(books, fn(b) { book_card.view(b, h.on_open_book) }),
              )
          },
        ]),
      ])
    }
  }
}

fn view_continue_reading(
  items: List(ContinueReadingItem),
  h: Handlers(msg),
) -> Element(msg) {
  html.section([attribute.class("section")], [
    html.div([attribute.class("section-header")], [
      html.h2([], [element.text("Continue reading")]),
    ]),
    html.div(
      [attribute.class("book-grid")],
      list.map(items, fn(item) {
        let pct = float.round(item.progress.fraction *. 100.0)
        let width_str = int.to_string(pct) <> "%"
        html.div([attribute.class("continue-wrap")], [
          book_card.view(item.book, h.on_read_book),
          html.div([attribute.class("continue-bar")], [
            html.div([attribute.class("progress-track")], [
              html.div(
                [
                  attribute.class("progress-fill"),
                  attribute.style("width", width_str),
                ],
                [],
              ),
            ]),
            html.span([attribute.class("muted")], [
              element.text(case item.progress.chapter {
                Some(ch) -> ch <> " · " <> width_str
                None -> width_str
              }),
            ]),
          ]),
        ])
      }),
    ),
  ])
}

fn view_attention(
  d: Dashboard,
  applying_series: Bool,
  h: Handlers(msg),
) -> Element(msg) {
  html.section([attribute.class("section")], [
    html.div([attribute.class("section-header")], [
      html.h2([], [element.text("Needs attention")]),
    ]),
    html.div([attribute.class("attention-grid")], [
      case d.missing_series {
        [] -> element.none()
        items -> view_missing_series_card(items, applying_series, h)
      },
      case d.missing_books {
        [] -> element.none()
        books ->
          card.new()
          |> card.variant(card_variant.Outlined)
          |> card.render([attribute.class("attention-card")], [
            html.div([card.slot(card.Content), attribute.class("attention-body")], [
              html.div([attribute.class("attention-title")], [
                icon.new() |> icon.name("link_off") |> icon.render([]),
                element.text(
                  int.to_string(list.length(books)) <> " missing file(s)",
                ),
              ]),
              html.ul(
                [attribute.class("compact-list")],
                list.take(books, 5)
                  |> list.map(fn(b) {
                    html.li([], [
                      html.a(
                        [
                          attribute.href("#"),
                          event.on_click(h.on_open_book(b.id))
                            |> event.prevent_default,
                        ],
                        [element.text(b.title)],
                      ),
                    ])
                  }),
              ),
            ]),
          ])
      },
      case d.changed_events {
        [] -> element.none()
        evs -> view_changed_card(evs, h)
      },
    ]),
  ])
}

fn view_missing_series_card(
  items: List(MissingSeriesItem),
  applying: Bool,
  h: Handlers(msg),
) -> Element(msg) {
  let count = list.length(items)
  card.new()
  |> card.variant(card_variant.Outlined)
  |> card.render([attribute.class("attention-card")], [
    html.div([card.slot(card.Content), attribute.class("attention-body")], [
      html.div([attribute.class("attention-title")], [
        icon.new() |> icon.name("warning") |> icon.render([]),
        element.text(
          int.to_string(count) <> " book(s) have folder series suggestions",
        ),
      ]),
      html.ul(
        [attribute.class("compact-list")],
        list.take(items, 5)
          |> list.map(fn(item) {
            html.li([], [
              html.a(
                [
                  attribute.href("#"),
                  event.on_click(h.on_open_book(item.book.id))
                    |> event.prevent_default,
                ],
                [element.text(item.book.title)],
              ),
              html.span([attribute.class("muted")], [
                element.text(" → " <> book_card.format_suggestion(item.suggestion)),
              ]),
            ])
          }),
      ),
      button.new()
        |> button.variant(button_variant.Tonal)
        |> button.disabled(case applying {
          True -> button.IsDisabled
          False -> button.IsNotDisabled
        })
        |> button.render([event.on_click(h.on_apply_all_series)], [
          element.text("Use folder for all " <> int.to_string(count)),
        ]),
    ]),
  ])
}

fn view_changed_card(
  events: List(LibraryEvent),
  h: Handlers(msg),
) -> Element(msg) {
  card.new()
  |> card.variant(card_variant.Outlined)
  |> card.render([attribute.class("attention-card")], [
    html.div([card.slot(card.Content), attribute.class("attention-body")], [
      html.div([attribute.class("attention-title")], [
        icon.new() |> icon.name("notifications") |> icon.render([]),
        element.text(
          int.to_string(list.length(events)) <> " file(s) changed on disk",
        ),
      ]),
      button.new()
        |> button.variant(button_variant.Text)
        |> button.render([event.on_click(h.on_open_events)], [
          element.text("View notifications"),
        ]),
    ]),
  ])
}
