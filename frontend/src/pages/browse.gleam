//// MPD-style browsing: Books, Authors, Series, Collections and raw Folders.

import api.{
  type AuthorItem, type BookSummary, type CollectionItem, type FolderListing,
  type SeriesItem,
}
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
import route.{type BrowseTab, Authors, Books, Collections, Folders, Series}
import ui/book_card

pub type State {
  State(
    query: String,
    sort: String,
    books: List(BookSummary),
    total: Int,
    authors: List(AuthorItem),
    series: List(SeriesItem),
    collections: List(CollectionItem),
    folder: Option(FolderListing),
    loading: Bool,
  )
}

pub fn empty() -> State {
  State(
    query: "",
    sort: "title",
    books: [],
    total: 0,
    authors: [],
    series: [],
    collections: [],
    folder: None,
    loading: False,
  )
}

pub type Handlers(msg) {
  Handlers(
    on_tab: fn(BrowseTab) -> msg,
    on_query: fn(String) -> msg,
    on_sort: fn(String) -> msg,
    on_scan: fn(String) -> msg,
    on_open_book: fn(Int) -> msg,
  )
}

pub fn view(
  tab: BrowseTab,
  state: State,
  scanning: Bool,
  h: Handlers(msg),
) -> Element(msg) {
  let scan_scope = case tab {
    Folders(path) -> path
    _ -> ""
  }
  html.div([attribute.class("page-stack")], [
    html.div([attribute.class("browse-bar")], [
      html.div([attribute.class("tab-strip")], [
        tab_button("Books", Books, is_books(tab), h.on_tab),
        tab_button("Authors", Authors(None), is_authors(tab), h.on_tab),
        tab_button("Series", Series(None), is_series(tab), h.on_tab),
        tab_button(
          "Collections",
          Collections(None),
          is_collections(tab),
          h.on_tab,
        ),
        tab_button("Folders", Folders(""), is_folders(tab), h.on_tab),
      ]),
      button.new()
        |> button.variant(button_variant.Tonal)
        |> button.disabled(case scanning {
          True -> button.IsDisabled
          False -> button.IsNotDisabled
        })
        |> button.render([event.on_click(h.on_scan(scan_scope))], [
          icon.new()
            |> icon.name("refresh")
            |> icon.render([button.slot(button.Icon)]),
          element.text(case scan_scope {
            "" -> "Scan library"
            _ -> "Scan folder"
          }),
        ]),
    ]),
    case tab {
      Books -> view_books_tab(state, h)
      Authors(None) -> view_authors_list(state.authors, h)
      Authors(Some(name)) ->
        view_filtered_books("Author: " <> name, Authors(None), state.books, h)
      Series(None) -> view_series_list(state.series, h)
      Series(Some(name)) -> view_series_detail(name, state.books, h)
      Collections(None) -> view_collections_list(state.collections, h)
      Collections(Some(name)) ->
        view_filtered_books(
          "Collection: " <> name,
          Collections(None),
          state.books,
          h,
        )
      Folders(_) -> view_folder(state.folder, h)
    },
  ])
}

fn tab_button(
  label: String,
  target: BrowseTab,
  active: Bool,
  on_tab: fn(BrowseTab) -> msg,
) -> Element(msg) {
  button.new()
  |> button.variant(case active {
    True -> button_variant.Filled
    False -> button_variant.Outlined
  })
  |> button.render([event.on_click(on_tab(target))], [element.text(label)])
}

fn is_books(tab: BrowseTab) -> Bool {
  case tab {
    Books -> True
    _ -> False
  }
}

fn is_authors(tab: BrowseTab) -> Bool {
  case tab {
    Authors(_) -> True
    _ -> False
  }
}

fn is_series(tab: BrowseTab) -> Bool {
  case tab {
    Series(_) -> True
    _ -> False
  }
}

fn is_collections(tab: BrowseTab) -> Bool {
  case tab {
    Collections(_) -> True
    _ -> False
  }
}

fn is_folders(tab: BrowseTab) -> Bool {
  case tab {
    Folders(_) -> True
    _ -> False
  }
}

fn view_books_tab(state: State, h: Handlers(msg)) -> Element(msg) {
  html.div([attribute.class("page-stack")], [
    html.div([attribute.class("filter-row")], [
      form_field.new()
        |> form_field.variant(form_field_variant.Outlined)
        |> form_field.render([attribute.class("search-field")], [
          html.label([form_field.slot(form_field.Label)], [
            element.text("Search title, author, series"),
          ]),
          icon.new()
            |> icon.name("search")
            |> icon.render([form_field.slot(form_field.Prefix)]),
          html.input([
            attribute.value(state.query),
            event.on_input(h.on_query),
          ]),
        ]),
      html.select(
        [
          attribute.class("sort-select"),
          attribute.aria_label("Sort books"),
          event.on_input(h.on_sort),
        ],
        [
          sort_opt("title", "Sort: Title", state.sort),
          sort_opt("author", "Sort: Author", state.sort),
          sort_opt("added", "Sort: Recently added", state.sort),
          sort_opt("series", "Sort: Series", state.sort),
        ],
      ),
    ]),
    case state.books {
      [] ->
        html.div([attribute.class("empty-state")], [
          icon.new()
            |> icon.name("library_books")
            |> icon.render([attribute.class("empty-icon")]),
          html.p([], [
            element.text(case state.loading {
              True -> "Loading…"
              False -> "No matching books."
            }),
          ]),
        ])
      books ->
        html.div(
          [attribute.class("book-grid")],
          list.map(books, fn(b) { book_card.view(b, h.on_open_book) }),
        )
    },
  ])
}

fn sort_opt(val: String, label: String, current: String) -> Element(msg) {
  html.option(
    [attribute.value(val), attribute.selected(val == current)],
    label,
  )
}

fn view_filtered_books(
  heading: String,
  back_tab: BrowseTab,
  books: List(BookSummary),
  h: Handlers(msg),
) -> Element(msg) {
  html.div([attribute.class("page-stack")], [
    html.div([attribute.class("sub-header")], [
      button.new()
        |> button.variant(button_variant.Text)
        |> button.render([event.on_click(h.on_tab(back_tab))], [
          icon.new()
            |> icon.name("arrow_back")
            |> icon.render([button.slot(button.Icon)]),
          element.text("Back"),
        ]),
      html.h2([], [element.text(heading)]),
    ]),
    html.div(
      [attribute.class("book-grid")],
      list.map(books, fn(b) { book_card.view(b, h.on_open_book) }),
    ),
  ])
}

type SeriesChunk {
  FlatBooks(List(BookSummary))
  VolumeParts(volume: Float, parts: List(BookSummary))
}

fn chunk_series_books(books: List(BookSummary)) -> List(SeriesChunk) {
  chunk_loop(books, [])
  |> list.reverse
}

fn chunk_loop(
  remaining: List(BookSummary),
  acc: List(SeriesChunk),
) -> List(SeriesChunk) {
  case remaining {
    [] -> acc
    [
      api.BookSummary(
        series_index: Some(vol),
        series_index_end: None,
        series_part: Some(_),
        ..,
      ) as first,
      ..rest
    ] -> {
      let #(more, tail) =
        list.split_while(rest, fn(b) {
          b.series_index == Some(vol)
          && b.series_index_end == None
          && option.is_some(b.series_part)
        })
      chunk_loop(tail, [VolumeParts(vol, [first, ..more]), ..acc])
    }
    [first, ..rest] -> {
      let #(more, tail) =
        list.split_while(rest, fn(b) {
          case b.series_index, b.series_index_end, b.series_part {
            Some(_), None, Some(_) -> False
            _, _, _ -> True
          }
        })
      chunk_loop(tail, [FlatBooks([first, ..more]), ..acc])
    }
  }
}

/// Series detail groups multi-book volume parts under their volume number.
fn view_series_detail(
  name: String,
  books: List(BookSummary),
  h: Handlers(msg),
) -> Element(msg) {
  html.div([attribute.class("page-stack")], [
    html.div([attribute.class("sub-header")], [
      button.new()
        |> button.variant(button_variant.Text)
        |> button.render([event.on_click(h.on_tab(Series(None)))], [
          icon.new()
            |> icon.name("arrow_back")
            |> icon.render([button.slot(button.Icon)]),
          element.text("All series"),
        ]),
      html.h2([], [element.text(name)]),
    ]),
    ..list.map(chunk_series_books(books), fn(chunk) {
      case chunk {
        FlatBooks(bs) ->
          html.div(
            [attribute.class("book-grid")],
            list.map(bs, fn(b) { book_card.view(b, h.on_open_book) }),
          )
        VolumeParts(vol, parts) ->
          html.section([attribute.class("volume-group")], [
            html.h3([attribute.class("volume-heading")], [
              element.text("Volume " <> book_card.format_number(vol)),
            ]),
            html.div(
              [attribute.class("book-grid")],
              list.map(parts, fn(b) { book_card.view(b, h.on_open_book) }),
            ),
          ])
      }
    })
  ])
}

fn view_authors_list(items: List(AuthorItem), h: Handlers(msg)) -> Element(msg) {
  view_index_list(
    items,
    "person",
    fn(a) { a.name },
    fn(a) { a.book_count },
    fn(a) { h.on_tab(Authors(Some(a.name))) },
    "No authors yet.",
  )
}

fn view_series_list(items: List(SeriesItem), h: Handlers(msg)) -> Element(msg) {
  view_index_list(
    items,
    "auto_stories",
    fn(s) { s.name },
    fn(s) { s.book_count },
    fn(s) { h.on_tab(Series(Some(s.name))) },
    "No series yet.",
  )
}

fn view_collections_list(
  items: List(CollectionItem),
  h: Handlers(msg),
) -> Element(msg) {
  view_index_list(
    items,
    "collections_bookmark",
    fn(c) { c.name },
    fn(c) { c.book_count },
    fn(c) { h.on_tab(Collections(Some(c.name))) },
    "No collections yet. Symlinked genre folders appear here automatically.",
  )
}

fn view_index_list(
  items: List(a),
  icon_name: String,
  name_of: fn(a) -> String,
  count_of: fn(a) -> Int,
  on_click: fn(a) -> msg,
  empty_text: String,
) -> Element(msg) {
  case items {
    [] ->
      html.div([attribute.class("empty-state")], [
        html.p([], [element.text(empty_text)]),
      ])
    xs ->
      html.div(
        [attribute.class("index-list")],
        list.map(xs, fn(item) {
          card.new()
          |> card.variant(card_variant.Outlined)
          |> card.actionable(card.IsActionable)
          |> card.render(
            [attribute.class("index-row"), event.on_click(on_click(item))],
            [
              html.div([card.slot(card.Content), attribute.class("index-row-inner")], [
                icon.new() |> icon.name(icon_name) |> icon.render([]),
                html.span([attribute.class("index-name")], [
                  element.text(name_of(item)),
                ]),
                html.span([attribute.class("muted")], [
                  element.text(int.to_string(count_of(item))),
                ]),
                icon.new() |> icon.name("chevron_right") |> icon.render([]),
              ]),
            ],
          )
        }),
      )
  }
}

fn view_folder(listing: Option(FolderListing), h: Handlers(msg)) -> Element(msg) {
  case listing {
    None ->
      html.div([attribute.class("empty-state")], [
        html.p([], [element.text("Loading folder…")]),
      ])
    Some(fl) ->
      html.div([attribute.class("page-stack")], [
        html.div([attribute.class("breadcrumbs")], [
          button.new()
            |> button.variant(button_variant.Text)
            |> button.render([event.on_click(h.on_tab(Folders("")))], [
              icon.new()
                |> icon.name("folder_open")
                |> icon.render([button.slot(button.Icon)]),
              element.text("Library root"),
            ]),
          case fl.path {
            "" -> element.none()
            p ->
              html.span([attribute.class("muted")], [
                element.text("/ " <> string.replace(p, "/", " / ")),
              ])
          },
          case fl.parent {
            Some(parent) ->
              button.new()
              |> button.variant(button_variant.Text)
              |> button.render([event.on_click(h.on_tab(Folders(parent)))], [
                icon.new()
                  |> icon.name("arrow_back")
                  |> icon.render([button.slot(button.Icon)]),
                element.text("Up"),
              ])
            None -> element.none()
          },
        ]),
        case fl.folders {
          [] -> element.none()
          folders ->
            html.div(
              [attribute.class("index-list")],
              list.map(folders, fn(f) {
                card.new()
                |> card.variant(card_variant.Outlined)
                |> card.actionable(card.IsActionable)
                |> card.render(
                  [
                    attribute.class("index-row"),
                    event.on_click(h.on_tab(Folders(f.path))),
                  ],
                  [
                    html.div(
                      [card.slot(card.Content), attribute.class("index-row-inner")],
                      [
                        icon.new() |> icon.name("folder") |> icon.render([]),
                        html.span([attribute.class("index-name")], [
                          element.text(f.name),
                        ]),
                        case f.is_symlink {
                          True ->
                            html.span([attribute.class("badge")], [
                              element.text("Link"),
                            ])
                          False -> element.none()
                        },
                        icon.new()
                          |> icon.name("chevron_right")
                          |> icon.render([]),
                      ],
                    ),
                  ],
                )
              }),
            )
        },
        case fl.books {
          [] ->
            case fl.folders {
              [] ->
                html.div([attribute.class("empty-state")], [
                  html.p([], [element.text("This folder is empty.")]),
                ])
              _ -> element.none()
            }
          books ->
            html.div(
              [attribute.class("book-grid")],
              list.map(books, fn(b) { book_card.view(b, h.on_open_book) }),
            )
        },
      ])
  }
}
