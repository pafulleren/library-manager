//// Full-screen EPUB reader page backed by foliate-js (reader_ffi.mjs).

import gleam/dynamic/decode
import gleam/float
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import lustre/attribute
import lustre/effect.{type Effect}
import lustre/element.{type Element}
import lustre/element/html
import lustre/event
import m3e/button
import m3e/button_variant
import m3e/icon
import m3e/icon_button
import m3e/linear_progress_indicator
import m3e/linear_progress_mode

pub type TocItem {
  TocItem(label: String, href: String, depth: Int)
}

pub type State {
  State(
    book_id: Int,
    title: String,
    loading: Bool,
    error: Option(String),
    toc: List(TocItem),
    toc_open: Bool,
    chrome_visible: Bool,
    chapter: String,
    fraction: Float,
    font_size: Int,
    flow: String,
  )
}

pub fn initial(book_id: Int, title: String) -> State {
  State(
    book_id:,
    title:,
    loading: True,
    error: None,
    toc: [],
    toc_open: False,
    chrome_visible: True,
    chapter: "",
    fraction: 0.0,
    font_size: 18,
    flow: "paginated",
  )
}

fn toc_item_decoder() -> decode.Decoder(TocItem) {
  use label <- decode.field("label", decode.string)
  use href <- decode.field("href", decode.string)
  use depth <- decode.field("depth", decode.int)
  decode.success(TocItem(label:, href:, depth:))
}

pub fn decode_toc(raw: String) -> List(TocItem) {
  case json.parse(raw, decode.list(toc_item_decoder())) {
    Ok(items) -> items
    Error(_) -> []
  }
}

// FFI -------------------------------------------------------------------------

@external(javascript, "../reader_ffi.mjs", "mount_reader")
fn do_mount(
  container_id: String,
  file_url: String,
  initial_cfi: String,
  font_size: Int,
  flow: String,
  on_ready: fn(String) -> Nil,
  on_relocate: fn(String, Float, String) -> Nil,
  on_toggle_chrome: fn() -> Nil,
  on_error: fn(String) -> Nil,
) -> Nil

@external(javascript, "../reader_ffi.mjs", "unmount_reader")
fn do_unmount() -> Nil

@external(javascript, "../reader_ffi.mjs", "reader_prev")
fn do_prev() -> Nil

@external(javascript, "../reader_ffi.mjs", "reader_next")
fn do_next() -> Nil

@external(javascript, "../reader_ffi.mjs", "reader_go_to_href")
fn do_go_to_href(href: String) -> Nil

@external(javascript, "../reader_ffi.mjs", "reader_set_font_size")
fn do_set_font_size(px: Int) -> Nil

@external(javascript, "../reader_ffi.mjs", "reader_set_flow")
fn do_set_flow(flow: String) -> Nil

pub fn mount(
  file_url: String,
  initial_cfi: String,
  font_size: Int,
  flow: String,
  on_ready on_ready: fn(List(TocItem)) -> msg,
  on_relocate on_relocate: fn(String, Float, String) -> msg,
  on_toggle_chrome on_toggle_chrome: msg,
  on_error on_error: fn(String) -> msg,
) -> Effect(msg) {
  effect.from(fn(dispatch) {
    do_mount(
      "reader-stage",
      file_url,
      initial_cfi,
      font_size,
      flow,
      fn(toc_json) { dispatch(on_ready(decode_toc(toc_json))) },
      fn(cfi, frac, chap) { dispatch(on_relocate(cfi, frac, chap)) },
      fn() { dispatch(on_toggle_chrome) },
      fn(err) { dispatch(on_error(err)) },
    )
  })
}

pub fn unmount() -> Effect(msg) {
  effect.from(fn(_) { do_unmount() })
}

pub fn prev() -> Effect(msg) {
  effect.from(fn(_) { do_prev() })
}

pub fn next() -> Effect(msg) {
  effect.from(fn(_) { do_next() })
}

pub fn go_to_href(href: String) -> Effect(msg) {
  effect.from(fn(_) { do_go_to_href(href) })
}

pub fn set_font_size(px: Int) -> Effect(msg) {
  effect.from(fn(_) { do_set_font_size(px) })
}

pub fn set_flow(flow: String) -> Effect(msg) {
  effect.from(fn(_) { do_set_flow(flow) })
}

// VIEW ------------------------------------------------------------------------

pub type Handlers(msg) {
  Handlers(
    on_close: msg,
    on_toggle_toc: msg,
    on_go_href: fn(String) -> msg,
    on_prev: msg,
    on_next: msg,
    on_font_smaller: msg,
    on_font_larger: msg,
    on_toggle_flow: msg,
  )
}

pub fn view(state: State, h: Handlers(msg)) -> Element(msg) {
  let pct = float.round(state.fraction *. 100.0)
  let shell_class = case state.chrome_visible || state.toc_open || option.is_some(state.error) {
    True -> "reader-shell"
    False -> "reader-shell chrome-hidden"
  }
  html.div([attribute.class(shell_class)], [
    html.header([attribute.class("reader-bar")], [
      html.div([attribute.class("reader-bar-group")], [
        icon_button.new()
          |> icon_button.render(
            [attribute.aria_label("Back to book"), event.on_click(h.on_close)],
            [icon.new() |> icon.name("arrow_back") |> icon.render([])],
          ),
        icon_button.new()
          |> icon_button.render(
            [
              attribute.aria_label("Table of contents"),
              event.on_click(h.on_toggle_toc),
            ],
            [icon.new() |> icon.name("toc") |> icon.render([])],
          ),
        html.span([attribute.class("reader-title")], [
          element.text(state.title),
        ]),
      ]),
      html.div([attribute.class("reader-bar-group")], [
        icon_button.new()
          |> icon_button.render(
            [
              attribute.aria_label("Decrease font size"),
              event.on_click(h.on_font_smaller),
            ],
            [icon.new() |> icon.name("remove") |> icon.render([])],
          ),
        html.span([attribute.class("muted")], [
          element.text(int.to_string(state.font_size) <> "px"),
        ]),
        icon_button.new()
          |> icon_button.render(
            [
              attribute.aria_label("Increase font size"),
              event.on_click(h.on_font_larger),
            ],
            [icon.new() |> icon.name("add") |> icon.render([])],
          ),
        button.new()
          |> button.variant(button_variant.Text)
          |> button.render([event.on_click(h.on_toggle_flow)], [
            icon.new()
              |> icon.name("view_day")
              |> icon.render([button.slot(button.Icon)]),
            element.text(case state.flow {
              "scrolled" -> "Scroll"
              _ -> "Pages"
            }),
          ]),
      ]),
    ]),
    case state.loading {
      True ->
        linear_progress_indicator.new()
        |> linear_progress_indicator.mode(linear_progress_mode.Indeterminate)
        |> linear_progress_indicator.render([attribute.class("shell-progress")])
      False -> element.none()
    },
    html.div([attribute.class("reader-body")], [
      case state.toc_open {
        True ->
          html.aside([attribute.class("reader-toc")], [
            html.div([attribute.class("section-header")], [
              html.strong([], [element.text("Contents")]),
              icon_button.new()
                |> icon_button.render(
                  [
                    attribute.aria_label("Close contents"),
                    event.on_click(h.on_toggle_toc),
                  ],
                  [icon.new() |> icon.name("close") |> icon.render([])],
                ),
            ]),
            case state.toc {
              [] ->
                html.p([attribute.class("muted")], [
                  element.text("No table of contents."),
                ])
              items ->
                html.ul(
                  [attribute.class("toc-list")],
                  list.map(items, fn(item) {
                    let pad = int.to_string(item.depth * 14) <> "px"
                    html.li([], [
                      html.button(
                        [
                          attribute.type_("button"),
                          attribute.class("toc-btn"),
                          attribute.style("padding-left", pad),
                          event.on_click(h.on_go_href(item.href)),
                        ],
                        [element.text(item.label)],
                      ),
                    ])
                  }),
                )
            },
          ])
        False -> element.none()
      },
      html.div([attribute.class("reader-stage-wrap")], [
        case state.error {
          Some(err) ->
            html.div([attribute.class("empty-state")], [
              icon.new()
                |> icon.name("error")
                |> icon.render([attribute.class("empty-icon")]),
              html.p([], [element.text(err)]),
            ])
          None -> element.none()
        },
        html.div([attribute.id("reader-stage"), attribute.class("reader-stage")], []),
      ]),
    ]),
    html.footer([attribute.class("reader-footer")], [
      icon_button.new()
        |> icon_button.render(
          [attribute.aria_label("Previous page"), event.on_click(h.on_prev)],
          [icon.new() |> icon.name("chevron_left") |> icon.render([])],
        ),
      html.span([attribute.class("reader-status muted")], [
        element.text(case state.chapter {
          "" -> int.to_string(pct) <> "%"
          ch -> ch <> " · " <> int.to_string(pct) <> "%"
        }),
      ]),
      icon_button.new()
        |> icon_button.render(
          [attribute.aria_label("Next page"), event.on_click(h.on_next)],
          [icon.new() |> icon.name("chevron_right") |> icon.render([])],
        ),
    ]),
  ])
}
