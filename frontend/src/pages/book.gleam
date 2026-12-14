//// Book detail and metadata edit views.

import api.{type BookDetail}
import gleam/float
import gleam/int
import gleam/json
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
import ui/lookup_panel

pub type EditForm {
  EditForm(
    title: String,
    authors: String,
    publisher: String,
    published: String,
    language: String,
    isbn13: String,
    series: String,
    series_index: String,
    series_index_end: String,
    series_part: String,
    description: String,
    saving: Bool,
  )
}

pub fn form_from_detail(d: BookDetail) -> EditForm {
  let fstr = fn(opt) {
    case opt {
      Some(f) -> book_card.format_number(f)
      None -> ""
    }
  }
  let istr = fn(opt) {
    case opt {
      Some(i) -> int.to_string(i)
      None -> ""
    }
  }
  EditForm(
    title: d.title,
    authors: string.join(d.authors, ", "),
    publisher: option.unwrap(d.publisher, ""),
    published: option.unwrap(d.published, ""),
    language: option.unwrap(d.language, ""),
    isbn13: option.unwrap(d.isbn13, ""),
    series: option.unwrap(d.series, ""),
    series_index: fstr(d.series_index),
    series_index_end: fstr(d.series_index_end),
    series_part: istr(d.series_part),
    description: option.unwrap(d.description, ""),
    saving: False,
  )
}

fn opt_str_json(s: String) -> json.Json {
  case string.trim(s) {
    "" -> json.null()
    t -> json.string(t)
  }
}

fn opt_num_json(s: String) -> json.Json {
  let t = string.trim(s)
  case float.parse(t) {
    Ok(f) -> json.float(f)
    Error(_) ->
      case int.parse(t) {
        Ok(i) -> json.int(i)
        Error(_) -> json.null()
      }
  }
}

fn opt_int_json(s: String) -> json.Json {
  case int.parse(string.trim(s)) {
    Ok(i) -> json.int(i)
    Error(_) -> json.null()
  }
}

pub fn form_to_json(f: EditForm) -> json.Json {
  let authors =
    string.split(f.authors, ",")
    |> list.map(string.trim)
    |> list.filter(fn(s) { s != "" })
  json.object([
    #("title", json.string(string.trim(f.title))),
    #("authors", json.array(authors, json.string)),
    #("publisher", opt_str_json(f.publisher)),
    #("published", opt_str_json(f.published)),
    #("language", opt_str_json(f.language)),
    #("isbn13", opt_str_json(f.isbn13)),
    #("series", opt_str_json(f.series)),
    #("series_index", opt_num_json(f.series_index)),
    #("series_index_end", opt_num_json(f.series_index_end)),
    #("series_part", opt_int_json(f.series_part)),
    #("description", opt_str_json(f.description)),
  ])
}

pub type DetailHandlers(msg) {
  DetailHandlers(
    on_back: msg,
    on_read: fn(Int) -> msg,
    on_edit: fn(Int) -> msg,
    on_toggle_enrich: msg,
    on_enrich_query: fn(String) -> msg,
    on_enrich_search: msg,
    on_enrich_apply: fn(api.LookupCandidate) -> msg,
    on_apply_folder_series: fn(Int) -> msg,
    on_request_delete: msg,
    on_cancel_delete: msg,
    on_confirm_delete: fn(Int) -> msg,
  )
}

pub fn view_detail(
  detail: Option(BookDetail),
  confirm_delete: Bool,
  enrich_state: Option(lookup_panel.State),
  h: DetailHandlers(msg),
) -> Element(msg) {
  case detail {
    None ->
      html.div([attribute.class("empty-state")], [
        html.p([], [element.text("Loading book…")]),
      ])
    Some(d) ->
      html.div([attribute.class("page-stack book-detail")], [
        html.div([attribute.class("sub-header")], [
          button.new()
            |> button.variant(button_variant.Text)
            |> button.render([event.on_click(h.on_back)], [
              icon.new()
                |> icon.name("arrow_back")
                |> icon.render([button.slot(button.Icon)]),
              element.text("Back"),
            ]),
        ]),
        case d.series_suggestion {
          Some(s) ->
            card.new()
            |> card.variant(card_variant.Outlined)
            |> card.render([attribute.class("banner banner-warn")], [
              html.div([card.slot(card.Content), attribute.class("banner-inner")], [
                icon.new() |> icon.name("warning") |> icon.render([]),
                html.span([], [
                  element.text("No series info in this file. Folder suggests "),
                  html.strong([], [element.text(book_card.format_suggestion(s))]),
                  element.text("."),
                ]),
                button.new()
                  |> button.variant(button_variant.Tonal)
                  |> button.render(
                    [event.on_click(h.on_apply_folder_series(d.id))],
                    [element.text("Use folder")],
                  ),
              ]),
            ])
          None -> element.none()
        },
        case d.last_changed {
          Some(ev) ->
            html.div([attribute.class("banner banner-info")], [
              icon.new() |> icon.name("notifications") |> icon.render([]),
              html.span([], [
                element.text("File changed on disk on " <> ev.created_at),
              ]),
            ])
          None -> element.none()
        },
        html.div([attribute.class("detail-layout")], [
          html.div([attribute.class("detail-cover")], [
            case d.has_cover {
              True ->
                html.img([
                  attribute.src("/api/books/" <> int.to_string(d.id) <> "/cover"),
                  attribute.alt(d.title),
                ])
              False ->
                html.div([attribute.class("book-cover-placeholder")], [
                  icon.new() |> icon.name("book") |> icon.render([]),
                ])
            },
          ]),
          html.div([attribute.class("detail-info")], [
            html.h1([], [element.text(d.title)]),
            html.p([attribute.class("detail-authors")], [
              element.text(case d.authors {
                [] -> "Unknown author"
                xs -> string.join(xs, ", ")
              }),
            ]),
            case
              d.series,
              book_card.format_series_badge(
                d.series_index,
                d.series_index_end,
                d.series_part,
                d.series_part_total,
              )
            {
              Some(s), Some(b) ->
                html.p([attribute.class("detail-series")], [
                  element.text(s <> " · " <> b),
                ])
              Some(s), None ->
                html.p([attribute.class("detail-series")], [element.text(s)])
              _, _ -> element.none()
            },
            html.div([attribute.class("row")], [
              case list.any(d.files, fn(f) { !f.missing }) {
                True ->
                  button.new()
                  |> button.variant(button_variant.Filled)
                  |> button.render([event.on_click(h.on_read(d.id))], [
                    icon.new()
                      |> icon.name("menu_book")
                      |> icon.render([button.slot(button.Icon)]),
                    element.text("Read"),
                  ])
                False -> element.none()
              },
              button.new()
                |> button.variant(button_variant.Tonal)
                |> button.render([event.on_click(h.on_edit(d.id))], [
                  icon.new()
                    |> icon.name("edit")
                    |> icon.render([button.slot(button.Icon)]),
                  element.text("Edit metadata"),
                ]),
              button.new()
                |> button.variant(button_variant.Outlined)
                |> button.render([event.on_click(h.on_toggle_enrich)], [
                  icon.new()
                    |> icon.name("search")
                    |> icon.render([button.slot(button.Icon)]),
                  element.text(case enrich_state {
                    Some(_) -> "Close lookup"
                    None -> "Fetch metadata"
                  }),
                ]),
              case confirm_delete {
                False ->
                  button.new()
                  |> button.variant(button_variant.Outlined)
                  |> button.render([event.on_click(h.on_request_delete)], [
                    icon.new()
                      |> icon.name("delete")
                      |> icon.render([button.slot(button.Icon)]),
                    element.text("Remove"),
                  ])
                True ->
                  html.div([attribute.class("row")], [
                    button.new()
                      |> button.variant(button_variant.Filled)
                      |> button.render(
                        [event.on_click(h.on_confirm_delete(d.id))],
                        [element.text("Confirm remove (file stays on disk)")],
                      ),
                    button.new()
                      |> button.variant(button_variant.Text)
                      |> button.render([event.on_click(h.on_cancel_delete)], [
                        element.text("Cancel"),
                      ]),
                  ])
              },
            ]),
            case enrich_state {
              Some(st) ->
                card.new()
                |> card.variant(card_variant.Outlined)
                |> card.render([attribute.class("enrich-card")], [
                  html.div([card.slot(card.Content), attribute.class("upload-body")], [
                    html.h3([], [element.text("Fetch metadata")]),
                    lookup_panel.view(
                      st,
                      "Apply metadata",
                      lookup_panel.Handlers(
                        on_query: h.on_enrich_query,
                        on_search: h.on_enrich_search,
                        on_select: h.on_enrich_apply,
                      ),
                    ),
                  ]),
                ])
              None -> element.none()
            },
            case d.description {
              Some(desc) ->
                html.p([attribute.class("detail-desc")], [element.text(desc)])
              None -> element.none()
            },
            html.dl([attribute.class("meta-dl")], [
              meta_row("Publisher", d.publisher),
              meta_row("Published", d.published),
              meta_row("Language", d.language),
              meta_row("ISBN", d.isbn13),
              case d.collections {
                [] -> element.none()
                cols -> meta_row("Collections", Some(string.join(cols, ", ")))
              },
            ]),
            html.h3([], [element.text("Files")]),
            case d.files {
              [] ->
                html.p([attribute.class("muted")], [
                  element.text("Metadata-only book (no file attached)."),
                ])
              files ->
                html.div(
                  [attribute.class("file-list")],
                  list.map(files, fn(f) {
                    html.div([attribute.class("file-row")], [
                      html.span([attribute.class("file-path")], [
                        element.text(f.path),
                      ]),
                      case f.missing {
                        True ->
                          html.span([attribute.class("badge badge-warn")], [
                            element.text("Missing"),
                          ])
                        False ->
                          html.a(
                            [
                              attribute.class("download-link"),
                              attribute.href(
                                "/api/books/"
                                <> int.to_string(d.id)
                                <> "/files/"
                                <> int.to_string(f.id),
                              ),
                            ],
                            [
                              icon.new()
                                |> icon.name("download")
                                |> icon.render([]),
                              element.text("Download"),
                            ],
                          )
                      },
                    ])
                  }),
                )
            },
          ]),
        ]),
      ])
  }
}

fn meta_row(label: String, value: Option(String)) -> Element(msg) {
  case value {
    None -> element.none()
    Some(v) ->
      html.div([attribute.class("meta-pair")], [
        html.dt([], [element.text(label)]),
        html.dd([], [element.text(v)]),
      ])
  }
}

pub type EditHandlers(msg) {
  EditHandlers(
    on_change: fn(EditForm) -> msg,
    on_save: msg,
    on_cancel: msg,
  )
}

pub fn view_edit(form: EditForm, h: EditHandlers(msg)) -> Element(msg) {
  let field = fn(label, value, update_fn) {
    form_field.new()
    |> form_field.variant(form_field_variant.Outlined)
    |> form_field.render([attribute.class("edit-field")], [
      html.label([form_field.slot(form_field.Label)], [element.text(label)]),
      html.input([
        attribute.value(value),
        attribute.disabled(form.saving),
        event.on_input(fn(v) { h.on_change(update_fn(form, v)) }),
      ]),
    ])
  }

  html.div([attribute.class("page-stack edit-page")], [
    html.h2([], [element.text("Edit metadata")]),
    field("Title", form.title, fn(f, v) { EditForm(..f, title: v) }),
    field("Authors (comma-separated)", form.authors, fn(f, v) {
      EditForm(..f, authors: v)
    }),
    html.div([attribute.class("edit-grid")], [
      field("Series", form.series, fn(f, v) { EditForm(..f, series: v) }),
      field("Number", form.series_index, fn(f, v) {
        EditForm(..f, series_index: v)
      }),
      field("End (omnibus)", form.series_index_end, fn(f, v) {
        EditForm(..f, series_index_end: v)
      }),
      field("Part", form.series_part, fn(f, v) { EditForm(..f, series_part: v) }),
    ]),
    html.div([attribute.class("edit-grid")], [
      field("Publisher", form.publisher, fn(f, v) { EditForm(..f, publisher: v) }),
      field("Published", form.published, fn(f, v) { EditForm(..f, published: v) }),
      field("Language", form.language, fn(f, v) { EditForm(..f, language: v) }),
      field("ISBN", form.isbn13, fn(f, v) { EditForm(..f, isbn13: v) }),
    ]),
    form_field.new()
      |> form_field.variant(form_field_variant.Outlined)
      |> form_field.render([attribute.class("edit-field")], [
        html.label([form_field.slot(form_field.Label)], [
          element.text("Description"),
        ]),
        html.textarea(
          [
            attribute.rows(5),
            attribute.disabled(form.saving),
            event.on_input(fn(v) { h.on_change(EditForm(..form, description: v)) }),
          ],
          form.description,
        ),
      ]),
    html.div([attribute.class("row")], [
      button.new()
        |> button.variant(button_variant.Filled)
        |> button.disabled(case form.saving {
          True -> button.IsDisabled
          False -> button.IsNotDisabled
        })
        |> button.render([event.on_click(h.on_save)], [element.text("Save")]),
      button.new()
        |> button.variant(button_variant.Text)
        |> button.render([event.on_click(h.on_cancel)], [element.text("Cancel")]),
    ]),
  ])
}
