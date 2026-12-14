//// Book card and series formatting helpers.

import api.{type BookSummary, type SeriesSuggestion}
import gleam/float
import gleam/int
import gleam/option.{type Option, None, Some}
import gleam/string
import lustre/attribute
import lustre/element.{type Element}
import lustre/element/html
import lustre/event
import m3e/card
import m3e/card_variant
import m3e/icon

pub fn format_number(f: Float) -> String {
  let rounded = float.truncate(f)
  case int.to_float(rounded) == f {
    True -> int.to_string(rounded)
    False -> float.to_string(f)
  }
}

pub fn format_series_badge(
  index: Option(Float),
  index_end: Option(Float),
  part: Option(Int),
  part_total: Int,
) -> Option(String) {
  case index, index_end, part {
    Some(s), Some(e), _ ->
      Some("Omnibus · #" <> format_number(s) <> "–" <> format_number(e))
    Some(s), None, Some(p) -> {
      let suffix = case part_total > 1 {
        True -> " of " <> int.to_string(part_total)
        False -> ""
      }
      Some("#" <> format_number(s) <> " · Part " <> int.to_string(p) <> suffix)
    }
    Some(s), None, None -> Some("#" <> format_number(s))
    None, _, _ -> None
  }
}

pub fn format_suggestion(s: SeriesSuggestion) -> String {
  let base = option.unwrap(s.series, "")
  let num = case s.index, s.index_end, s.part {
    Some(a), Some(b), _ -> " #" <> format_number(a) <> "–" <> format_number(b)
    Some(a), None, Some(p) ->
      " #" <> format_number(a) <> " Part " <> int.to_string(p)
    Some(a), None, None -> " #" <> format_number(a)
    None, _, _ -> ""
  }
  string.trim(base <> num)
}

pub fn view(book: BookSummary, on_open: fn(Int) -> msg) -> Element(msg) {
  let card_class = case book.missing {
    True -> "book-card is-missing"
    False -> "book-card"
  }
  let badge =
    format_series_badge(
      book.series_index,
      book.series_index_end,
      book.series_part,
      book.series_part_total,
    )
  let authors_text = case book.authors {
    [] -> "Unknown author"
    xs -> string.join(xs, ", ")
  }

  card.new()
  |> card.variant(card_variant.Outlined)
  |> card.actionable(card.IsActionable)
  |> card.render([attribute.class(card_class), event.on_click(on_open(book.id))], [
    html.div([card.slot(card.Content), attribute.class("book-card-inner")], [
      html.div([attribute.class("book-cover")], [
        case book.has_cover {
          True ->
            html.img([
              attribute.src("/api/books/" <> int.to_string(book.id) <> "/cover"),
              attribute.alt(book.title),
              attribute.attribute("loading", "lazy"),
            ])
          False ->
            html.div([attribute.class("book-cover-placeholder")], [
              icon.new() |> icon.name("book") |> icon.render([]),
            ])
        },
        case book.missing {
          True ->
            html.span([attribute.class("badge badge-warn cover-badge")], [
              element.text("Missing"),
            ])
          False -> element.none()
        },
      ]),
      html.div([attribute.class("book-meta")], [
        html.div([attribute.class("book-title"), attribute.title(book.title)], [
          element.text(book.title),
        ]),
        html.div([attribute.class("book-author")], [element.text(authors_text)]),
        case badge, book.series {
          Some(b), Some(s) ->
            html.div([attribute.class("book-series")], [
              element.text(s <> " · " <> b),
            ])
          None, Some(s) ->
            html.div([attribute.class("book-series")], [element.text(s)])
          Some(b), None ->
            html.div([attribute.class("book-series")], [element.text(b)])
          None, None -> element.none()
        },
      ]),
    ]),
  ])
}
