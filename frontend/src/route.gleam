//// Client-side routes.

import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string
import gleam/uri.{type Uri}

pub type BrowseTab {
  Books
  Authors(selected: Option(String))
  Series(selected: Option(String))
  Collections(selected: Option(String))
  Folders(path: String)
}

pub type Route {
  Home
  Browse(BrowseTab)
  Book(id: Int)
  ReadBook(id: Int)
  EditBook(id: Int)
  Add
  Settings
  NotFound
}

fn decode_seg(s: String) -> String {
  case uri.percent_decode(s) {
    Ok(d) -> d
    Error(_) -> s
  }
}

pub fn from_uri(uri: Uri) -> Route {
  case uri.path_segments(uri.path) {
    [] -> Home
    ["browse"] -> Browse(Books)
    ["authors"] -> Browse(Authors(None))
    ["authors", name] -> Browse(Authors(Some(decode_seg(name))))
    ["series"] -> Browse(Series(None))
    ["series", name] -> Browse(Series(Some(decode_seg(name))))
    ["collections"] -> Browse(Collections(None))
    ["collections", name] -> Browse(Collections(Some(decode_seg(name))))
    ["folders"] -> Browse(Folders(""))
    ["folders", ..rest] ->
      Browse(Folders(string.join(list.map(rest, decode_seg), "/")))
    ["books", id_str] ->
      case int.parse(id_str) {
        Ok(id) -> Book(id)
        Error(_) -> NotFound
      }
    ["books", id_str, "read"] ->
      case int.parse(id_str) {
        Ok(id) -> ReadBook(id)
        Error(_) -> NotFound
      }
    ["books", id_str, "edit"] ->
      case int.parse(id_str) {
        Ok(id) -> EditBook(id)
        Error(_) -> NotFound
      }
    ["add"] -> Add
    ["settings"] -> Settings
    _ -> NotFound
  }
}

pub fn to_path(route: Route) -> String {
  case route {
    Home -> "/"
    Browse(Books) -> "/browse"
    Browse(Authors(None)) -> "/authors"
    Browse(Authors(Some(name))) -> "/authors/" <> uri.percent_encode(name)
    Browse(Series(None)) -> "/series"
    Browse(Series(Some(name))) -> "/series/" <> uri.percent_encode(name)
    Browse(Collections(None)) -> "/collections"
    Browse(Collections(Some(name))) ->
      "/collections/" <> uri.percent_encode(name)
    Browse(Folders("")) -> "/folders"
    Browse(Folders(path)) ->
      "/folders/"
      <> string.join(
        list.map(string.split(path, "/"), uri.percent_encode),
        "/",
      )
    Book(id) -> "/books/" <> int.to_string(id)
    ReadBook(id) -> "/books/" <> int.to_string(id) <> "/read"
    EditBook(id) -> "/books/" <> int.to_string(id) <> "/edit"
    Add -> "/add"
    Settings -> "/settings"
    NotFound -> "/"
  }
}

pub fn title(route: Route) -> String {
  case route {
    Home -> "Home"
    Browse(Books) -> "Library"
    Browse(Authors(None)) -> "Authors"
    Browse(Authors(Some(name))) -> name
    Browse(Series(None)) -> "Series"
    Browse(Series(Some(name))) -> name
    Browse(Collections(None)) -> "Collections"
    Browse(Collections(Some(name))) -> name
    Browse(Folders("")) -> "Folders"
    Browse(Folders(path)) ->
      case list.last(string.split(path, "/")) {
        Ok(last) if last != "" -> last
        _ -> "Folders"
      }
    Book(_) -> "Book"
    ReadBook(_) -> "Reader"
    EditBook(_) -> "Edit book"
    Add -> "Add books"
    Settings -> "Settings"
    NotFound -> "Not found"
  }
}

/// Which top-level nav destination should be highlighted.
pub fn nav_section(route: Route) -> Route {
  case route {
    Home -> Home
    Browse(_) | Book(_) | ReadBook(_) | EditBook(_) -> Browse(Books)
    Add -> Add
    Settings -> Settings
    NotFound -> Home
  }
}
