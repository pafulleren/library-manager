//// Client-side routes.

import gleam/uri.{type Uri}

pub type Route {
  Library
  Add
  Settings
  NotFound
}

pub fn from_uri(uri: Uri) -> Route {
  case uri.path_segments(uri.path) {
    [] -> Library
    ["add"] -> Add
    ["settings"] -> Settings
    _ -> NotFound
  }
}

pub fn to_path(route: Route) -> String {
  case route {
    Library -> "/"
    Add -> "/add"
    Settings -> "/settings"
    NotFound -> "/"
  }
}

pub fn title(route: Route) -> String {
  case route {
    Library -> "Library"
    Add -> "Add books"
    Settings -> "Settings"
    NotFound -> "Not found"
  }
}
