//// The responsive app shell: theme, navigation and top app bar.
////
//// Pages never use m3e directly for layout; they render into this scaffold.
//// Below 600px a bottom navigation bar is shown, otherwise a navigation rail
//// (switched in CSS, see assets/app.css).

import lustre/attribute
import lustre/element.{type Element}
import lustre/element/html
import lustre/event
import m3e/app_bar
import m3e/icon
import m3e/linear_progress_indicator
import m3e/linear_progress_mode
import m3e/nav_bar
import m3e/nav_bar_mode
import m3e/nav_item
import m3e/nav_rail
import m3e/theme
import m3e/theme_variant

/// Seed colour for the generated Material 3 palette. The Fidelity variant
/// keeps the primary colour close to this value.
pub const seed_colour = "#1A73E8"

pub type Destination(route) {
  Destination(route: route, icon: String, label: String)
}

/// The theme on its own, for screens shown without navigation (sign-in,
/// first-run setup).
pub fn themed(content: List(Element(msg))) -> Element(msg) {
  theme.new()
  |> theme.color(seed_colour)
  |> theme.variant(theme_variant.Fidelity)
  |> theme.render([attribute.class("app-theme")], content)
}

pub fn view(
  title title: String,
  destinations destinations: List(Destination(route)),
  current current: route,
  on_navigate on_navigate: fn(route) -> msg,
  trailing trailing: List(Element(msg)),
  scanning scanning: Bool,
  content content: List(Element(msg)),
) -> Element(msg) {
  let items = fn() { nav_items(destinations, current, on_navigate) }

  themed([
    html.div([attribute.class("shell")], [
      nav_rail.new(nav_bar_mode.Compact)
        |> nav_rail.render([attribute.class("shell-rail")], items()),
      html.div([attribute.class("shell-main")], [
        app_bar.new()
          |> app_bar.render([attribute.class("shell-app-bar")], [
            html.span([app_bar.slot(app_bar.Title)], [element.text(title)]),
            html.div([app_bar.slot(app_bar.Trailing)], trailing),
          ]),
        case scanning {
          True ->
            linear_progress_indicator.new()
            |> linear_progress_indicator.mode(linear_progress_mode.Indeterminate)
            |> linear_progress_indicator.render([
              attribute.class("shell-progress"),
            ])
          False -> element.none()
        },
        html.main([attribute.class("shell-content")], content),
      ]),
      nav_bar.new(nav_bar_mode.Compact)
        |> nav_bar.render([attribute.class("shell-bar")], items()),
    ]),
  ])
}

fn nav_items(
  destinations: List(Destination(route)),
  current: route,
  on_navigate: fn(route) -> msg,
) -> List(Element(msg)) {
  case destinations {
    [] -> []
    [destination, ..rest] -> [
      nav_item.new()
        |> nav_item.selected(case destination.route == current {
          True -> nav_item.IsSelected
          False -> nav_item.IsNotSelected
        })
        |> nav_item.render([event.on_click(on_navigate(destination.route))], [
          icon.new()
            |> icon.name(destination.icon)
            |> icon.render([nav_item.slot(nav_item.Icon)]),
          element.text(destination.label),
        ]),
      ..nav_items(rest, current, on_navigate)
    ]
  }
}
