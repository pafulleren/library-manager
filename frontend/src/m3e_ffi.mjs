// Registers the M3E custom elements and SVG icons used by the app.
//
// Only what is imported here ends up in the bundle: add an import whenever a
// page starts using a new component or icon. Icon names must match the
// `name` given to m3e/icon.

import "@fontsource-variable/roboto-flex";

import "@m3e/web/theme";
import "@m3e/web/app-bar";
import "@m3e/web/button";
import "@m3e/web/icon-button";
import "@m3e/web/card";
import "@m3e/web/form-field";
import "@m3e/web/icon";
import "@m3e/web/progress-indicator";
import "@m3e/web/nav-bar";
import "@m3e/web/nav-rail";
import { M3eSnackbar } from "@m3e/web/snackbar";

import "@m3e/icons/outlined/account_circle";
import "@m3e/icons/outlined/add";
import "@m3e/icons/outlined/arrow_back";
import "@m3e/icons/outlined/auto_stories";
import "@m3e/icons/outlined/book";
import "@m3e/icons/outlined/check_circle";
import "@m3e/icons/outlined/chevron_left";
import "@m3e/icons/outlined/chevron_right";
import "@m3e/icons/outlined/close";
import "@m3e/icons/outlined/cloud";
import "@m3e/icons/outlined/cloud_done";
import "@m3e/icons/outlined/cloud_off";
import "@m3e/icons/outlined/collections_bookmark";
import "@m3e/icons/outlined/delete";
import "@m3e/icons/outlined/download";
import "@m3e/icons/outlined/edit";
import "@m3e/icons/outlined/error";
import "@m3e/icons/outlined/folder";
import "@m3e/icons/outlined/folder_open";
import "@m3e/icons/outlined/home";
import "@m3e/icons/outlined/library_books";
import "@m3e/icons/outlined/link_off";
import "@m3e/icons/outlined/lock";
import "@m3e/icons/outlined/logout";
import "@m3e/icons/outlined/menu_book";
import "@m3e/icons/outlined/notifications";
import "@m3e/icons/outlined/person";
import "@m3e/icons/outlined/refresh";
import "@m3e/icons/outlined/remove";
import "@m3e/icons/outlined/restore_from_trash";
import "@m3e/icons/outlined/search";
import "@m3e/icons/outlined/settings";
import "@m3e/icons/outlined/toc";
import "@m3e/icons/outlined/upload";
import "@m3e/icons/outlined/view_day";
import "@m3e/icons/outlined/warning";

export function register() {
  // The m3e package's snackbar helper calls this global.
  globalThis.M3eSnackbar = M3eSnackbar;
}

export function show_snackbar(message) {
  M3eSnackbar.open(message, true);
}
