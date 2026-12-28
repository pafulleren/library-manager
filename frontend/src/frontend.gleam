import api
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string
import gleam/uri
import lustre
import lustre/attribute
import lustre/effect.{type Effect}
import lustre/element.{type Element}
import lustre/element/html
import lustre/event
import m3e/button
import m3e/button_variant
import m3e/card
import m3e/card_variant
import m3e/icon
import m3e/icon_button
import modem
import pages/auth
import pages/book
import pages/browse
import pages/dashboard
import pages/reader
import pages/settings
import route.{type BrowseTab, type Route}
import rsvp
import ui/lookup_panel
import ui/scaffold

pub fn main() -> Nil {
  register_components()
  let app = lustre.application(init, update, view)
  let assert Ok(_) = lustre.start(app, "#app", Nil)
  Nil
}

@external(javascript, "./m3e_ffi.mjs", "register")
fn register_components() -> Nil

@external(javascript, "./m3e_ffi.mjs", "show_snackbar")
fn do_snackbar(message: String) -> Nil

@external(javascript, "./android_ffi.mjs", "has_android_bridge")
fn has_android_bridge() -> Bool

@external(javascript, "./android_ffi.mjs", "open_android_settings")
fn do_open_android_settings() -> Nil

fn snackbar(message: String) -> Effect(Msg) {
  effect.from(fn(_) { do_snackbar(message) })
}

// MODEL -----------------------------------------------------------------------

pub type Session {
  /// Asking the server who we are.
  Checking
  /// No account exists yet: show first-run setup.
  NeedsSetup(auth.Form)
  SignedOut(auth.Form)
  SignedIn(api.User)
  /// The server couldn't be reached while checking the session.
  Offline
}

type UploadStatus {
  UploadError(String)
  UploadDuplicate(Int)
  UploadWasExcluded
}

type Model {
  Model(
    route: Route,
    last_browse: BrowseTab,
    session: Session,
    health: Option(Result(api.Health, Nil)),
    scanning: Bool,
    dashboard: Option(api.Dashboard),
    applying_series: Bool,
    browse: browse.State,
    book_detail: Option(api.BookDetail),
    confirm_delete: Bool,
    enrich: Option(lookup_panel.State),
    edit_form: Option(book.EditForm),
    reader: Option(reader.State),
    reader_progress: Option(Option(api.ReadingProgress)),
    reader_mounted: Bool,
    settings: settings.State,
    events: List(api.LibraryEvent),
    unseen_events: Int,
    events_open: Bool,
    uploading: Bool,
    upload_status: Option(UploadStatus),
    add_lookup: lookup_panel.State,
  )
}

fn init(_: Nil) -> #(Model, Effect(Msg)) {
  let initial_route = case modem.initial_uri() {
    Ok(u) -> route.from_uri(u)
    Error(_) -> route.Home
  }
  let last_browse = case initial_route {
    route.Browse(tab) -> tab
    _ -> route.Books
  }
  #(
    Model(
      route: initial_route,
      last_browse:,
      session: Checking,
      health: None,
      scanning: False,
      dashboard: None,
      applying_series: False,
      browse: browse.empty(),
      book_detail: None,
      confirm_delete: False,
      enrich: None,
      edit_form: None,
      reader: None,
      reader_progress: None,
      reader_mounted: False,
      settings: settings.empty(),
      events: [],
      unseen_events: 0,
      events_open: False,
      uploading: False,
      upload_status: None,
      add_lookup: lookup_panel.empty(),
    ),
    effect.batch([
      modem.init(fn(u) { RouteChanged(route.from_uri(u)) }),
      api.get_session(ApiReturnedSession),
    ]),
  )
}

// UPDATE ----------------------------------------------------------------------

type Msg {
  RouteChanged(Route)
  UserNavigated(Route)
  UserClickedNavDestination(Route)
  ApiReturnedHealth(Result(api.Health, rsvp.Error(String)))
  ApiReturnedSession(Result(api.SessionInfo, api.ApiError))
  UserTypedUsername(String)
  UserTypedPassword(String)
  UserTypedConfirm(String)
  UserSubmittedAuth
  ApiReturnedAuth(Result(api.User, api.ApiError))
  UserClickedRetry
  UserClickedSignOut
  ApiReturnedSignOut(Result(Nil, api.ApiError))

  // Dashboard
  ApiReturnedDashboard(Result(api.Dashboard, api.ApiError))
  UserClickedApplyAllSeries
  ApiReturnedApplyAllSeries(Result(Int, api.ApiError))

  // Browse
  UserChangedSearch(String)
  UserChangedSort(String)
  ApiReturnedBooks(Result(api.BooksPage, api.ApiError))
  ApiReturnedAuthors(Result(List(api.AuthorItem), api.ApiError))
  ApiReturnedSeries(Result(List(api.SeriesItem), api.ApiError))
  ApiReturnedCollections(Result(List(api.CollectionItem), api.ApiError))
  ApiReturnedFolder(Result(api.FolderListing, api.ApiError))

  // Scan
  UserClickedScan(String)
  ApiReturnedScan(is_auto: Bool, result: Result(api.ScanResponse, api.ApiError))

  // Book detail & edit
  ApiReturnedBook(Result(api.BookDetail, api.ApiError))
  UserClickedApplyFolderSeries(Int)
  UserRequestedDelete
  UserCancelledDelete
  UserConfirmedDelete(Int)
  ApiReturnedDelete(Result(Nil, api.ApiError))
  UserEditedBookForm(book.EditForm)
  UserSavedBookForm
  ApiReturnedSavedBook(Result(api.BookDetail, api.ApiError))

  // Upload & Add lookup
  UserClickedUpload
  ApiReturnedUpload(Result(api.UploadResult, api.ApiError))
  UserEditedAddLookupQuery(String)
  UserSubmittedAddLookup
  ApiReturnedAddLookup(Result(api.LookupResponse, api.ApiError))
  UserSelectedAddCandidate(api.LookupCandidate)
  ApiReturnedCreatedBook(Result(api.BookDetail, api.ApiError))

  // Book enrich lookup
  UserToggledEnrich
  UserEditedEnrichQuery(String)
  UserSubmittedEnrich
  ApiReturnedEnrichLookup(Result(api.LookupResponse, api.ApiError))
  UserSelectedEnrichCandidate(api.LookupCandidate)
  ApiReturnedEnrichedBook(Result(api.BookDetail, api.ApiError))

  // Reader
  ApiReturnedProgress(Result(Option(api.ReadingProgress), api.ApiError))
  ReaderReady(List(reader.TocItem))
  ReaderRelocated(cfi: String, fraction: Float, chapter: String)
  ReaderToggledChrome
  ReaderFailed(String)
  ApiReturnedSavedProgress(Result(api.ReadingProgress, api.ApiError))
  UserToggledToc
  UserSelectedTocHref(String)
  UserClickedReaderPrev
  UserClickedReaderNext
  UserClickedFontSmaller
  UserClickedFontLarger
  UserToggledReaderFlow

  // Notifications
  UserToggledEvents
  UserClosedEvents
  ApiReturnedEvents(Result(api.EventsResponse, api.ApiError))
  UserClickedMarkEventsSeen
  ApiReturnedMarkEventsSeen(Result(Nil, api.ApiError))

  // Settings
  UserClickedAndroidSettings
  ApiReturnedLibrarySettings(Result(api.LibrarySettings, api.ApiError))
  UserEditedGenresDir(String)
  UserClickedSaveLibrarySettings
  ApiReturnedSavedLibrarySettings(Result(api.LibrarySettings, api.ApiError))
  UserEditedHardcoverToken(String)
  UserClickedSaveHardcoverToken
  UserClickedClearHardcoverToken
  ApiReturnedSavedHardcoverToken(Result(api.LibrarySettings, api.ApiError))
  ApiReturnedNaming(Result(api.NamingPatterns, api.ApiError))
  UserEditedFolderPatterns(String)
  UserEditedFilePatterns(String)
  UserClickedPreviewNaming
  ApiReturnedNamingPreview(Result(api.NamingPreview, api.ApiError))
  UserClickedSaveNaming
  ApiReturnedSavedNaming(Result(api.NamingPatterns, api.ApiError))
  ApiReturnedExcluded(Result(List(api.ExcludedItem), api.ApiError))
  UserClickedRestoreExcluded(String)
  ApiReturnedRestoreExcluded(Result(Nil, api.ApiError))
}

fn update(model: Model, msg: Msg) -> #(Model, Effect(Msg)) {
  case msg {
    RouteChanged(new_route) -> enter_route(model, new_route, push: False)
    UserNavigated(new_route) -> enter_route(model, new_route, push: True)
    UserClickedNavDestination(dest) -> {
      let target = case dest {
        route.Browse(_) -> route.Browse(model.last_browse)
        other -> other
      }
      enter_route(model, target, push: True)
    }

    ApiReturnedHealth(Ok(health)) -> #(
      Model(..model, health: Some(Ok(health))),
      effect.none(),
    )
    ApiReturnedHealth(Error(_)) -> #(
      Model(..model, health: Some(Error(Nil))),
      effect.none(),
    )

    // Session check at startup.
    ApiReturnedSession(Ok(api.SessionInfo(user: Some(user), ..))) ->
      signed_in(model, user)
    ApiReturnedSession(Ok(api.SessionInfo(user: None, setup_needed: True))) -> #(
      Model(..model, session: NeedsSetup(auth.empty())),
      effect.none(),
    )
    ApiReturnedSession(Ok(api.SessionInfo(user: None, setup_needed: False))) -> #(
      Model(..model, session: SignedOut(auth.empty())),
      effect.none(),
    )
    ApiReturnedSession(Error(_)) -> #(
      Model(..model, session: Offline),
      effect.none(),
    )
    UserClickedRetry -> #(
      Model(..model, session: Checking),
      api.get_session(ApiReturnedSession),
    )

    // Setup / sign-in form.
    UserTypedUsername(username) ->
      edit_form(model, fn(f) { auth.Form(..f, username:) })
    UserTypedPassword(password) ->
      edit_form(model, fn(f) { auth.Form(..f, password:) })
    UserTypedConfirm(confirm) ->
      edit_form(model, fn(f) { auth.Form(..f, confirm:) })
    UserSubmittedAuth -> submit(model)
    ApiReturnedAuth(Ok(user)) -> signed_in(model, user)
    ApiReturnedAuth(Error(error)) -> auth_failed(model, error)

    UserClickedSignOut -> #(model, api.logout(ApiReturnedSignOut))
    ApiReturnedSignOut(_) -> #(
      Model(
        ..model,
        session: SignedOut(auth.empty()),
        health: None,
        events_open: False,
      ),
      effect.none(),
    )

    // Dashboard
    ApiReturnedDashboard(Ok(d)) -> #(
      Model(..model, dashboard: Some(d), unseen_events: d.unseen_events),
      effect.none(),
    )
    ApiReturnedDashboard(Error(err)) -> handle_api_error(model, err)

    UserClickedApplyAllSeries -> #(
      Model(..model, applying_series: True),
      api.apply_all_series_from_folders(ApiReturnedApplyAllSeries),
    )
    ApiReturnedApplyAllSeries(Ok(updated)) -> #(
      Model(..model, applying_series: False),
      effect.batch([
        api.get_dashboard(ApiReturnedDashboard),
        snackbar("Updated series on " <> int.to_string(updated) <> " book(s)."),
      ]),
    )
    ApiReturnedApplyAllSeries(Error(err)) ->
      handle_api_error(Model(..model, applying_series: False), err)

    // Browse
    UserChangedSearch(q) -> {
      let b = browse.State(..model.browse, query: q, loading: True)
      #(
        Model(..model, browse: b),
        api.get_books(
          q:,
          sort: b.sort,
          author: None,
          series: None,
          collection: None,
          handler: ApiReturnedBooks,
        ),
      )
    }
    UserChangedSort(sort) -> {
      let b = browse.State(..model.browse, sort:, loading: True)
      #(
        Model(..model, browse: b),
        api.get_books(
          q: b.query,
          sort:,
          author: None,
          series: None,
          collection: None,
          handler: ApiReturnedBooks,
        ),
      )
    }
    ApiReturnedBooks(Ok(page)) -> #(
      Model(
        ..model,
        browse: browse.State(
          ..model.browse,
          books: page.books,
          total: page.total,
          loading: False,
        ),
      ),
      effect.none(),
    )
    ApiReturnedBooks(Error(err)) ->
      handle_api_error(
        Model(..model, browse: browse.State(..model.browse, loading: False)),
        err,
      )

    ApiReturnedAuthors(Ok(authors)) -> #(
      Model(..model, browse: browse.State(..model.browse, authors:, loading: False)),
      effect.none(),
    )
    ApiReturnedAuthors(Error(err)) -> handle_api_error(model, err)

    ApiReturnedSeries(Ok(series)) -> #(
      Model(..model, browse: browse.State(..model.browse, series:, loading: False)),
      effect.none(),
    )
    ApiReturnedSeries(Error(err)) -> handle_api_error(model, err)

    ApiReturnedCollections(Ok(collections)) -> #(
      Model(
        ..model,
        browse: browse.State(..model.browse, collections:, loading: False),
      ),
      effect.none(),
    )
    ApiReturnedCollections(Error(err)) -> handle_api_error(model, err)

    ApiReturnedFolder(Ok(folder)) -> #(
      Model(
        ..model,
        browse: browse.State(..model.browse, folder: Some(folder), loading: False),
      ),
      effect.none(),
    )
    ApiReturnedFolder(Error(err)) -> handle_api_error(model, err)

    // Scan
    UserClickedScan(folder) -> #(
      Model(..model, scanning: True),
      api.trigger_scan(folder:, if_stale: False, handler: fn(r) {
        ApiReturnedScan(is_auto: False, result: r)
      }),
    )
    ApiReturnedScan(is_auto, Ok(api.ScanResponse(skipped:, report:))) -> {
      let model = Model(..model, scanning: False)
      case skipped, report {
        True, _ ->
          case is_auto {
            True -> #(model, effect.none())
            False -> #(model, snackbar("Scan already in progress or up to date."))
          }
        False, Some(r) ->
          case format_scan_summary(r) {
            Some(summary) -> {
              let #(m2, reload) = load_route_data(model, model.route)
              #(
                m2,
                effect.batch([
                  reload,
                  api.get_events(ApiReturnedEvents),
                  snackbar(summary),
                ]),
              )
            }
            None ->
              case is_auto {
                True -> #(model, effect.none())
                False -> #(model, snackbar("Library is up to date."))
              }
          }
        False, None -> #(model, effect.none())
      }
    }
    ApiReturnedScan(_, Error(err)) ->
      handle_api_error(Model(..model, scanning: False), err)

    // Book detail & edit
    ApiReturnedBook(Ok(detail)) -> {
      let edit_form = case model.route {
        route.EditBook(id) if id == detail.id ->
          Some(book.form_from_detail(detail))
        _ -> model.edit_form
      }
      let m2 = Model(..model, book_detail: Some(detail), edit_form:)
      maybe_mount_reader(m2)
    }
    ApiReturnedBook(Error(err)) -> handle_api_error(model, err)

    UserClickedApplyFolderSeries(id) -> #(
      model,
      api.apply_series_from_folder(id, ApiReturnedSavedBook),
    )

    UserRequestedDelete -> #(Model(..model, confirm_delete: True), effect.none())
    UserCancelledDelete -> #(Model(..model, confirm_delete: False), effect.none())
    UserConfirmedDelete(id) -> #(
      Model(..model, confirm_delete: False),
      api.delete_book(id, ApiReturnedDelete),
    )
    ApiReturnedDelete(Ok(Nil)) -> {
      let target = route.Browse(model.last_browse)
      let #(m2, eff) = enter_route(model, target, push: True)
      #(
        Model(..m2, book_detail: None),
        effect.batch([eff, snackbar("Book removed from catalogue.")]),
      )
    }
    ApiReturnedDelete(Error(err)) -> handle_api_error(model, err)

    UserEditedBookForm(form) -> #(
      Model(..model, edit_form: Some(form)),
      effect.none(),
    )
    UserSavedBookForm ->
      case model.route, model.edit_form {
        route.EditBook(id), Some(form) -> #(
          Model(..model, edit_form: Some(book.EditForm(..form, saving: True))),
          api.patch_book(id, book.form_to_json(form), ApiReturnedSavedBook),
        )
        _, _ -> #(model, effect.none())
      }
    ApiReturnedSavedBook(Ok(detail)) -> {
      let model =
        Model(..model, book_detail: Some(detail), edit_form: None)
      case model.route {
        route.EditBook(id) -> {
          let #(m2, eff) = enter_route(model, route.Book(id), push: True)
          #(m2, effect.batch([eff, snackbar("Saved changes.")]))
        }
        _ -> #(model, snackbar("Updated series from folder."))
      }
    }
    ApiReturnedSavedBook(Error(err)) -> {
      let edit_form = case model.edit_form {
        Some(f) -> Some(book.EditForm(..f, saving: False))
        None -> None
      }
      handle_api_error(Model(..model, edit_form:), err)
    }

    // Upload
    UserClickedUpload -> #(
      Model(..model, uploading: True, upload_status: None),
      api.upload_from_input("epub-upload", ApiReturnedUpload),
    )
    ApiReturnedUpload(Ok(api.Uploaded(detail))) -> {
      let model =
        Model(
          ..model,
          uploading: False,
          upload_status: None,
          book_detail: Some(detail),
        )
      let #(m2, eff) = enter_route(model, route.Book(detail.id), push: True)
      #(m2, effect.batch([eff, snackbar("Uploaded " <> detail.title)]))
    }
    ApiReturnedUpload(Ok(api.AlreadyInLibrary(book_id))) -> #(
      Model(
        ..model,
        uploading: False,
        upload_status: Some(UploadDuplicate(book_id)),
      ),
      effect.none(),
    )
    ApiReturnedUpload(Ok(api.UploadExcluded(_))) -> #(
      Model(
        ..model,
        uploading: False,
        upload_status: Some(UploadWasExcluded),
      ),
      effect.none(),
    )
    ApiReturnedUpload(Error(err)) -> #(
      Model(
        ..model,
        uploading: False,
        upload_status: Some(UploadError(api.message(err))),
      ),
      effect.none(),
    )

    // Add lookup
    UserEditedAddLookupQuery(query) -> #(
      Model(
        ..model,
        add_lookup: lookup_panel.State(..model.add_lookup, query:, error: None),
      ),
      effect.none(),
    )
    UserSubmittedAddLookup ->
      case string.trim(model.add_lookup.query) {
        "" -> #(
          Model(
            ..model,
            add_lookup: lookup_panel.State(
              ..model.add_lookup,
              error: Some("Enter an ISBN, title, or author."),
            ),
          ),
          effect.none(),
        )
        q -> #(
          Model(
            ..model,
            add_lookup: lookup_panel.State(
              ..model.add_lookup,
              searching: True,
              error: None,
              warning: None,
            ),
          ),
          api.lookup_books(q, ApiReturnedAddLookup),
        )
      }
    ApiReturnedAddLookup(Ok(resp)) -> #(
      Model(
        ..model,
        add_lookup: lookup_panel.State(
          ..model.add_lookup,
          searching: False,
          results: Some(resp.results),
          warning: resp.warning,
          error: None,
        ),
      ),
      effect.none(),
    )
    ApiReturnedAddLookup(Error(err)) -> #(
      Model(
        ..model,
        add_lookup: lookup_panel.State(
          ..model.add_lookup,
          searching: False,
          error: Some(api.message(err)),
        ),
      ),
      effect.none(),
    )
    UserSelectedAddCandidate(cand) -> #(
      Model(
        ..model,
        add_lookup: lookup_panel.State(..model.add_lookup, applying: True),
      ),
      api.create_book(cand, ApiReturnedCreatedBook),
    )
    ApiReturnedCreatedBook(Ok(detail)) -> {
      let model =
        Model(
          ..model,
          add_lookup: lookup_panel.empty(),
          book_detail: Some(detail),
        )
      let #(m2, eff) = enter_route(model, route.Book(detail.id), push: True)
      #(m2, effect.batch([eff, snackbar("Added " <> detail.title)]))
    }
    ApiReturnedCreatedBook(Error(err)) ->
      handle_api_error(
        Model(
          ..model,
          add_lookup: lookup_panel.State(..model.add_lookup, applying: False),
        ),
        err,
      )

    // Book enrich lookup
    UserToggledEnrich ->
      case model.enrich {
        Some(_) -> #(Model(..model, enrich: None), effect.none())
        None -> {
          let initial_q = case model.book_detail {
            Some(d) -> option.unwrap(d.isbn13, d.title)
            None -> ""
          }
          #(
            Model(..model, enrich: Some(lookup_panel.with_query(initial_q))),
            effect.none(),
          )
        }
      }
    UserEditedEnrichQuery(query) ->
      case model.enrich {
        Some(st) -> #(
          Model(..model, enrich: Some(lookup_panel.State(..st, query:, error: None))),
          effect.none(),
        )
        None -> #(model, effect.none())
      }
    UserSubmittedEnrich ->
      case model.enrich {
        Some(st) ->
          case string.trim(st.query) {
            "" -> #(
              Model(
                ..model,
                enrich: Some(lookup_panel.State(
                  ..st,
                  error: Some("Enter an ISBN, title, or author."),
                )),
              ),
              effect.none(),
            )
            q -> #(
              Model(
                ..model,
                enrich: Some(lookup_panel.State(
                  ..st,
                  searching: True,
                  error: None,
                  warning: None,
                )),
              ),
              api.lookup_books(q, ApiReturnedEnrichLookup),
            )
          }
        None -> #(model, effect.none())
      }
    ApiReturnedEnrichLookup(Ok(resp)) ->
      case model.enrich {
        Some(st) -> #(
          Model(
            ..model,
            enrich: Some(lookup_panel.State(
              ..st,
              searching: False,
              results: Some(resp.results),
              warning: resp.warning,
              error: None,
            )),
          ),
          effect.none(),
        )
        None -> #(model, effect.none())
      }
    ApiReturnedEnrichLookup(Error(err)) ->
      case model.enrich {
        Some(st) -> #(
          Model(
            ..model,
            enrich: Some(lookup_panel.State(
              ..st,
              searching: False,
              error: Some(api.message(err)),
            )),
          ),
          effect.none(),
        )
        None -> #(model, effect.none())
      }
    UserSelectedEnrichCandidate(cand) ->
      case model.route, model.enrich {
        route.Book(id), Some(st) -> #(
          Model(
            ..model,
            enrich: Some(lookup_panel.State(..st, applying: True)),
          ),
          api.enrich_book(id, cand, ApiReturnedEnrichedBook),
        )
        _, _ -> #(model, effect.none())
      }
    ApiReturnedEnrichedBook(Ok(detail)) -> #(
      Model(..model, book_detail: Some(detail), enrich: None),
      snackbar("Updated metadata for " <> detail.title),
    )
    ApiReturnedEnrichedBook(Error(err)) -> {
      let enrich = case model.enrich {
        Some(st) -> Some(lookup_panel.State(..st, applying: False))
        None -> None
      }
      handle_api_error(Model(..model, enrich:), err)
    }

    // Reader
    ApiReturnedProgress(Ok(prog)) ->
      maybe_mount_reader(Model(..model, reader_progress: Some(prog)))
    ApiReturnedProgress(Error(_)) ->
      maybe_mount_reader(Model(..model, reader_progress: Some(None)))
    ReaderReady(toc) ->
      case model.reader {
        Some(r) -> #(
          Model(..model, reader: Some(reader.State(..r, toc:, loading: False))),
          effect.none(),
        )
        None -> #(model, effect.none())
      }
    ReaderRelocated(cfi, fraction, chapter) ->
      case model.reader {
        Some(r) -> {
          let r2 = reader.State(..r, fraction:, chapter:)
          let ch_opt = case string.trim(chapter) {
            "" -> None
            s -> Some(s)
          }
          let save_eff = case cfi {
            "" -> effect.none()
            _ ->
              api.save_progress(
                r.book_id,
                cfi,
                fraction,
                ch_opt,
                ApiReturnedSavedProgress,
              )
          }
          #(Model(..model, reader: Some(r2)), save_eff)
        }
        None -> #(model, effect.none())
      }
    ReaderToggledChrome ->
      case model.reader {
        Some(r) -> #(
          Model(
            ..model,
            reader: Some(reader.State(..r, chrome_visible: !r.chrome_visible)),
          ),
          effect.none(),
        )
        None -> #(model, effect.none())
      }
    ReaderFailed(err) ->
      case model.reader {
        Some(r) -> #(
          Model(
            ..model,
            reader: Some(reader.State(..r, loading: False, error: Some(err))),
          ),
          effect.none(),
        )
        None -> #(model, effect.none())
      }
    ApiReturnedSavedProgress(_) -> #(model, effect.none())
    UserToggledToc ->
      case model.reader {
        Some(r) -> #(
          Model(..model, reader: Some(reader.State(..r, toc_open: !r.toc_open))),
          effect.none(),
        )
        None -> #(model, effect.none())
      }
    UserSelectedTocHref(href) ->
      case model.reader {
        Some(r) -> #(
          Model(..model, reader: Some(reader.State(..r, toc_open: False))),
          reader.go_to_href(href),
        )
        None -> #(model, effect.none())
      }
    UserClickedReaderPrev -> #(model, reader.prev())
    UserClickedReaderNext -> #(model, reader.next())
    UserClickedFontSmaller ->
      case model.reader {
        Some(r) -> {
          let sz = int.max(12, r.font_size - 2)
          #(
            Model(..model, reader: Some(reader.State(..r, font_size: sz))),
            reader.set_font_size(sz),
          )
        }
        None -> #(model, effect.none())
      }
    UserClickedFontLarger ->
      case model.reader {
        Some(r) -> {
          let sz = int.min(32, r.font_size + 2)
          #(
            Model(..model, reader: Some(reader.State(..r, font_size: sz))),
            reader.set_font_size(sz),
          )
        }
        None -> #(model, effect.none())
      }
    UserToggledReaderFlow ->
      case model.reader {
        Some(r) -> {
          let flow = case r.flow {
            "scrolled" -> "paginated"
            _ -> "scrolled"
          }
          #(
            Model(..model, reader: Some(reader.State(..r, flow:))),
            reader.set_flow(flow),
          )
        }
        None -> #(model, effect.none())
      }

    // Notifications
    UserToggledEvents -> {
      let open = !model.events_open
      let eff = case open {
        True -> api.get_events(ApiReturnedEvents)
        False -> effect.none()
      }
      #(Model(..model, events_open: open), eff)
    }
    UserClosedEvents -> #(Model(..model, events_open: False), effect.none())
    ApiReturnedEvents(Ok(resp)) -> #(
      Model(..model, events: resp.events, unseen_events: resp.unseen_count),
      effect.none(),
    )
    ApiReturnedEvents(Error(err)) -> handle_api_error(model, err)
    UserClickedMarkEventsSeen -> #(
      model,
      api.mark_events_seen(ApiReturnedMarkEventsSeen),
    )
    ApiReturnedMarkEventsSeen(Ok(Nil)) -> {
      let events =
        list.map(model.events, fn(e) { api.LibraryEvent(..e, seen: True) })
      #(Model(..model, events:, unseen_events: 0), effect.none())
    }
    ApiReturnedMarkEventsSeen(Error(err)) -> handle_api_error(model, err)

    // Settings
    UserClickedAndroidSettings -> #(
      model,
      effect.from(fn(_) { do_open_android_settings() }),
    )
    ApiReturnedLibrarySettings(Ok(s)) -> #(
      Model(
        ..model,
        settings: settings.from_library_settings(model.settings, s),
      ),
      effect.none(),
    )
    ApiReturnedLibrarySettings(Error(err)) -> handle_api_error(model, err)
    UserEditedGenresDir(genres_dir) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          genres_dir:,
          library_error: None,
        ),
      ),
      effect.none(),
    )
    UserClickedSaveLibrarySettings -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          saving_library: True,
          library_error: None,
        ),
      ),
      api.save_library_settings(
        model.settings.genres_dir,
        ApiReturnedSavedLibrarySettings,
      ),
    )
    ApiReturnedSavedLibrarySettings(Ok(s)) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..settings.from_library_settings(model.settings, s),
          saving_library: False,
        ),
      ),
      snackbar("Saved library settings — scan to refresh collections."),
    )
    ApiReturnedSavedLibrarySettings(Error(err)) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          saving_library: False,
          library_error: Some(api.message(err)),
        ),
      ),
      effect.none(),
    )
    UserEditedHardcoverToken(hardcover_token_input) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          hardcover_token_input:,
          library_error: None,
        ),
      ),
      effect.none(),
    )
    UserClickedSaveHardcoverToken -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          saving_library: True,
          library_error: None,
        ),
      ),
      api.save_hardcover_token(
        model.settings.hardcover_token_input,
        ApiReturnedSavedHardcoverToken,
      ),
    )
    UserClickedClearHardcoverToken -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          saving_library: True,
          library_error: None,
        ),
      ),
      api.save_hardcover_token("", ApiReturnedSavedHardcoverToken),
    )
    ApiReturnedSavedHardcoverToken(Ok(s)) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..settings.from_library_settings(model.settings, s),
          hardcover_token_input: "",
          saving_library: False,
        ),
      ),
      snackbar(case s.hardcover_configured {
        True -> "Saved Hardcover API token."
        False -> "Cleared Hardcover API token."
      }),
    )
    ApiReturnedSavedHardcoverToken(Error(err)) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          saving_library: False,
          library_error: Some(api.message(err)),
        ),
      ),
      effect.none(),
    )
    ApiReturnedNaming(Ok(p)) -> #(
      Model(..model, settings: settings.from_patterns(model.settings, p)),
      effect.none(),
    )
    ApiReturnedNaming(Error(err)) -> handle_api_error(model, err)
    UserEditedFolderPatterns(folder_text) -> #(
      Model(
        ..model,
        settings: settings.State(..model.settings, folder_text:, error: None),
      ),
      effect.none(),
    )
    UserEditedFilePatterns(file_text) -> #(
      Model(
        ..model,
        settings: settings.State(..model.settings, file_text:, error: None),
      ),
      effect.none(),
    )
    UserClickedPreviewNaming -> #(
      model,
      api.preview_naming(
        settings.to_patterns(model.settings),
        ApiReturnedNamingPreview,
      ),
    )
    ApiReturnedNamingPreview(Ok(prev)) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          preview: Some(prev),
          error: None,
        ),
      ),
      effect.none(),
    )
    ApiReturnedNamingPreview(Error(err)) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          error: Some(api.message(err)),
        ),
      ),
      effect.none(),
    )
    UserClickedSaveNaming -> #(
      Model(
        ..model,
        settings: settings.State(..model.settings, saving: True, error: None),
      ),
      api.save_naming(
        settings.to_patterns(model.settings),
        ApiReturnedSavedNaming,
      ),
    )
    ApiReturnedSavedNaming(Ok(p)) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..settings.from_patterns(model.settings, p),
          saving: False,
        ),
      ),
      snackbar("Saved naming patterns."),
    )
    ApiReturnedSavedNaming(Error(err)) -> #(
      Model(
        ..model,
        settings: settings.State(
          ..model.settings,
          saving: False,
          error: Some(api.message(err)),
        ),
      ),
      effect.none(),
    )
    ApiReturnedExcluded(Ok(excluded)) -> #(
      Model(..model, settings: settings.State(..model.settings, excluded:)),
      effect.none(),
    )
    ApiReturnedExcluded(Error(err)) -> handle_api_error(model, err)
    UserClickedRestoreExcluded(sha) -> #(
      model,
      api.restore_excluded(sha, ApiReturnedRestoreExcluded),
    )
    ApiReturnedRestoreExcluded(Ok(Nil)) -> #(
      model,
      effect.batch([
        api.get_excluded(ApiReturnedExcluded),
        snackbar("Restored — the next scan will pick it up again."),
      ]),
    )
    ApiReturnedRestoreExcluded(Error(err)) -> handle_api_error(model, err)
  }
}

fn handle_api_error(model: Model, err: api.ApiError) -> #(Model, Effect(Msg)) {
  case err {
    api.Unauthorized(_) -> #(
      Model(..model, session: SignedOut(auth.empty()), events_open: False),
      effect.none(),
    )
    _ -> #(model, snackbar(api.message(err)))
  }
}

fn signed_in(model: Model, user: api.User) -> #(Model, Effect(Msg)) {
  let model = Model(..model, session: SignedIn(user))
  let #(m2, route_eff) = load_on_enter(model, model.route)
  #(
    m2,
    effect.batch([
      api.get_health(ApiReturnedHealth),
      api.get_events(ApiReturnedEvents),
      route_eff,
    ]),
  )
}

fn enter_route(
  model: Model,
  new_route: Route,
  push push: Bool,
) -> #(Model, Effect(Msg)) {
  let unmount_eff = case model.reader_mounted, new_route {
    True, route.ReadBook(_) -> effect.none()
    True, _ -> reader.unmount()
    False, _ -> effect.none()
  }
  let #(reader_state, reader_progress, reader_mounted) = case new_route {
    route.ReadBook(_) -> #(
      model.reader,
      model.reader_progress,
      model.reader_mounted,
    )
    _ -> #(None, None, False)
  }
  let last_browse = case new_route {
    route.Browse(tab) -> tab
    _ -> model.last_browse
  }
  let model =
    Model(
      ..model,
      route: new_route,
      last_browse:,
      events_open: False,
      confirm_delete: False,
      enrich: None,
      reader: reader_state,
      reader_progress:,
      reader_mounted:,
    )
  let nav_eff = case push {
    True -> modem.push(route.to_path(new_route), None, None)
    False -> effect.none()
  }
  case model.session {
    SignedIn(_) -> {
      let #(m2, load_eff) = load_on_enter(model, new_route)
      #(m2, effect.batch([unmount_eff, nav_eff, load_eff]))
    }
    _ -> #(model, effect.batch([unmount_eff, nav_eff]))
  }
}

fn maybe_mount_reader(model: Model) -> #(Model, Effect(Msg)) {
  case model.route, model.reader_mounted, model.book_detail, model.reader_progress {
    route.ReadBook(id), False, Some(d), Some(prog_opt) if d.id == id -> {
      let base = case model.reader {
        Some(r) -> reader.State(..r, title: d.title)
        None -> reader.initial(id, d.title)
      }
      case list.find(d.files, fn(f) { !f.missing }) {
        Error(_) -> #(
          Model(
            ..model,
            reader: Some(reader.State(
              ..base,
              loading: False,
              error: Some("No readable EPUB file is available for this book."),
            )),
            reader_mounted: True,
          ),
          effect.none(),
        )
        Ok(f) -> {
          let file_url =
            "/api/books/"
            <> int.to_string(d.id)
            <> "/files/"
            <> int.to_string(f.id)
          let initial_cfi = case prog_opt {
            Some(p) -> p.cfi
            None -> ""
          }
          #(
            Model(..model, reader: Some(base), reader_mounted: True),
            reader.mount(
              file_url,
              initial_cfi,
              base.font_size,
              base.flow,
              on_ready: ReaderReady,
              on_relocate: ReaderRelocated,
              on_toggle_chrome: ReaderToggledChrome,
              on_error: ReaderFailed,
            ),
          )
        }
      }
    }
    _, _, _, _ -> #(model, effect.none())
  }
}

/// Loads data for the route AND triggers a staleness-checked auto-scan when
/// entering a Browse page (never on Home / Dashboard).
fn load_on_enter(model: Model, r: Route) -> #(Model, Effect(Msg)) {
  let #(m2, data_eff) = load_route_data(model, r)
  case r {
    route.Browse(tab) -> {
      let scope = case tab {
        route.Folders(path) -> path
        _ -> ""
      }
      case m2.scanning {
        True -> #(m2, data_eff)
        False -> #(
          Model(..m2, scanning: True),
          effect.batch([
            data_eff,
            api.trigger_scan(folder: scope, if_stale: True, handler: fn(res) {
              ApiReturnedScan(is_auto: True, result: res)
            }),
          ]),
        )
      }
    }
    _ -> #(m2, data_eff)
  }
}

fn load_route_data(model: Model, r: Route) -> #(Model, Effect(Msg)) {
  case r {
    route.Home -> #(model, api.get_dashboard(ApiReturnedDashboard))
    route.Browse(tab) -> load_browse_tab(model, tab)
    route.Book(id) -> #(
      Model(..model, book_detail: None),
      api.get_book(id, ApiReturnedBook),
    )
    route.ReadBook(id) -> {
      let #(title, book_eff) = case model.book_detail {
        Some(d) if d.id == id -> #(d.title, effect.none())
        _ -> #("Loading…", api.get_book(id, ApiReturnedBook))
      }
      #(
        Model(
          ..model,
          reader: Some(reader.initial(id, title)),
          reader_progress: None,
          reader_mounted: False,
        ),
        effect.batch([
          book_eff,
          api.get_progress(id, ApiReturnedProgress),
        ]),
      )
    }
    route.EditBook(id) ->
      case model.book_detail {
        Some(d) if d.id == id -> #(
          Model(..model, edit_form: Some(book.form_from_detail(d))),
          effect.none(),
        )
        _ -> #(
          Model(..model, book_detail: None, edit_form: None),
          api.get_book(id, ApiReturnedBook),
        )
      }
    route.Add -> #(Model(..model, upload_status: None), effect.none())
    route.Settings -> #(
      model,
      effect.batch([
        api.get_library_settings(ApiReturnedLibrarySettings),
        api.get_naming(ApiReturnedNaming),
        api.get_excluded(ApiReturnedExcluded),
      ]),
    )
    route.NotFound -> #(model, effect.none())
  }
}

fn load_browse_tab(model: Model, tab: BrowseTab) -> #(Model, Effect(Msg)) {
  let b = browse.State(..model.browse, loading: True)
  let eff = case tab {
    route.Books ->
      api.get_books(
        q: b.query,
        sort: b.sort,
        author: None,
        series: None,
        collection: None,
        handler: ApiReturnedBooks,
      )
    route.Authors(None) -> api.get_authors(ApiReturnedAuthors)
    route.Authors(Some(name)) ->
      api.get_books(
        q: "",
        sort: "title",
        author: Some(name),
        series: None,
        collection: None,
        handler: ApiReturnedBooks,
      )
    route.Series(None) -> api.get_series(ApiReturnedSeries)
    route.Series(Some(name)) ->
      api.get_books(
        q: "",
        sort: "series",
        author: None,
        series: Some(name),
        collection: None,
        handler: ApiReturnedBooks,
      )
    route.Collections(None) -> api.get_collections(ApiReturnedCollections)
    route.Collections(Some(name)) ->
      api.get_books(
        q: "",
        sort: "title",
        author: None,
        series: None,
        collection: Some(name),
        handler: ApiReturnedBooks,
      )
    route.Folders(path) -> api.get_folder(path, ApiReturnedFolder)
  }
  #(Model(..model, browse: b), eff)
}

fn format_scan_summary(r: api.ScanReport) -> Option(String) {
  let parts =
    [
      #(r.added, "added"),
      #(r.moved, "moved"),
      #(r.changed, "changed"),
      #(r.relinked, "relinked"),
      #(r.missing, "missing"),
    ]
    |> list.filter(fn(p) { p.0 > 0 })
    |> list.map(fn(p) { int.to_string(p.0) <> " " <> p.1 })
  case parts {
    [] -> None
    xs -> Some("Scan complete: " <> string.join(xs, ", "))
  }
}

fn edit_form(
  model: Model,
  f: fn(auth.Form) -> auth.Form,
) -> #(Model, Effect(Msg)) {
  let session = case model.session {
    NeedsSetup(form) -> NeedsSetup(f(form))
    SignedOut(form) -> SignedOut(f(form))
    other -> other
  }
  #(Model(..model, session:), effect.none())
}

fn submit(model: Model) -> #(Model, Effect(Msg)) {
  case model.session {
    NeedsSetup(form) -> submit_form(model, auth.Setup, form, NeedsSetup)
    SignedOut(form) -> submit_form(model, auth.SignIn, form, SignedOut)
    _ -> #(model, effect.none())
  }
}

fn submit_form(
  model: Model,
  mode: auth.Mode,
  form: auth.Form,
  wrap: fn(auth.Form) -> Session,
) -> #(Model, Effect(Msg)) {
  case form.submitting, auth.validate(mode, form) {
    True, _ -> #(model, effect.none())
    False, [_, ..] as field_errors -> #(
      Model(
        ..model,
        session: wrap(auth.Form(..form, field_errors:, error: None)),
      ),
      effect.none(),
    )
    False, [] -> {
      let form =
        auth.Form(..form, field_errors: [], error: None, submitting: True)
      let request = case mode {
        auth.Setup -> api.setup(form.username, form.password, ApiReturnedAuth)
        auth.SignIn -> api.login(form.username, form.password, ApiReturnedAuth)
      }
      #(Model(..model, session: wrap(form)), request)
    }
  }
}

fn auth_failed(model: Model, error: api.ApiError) -> #(Model, Effect(Msg)) {
  let fail = fn(form: auth.Form) {
    let form = auth.Form(..form, submitting: False)
    case error {
      api.Invalid(field, message) ->
        auth.Form(..form, field_errors: [#(field, message)], error: None)
      _ -> auth.Form(..form, error: Some(api.message(error)), password: "")
    }
  }
  case model.session, error {
    // Someone else finished setup in the meantime.
    NeedsSetup(_), api.Failed(409, _) -> #(
      Model(..model, session: SignedOut(auth.empty())),
      effect.none(),
    )
    NeedsSetup(form), _ -> #(
      Model(..model, session: NeedsSetup(fail(form))),
      effect.none(),
    )
    SignedOut(form), _ -> #(
      Model(..model, session: SignedOut(fail(form))),
      effect.none(),
    )
    _, _ -> #(model, effect.none())
  }
}

// VIEW ------------------------------------------------------------------------

const destinations = [
  scaffold.Destination(route.Home, "home", "Home"),
  scaffold.Destination(route.Browse(route.Books), "library_books", "Browse"),
  scaffold.Destination(route.Add, "add", "Add"),
  scaffold.Destination(route.Settings, "settings", "Settings"),
]

fn auth_handlers() -> auth.Handlers(Msg) {
  auth.Handlers(
    on_username: UserTypedUsername,
    on_password: UserTypedPassword,
    on_confirm: UserTypedConfirm,
    on_submit: UserSubmittedAuth,
  )
}

fn view(model: Model) -> Element(Msg) {
  case model.session {
    Checking -> scaffold.themed([html.div([attribute.class("splash")], [])])
    Offline -> scaffold.themed([view_offline()])
    NeedsSetup(form) ->
      scaffold.themed([auth.view(auth.Setup, form, auth_handlers())])
    SignedOut(form) ->
      scaffold.themed([auth.view(auth.SignIn, form, auth_handlers())])
    SignedIn(user) ->
      case model.route, model.reader {
        route.ReadBook(id), Some(r) ->
          scaffold.themed([
            reader.view(
              r,
              reader.Handlers(
                on_close: UserNavigated(route.Book(id)),
                on_toggle_toc: UserToggledToc,
                on_go_href: UserSelectedTocHref,
                on_prev: UserClickedReaderPrev,
                on_next: UserClickedReaderNext,
                on_font_smaller: UserClickedFontSmaller,
                on_font_larger: UserClickedFontLarger,
                on_toggle_flow: UserToggledReaderFlow,
              ),
            ),
          ])
        _, _ ->
          scaffold.view(
            title: route.title(model.route),
            destinations:,
            current: route.nav_section(model.route),
            on_navigate: UserClickedNavDestination,
            trailing: [
              view_notifications_button(model.unseen_events),
              view_health(model.health),
            ],
            scanning: model.scanning,
            content: [
              case model.events_open {
                True -> view_events_panel(model.events, model.unseen_events)
                False -> element.none()
              },
              view_page(model, user),
            ],
          )
      }
  }
}

fn view_offline() -> Element(Msg) {
  html.div([attribute.class("empty-state")], [
    icon.new()
      |> icon.name("cloud_off")
      |> icon.render([attribute.class("empty-icon")]),
    html.h2([], [element.text("Can't reach the server")]),
    html.p([], [element.text("Check that it's running, then try again.")]),
    button.new()
      |> button.variant(button_variant.Tonal)
      |> button.render([event.on_click(UserClickedRetry)], [
        element.text("Retry"),
      ]),
  ])
}

fn view_notifications_button(unseen: Int) -> Element(Msg) {
  html.div([attribute.class("notif-wrap")], [
    icon_button.new()
      |> icon_button.render(
        [
          attribute.aria_label("Notifications"),
          event.on_click(UserToggledEvents),
        ],
        [icon.new() |> icon.name("notifications") |> icon.render([])],
      ),
    case unseen > 0 {
      True ->
        html.span([attribute.class("notif-badge")], [
          element.text(int.to_string(unseen)),
        ])
      False -> element.none()
    },
  ])
}

fn view_events_panel(
  events: List(api.LibraryEvent),
  unseen: Int,
) -> Element(Msg) {
  card.new()
  |> card.variant(card_variant.Elevated)
  |> card.render([attribute.class("notifications-panel")], [
    html.div([card.slot(card.Content), attribute.class("notifications-body")], [
      html.div([attribute.class("section-header")], [
        html.h3([], [element.text("Library activity")]),
        html.div([attribute.class("row")], [
          case unseen > 0 {
            True ->
              button.new()
              |> button.variant(button_variant.Text)
              |> button.render([event.on_click(UserClickedMarkEventsSeen)], [
                element.text("Mark all seen"),
              ])
            False -> element.none()
          },
          button.new()
            |> button.variant(button_variant.Text)
            |> button.render([event.on_click(UserClosedEvents)], [
              element.text("Close"),
            ]),
        ]),
      ]),
      case events {
        [] ->
          html.p([attribute.class("muted")], [
            element.text("No recent library events."),
          ])
        xs ->
          html.ul(
            [attribute.class("events-list")],
            list.map(xs, view_event_item),
          )
      },
    ]),
  ])
}

fn view_event_item(ev: api.LibraryEvent) -> Element(Msg) {
  let cls = case ev.seen {
    True -> "event-item"
    False -> "event-item is-unseen"
  }
  let label = case ev.kind {
    "file_changed" -> "File changed on disk"
    "file_moved" -> "File moved"
    "file_missing" -> "File missing"
    "file_relinked" -> "Missing file relinked"
    "broken_symlink" -> "Broken symlink"
    other -> other
  }
  let subject = option.or(ev.title, ev.path) |> option.unwrap("")
  html.li([attribute.class(cls)], [
    html.div([attribute.class("event-main")], [
      html.strong([], [element.text(label)]),
      case subject, ev.book_id {
        "", _ -> element.none()
        s, Some(id) ->
          html.a(
            [
              attribute.href(route.to_path(route.Book(id))),
              event.on_click(UserNavigated(route.Book(id)))
                |> event.prevent_default,
            ],
            [element.text(s)],
          )
        s, None -> html.span([], [element.text(s)])
      },
      case ev.replaced_overrides {
        [] -> element.none()
        fields ->
          html.span([attribute.class("muted")], [
            element.text("Replaced edits: " <> string.join(fields, ", ")),
          ])
      },
    ]),
    html.span([attribute.class("muted event-time")], [
      element.text(ev.created_at),
    ]),
  ])
}

fn view_health(health: Option(Result(api.Health, Nil))) -> Element(Msg) {
  let #(class, label, icon_name) = case health {
    None -> #("health pending", "Connecting…", "cloud")
    Some(Ok(api.Health(status: "ok", version:, ..))) -> #(
      "health ok",
      "v" <> version,
      "cloud_done",
    )
    Some(_) -> #("health error", "Server unavailable", "cloud_off")
  }
  html.span([attribute.class(class), attribute.title(label)], [
    icon.new() |> icon.name(icon_name) |> icon.render([]),
    html.span([attribute.class("health-label")], [element.text(label)]),
  ])
}

fn view_page(model: Model, user: api.User) -> Element(Msg) {
  case model.route {
    route.Home ->
      dashboard.view(
        model.dashboard,
        model.applying_series,
        dashboard.Handlers(
          on_open_book: fn(id) { UserNavigated(route.Book(id)) },
          on_read_book: fn(id) { UserNavigated(route.ReadBook(id)) },
          on_apply_all_series: UserClickedApplyAllSeries,
          on_open_browse: UserNavigated(route.Browse(model.last_browse)),
          on_open_add: UserNavigated(route.Add),
          on_open_events: UserToggledEvents,
        ),
      )

    route.Browse(tab) ->
      browse.view(
        tab,
        model.browse,
        model.scanning,
        browse.Handlers(
          on_tab: fn(t) { UserNavigated(route.Browse(t)) },
          on_query: UserChangedSearch,
          on_sort: UserChangedSort,
          on_scan: UserClickedScan,
          on_open_book: fn(id) { UserNavigated(route.Book(id)) },
        ),
      )

    route.Book(_) ->
      book.view_detail(
        model.book_detail,
        model.confirm_delete,
        model.enrich,
        book.DetailHandlers(
          on_back: UserNavigated(route.Browse(model.last_browse)),
          on_read: fn(id) { UserNavigated(route.ReadBook(id)) },
          on_edit: fn(id) { UserNavigated(route.EditBook(id)) },
          on_toggle_enrich: UserToggledEnrich,
          on_enrich_query: UserEditedEnrichQuery,
          on_enrich_search: UserSubmittedEnrich,
          on_enrich_apply: UserSelectedEnrichCandidate,
          on_apply_folder_series: UserClickedApplyFolderSeries,
          on_request_delete: UserRequestedDelete,
          on_cancel_delete: UserCancelledDelete,
          on_confirm_delete: UserConfirmedDelete,
        ),
      )

    route.ReadBook(_) ->
      html.div([attribute.class("empty-state")], [
        html.p([], [element.text("Opening reader…")]),
      ])

    route.EditBook(id) ->
      case model.edit_form {
        Some(form) ->
          book.view_edit(
            form,
            book.EditHandlers(
              on_change: UserEditedBookForm,
              on_save: UserSavedBookForm,
              on_cancel: UserNavigated(route.Book(id)),
            ),
          )
        None ->
          html.div([attribute.class("empty-state")], [
            html.p([], [element.text("Loading book…")]),
          ])
      }

    route.Add -> view_add(model)

    route.Settings ->
      settings.view(
        user,
        model.settings,
        has_android_bridge(),
        settings.Handlers(
          on_sign_out: UserClickedSignOut,
          on_open_android_settings: UserClickedAndroidSettings,
          on_genres_dir: UserEditedGenresDir,
          on_save_library: UserClickedSaveLibrarySettings,
          on_hardcover_token: UserEditedHardcoverToken,
          on_save_hardcover_token: UserClickedSaveHardcoverToken,
          on_clear_hardcover_token: UserClickedClearHardcoverToken,
          on_folder_text: UserEditedFolderPatterns,
          on_file_text: UserEditedFilePatterns,
          on_preview: UserClickedPreviewNaming,
          on_save_naming: UserClickedSaveNaming,
          on_restore_excluded: UserClickedRestoreExcluded,
        ),
      )

    route.NotFound ->
      empty_state(
        "error",
        "Page not found",
        "There's nothing at " <> current_path() <> ".",
      )
  }
}

fn view_add(model: Model) -> Element(Msg) {
  html.div([attribute.class("page-stack add-page")], [
    card.new()
      |> card.variant(card_variant.Outlined)
      |> card.render([attribute.class("upload-card")], [
        html.div([card.slot(card.Content), attribute.class("upload-body")], [
          html.h2([], [element.text("Add by ISBN or title")]),
          html.p([attribute.class("muted")], [
            element.text(
              "Look up a book via Hardcover or Open Library and add it as a metadata-only entry.",
            ),
          ]),
          lookup_panel.view(
            model.add_lookup,
            "Add to library",
            lookup_panel.Handlers(
              on_query: UserEditedAddLookupQuery,
              on_search: UserSubmittedAddLookup,
              on_select: UserSelectedAddCandidate,
            ),
          ),
        ]),
      ]),
    card.new()
      |> card.variant(card_variant.Outlined)
      |> card.render([attribute.class("upload-card")], [
        html.div([card.slot(card.Content), attribute.class("upload-body")], [
          html.h2([], [element.text("Upload an EPUB")]),
          html.p([attribute.class("muted")], [
            element.text(
              "Uploaded books are saved into your library folder under Author / Title.epub.",
            ),
          ]),
          html.div([attribute.class("row")], [
            html.input([
              attribute.id("epub-upload"),
              attribute.type_("file"),
              attribute.accept([".epub", "application/epub+zip"]),
              attribute.disabled(model.uploading),
            ]),
            button.new()
              |> button.variant(button_variant.Filled)
              |> button.disabled(case model.uploading {
                True -> button.IsDisabled
                False -> button.IsNotDisabled
              })
              |> button.render([event.on_click(UserClickedUpload)], [
                icon.new()
                  |> icon.name("upload")
                  |> icon.render([button.slot(button.Icon)]),
                element.text(case model.uploading {
                  True -> "Uploading…"
                  False -> "Upload"
                }),
              ]),
          ]),
          case model.upload_status {
            None -> element.none()
            Some(UploadError(msg)) ->
              html.p([attribute.class("auth-error"), attribute.role("alert")], [
                element.text(msg),
              ])
            Some(UploadDuplicate(book_id)) ->
              html.div([attribute.class("banner banner-info")], [
                html.span([], [
                  element.text("This book is already in your library."),
                ]),
                button.new()
                  |> button.variant(button_variant.Tonal)
                  |> button.render(
                    [event.on_click(UserNavigated(route.Book(book_id)))],
                    [element.text("Open book")],
                  ),
              ])
            Some(UploadWasExcluded) ->
              html.div([attribute.class("banner banner-warn")], [
                html.span([], [
                  element.text(
                    "This book was previously removed. Restore it in Settings to add it again.",
                  ),
                ]),
                button.new()
                  |> button.variant(button_variant.Tonal)
                  |> button.render(
                    [event.on_click(UserNavigated(route.Settings))],
                    [element.text("Open Settings")],
                  ),
              ])
          },
        ]),
      ]),
    card.new()
      |> card.variant(card_variant.Outlined)
      |> card.render([attribute.class("upload-card")], [
        html.div([card.slot(card.Content), attribute.class("upload-body")], [
          html.h2([], [element.text("Scan library folder")]),
          html.p([attribute.class("muted")], [
            element.text(
              "Drop EPUB files directly into your library directory (with optional genre symlinks) and scan to import them.",
            ),
          ]),
          html.div([attribute.class("row")], [
            button.new()
              |> button.variant(button_variant.Tonal)
              |> button.disabled(case model.scanning {
                True -> button.IsDisabled
                False -> button.IsNotDisabled
              })
              |> button.render([event.on_click(UserClickedScan(""))], [
                icon.new()
                  |> icon.name("refresh")
                  |> icon.render([button.slot(button.Icon)]),
                element.text("Scan library now"),
              ]),
          ]),
        ]),
      ]),
  ])
}

fn empty_state(
  icon_name: String,
  heading: String,
  text: String,
) -> Element(Msg) {
  html.div([attribute.class("empty-state")], [
    icon.new()
      |> icon.name(icon_name)
      |> icon.render([attribute.class("empty-icon")]),
    html.h2([], [element.text(heading)]),
    html.p([], [element.text(text)]),
  ])
}

fn current_path() -> String {
  case modem.initial_uri() {
    Ok(u) -> u.path
    Error(_) -> uri.empty.path
  }
}
