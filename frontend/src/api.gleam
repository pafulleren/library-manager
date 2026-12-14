//// Typed client for the server API.

import gleam/dynamic/decode
import gleam/http/response.{type Response}
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import gleam/uri
import lustre/effect.{type Effect}
import rsvp

// ERRORS ----------------------------------------------------------------------

pub type ApiError {
  /// 401: not signed in, or wrong credentials on login.
  Unauthorized(message: String)
  /// 422: a form field was rejected.
  Invalid(field: String, message: String)
  /// 429: locked out after too many failed attempts.
  TooManyAttempts(message: String, retry_after: Int)
  /// Any other error response from the server.
  Failed(status: Int, message: String)
  /// The server couldn't be reached or sent something unexpected.
  Unreachable
}

type ErrorBody {
  ErrorBody(error: String, field: Option(String), retry_after: Option(Int))
}

fn error_body_decoder() -> decode.Decoder(ErrorBody) {
  use error <- decode.field("error", decode.string)
  use field <- decode.optional_field("field", None, decode.optional(decode.string))
  use retry_after <- decode.optional_field(
    "retry_after",
    None,
    decode.optional(decode.int),
  )
  decode.success(ErrorBody(error:, field:, retry_after:))
}

pub fn error_from_response(response: Response(String)) -> ApiError {
  let body =
    json.parse(response.body, error_body_decoder())
    |> result.unwrap(ErrorBody("Something went wrong", None, None))
  case response.status, body {
    401, ErrorBody(error:, ..) -> Unauthorized(error)
    422, ErrorBody(error:, field: Some(field), ..) -> Invalid(field, error)
    429, ErrorBody(error:, retry_after:, ..) ->
      TooManyAttempts(error, option.unwrap(retry_after, 60))
    status, ErrorBody(error:, ..) -> Failed(status, error)
  }
}

fn from_rsvp(error: rsvp.Error(String)) -> ApiError {
  case error {
    rsvp.HttpError(response) -> error_from_response(response)
    _ -> Unreachable
  }
}

pub fn message(error: ApiError) -> String {
  case error {
    Unauthorized(message) -> message
    Invalid(_, message) -> message
    TooManyAttempts(message, _) -> message
    Failed(_, message) -> message
    Unreachable -> "Can't reach the server. Check your connection."
  }
}

fn expect(
  decoder: decode.Decoder(a),
  handler: fn(Result(a, ApiError)) -> msg,
) -> rsvp.Handler(String, msg) {
  rsvp.expect_json(decoder, fn(r) { handler(result.map_error(r, from_rsvp)) })
}

fn expect_nothing(
  handler: fn(Result(Nil, ApiError)) -> msg,
) -> rsvp.Handler(String, msg) {
  rsvp.expect_ok_response(fn(r) {
    handler(r |> result.replace(Nil) |> result.map_error(from_rsvp))
  })
}

fn float_or_int() -> decode.Decoder(Float) {
  decode.one_of(decode.float, [decode.int |> decode.map(int.to_float)])
}

// HEALTH ----------------------------------------------------------------------

pub type Health {
  Health(status: String, version: String, db: String)
}

pub fn health_decoder() -> decode.Decoder(Health) {
  use status <- decode.field("status", decode.string)
  use version <- decode.field("version", decode.string)
  use db <- decode.field("db", decode.string)
  decode.success(Health(status:, version:, db:))
}

pub fn get_health(
  handler: fn(Result(Health, rsvp.Error(String))) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/health", rsvp.expect_json(health_decoder(), handler))
}

// ACCOUNTS --------------------------------------------------------------------

pub type User {
  User(username: String)
}

pub fn user_decoder() -> decode.Decoder(User) {
  use username <- decode.field("username", decode.string)
  decode.success(User(username:))
}

fn wrapped_user_decoder() -> decode.Decoder(User) {
  use user <- decode.field("user", user_decoder())
  decode.success(user)
}

pub fn setup_needed_decoder() -> decode.Decoder(Bool) {
  use needed <- decode.field("needed", decode.bool)
  decode.success(needed)
}

pub type SessionInfo {
  SessionInfo(user: Option(User), setup_needed: Bool)
}

pub fn session_decoder() -> decode.Decoder(SessionInfo) {
  use user <- decode.field("user", decode.optional(user_decoder()))
  use setup_needed <- decode.field("setup_needed", decode.bool)
  decode.success(SessionInfo(user:, setup_needed:))
}

pub fn get_session(
  handler: fn(Result(SessionInfo, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/session", expect(session_decoder(), handler))
}

pub fn get_me(handler: fn(Result(User, ApiError)) -> msg) -> Effect(msg) {
  rsvp.get("/api/me", expect(wrapped_user_decoder(), handler))
}

pub fn get_setup_needed(
  handler: fn(Result(Bool, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/setup", expect(setup_needed_decoder(), handler))
}

fn credentials(username: String, password: String) -> json.Json {
  json.object([
    #("username", json.string(username)),
    #("password", json.string(password)),
  ])
}

pub fn setup(
  username: String,
  password: String,
  handler: fn(Result(User, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.post(
    "/api/setup",
    credentials(username, password),
    expect(wrapped_user_decoder(), handler),
  )
}

pub fn login(
  username: String,
  password: String,
  handler: fn(Result(User, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.post(
    "/api/login",
    credentials(username, password),
    expect(wrapped_user_decoder(), handler),
  )
}

pub fn logout(handler: fn(Result(Nil, ApiError)) -> msg) -> Effect(msg) {
  rsvp.post("/api/logout", json.object([]), expect_nothing(handler))
}

// CATALOGUE TYPES -------------------------------------------------------------

pub type BookSummary {
  BookSummary(
    id: Int,
    title: String,
    sort_title: String,
    authors: List(String),
    series: Option(String),
    series_index: Option(Float),
    series_index_end: Option(Float),
    series_part: Option(Int),
    series_part_total: Int,
    has_cover: Bool,
    missing: Bool,
    collections: List(String),
    added_at: String,
  )
}

pub type BookFile {
  BookFile(id: Int, path: String, format: String, size: Int, missing: Bool)
}

pub type SeriesSuggestion {
  SeriesSuggestion(
    series: Option(String),
    index: Option(Float),
    index_end: Option(Float),
    part: Option(Int),
    pattern: Option(String),
  )
}

pub type LibraryEvent {
  LibraryEvent(
    id: Int,
    kind: String,
    book_id: Option(Int),
    path: Option(String),
    title: Option(String),
    replaced_overrides: List(String),
    created_at: String,
    seen: Bool,
  )
}

pub type BookDetail {
  BookDetail(
    id: Int,
    title: String,
    subtitle: Option(String),
    description: Option(String),
    publisher: Option(String),
    published: Option(String),
    language: Option(String),
    isbn13: Option(String),
    page_count: Option(Int),
    authors: List(String),
    series: Option(String),
    series_index: Option(Float),
    series_index_end: Option(Float),
    series_part: Option(Int),
    series_part_total: Int,
    has_cover: Bool,
    missing: Bool,
    collections: List(String),
    added_at: String,
    updated_at: String,
    files: List(BookFile),
    overrides: List(String),
    series_suggestion: Option(SeriesSuggestion),
    last_changed: Option(LibraryEvent),
  )
}

pub type BooksPage {
  BooksPage(books: List(BookSummary), total: Int, page: Int, per_page: Int)
}

pub type AuthorItem {
  AuthorItem(id: Int, name: String, sort_name: String, book_count: Int)
}

pub type SeriesItem {
  SeriesItem(name: String, book_count: Int)
}

pub type CollectionItem {
  CollectionItem(id: Int, name: String, source: String, book_count: Int)
}

pub type FolderEntry {
  FolderEntry(name: String, path: String, is_symlink: Bool)
}

pub type FolderListing {
  FolderListing(
    path: String,
    parent: Option(String),
    folders: List(FolderEntry),
    books: List(BookSummary),
  )
}

pub type MissingSeriesItem {
  MissingSeriesItem(book: BookSummary, suggestion: SeriesSuggestion)
}

pub type ReadingProgress {
  ReadingProgress(
    cfi: String,
    fraction: Float,
    chapter: Option(String),
    updated_at: String,
  )
}

pub type ContinueReadingItem {
  ContinueReadingItem(book: BookSummary, progress: ReadingProgress)
}

pub type Dashboard {
  Dashboard(
    continue_reading: List(ContinueReadingItem),
    recently_added: List(BookSummary),
    missing_books: List(BookSummary),
    missing_series: List(MissingSeriesItem),
    changed_events: List(LibraryEvent),
    unseen_events: Int,
  )
}

pub type ScanReport {
  ScanReport(
    added: Int,
    moved: Int,
    changed: Int,
    duplicates: Int,
    missing: Int,
    relinked: Int,
    skipped_excluded: Int,
    broken_links: List(String),
  )
}

pub type ScanResponse {
  ScanResponse(skipped: Bool, report: Option(ScanReport))
}

pub type EventsResponse {
  EventsResponse(events: List(LibraryEvent), unseen_count: Int)
}

pub type ExcludedItem {
  ExcludedItem(
    sha256: String,
    path: String,
    title: Option(String),
    excluded_at: String,
  )
}

pub type NamingPatterns {
  NamingPatterns(folder_patterns: List(String), file_patterns: List(String))
}

pub type PreviewSample {
  PreviewSample(
    book_id: Int,
    title: String,
    path: String,
    suggestion: SeriesSuggestion,
  )
}

pub type NamingPreview {
  NamingPreview(
    total_without_series: Int,
    matched: Int,
    samples: List(PreviewSample),
  )
}

pub type LibrarySettings {
  LibrarySettings(
    genres_dir: String,
    hardcover_configured: Bool,
    hardcover_source: String,
  )
}

pub type LookupCandidate {
  LookupCandidate(
    title: String,
    subtitle: Option(String),
    authors: List(String),
    description: Option(String),
    publisher: Option(String),
    published: Option(String),
    language: Option(String),
    isbn13: Option(String),
    page_count: Option(Int),
    series: Option(String),
    series_index: Option(Float),
    cover_url: Option(String),
    source: String,
  )
}

pub type LookupResponse {
  LookupResponse(
    results: List(LookupCandidate),
    provider: String,
    warning: Option(String),
  )
}

// DECODERS --------------------------------------------------------------------

pub fn book_summary_decoder() -> decode.Decoder(BookSummary) {
  use id <- decode.field("id", decode.int)
  use title <- decode.field("title", decode.string)
  use sort_title <- decode.field("sort_title", decode.string)
  use authors <- decode.field("authors", decode.list(decode.string))
  use series <- decode.field("series", decode.optional(decode.string))
  use series_index <- decode.field("series_index", decode.optional(float_or_int()))
  use series_index_end <- decode.field(
    "series_index_end",
    decode.optional(float_or_int()),
  )
  use series_part <- decode.field("series_part", decode.optional(decode.int))
  use series_part_total <- decode.field("series_part_total", decode.int)
  use has_cover <- decode.field("has_cover", decode.bool)
  use missing <- decode.field("missing", decode.bool)
  use collections <- decode.field("collections", decode.list(decode.string))
  use added_at <- decode.field("added_at", decode.string)
  decode.success(BookSummary(
    id:,
    title:,
    sort_title:,
    authors:,
    series:,
    series_index:,
    series_index_end:,
    series_part:,
    series_part_total:,
    has_cover:,
    missing:,
    collections:,
    added_at:,
  ))
}

fn book_file_decoder() -> decode.Decoder(BookFile) {
  use id <- decode.field("id", decode.int)
  use path <- decode.field("path", decode.string)
  use format <- decode.field("format", decode.string)
  use size <- decode.field("size", decode.int)
  use missing <- decode.field("missing", decode.bool)
  decode.success(BookFile(id:, path:, format:, size:, missing:))
}

pub fn suggestion_decoder() -> decode.Decoder(SeriesSuggestion) {
  use series <- decode.field("series", decode.optional(decode.string))
  use index <- decode.field("index", decode.optional(float_or_int()))
  use index_end <- decode.field("index_end", decode.optional(float_or_int()))
  use part <- decode.field("part", decode.optional(decode.int))
  use pattern <- decode.field("pattern", decode.optional(decode.string))
  decode.success(SeriesSuggestion(series:, index:, index_end:, part:, pattern:))
}

fn event_details_decoder() -> decode.Decoder(
  #(Option(String), Option(String), List(String)),
) {
  use path <- decode.optional_field("path", None, decode.optional(decode.string))
  use to_path <- decode.optional_field("to", None, decode.optional(decode.string))
  use title <- decode.optional_field(
    "title",
    None,
    decode.optional(decode.string),
  )
  use replaced <- decode.optional_field(
    "replaced_overrides",
    [],
    decode.list(decode.string),
  )
  decode.success(#(option.or(path, to_path), title, replaced))
}

fn event_decoder() -> decode.Decoder(LibraryEvent) {
  use id <- decode.field("id", decode.int)
  use kind <- decode.field("kind", decode.string)
  use book_id <- decode.field("book_id", decode.optional(decode.int))
  use details <- decode.optional_field(
    "details",
    #(None, None, []),
    event_details_decoder(),
  )
  use created_at <- decode.field("created_at", decode.string)
  use seen <- decode.field("seen", decode.bool)
  let #(path, title, replaced_overrides) = details
  decode.success(LibraryEvent(
    id:,
    kind:,
    book_id:,
    path:,
    title:,
    replaced_overrides:,
    created_at:,
    seen:,
  ))
}

pub fn book_detail_decoder() -> decode.Decoder(BookDetail) {
  use id <- decode.field("id", decode.int)
  use title <- decode.field("title", decode.string)
  use subtitle <- decode.field("subtitle", decode.optional(decode.string))
  use description <- decode.field("description", decode.optional(decode.string))
  use publisher <- decode.field("publisher", decode.optional(decode.string))
  use published <- decode.field("published", decode.optional(decode.string))
  use language <- decode.field("language", decode.optional(decode.string))
  use isbn13 <- decode.field("isbn13", decode.optional(decode.string))
  use page_count <- decode.field("page_count", decode.optional(decode.int))
  use authors <- decode.field("authors", decode.list(decode.string))
  use series <- decode.field("series", decode.optional(decode.string))
  use series_index <- decode.field("series_index", decode.optional(float_or_int()))
  use series_index_end <- decode.field(
    "series_index_end",
    decode.optional(float_or_int()),
  )
  use series_part <- decode.field("series_part", decode.optional(decode.int))
  use series_part_total <- decode.field("series_part_total", decode.int)
  use has_cover <- decode.field("has_cover", decode.bool)
  use missing <- decode.field("missing", decode.bool)
  use collections <- decode.field("collections", decode.list(decode.string))
  use added_at <- decode.field("added_at", decode.string)
  use updated_at <- decode.field("updated_at", decode.string)
  use files <- decode.field("files", decode.list(book_file_decoder()))
  use overrides <- decode.field("overrides", decode.list(decode.string))
  use series_suggestion <- decode.field(
    "series_suggestion",
    decode.optional(suggestion_decoder()),
  )
  use last_changed <- decode.field(
    "last_changed",
    decode.optional(event_decoder()),
  )
  decode.success(BookDetail(
    id:,
    title:,
    subtitle:,
    description:,
    publisher:,
    published:,
    language:,
    isbn13:,
    page_count:,
    authors:,
    series:,
    series_index:,
    series_index_end:,
    series_part:,
    series_part_total:,
    has_cover:,
    missing:,
    collections:,
    added_at:,
    updated_at:,
    files:,
    overrides:,
    series_suggestion:,
    last_changed:,
  ))
}

fn books_page_decoder() -> decode.Decoder(BooksPage) {
  use books <- decode.field("books", decode.list(book_summary_decoder()))
  use total <- decode.field("total", decode.int)
  use page <- decode.field("page", decode.int)
  use per_page <- decode.field("per_page", decode.int)
  decode.success(BooksPage(books:, total:, page:, per_page:))
}

fn author_item_decoder() -> decode.Decoder(AuthorItem) {
  use id <- decode.field("id", decode.int)
  use name <- decode.field("name", decode.string)
  use sort_name <- decode.field("sort_name", decode.string)
  use book_count <- decode.field("book_count", decode.int)
  decode.success(AuthorItem(id:, name:, sort_name:, book_count:))
}

fn series_item_decoder() -> decode.Decoder(SeriesItem) {
  use name <- decode.field("name", decode.string)
  use book_count <- decode.field("book_count", decode.int)
  decode.success(SeriesItem(name:, book_count:))
}

fn collection_item_decoder() -> decode.Decoder(CollectionItem) {
  use id <- decode.field("id", decode.int)
  use name <- decode.field("name", decode.string)
  use source <- decode.field("source", decode.string)
  use book_count <- decode.field("book_count", decode.int)
  decode.success(CollectionItem(id:, name:, source:, book_count:))
}

fn folder_entry_decoder() -> decode.Decoder(FolderEntry) {
  use name <- decode.field("name", decode.string)
  use path <- decode.field("path", decode.string)
  use is_symlink <- decode.field("is_symlink", decode.bool)
  decode.success(FolderEntry(name:, path:, is_symlink:))
}

fn folder_listing_decoder() -> decode.Decoder(FolderListing) {
  use path <- decode.field("path", decode.string)
  use parent <- decode.field("parent", decode.optional(decode.string))
  use folders <- decode.field("folders", decode.list(folder_entry_decoder()))
  use books <- decode.field("books", decode.list(book_summary_decoder()))
  decode.success(FolderListing(path:, parent:, folders:, books:))
}

fn missing_series_decoder() -> decode.Decoder(MissingSeriesItem) {
  use book <- decode.field("book", book_summary_decoder())
  use suggestion <- decode.field("suggestion", suggestion_decoder())
  decode.success(MissingSeriesItem(book:, suggestion:))
}

pub fn reading_progress_decoder() -> decode.Decoder(ReadingProgress) {
  use cfi <- decode.field("cfi", decode.string)
  use fraction <- decode.field("fraction", float_or_int())
  use chapter <- decode.field("chapter", decode.optional(decode.string))
  use updated_at <- decode.field("updated_at", decode.string)
  decode.success(ReadingProgress(cfi:, fraction:, chapter:, updated_at:))
}

fn continue_reading_decoder() -> decode.Decoder(ContinueReadingItem) {
  use book <- decode.field("book", book_summary_decoder())
  use progress <- decode.field("progress", reading_progress_decoder())
  decode.success(ContinueReadingItem(book:, progress:))
}

fn dashboard_decoder() -> decode.Decoder(Dashboard) {
  use continue_reading <- decode.optional_field(
    "continue_reading",
    [],
    decode.list(continue_reading_decoder()),
  )
  use recently_added <- decode.field(
    "recently_added",
    decode.list(book_summary_decoder()),
  )
  use missing_books <- decode.subfield(
    ["needs_attention", "missing_books"],
    decode.list(book_summary_decoder()),
  )
  use missing_series <- decode.subfield(
    ["needs_attention", "missing_series"],
    decode.list(missing_series_decoder()),
  )
  use changed_events <- decode.subfield(
    ["needs_attention", "changed_events"],
    decode.list(event_decoder()),
  )
  use unseen_events <- decode.subfield(
    ["needs_attention", "unseen_events"],
    decode.int,
  )
  decode.success(Dashboard(
    continue_reading:,
    recently_added:,
    missing_books:,
    missing_series:,
    changed_events:,
    unseen_events:,
  ))
}

fn scan_report_decoder() -> decode.Decoder(ScanReport) {
  use added <- decode.field("added", decode.int)
  use moved <- decode.field("moved", decode.int)
  use changed <- decode.field("changed", decode.int)
  use duplicates <- decode.field("duplicates", decode.int)
  use missing <- decode.field("missing", decode.int)
  use relinked <- decode.field("relinked", decode.int)
  use skipped_excluded <- decode.field("skipped_excluded", decode.int)
  use broken_links <- decode.field("broken_links", decode.list(decode.string))
  decode.success(ScanReport(
    added:,
    moved:,
    changed:,
    duplicates:,
    missing:,
    relinked:,
    skipped_excluded:,
    broken_links:,
  ))
}

fn scan_response_decoder() -> decode.Decoder(ScanResponse) {
  use skipped <- decode.field("skipped", decode.bool)
  use report <- decode.field("report", decode.optional(scan_report_decoder()))
  decode.success(ScanResponse(skipped:, report:))
}

fn events_response_decoder() -> decode.Decoder(EventsResponse) {
  use events <- decode.field("events", decode.list(event_decoder()))
  use unseen_count <- decode.field("unseen_count", decode.int)
  decode.success(EventsResponse(events:, unseen_count:))
}

fn excluded_item_decoder() -> decode.Decoder(ExcludedItem) {
  use sha256 <- decode.field("sha256", decode.string)
  use path <- decode.field("path", decode.string)
  use title <- decode.field("title", decode.optional(decode.string))
  use excluded_at <- decode.field("excluded_at", decode.string)
  decode.success(ExcludedItem(sha256:, path:, title:, excluded_at:))
}

fn naming_patterns_decoder() -> decode.Decoder(NamingPatterns) {
  use folder_patterns <- decode.field(
    "folder_patterns",
    decode.list(decode.string),
  )
  use file_patterns <- decode.field("file_patterns", decode.list(decode.string))
  decode.success(NamingPatterns(folder_patterns:, file_patterns:))
}

fn preview_sample_decoder() -> decode.Decoder(PreviewSample) {
  use book_id <- decode.field("book_id", decode.int)
  use title <- decode.field("title", decode.string)
  use path <- decode.field("path", decode.string)
  use suggestion <- decode.field("suggestion", suggestion_decoder())
  decode.success(PreviewSample(book_id:, title:, path:, suggestion:))
}

fn naming_preview_decoder() -> decode.Decoder(NamingPreview) {
  use total_without_series <- decode.field("total_without_series", decode.int)
  use matched <- decode.field("matched", decode.int)
  use samples <- decode.field("samples", decode.list(preview_sample_decoder()))
  decode.success(NamingPreview(total_without_series:, matched:, samples:))
}

// CATALOGUE CALLS -------------------------------------------------------------

pub fn get_dashboard(
  handler: fn(Result(Dashboard, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/dashboard", expect(dashboard_decoder(), handler))
}

pub fn get_books(
  q q: String,
  sort sort: String,
  author author: Option(String),
  series series: Option(String),
  collection collection: Option(String),
  handler handler: fn(Result(BooksPage, ApiError)) -> msg,
) -> Effect(msg) {
  let params =
    [
      #("q", q),
      #("sort", sort),
      #("author", option.unwrap(author, "")),
      #("series", option.unwrap(series, "")),
      #("collection", option.unwrap(collection, "")),
    ]
    |> list.filter(fn(p) { p.1 != "" })
    |> list.map(fn(p) { p.0 <> "=" <> uri.percent_encode(p.1) })
  let qs = case params {
    [] -> ""
    xs -> "?" <> string.join(xs, "&")
  }
  rsvp.get("/api/books" <> qs, expect(books_page_decoder(), handler))
}

pub fn get_book(
  id: Int,
  handler: fn(Result(BookDetail, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.get(
    "/api/books/" <> int.to_string(id),
    expect(book_detail_decoder(), handler),
  )
}

pub fn patch_book(
  id: Int,
  body: json.Json,
  handler: fn(Result(BookDetail, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.patch(
    "/api/books/" <> int.to_string(id),
    body,
    expect(book_detail_decoder(), handler),
  )
}

pub fn delete_book(
  id: Int,
  handler: fn(Result(Nil, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.delete(
    "/api/books/" <> int.to_string(id),
    json.object([]),
    expect_nothing(handler),
  )
}

pub fn apply_series_from_folder(
  id: Int,
  handler: fn(Result(BookDetail, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.post(
    "/api/books/" <> int.to_string(id) <> "/series/from-folder",
    json.object([]),
    expect(book_detail_decoder(), handler),
  )
}

pub fn apply_all_series_from_folders(
  handler: fn(Result(Int, ApiError)) -> msg,
) -> Effect(msg) {
  let decoder = {
    use updated <- decode.field("updated", decode.int)
    decode.success(updated)
  }
  rsvp.post("/api/series/from-folders", json.object([]), expect(decoder, handler))
}

pub fn get_authors(
  handler: fn(Result(List(AuthorItem), ApiError)) -> msg,
) -> Effect(msg) {
  let decoder = {
    use authors <- decode.field("authors", decode.list(author_item_decoder()))
    decode.success(authors)
  }
  rsvp.get("/api/authors", expect(decoder, handler))
}

pub fn get_series(
  handler: fn(Result(List(SeriesItem), ApiError)) -> msg,
) -> Effect(msg) {
  let decoder = {
    use series <- decode.field("series", decode.list(series_item_decoder()))
    decode.success(series)
  }
  rsvp.get("/api/series", expect(decoder, handler))
}

pub fn get_collections(
  handler: fn(Result(List(CollectionItem), ApiError)) -> msg,
) -> Effect(msg) {
  let decoder = {
    use cols <- decode.field(
      "collections",
      decode.list(collection_item_decoder()),
    )
    decode.success(cols)
  }
  rsvp.get("/api/collections", expect(decoder, handler))
}

pub fn get_folder(
  path: String,
  handler: fn(Result(FolderListing, ApiError)) -> msg,
) -> Effect(msg) {
  let qs = case path {
    "" -> ""
    p -> "?path=" <> uri.percent_encode(p)
  }
  rsvp.get("/api/folders" <> qs, expect(folder_listing_decoder(), handler))
}

pub fn trigger_scan(
  folder folder: String,
  if_stale if_stale: Bool,
  handler handler: fn(Result(ScanResponse, ApiError)) -> msg,
) -> Effect(msg) {
  let body =
    json.object([
      #("folder", json.string(folder)),
      #("if_stale", json.bool(if_stale)),
    ])
  rsvp.post("/api/library/scan", body, expect(scan_response_decoder(), handler))
}

pub fn get_events(
  handler: fn(Result(EventsResponse, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/events?limit=30", expect(events_response_decoder(), handler))
}

pub fn mark_events_seen(
  handler: fn(Result(Nil, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.post("/api/events/seen", json.object([]), expect_nothing(handler))
}

pub fn get_excluded(
  handler: fn(Result(List(ExcludedItem), ApiError)) -> msg,
) -> Effect(msg) {
  let decoder = {
    use items <- decode.field("excluded", decode.list(excluded_item_decoder()))
    decode.success(items)
  }
  rsvp.get("/api/library/excluded", expect(decoder, handler))
}

pub fn restore_excluded(
  sha256: String,
  handler: fn(Result(Nil, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.delete(
    "/api/library/excluded/" <> uri.percent_encode(sha256),
    json.object([]),
    expect_nothing(handler),
  )
}

fn library_settings_decoder() -> decode.Decoder(LibrarySettings) {
  use genres_dir <- decode.field("genres_dir", decode.string)
  use hardcover_configured <- decode.field("hardcover_configured", decode.bool)
  use hardcover_source <- decode.field("hardcover_source", decode.string)
  decode.success(LibrarySettings(
    genres_dir:,
    hardcover_configured:,
    hardcover_source:,
  ))
}

pub fn lookup_candidate_decoder() -> decode.Decoder(LookupCandidate) {
  use title <- decode.field("title", decode.string)
  use subtitle <- decode.field("subtitle", decode.optional(decode.string))
  use authors <- decode.field("authors", decode.list(decode.string))
  use description <- decode.field("description", decode.optional(decode.string))
  use publisher <- decode.field("publisher", decode.optional(decode.string))
  use published <- decode.field("published", decode.optional(decode.string))
  use language <- decode.field("language", decode.optional(decode.string))
  use isbn13 <- decode.field("isbn13", decode.optional(decode.string))
  use page_count <- decode.field("page_count", decode.optional(decode.int))
  use series <- decode.field("series", decode.optional(decode.string))
  use series_index <- decode.field("series_index", decode.optional(float_or_int()))
  use cover_url <- decode.field("cover_url", decode.optional(decode.string))
  use source <- decode.field("source", decode.string)
  decode.success(LookupCandidate(
    title:,
    subtitle:,
    authors:,
    description:,
    publisher:,
    published:,
    language:,
    isbn13:,
    page_count:,
    series:,
    series_index:,
    cover_url:,
    source:,
  ))
}

fn lookup_response_decoder() -> decode.Decoder(LookupResponse) {
  use results <- decode.field("results", decode.list(lookup_candidate_decoder()))
  use provider <- decode.field("provider", decode.string)
  use warning <- decode.field("warning", decode.optional(decode.string))
  decode.success(LookupResponse(results:, provider:, warning:))
}

fn opt_string_json(opt: Option(String)) -> json.Json {
  case opt {
    Some(s) -> json.string(s)
    None -> json.null()
  }
}

fn opt_int_json(opt: Option(Int)) -> json.Json {
  case opt {
    Some(i) -> json.int(i)
    None -> json.null()
  }
}

fn opt_float_json(opt: Option(Float)) -> json.Json {
  case opt {
    Some(f) -> json.float(f)
    None -> json.null()
  }
}

fn candidate_to_json(c: LookupCandidate) -> json.Json {
  json.object([
    #("title", json.string(c.title)),
    #("subtitle", opt_string_json(c.subtitle)),
    #("authors", json.array(c.authors, json.string)),
    #("description", opt_string_json(c.description)),
    #("publisher", opt_string_json(c.publisher)),
    #("published", opt_string_json(c.published)),
    #("language", opt_string_json(c.language)),
    #("isbn13", opt_string_json(c.isbn13)),
    #("page_count", opt_int_json(c.page_count)),
    #("series", opt_string_json(c.series)),
    #("series_index", opt_float_json(c.series_index)),
    #("cover_url", opt_string_json(c.cover_url)),
    #("source", json.string(c.source)),
  ])
}

pub fn get_library_settings(
  handler: fn(Result(LibrarySettings, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.get(
    "/api/settings/library",
    expect(library_settings_decoder(), handler),
  )
}

pub fn save_library_settings(
  genres_dir: String,
  handler: fn(Result(LibrarySettings, ApiError)) -> msg,
) -> Effect(msg) {
  let body = json.object([#("genres_dir", json.string(genres_dir))])
  rsvp.put(
    "/api/settings/library",
    body,
    expect(library_settings_decoder(), handler),
  )
}

pub fn save_hardcover_token(
  token: String,
  handler: fn(Result(LibrarySettings, ApiError)) -> msg,
) -> Effect(msg) {
  let body = json.object([#("hardcover_token", json.string(token))])
  rsvp.put(
    "/api/settings/library",
    body,
    expect(library_settings_decoder(), handler),
  )
}

pub fn lookup_books(
  query: String,
  handler: fn(Result(LookupResponse, ApiError)) -> msg,
) -> Effect(msg) {
  let body = json.object([#("query", json.string(query))])
  rsvp.post("/api/lookup", body, expect(lookup_response_decoder(), handler))
}

pub fn create_book(
  candidate: LookupCandidate,
  handler: fn(Result(BookDetail, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.post(
    "/api/books",
    candidate_to_json(candidate),
    expect(book_detail_decoder(), handler),
  )
}

pub fn enrich_book(
  book_id: Int,
  candidate: LookupCandidate,
  handler: fn(Result(BookDetail, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.post(
    "/api/books/" <> int.to_string(book_id) <> "/enrich",
    candidate_to_json(candidate),
    expect(book_detail_decoder(), handler),
  )
}

pub fn get_progress(
  book_id: Int,
  handler: fn(Result(Option(ReadingProgress), ApiError)) -> msg,
) -> Effect(msg) {
  let decoder = {
    use prog <- decode.field("progress", decode.optional(reading_progress_decoder()))
    decode.success(prog)
  }
  rsvp.get(
    "/api/books/" <> int.to_string(book_id) <> "/progress",
    expect(decoder, handler),
  )
}

pub fn save_progress(
  book_id: Int,
  cfi: String,
  fraction: Float,
  chapter: Option(String),
  handler: fn(Result(ReadingProgress, ApiError)) -> msg,
) -> Effect(msg) {
  let body =
    json.object([
      #("cfi", json.string(cfi)),
      #("fraction", json.float(fraction)),
      #("chapter", opt_string_json(chapter)),
    ])
  let decoder = {
    use prog <- decode.field("progress", reading_progress_decoder())
    decode.success(prog)
  }
  rsvp.put(
    "/api/books/" <> int.to_string(book_id) <> "/progress",
    body,
    expect(decoder, handler),
  )
}

pub fn get_naming(
  handler: fn(Result(NamingPatterns, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/settings/naming", expect(naming_patterns_decoder(), handler))
}

fn naming_body(p: NamingPatterns) -> json.Json {
  json.object([
    #("folder_patterns", json.array(p.folder_patterns, json.string)),
    #("file_patterns", json.array(p.file_patterns, json.string)),
  ])
}

pub fn save_naming(
  patterns: NamingPatterns,
  handler: fn(Result(NamingPatterns, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.put(
    "/api/settings/naming",
    naming_body(patterns),
    expect(naming_patterns_decoder(), handler),
  )
}

pub fn preview_naming(
  patterns: NamingPatterns,
  handler: fn(Result(NamingPreview, ApiError)) -> msg,
) -> Effect(msg) {
  rsvp.post(
    "/api/settings/naming/preview",
    naming_body(patterns),
    expect(naming_preview_decoder(), handler),
  )
}

pub type UploadResult {
  Uploaded(BookDetail)
  AlreadyInLibrary(book_id: Int)
  UploadExcluded(sha256: String)
}

@external(javascript, "./upload_ffi.mjs", "upload_from_input")
fn do_upload(input_id: String, callback: fn(Int, String) -> Nil) -> Nil

fn upload_conflict_decoder() -> decode.Decoder(UploadResult) {
  use err <- decode.field("error", decode.string)
  case err {
    "already_in_library" -> {
      use book_id <- decode.field("book_id", decode.int)
      decode.success(AlreadyInLibrary(book_id:))
    }
    "excluded" -> {
      use sha256 <- decode.field("sha256", decode.string)
      decode.success(UploadExcluded(sha256:))
    }
    _ -> decode.failure(AlreadyInLibrary(0), "upload conflict")
  }
}

pub fn upload_from_input(
  input_id: String,
  handler: fn(Result(UploadResult, ApiError)) -> msg,
) -> Effect(msg) {
  effect.from(fn(dispatch) {
    do_upload(input_id, fn(status, body) {
      let res = case status {
        s if s >= 200 && s < 300 ->
          case json.parse(body, book_detail_decoder()) {
            Ok(detail) -> Ok(Uploaded(detail))
            Error(_) -> Error(Unreachable)
          }
        409 ->
          case json.parse(body, upload_conflict_decoder()) {
            Ok(conflict) -> Ok(conflict)
            Error(_) ->
              Error(
                error_from_response(
                  response.new(status) |> response.set_body(body),
                ),
              )
          }
        _ ->
          Error(
            error_from_response(
              response.new(status) |> response.set_body(body),
            ),
          )
      }
      dispatch(handler(res))
    })
  })
}
