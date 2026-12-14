(* Schema migrations.

   Each migration is a version number and a list of SQL statements (SQLite
   prepares one statement at a time). Migrations are applied in order at
   startup, each in its own transaction. Never edit a released migration:
   add a new one instead. *)

open Caqti_request.Infix

let all : (int * string list) list =
  [
    ( 1,
      [
        {|CREATE TABLE users (
            id INTEGER PRIMARY KEY,
            username TEXT NOT NULL UNIQUE,
            password_hash TEXT NOT NULL,
            created_at TEXT NOT NULL DEFAULT (datetime('now'))
          )|};
        {|CREATE TABLE books (
            id INTEGER PRIMARY KEY,
            title TEXT NOT NULL,
            sort_title TEXT NOT NULL,
            subtitle TEXT,
            description TEXT,
            publisher TEXT,
            published TEXT,
            language TEXT,
            isbn13 TEXT,
            page_count INTEGER,
            cover TEXT,
            added_at TEXT NOT NULL DEFAULT (datetime('now')),
            updated_at TEXT NOT NULL DEFAULT (datetime('now'))
          )|};
        "CREATE INDEX books_isbn13 ON books(isbn13)";
        "CREATE INDEX books_sort_title ON books(sort_title)";
        {|CREATE TABLE authors (
            id INTEGER PRIMARY KEY,
            name TEXT NOT NULL UNIQUE,
            sort_name TEXT NOT NULL
          )|};
        {|CREATE TABLE book_authors (
            book_id INTEGER NOT NULL REFERENCES books(id) ON DELETE CASCADE,
            author_id INTEGER NOT NULL REFERENCES authors(id),
            position INTEGER NOT NULL,
            PRIMARY KEY (book_id, author_id)
          )|};
        "CREATE INDEX book_authors_author ON book_authors(author_id)";
        {|CREATE TABLE book_files (
            id INTEGER PRIMARY KEY,
            book_id INTEGER NOT NULL REFERENCES books(id) ON DELETE CASCADE,
            path TEXT NOT NULL UNIQUE,
            format TEXT NOT NULL,
            size INTEGER NOT NULL,
            sha256 TEXT NOT NULL,
            added_at TEXT NOT NULL DEFAULT (datetime('now'))
          )|};
        "CREATE INDEX book_files_book ON book_files(book_id)";
        "CREATE INDEX book_files_sha256 ON book_files(sha256)";
      ] );
    ( 2,
      [
        (* Login sessions. Only a SHA-256 hash of the cookie token is stored,
           so a leaked database doesn't leak usable sessions. *)
        {|CREATE TABLE sessions (
            token_hash TEXT PRIMARY KEY,
            user_id INTEGER NOT NULL REFERENCES users(id) ON DELETE CASCADE,
            created_at TEXT NOT NULL DEFAULT (datetime('now')),
            expires_at TEXT NOT NULL
          )|};
        "CREATE INDEX sessions_user ON sessions(user_id)";
        "CREATE INDEX sessions_expires ON sessions(expires_at)";
      ] );
    ( 3,
      [
        (* File tracking: fast unchanged check, missing files, moved+edited
           detection and the metadata snapshot used to diff file changes. *)
        "ALTER TABLE book_files ADD COLUMN mtime INTEGER";
        "ALTER TABLE book_files ADD COLUMN missing_since TEXT";
        "ALTER TABLE book_files ADD COLUMN epub_uid TEXT";
        "ALTER TABLE book_files ADD COLUMN file_metadata TEXT";
        "CREATE INDEX book_files_epub_uid ON book_files(epub_uid)";
        "CREATE INDEX book_files_missing ON book_files(missing_since)";
        (* Series, including multi-volume books (index..index_end) and
           multi-book volumes (part). *)
        "ALTER TABLE books ADD COLUMN series TEXT";
        "ALTER TABLE books ADD COLUMN series_index REAL";
        "ALTER TABLE books ADD COLUMN series_index_end REAL";
        "ALTER TABLE books ADD COLUMN series_part INTEGER";
        "CREATE INDEX books_series ON books(series, series_index, series_part)";
        (* Fields edited in the app (overrides on top of file metadata). *)
        {|CREATE TABLE book_overrides (
            book_id INTEGER NOT NULL REFERENCES books(id) ON DELETE CASCADE,
            field TEXT NOT NULL,
            PRIMARY KEY (book_id, field)
          )|};
        {|CREATE TABLE collections (
            id INTEGER PRIMARY KEY,
            name TEXT NOT NULL,
            source TEXT NOT NULL,
            UNIQUE (name, source)
          )|};
        {|CREATE TABLE book_collections (
            book_id INTEGER NOT NULL REFERENCES books(id) ON DELETE CASCADE,
            collection_id INTEGER NOT NULL REFERENCES collections(id) ON DELETE CASCADE,
            PRIMARY KEY (book_id, collection_id)
          )|};
        (* Books removed in the app; scans skip their files. *)
        {|CREATE TABLE excluded_files (
            sha256 TEXT PRIMARY KEY,
            path TEXT NOT NULL,
            title TEXT,
            excluded_at TEXT NOT NULL DEFAULT (datetime('now'))
          )|};
        {|CREATE TABLE library_events (
            id INTEGER PRIMARY KEY,
            kind TEXT NOT NULL,
            book_id INTEGER REFERENCES books(id) ON DELETE SET NULL,
            details TEXT NOT NULL,
            created_at TEXT NOT NULL DEFAULT (datetime('now')),
            seen INTEGER NOT NULL DEFAULT 0
          )|};
        "CREATE INDEX library_events_unseen ON library_events(seen, created_at)";
        {|CREATE TABLE scan_state (
            folder TEXT PRIMARY KEY,
            scanned_at TEXT NOT NULL
          )|};
        {|CREATE TABLE settings (
            key TEXT PRIMARY KEY,
            value TEXT NOT NULL
          )|};
      ] );
    ( 4,
      [
        {|CREATE TABLE reading_progress (
            user_id INTEGER NOT NULL REFERENCES users(id) ON DELETE CASCADE,
            book_id INTEGER NOT NULL REFERENCES books(id) ON DELETE CASCADE,
            cfi TEXT NOT NULL,
            fraction REAL NOT NULL DEFAULT 0.0,
            chapter TEXT,
            updated_at TEXT NOT NULL DEFAULT (datetime('now')),
            PRIMARY KEY (user_id, book_id)
          )|};
        "CREATE INDEX reading_progress_recent ON reading_progress(user_id, updated_at DESC)";
      ] );
  ]

let create_table =
  (Caqti_type.unit ->. Caqti_type.unit)
    {|CREATE TABLE IF NOT EXISTS schema_migrations (
        version INTEGER PRIMARY KEY,
        applied_at TEXT NOT NULL DEFAULT (datetime('now'))
      )|}

let current_version =
  (Caqti_type.unit ->! Caqti_type.int)
    "SELECT COALESCE(MAX(version), 0) FROM schema_migrations"

let record_version =
  (Caqti_type.int ->. Caqti_type.unit)
    "INSERT INTO schema_migrations (version) VALUES (?)"

let statement sql = (Caqti_type.unit ->. Caqti_type.unit) ~oneshot:true sql

let latest = List.fold_left (fun acc (v, _) -> max acc v) 0 all

(* Applies pending migrations and returns the list of versions applied. *)
let run (module C : Caqti_lwt.CONNECTION) =
  let open Lwt.Syntax in
  let ok = Db.or_fail in
  let* () = ok (C.exec create_table ()) in
  let* current = ok (C.find current_version ()) in
  let pending = List.filter (fun (v, _) -> v > current) all in
  let apply (version, statements) =
    let* () = ok (C.start ()) in
    Lwt.catch
      (fun () ->
        let* () =
          Lwt_list.iter_s (fun sql -> ok (C.exec (statement sql) ())) statements
        in
        let* () = ok (C.exec record_version version) in
        ok (C.commit ()))
      (fun exn ->
        let* _ = C.rollback () in
        Lwt.fail exn)
  in
  let* () = Lwt_list.iter_s apply pending in
  Lwt.return (List.map fst pending)
