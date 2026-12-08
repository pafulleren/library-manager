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
