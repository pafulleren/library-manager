(* Catalogue queries, updates, browsing, events, naming settings and uploads. *)

open Lwt.Syntax
open Caqti_request.Infix

let ok = Db.or_fail

(* Types ------------------------------------------------------------------ *)

type book_summary = {
  id : int;
  title : string;
  sort_title : string;
  authors : string list;
  series : string option;
  series_index : float option;
  series_index_end : float option;
  series_part : int option;
  series_part_total : int;
  has_cover : bool;
  missing : bool;
  collections : string list;
  added_at : string;
}

type book_file = {
  file_id : int;
  path : string;
  format : string;
  size : int;
  missing : bool;
}

type series_suggestion = {
  series : string option;
  index : float option;
  index_end : float option;
  part : int option;
  pattern : string option;
}

type event_row = {
  event_id : int;
  kind : string;
  book_id : int option;
  details : Yojson.Safe.t;
  created_at : string;
  seen : bool;
}

type book_detail = {
  summary : book_summary;
  subtitle : string option;
  description : string option;
  publisher : string option;
  published : string option;
  language : string option;
  isbn13 : string option;
  page_count : int option;
  updated_at : string;
  files : book_file list;
  overrides : string list;
  series_suggestion : series_suggestion option;
  last_changed : event_row option;
}

type author_item = {
  author_id : int;
  name : string;
  sort_name : string;
  book_count : int;
}

type series_item = {
  series_name : string;
  book_count : int;
}

type collection_item = {
  collection_id : int;
  name : string;
  source : string;
  book_count : int;
}

type excluded_item = {
  sha256 : string;
  path : string;
  title : string option;
  excluded_at : string;
}

type folder_entry = {
  entry_name : string;
  entry_path : string;
  is_symlink : bool;
}

type folder_listing = {
  path : string;
  parent : string option;
  folders : folder_entry list;
  books : book_summary list;
}

type naming_patterns = {
  folder_patterns : string list;
  file_patterns : string list;
}

type preview_sample = {
  book_id : int;
  title : string;
  path : string;
  suggestion : series_suggestion;
}

type reading_progress = {
  cfi : string;
  fraction : float;
  chapter : string option;
  updated_at : string;
}

let progress_to_json (p : reading_progress) : Yojson.Safe.t =
  `Assoc
    [
      ("cfi", `String p.cfi);
      ("fraction", `Float p.fraction);
      ("chapter", match p.chapter with Some s -> `String s | None -> `Null);
      ("updated_at", `String p.updated_at);
    ]

type naming_preview = {
  total_without_series : int;
  matched : int;
  samples : preview_sample list;
}

(* Helpers ---------------------------------------------------------------- *)

let opt_str = function Some s -> `String s | None -> `Null
let opt_int = function Some i -> `Int i | None -> `Null
let opt_float = function Some f -> `Float f | None -> `Null

let suggestion_to_json (s : series_suggestion) =
  `Assoc
    [
      ("series", opt_str s.series);
      ("index", opt_float s.index);
      ("index_end", opt_float s.index_end);
      ("part", opt_int s.part);
      ("pattern", opt_str s.pattern);
    ]

let event_to_json (e : event_row) =
  `Assoc
    [
      ("id", `Int e.event_id);
      ("kind", `String e.kind);
      ("book_id", opt_int e.book_id);
      ("details", e.details);
      ("created_at", `String e.created_at);
      ("seen", `Bool e.seen);
    ]

let summary_to_json (b : book_summary) =
  `Assoc
    [
      ("id", `Int b.id);
      ("title", `String b.title);
      ("sort_title", `String b.sort_title);
      ("authors", `List (List.map (fun s -> `String s) b.authors));
      ("series", opt_str b.series);
      ("series_index", opt_float b.series_index);
      ("series_index_end", opt_float b.series_index_end);
      ("series_part", opt_int b.series_part);
      ("series_part_total", `Int b.series_part_total);
      ("has_cover", `Bool b.has_cover);
      ("missing", `Bool b.missing);
      ("collections", `List (List.map (fun s -> `String s) b.collections));
      ("added_at", `String b.added_at);
    ]

let detail_to_json (d : book_detail) =
  `Assoc
    [
      ("id", `Int d.summary.id);
      ("title", `String d.summary.title);
      ("sort_title", `String d.summary.sort_title);
      ("subtitle", opt_str d.subtitle);
      ("description", opt_str d.description);
      ("publisher", opt_str d.publisher);
      ("published", opt_str d.published);
      ("language", opt_str d.language);
      ("isbn13", opt_str d.isbn13);
      ("page_count", opt_int d.page_count);
      ("authors", `List (List.map (fun s -> `String s) d.summary.authors));
      ("series", opt_str d.summary.series);
      ("series_index", opt_float d.summary.series_index);
      ("series_index_end", opt_float d.summary.series_index_end);
      ("series_part", opt_int d.summary.series_part);
      ("series_part_total", `Int d.summary.series_part_total);
      ("has_cover", `Bool d.summary.has_cover);
      ("missing", `Bool d.summary.missing);
      ("collections", `List (List.map (fun s -> `String s) d.summary.collections));
      ("added_at", `String d.summary.added_at);
      ("updated_at", `String d.updated_at);
      ( "files",
        `List
          (List.map
             (fun (f : book_file) ->
               `Assoc
                 [
                   ("id", `Int f.file_id);
                   ("path", `String f.path);
                   ("format", `String f.format);
                   ("size", `Int f.size);
                   ("missing", `Bool f.missing);
                 ])
             d.files) );
      ("overrides", `List (List.map (fun s -> `String s) d.overrides));
      ( "series_suggestion",
        match d.series_suggestion with Some s -> suggestion_to_json s | None -> `Null );
      ( "last_changed",
        match d.last_changed with Some e -> event_to_json e | None -> `Null );
    ]

(* Naming settings -------------------------------------------------------- *)

module Q = struct
  open Caqti_type

  let get_setting = (string ->? string) "SELECT value FROM settings WHERE key = ?"

  let set_setting =
    (t2 string string ->. unit)
      "INSERT OR REPLACE INTO settings (key, value) VALUES (?, ?)"

  let all_books_raw =
    (unit
    ->* t3
          (t4 int string string (option string))
          (t4 (option string) (option float) (option float) (option int))
          string)
      "SELECT id, title, sort_title, cover, series, series_index, series_index_end, \
              series_part, added_at \
       FROM books"

  let book_detail_raw =
    (int
    ->? t4
          (t4 int string string (option string))
          (t4 (option string) (option string) (option string) (option string))
          (t4 (option string) (option int) (option string) (option string))
          (t4 (option float) (option float) (option int) (t2 string string)))
      "SELECT id, title, sort_title, subtitle, description, publisher, published, language, \
              isbn13, page_count, cover, series, series_index, series_index_end, series_part, \
              added_at, updated_at \
       FROM books WHERE id = ?"

  let all_book_authors =
    (unit ->* t2 int string)
      "SELECT ba.book_id, a.name FROM book_authors ba \
       JOIN authors a ON a.id = ba.author_id \
       ORDER BY ba.book_id, ba.position"

  let all_book_collections =
    (unit ->* t2 int string)
      "SELECT bc.book_id, c.name FROM book_collections bc \
       JOIN collections c ON c.id = bc.collection_id \
       ORDER BY bc.book_id, c.name"

  let all_book_files_summary =
    (unit ->* t3 int string (option string))
      "SELECT book_id, path, missing_since FROM book_files ORDER BY id"

  let files_for_book =
    (int ->* t4 int string (t2 string int) (option string))
      "SELECT id, path, format, size, missing_since FROM book_files \
       WHERE book_id = ? ORDER BY id"

  let file_hashes_for_book =
    (int ->* t2 string string)
      "SELECT sha256, path FROM book_files WHERE book_id = ?"

  let overrides_for_book =
    (int ->* string) "SELECT field FROM book_overrides WHERE book_id = ? ORDER BY field"

  let upsert_override =
    (t2 int string ->. unit)
      "INSERT OR IGNORE INTO book_overrides (book_id, field) VALUES (?, ?)"

  let last_changed_for_book =
    (int ->? t4 int string (t2 (option int) string) (t2 string int))
      "SELECT id, kind, book_id, details, created_at, seen FROM library_events \
       WHERE book_id = ? AND kind = 'changed' ORDER BY id DESC LIMIT 1"

  let delete_book = (int ->. unit) "DELETE FROM books WHERE id = ?"

  let insert_excluded =
    (t3 string string (option string) ->. unit)
      "INSERT OR REPLACE INTO excluded_files (sha256, path, title) VALUES (?, ?, ?)"

  let list_excluded =
    (unit ->* t4 string string (option string) string)
      "SELECT sha256, path, title, excluded_at FROM excluded_files ORDER BY excluded_at DESC"

  let delete_excluded =
    (string ->. unit) "DELETE FROM excluded_files WHERE sha256 = ?"

  let list_authors =
    (unit ->* t4 int string string int)
      "SELECT a.id, a.name, a.sort_name, COUNT(ba.book_id) \
       FROM authors a JOIN book_authors ba ON ba.author_id = a.id \
       GROUP BY a.id ORDER BY a.sort_name COLLATE NOCASE"

  let list_series =
    (unit ->* t2 string int)
      "SELECT series, COUNT(*) FROM books \
       WHERE series IS NOT NULL AND series <> '' \
       GROUP BY series ORDER BY series COLLATE NOCASE"

  let list_collections =
    (unit ->* t4 int string string int)
      "SELECT c.id, c.name, c.source, COUNT(bc.book_id) \
       FROM collections c JOIN book_collections bc ON bc.collection_id = c.id \
       GROUP BY c.id ORDER BY c.name COLLATE NOCASE"

  let list_events_all =
    (int ->* t4 int string (t2 (option int) string) (t2 string int))
      "SELECT id, kind, book_id, details, created_at, seen \
       FROM library_events ORDER BY id DESC LIMIT ?"

  let list_events_unseen =
    (int ->* t4 int string (t2 (option int) string) (t2 string int))
      "SELECT id, kind, book_id, details, created_at, seen \
       FROM library_events WHERE seen = 0 ORDER BY id DESC LIMIT ?"

  let unseen_event_count =
    (unit ->! int) "SELECT COUNT(*) FROM library_events WHERE seen = 0"

  let mark_all_events_seen =
    (unit ->. unit) "UPDATE library_events SET seen = 1 WHERE seen = 0"

  let mark_event_seen =
    (int ->. unit) "UPDATE library_events SET seen = 1 WHERE id = ?"

  let get_book_cover =
    (int ->? option string) "SELECT cover FROM books WHERE id = ?"

  let get_file_for_book =
    (t2 int int ->? t3 string string (option string))
      "SELECT path, format, missing_since FROM book_files WHERE id = ? AND book_id = ?"

  let mark_file_missing =
    (int ->. unit)
      "UPDATE book_files SET missing_since = datetime('now') WHERE id = ? AND missing_since IS NULL"

  let find_file_by_sha =
    (string ->? int) "SELECT book_id FROM book_files WHERE sha256 = ? LIMIT 1"

  let is_excluded_sha =
    (string ->? string) "SELECT sha256 FROM excluded_files WHERE sha256 = ?"

  let update_book_series =
    (t4 (option string) (option float) (option float) (t2 (option int) int) ->. unit)
      "UPDATE books SET series = ?, series_index = ?, series_index_end = ?, series_part = ?, \
       updated_at = datetime('now') WHERE id = ?"

  let update_book_opt_text col =
    (t2 (option string) int ->. unit) ~oneshot:true
      (Printf.sprintf "UPDATE books SET %s = ?, updated_at = datetime('now') WHERE id = ?" col)

  let update_book_opt_int col =
    (t2 (option int) int ->. unit) ~oneshot:true
      (Printf.sprintf "UPDATE books SET %s = ?, updated_at = datetime('now') WHERE id = ?" col)

  let update_book_opt_float col =
    (t2 (option float) int ->. unit) ~oneshot:true
      (Printf.sprintf "UPDATE books SET %s = ?, updated_at = datetime('now') WHERE id = ?" col)

  let update_book_title =
    (t3 string string int ->. unit)
      "UPDATE books SET title = ?, sort_title = ?, updated_at = datetime('now') WHERE id = ?"

  let get_progress =
    (t2 int int ->? t4 string float (option string) string)
      "SELECT cfi, fraction, chapter, updated_at FROM reading_progress \
       WHERE user_id = ? AND book_id = ?"

  let upsert_progress =
    (t2 (t2 int int) (t3 string float (option string)) ->. unit)
      "INSERT INTO reading_progress (user_id, book_id, cfi, fraction, chapter, updated_at) \
       VALUES (?, ?, ?, ?, ?, datetime('now')) \
       ON CONFLICT(user_id, book_id) DO UPDATE SET \
         cfi = excluded.cfi, fraction = excluded.fraction, chapter = excluded.chapter, \
         updated_at = datetime('now')"

  let recent_progress =
    (t2 int int ->* t2 int (t4 string float (option string) string))
      "SELECT book_id, cfi, fraction, chapter, updated_at FROM reading_progress \
       WHERE user_id = ? AND fraction < 0.99 \
       ORDER BY updated_at DESC LIMIT ?"

  let vacuum_into = (string ->. unit) "VACUUM INTO ?"
  let clear_sessions = (unit ->. unit) "DELETE FROM sessions"
end

let decode_string_list raw =
  try
    match Yojson.Safe.from_string raw with
    | `List items ->
        Some
          (List.filter_map (function `String s -> Some s | _ -> None) items)
    | _ -> None
  with _ -> None

let get_naming_patterns (module C : Caqti_lwt.CONNECTION) =
  let* f_raw = ok (C.find_opt Q.get_setting "naming.folder_patterns") in
  let* fi_raw = ok (C.find_opt Q.get_setting "naming.file_patterns") in
  let folder_patterns =
    Option.bind f_raw decode_string_list
    |> Option.value ~default:Naming.default_folder_patterns
  in
  let file_patterns =
    Option.bind fi_raw decode_string_list
    |> Option.value ~default:Naming.default_file_patterns
  in
  Lwt.return { folder_patterns; file_patterns }

type pattern_error = {
  list_name : string;
  index : int;
  position : int;
  message : string;
}

let validate_patterns patterns =
  let check list_name xs =
    let rec go i = function
      | [] -> Ok []
      | s :: rest -> (
          match Naming.parse s with
          | Error (position, message) -> Error { list_name; index = i; position; message }
          | Ok compiled -> (
              match go (i + 1) rest with
              | Ok acc -> Ok (compiled :: acc)
              | Error e -> Error e))
    in
    go 0 xs
  in
  match check "folder_patterns" patterns.folder_patterns with
  | Error e -> Error e
  | Ok fp -> (
      match check "file_patterns" patterns.file_patterns with
      | Error e -> Error e
      | Ok fip -> Ok (fp, fip))

let save_naming_patterns (module C : Caqti_lwt.CONNECTION) patterns =
  match validate_patterns patterns with
  | Error e -> Lwt.return (Error e)
  | Ok _ ->
      let encode xs = Yojson.Safe.to_string (`List (List.map (fun s -> `String s) xs)) in
      let* () = ok (C.exec Q.set_setting ("naming.folder_patterns", encode patterns.folder_patterns)) in
      let* () = ok (C.exec Q.set_setting ("naming.file_patterns", encode patterns.file_patterns)) in
      Lwt.return (Ok patterns)

let get_genres_dir db = Library.get_genres_dir db

let save_genres_dir (module C : Caqti_lwt.CONNECTION) raw =
  let trimmed = String.trim raw in
  if String.starts_with ~prefix:"/" trimmed then
    Lwt.return (Error "Genres directory must be a relative path inside the library folder")
  else
    match try Ok (Library.normalise_folder trimmed) with Invalid_argument _ -> Error () with
    | Error () ->
        Lwt.return (Error "Genres directory must not contain . or .. segments")
    | Ok normalised ->
        let* () = ok (C.exec Q.set_setting ("genres_dir", normalised)) in
        Lwt.return (Ok normalised)

let get_hardcover_token ~env_token (module C : Caqti_lwt.CONNECTION) =
  let+ stored = ok (C.find_opt Q.get_setting "hardcover_token") in
  match stored with
  | Some s when String.trim s <> "" -> (Some (String.trim s), "settings")
  | _ -> (
      match env_token with
      | Some s when String.trim s <> "" -> (Some (String.trim s), "env")
      | _ -> (None, "none"))

let save_hardcover_token (module C : Caqti_lwt.CONNECTION) raw =
  let trimmed = String.trim raw in
  ok (C.exec Q.set_setting ("hardcover_token", trimmed))

(* Book summaries --------------------------------------------------------- *)

let load_all_summaries (module C : Caqti_lwt.CONNECTION) =
  let* raw_books = ok (C.collect_list Q.all_books_raw ()) in
  let* raw_authors = ok (C.collect_list Q.all_book_authors ()) in
  let* raw_cols = ok (C.collect_list Q.all_book_collections ()) in
  let* raw_files = ok (C.collect_list Q.all_book_files_summary ()) in

  let authors_tbl : (int, string list) Hashtbl.t = Hashtbl.create 64 in
  List.iter
    (fun (bid, name) ->
      let cur = Option.value (Hashtbl.find_opt authors_tbl bid) ~default:[] in
      Hashtbl.replace authors_tbl bid (name :: cur))
    raw_authors;
  let cols_tbl : (int, string list) Hashtbl.t = Hashtbl.create 64 in
  List.iter
    (fun (bid, name) ->
      let cur = Option.value (Hashtbl.find_opt cols_tbl bid) ~default:[] in
      Hashtbl.replace cols_tbl bid (name :: cur))
    raw_cols;
  let files_tbl : (int, (string * bool) list) Hashtbl.t = Hashtbl.create 64 in
  List.iter
    (fun (bid, path, miss) ->
      let cur = Option.value (Hashtbl.find_opt files_tbl bid) ~default:[] in
      Hashtbl.replace files_tbl bid ((path, miss <> None) :: cur))
    raw_files;

  (* Count parts per (series, series_index) *)
  let part_counts : (string * float, int) Hashtbl.t = Hashtbl.create 32 in
  List.iter
    (fun (_, (series, sidx, _, spart), _) ->
      match (series, sidx, spart) with
      | Some s, Some idx, Some _ ->
          let k = (String.lowercase_ascii s, idx) in
          let n = Option.value (Hashtbl.find_opt part_counts k) ~default:0 in
          Hashtbl.replace part_counts k (n + 1)
      | _ -> ())
    raw_books;

  let summaries =
    List.map
      (fun ((id, title, sort_title, cover), (series, series_index, series_index_end, series_part), added_at) ->
        let authors = Option.value (Hashtbl.find_opt authors_tbl id) ~default:[] |> List.rev in
        let collections = Option.value (Hashtbl.find_opt cols_tbl id) ~default:[] |> List.rev in
        let files = Option.value (Hashtbl.find_opt files_tbl id) ~default:[] in
        let missing = files <> [] && List.for_all snd files in
        let series_part_total =
          match (series, series_index, series_part) with
          | Some s, Some idx, Some _ ->
              Option.value (Hashtbl.find_opt part_counts (String.lowercase_ascii s, idx)) ~default:0
          | _ -> 0
        in
        {
          id;
          title;
          sort_title;
          authors;
          series;
          series_index;
          series_index_end;
          series_part;
          series_part_total;
          has_cover = cover <> None;
          missing;
          collections;
          added_at;
        })
      raw_books
  in
  Lwt.return (summaries, files_tbl)

let contains_ci ~needle haystack =
  let needle = String.lowercase_ascii needle in
  let haystack = String.lowercase_ascii haystack in
  let nl = String.length needle and hl = String.length haystack in
  if nl = 0 then true
  else if nl > hl then false
  else
    let rec go i =
      if i + nl > hl then false
      else if String.sub haystack i nl = needle then true
      else go (i + 1)
    in
    go 0

let compare_opt cmp a b =
  match (a, b) with
  | None, None -> 0
  | None, Some _ -> 1
  | Some _, None -> -1
  | Some x, Some y -> cmp x y

let compare_ci a b = String.compare (String.lowercase_ascii a) (String.lowercase_ascii b)

let sort_books sort books =
  let cmp (a : book_summary) (b : book_summary) =
    match sort with
    | "added" ->
        let c = String.compare b.added_at a.added_at in
        if c <> 0 then c else Int.compare b.id a.id
    | "author" ->
        let aa = match a.authors with x :: _ -> x | [] -> "" in
        let ba = match b.authors with x :: _ -> x | [] -> "" in
        let c = compare_ci aa ba in
        if c <> 0 then c else compare_ci a.sort_title b.sort_title
    | "series" ->
        let c = compare_opt compare_ci a.series b.series in
        if c <> 0 then c
        else
          let c = compare_opt Float.compare a.series_index b.series_index in
          if c <> 0 then c
          else
            let c = compare_opt Int.compare a.series_part b.series_part in
            if c <> 0 then c else compare_ci a.sort_title b.sort_title
    | _ -> compare_ci a.sort_title b.sort_title
  in
  List.sort cmp books

let list_books db ?(q = "") ?(sort = "title") ?(page = 1) ?(per_page = 50)
    ?author ?series ?collection () =
  let* all, _ = load_all_summaries db in
  let q = String.trim q in
  let filtered =
    all
    |> List.filter (fun (b : book_summary) ->
           let match_q =
             q = ""
             || contains_ci ~needle:q b.title
             || (match b.series with Some s -> contains_ci ~needle:q s | None -> false)
             || List.exists (contains_ci ~needle:q) b.authors
           in
           let match_author =
             match author with
             | None | Some "" -> true
             | Some a -> List.exists (fun x -> compare_ci x a = 0) b.authors
           in
           let match_series =
             match series with
             | None | Some "" -> true
             | Some s -> ( match b.series with Some bs -> compare_ci bs s = 0 | None -> false)
           in
           let match_col =
             match collection with
             | None | Some "" -> true
             | Some c -> List.exists (fun x -> compare_ci x c = 0) b.collections
           in
           match_q && match_author && match_series && match_col)
    |> sort_books sort
  in
  let total = List.length filtered in
  let page = max 1 page in
  let per_page = max 1 (min 200 per_page) in
  let offset = (page - 1) * per_page in
  let slice =
    filtered
    |> List.filteri (fun i _ -> i >= offset && i < offset + per_page)
  in
  Lwt.return (slice, total, page, per_page)

(* Series suggestions ----------------------------------------------------- *)

let suggest_for_book ~folder_patterns ~file_patterns ~title files =
  List.find_map
    (fun path ->
      match Naming.suggest ~folder_patterns ~file_patterns ~title path with
      | None -> None
      | Some s ->
          Some
            {
              series = s.s_series;
              index = Option.map (fun (i : Naming.index) -> i.start) s.s_index;
              index_end = Option.bind s.s_index (fun (i : Naming.index) -> i.finish);
              part = s.s_part;
              pattern = s.pattern;
            })
    files

let parse_event (event_id, kind, (book_id, details_raw), (created_at, seen_int)) =
  let details =
    try Yojson.Safe.from_string details_raw with _ -> `String details_raw
  in
  { event_id; kind; book_id; details; created_at; seen = seen_int <> 0 }

let get_book ((module C : Caqti_lwt.CONNECTION) as db) id =
  let* raw = ok (C.find_opt Q.book_detail_raw id) in
  match raw with
  | None -> Lwt.return None
  | Some
      ( (_, title, sort_title, subtitle),
        (description, publisher, published, language),
        (isbn13, page_count, cover, series),
        (series_index, series_index_end, series_part, (added_at, updated_at)) ) ->
      let* all, _ = load_all_summaries db in
      let summary =
        match List.find_opt (fun (b : book_summary) -> b.id = id) all with
        | Some s -> s
        | None ->
            {
              id;
              title;
              sort_title;
              authors = [];
              series;
              series_index;
              series_index_end;
              series_part;
              series_part_total = 0;
              has_cover = cover <> None;
              missing = false;
              collections = [];
              added_at;
            }
      in
      let* raw_files = ok (C.collect_list Q.files_for_book id) in
      let files =
        List.map
          (fun (file_id, path, (format, size), miss) ->
            { file_id; path; format; size; missing = miss <> None })
          raw_files
      in
      let* overrides = ok (C.collect_list Q.overrides_for_book id) in
      let* last_changed_raw = ok (C.find_opt Q.last_changed_for_book id) in
      let last_changed = Option.map parse_event last_changed_raw in
      let* series_suggestion =
        if series <> None then Lwt.return None
        else
          let* pats = get_naming_patterns db in
          let fp = Naming.compile_all pats.folder_patterns in
          let fip = Naming.compile_all pats.file_patterns in
          Lwt.return
            (suggest_for_book ~folder_patterns:fp ~file_patterns:fip ~title
               (List.map (fun (f : book_file) -> f.path) files))
      in
      Lwt.return
        (Some
           {
             summary;
             subtitle;
             description;
             publisher;
             published;
             language;
             isbn13;
             page_count;
             updated_at;
             files;
             overrides;
             series_suggestion;
             last_changed;
           })

(* Updates, overrides, delete --------------------------------------------- *)

let update_book ((module C : Caqti_lwt.CONNECTION) as db) id fields =
  let* existing = ok (C.find_opt Q.book_detail_raw id) in
  match existing with
  | None -> Lwt.return None
  | Some _ ->
      let* () = ok (C.start ()) in
      let* () =
        Lwt.catch
          (fun () ->
            let opt_s = function `String s when String.trim s <> "" -> Some (String.trim s) | _ -> None in
            let opt_f = function `Float f -> Some f | `Int i -> Some (float_of_int i) | _ -> None in
            let opt_i = function `Int i -> Some i | _ -> None in
            let* () =
              Lwt_list.iter_s
                (fun (key, value) ->
                  match key with
                  | "title" -> (
                      match opt_s value with
                      | Some t ->
                          let* () =
                            ok (C.exec Q.update_book_title (t, Library.sort_title_of t, id))
                          in
                          ok (C.exec Q.upsert_override (id, "title"))
                      | None -> Lwt.return_unit)
                  | "subtitle" | "description" | "publisher" | "published" | "language"
                  | "isbn13" | "series" ->
                      let* () = ok (C.exec (Q.update_book_opt_text key) (opt_s value, id)) in
                      ok (C.exec Q.upsert_override (id, key))
                  | "page_count" | "series_part" ->
                      let* () = ok (C.exec (Q.update_book_opt_int key) (opt_i value, id)) in
                      ok (C.exec Q.upsert_override (id, key))
                  | "series_index" | "series_index_end" ->
                      let* () = ok (C.exec (Q.update_book_opt_float key) (opt_f value, id)) in
                      ok (C.exec Q.upsert_override (id, key))
                  | "authors" -> (
                      match value with
                      | `List items ->
                          let authors =
                            List.filter_map
                              (function
                                | `String s when String.trim s <> "" ->
                                    Some { Epub.name = String.trim s; sort_name = None }
                                | _ -> None)
                              items
                          in
                          let* () = Library.set_authors db ~book_id:id authors in
                          ok (C.exec Q.upsert_override (id, "authors"))
                      | _ -> Lwt.return_unit)
                  | _ -> Lwt.return_unit)
                fields
            in
            ok (C.commit ()))
          (fun exn ->
            let* _ = C.rollback () in
            Lwt.fail exn)
      in
      get_book db id

let delete_book (module C : Caqti_lwt.CONNECTION) id =
  let* existing = ok (C.find_opt Q.book_detail_raw id) in
  match existing with
  | None -> Lwt.return false
  | Some ((_, title, _, _), _, _, _) ->
      let* () = ok (C.start ()) in
      Lwt.catch
        (fun () ->
          let* files = ok (C.collect_list Q.file_hashes_for_book id) in
          let* () =
            Lwt_list.iter_s
              (fun (sha, path) -> ok (C.exec Q.insert_excluded (sha, path, Some title)))
              files
          in
          let* () = ok (C.exec Q.delete_book id) in
          let* () = ok (C.commit ()) in
          Lwt.return true)
        (fun exn ->
          let* _ = C.rollback () in
          Lwt.fail exn)

let apply_suggestion (module C : Caqti_lwt.CONNECTION) ~book_id (s : series_suggestion) =
  let* () =
    ok (C.exec Q.update_book_series (s.series, s.index, s.index_end, (s.part, book_id)))
  in
  let mark f opt =
    if Option.is_some opt then ok (C.exec Q.upsert_override (book_id, f)) else Lwt.return_unit
  in
  let* () = mark "series" s.series in
  let* () = mark "series_index" s.index in
  let* () = mark "series_index_end" s.index_end in
  mark "series_part" s.part

let apply_series_from_folder ((module C : Caqti_lwt.CONNECTION) as db) id =
  let* detail = get_book db id in
  match detail with
  | None -> Lwt.return (Error `Not_found)
  | Some d -> (
      match d.series_suggestion with
      | None -> Lwt.return (Error `No_suggestion)
      | Some s ->
          let* () = ok (C.start ()) in
          let* () =
            Lwt.catch
              (fun () ->
                let* () = apply_suggestion db ~book_id:id s in
                ok (C.commit ()))
              (fun exn ->
                let* _ = C.rollback () in
                Lwt.fail exn)
          in
          let+ updated = get_book db id in
          Ok (Option.get updated))

let apply_all_series_from_folders ((module C : Caqti_lwt.CONNECTION) as db) =
  let* pats = get_naming_patterns db in
  let fp = Naming.compile_all pats.folder_patterns in
  let fip = Naming.compile_all pats.file_patterns in
  let* all, files_tbl = load_all_summaries db in
  let targets =
    all
    |> List.filter_map (fun (b : book_summary) ->
           if b.series <> None then None
           else
             let paths =
               Option.value (Hashtbl.find_opt files_tbl b.id) ~default:[] |> List.map fst
             in
             match suggest_for_book ~folder_patterns:fp ~file_patterns:fip ~title:b.title paths with
             | Some s -> Some (b.id, s)
             | None -> None)
  in
  let* () = ok (C.start ()) in
  let* () =
    Lwt.catch
      (fun () ->
        let* () =
          Lwt_list.iter_s (fun (book_id, s) -> apply_suggestion db ~book_id s) targets
        in
        ok (C.commit ()))
      (fun exn ->
        let* _ = C.rollback () in
        Lwt.fail exn)
  in
  Lwt.return (List.length targets)

let preview_naming_patterns db patterns =
  match validate_patterns patterns with
  | Error e -> Lwt.return (Error e)
  | Ok (fp, fip) ->
      let* all, files_tbl = load_all_summaries db in
      let without_series = List.filter (fun (b : book_summary) -> b.series = None) all in
      let matches =
        without_series
        |> List.filter_map (fun (b : book_summary) ->
               let paths =
                 Option.value (Hashtbl.find_opt files_tbl b.id) ~default:[] |> List.map fst
               in
               match
                 suggest_for_book ~folder_patterns:fp ~file_patterns:fip ~title:b.title paths
               with
               | Some suggestion ->
                   let path = match paths with p :: _ -> p | [] -> "" in
                   Some { book_id = b.id; title = b.title; path; suggestion }
               | None -> None)
      in
      let samples = matches |> List.filteri (fun i _ -> i < 20) in
      Lwt.return
        (Ok
           {
             total_without_series = List.length without_series;
             matched = List.length matches;
             samples;
           })

(* Browsing & Dashboard --------------------------------------------------- *)

let list_authors (module C : Caqti_lwt.CONNECTION) =
  let+ rows = ok (C.collect_list Q.list_authors ()) in
  List.map (fun (author_id, name, sort_name, book_count) -> { author_id; name; sort_name; book_count }) rows

let list_series (module C : Caqti_lwt.CONNECTION) =
  let+ rows = ok (C.collect_list Q.list_series ()) in
  List.map (fun (series_name, book_count) -> { series_name; book_count }) rows

let list_collections (module C : Caqti_lwt.CONNECTION) =
  let+ rows = ok (C.collect_list Q.list_collections ()) in
  List.map
    (fun (collection_id, name, source, book_count) -> { collection_id; name; source; book_count })
    rows

let list_folder db ~library_dir ~path =
  let rel =
    try Ok (Library.normalise_folder path) with Invalid_argument _ -> Error `Invalid_path
  in
  match rel with
  | Error e -> Lwt.return (Error e)
  | Ok rel ->
      if not (Sys.file_exists library_dir) then
        Lwt.return (Ok { path = rel; parent = None; folders = []; books = [] })
      else
        let real_root = Unix.realpath library_dir in
        let dir_abs = if rel = "" then real_root else Filename.concat real_root rel in
        if not (Sys.file_exists dir_abs) then Lwt.return (Error `Not_found)
        else
          let entries =
            try Sys.readdir dir_abs |> Array.to_list |> List.sort String.compare
            with Sys_error _ -> []
          in
          let folders = ref [] in
          let file_paths = ref [] in
          List.iter
            (fun name ->
              if name <> "" && name.[0] <> '.' then
                let entry_abs = Filename.concat dir_abs name in
                let entry_rel = if rel = "" then name else rel ^ "/" ^ name in
                match (Unix.lstat entry_abs, Unix.stat entry_abs) with
                | lstat, stat -> (
                    let is_symlink = lstat.Unix.st_kind = Unix.S_LNK in
                    match stat.Unix.st_kind with
                    | Unix.S_DIR ->
                        folders := { entry_name = name; entry_path = entry_rel; is_symlink } :: !folders
                    | Unix.S_REG when Library.is_supported_file name ->
                        let real_file =
                          try Unix.realpath entry_abs with Unix.Unix_error _ -> entry_abs
                        in
                        let key =
                          match Library.rel_to_root ~real_root real_file with
                          | Some r -> r
                          | None -> entry_rel
                        in
                        file_paths := key :: !file_paths
                    | _ -> ())
                | exception Unix.Unix_error _ -> ())
            entries;
          let* all, files_tbl = load_all_summaries db in
          let by_file_path : (string, book_summary) Hashtbl.t = Hashtbl.create 64 in
          List.iter
            (fun (b : book_summary) ->
              let paths = Option.value (Hashtbl.find_opt files_tbl b.id) ~default:[] in
              List.iter (fun (p, _) -> Hashtbl.replace by_file_path p b) paths)
            all;
          let seen_ids = Hashtbl.create 16 in
          let books =
            List.rev !file_paths
            |> List.filter_map (fun p ->
                   match Hashtbl.find_opt by_file_path p with
                   | Some b when not (Hashtbl.mem seen_ids b.id) ->
                       Hashtbl.replace seen_ids b.id ();
                       Some b
                   | _ -> None)
          in
          let parent =
            if rel = "" then None
            else
              match String.rindex_opt rel '/' with
              | None -> Some ""
              | Some i -> Some (String.sub rel 0 i)
          in
          Lwt.return (Ok { path = rel; parent; folders = List.rev !folders; books })

let list_events (module C : Caqti_lwt.CONNECTION) ?(unseen = false) ?(limit = 50) () =
  let* rows =
    if unseen then ok (C.collect_list Q.list_events_unseen limit)
    else ok (C.collect_list Q.list_events_all limit)
  in
  let* unseen_count = ok (C.find Q.unseen_event_count ()) in
  Lwt.return (List.map parse_event rows, unseen_count)

let mark_events_seen (module C : Caqti_lwt.CONNECTION) = function
  | None -> ok (C.exec Q.mark_all_events_seen ())
  | Some ids -> Lwt_list.iter_s (fun id -> ok (C.exec Q.mark_event_seen id)) ids

let list_excluded (module C : Caqti_lwt.CONNECTION) =
  let+ rows = ok (C.collect_list Q.list_excluded ()) in
  List.map (fun (sha256, path, title, excluded_at) -> { sha256; path; title; excluded_at }) rows

let restore_excluded (module C : Caqti_lwt.CONNECTION) sha256 =
  ok (C.exec Q.delete_excluded sha256)

let get_progress (module C : Caqti_lwt.CONNECTION) ~user_id ~book_id =
  let+ row = ok (C.find_opt Q.get_progress (user_id, book_id)) in
  Option.map
    (fun (cfi, fraction, chapter, updated_at) -> { cfi; fraction; chapter; updated_at })
    row

let save_progress ((module C : Caqti_lwt.CONNECTION) as db) ~user_id ~book_id ~cfi ~fraction
    ~chapter =
  let* existing = ok (C.find_opt Q.book_detail_raw book_id) in
  match existing with
  | None -> Lwt.return None
  | Some _ ->
      let frac = max 0.0 (min 1.0 fraction) in
      let* () = ok (C.exec Q.upsert_progress ((user_id, book_id), (cfi, frac, chapter))) in
      get_progress db ~user_id ~book_id

let dashboard db ~user_id =
  let (module C : Caqti_lwt.CONNECTION) = db in
  let* all, files_tbl = load_all_summaries db in
  let by_id : (int, book_summary) Hashtbl.t = Hashtbl.create (List.length all + 8) in
  List.iter (fun (b : book_summary) -> Hashtbl.replace by_id b.id b) all;
  let* prog_rows = ok (C.collect_list Q.recent_progress (user_id, 12)) in
  let continue_reading =
    List.filter_map
      (fun (bid, (cfi, fraction, chapter, updated_at)) ->
        Option.map
          (fun b -> (b, { cfi; fraction; chapter; updated_at }))
          (Hashtbl.find_opt by_id bid))
      prog_rows
  in
  let recently_added = sort_books "added" all |> List.filteri (fun i _ -> i < 12) in
  let missing_books = List.filter (fun (b : book_summary) -> b.missing) all in
  let* pats = get_naming_patterns db in
  let fp = Naming.compile_all pats.folder_patterns in
  let fip = Naming.compile_all pats.file_patterns in
  let missing_series =
    all
    |> List.filter_map (fun (b : book_summary) ->
           if b.series <> None then None
           else
             let paths =
               Option.value (Hashtbl.find_opt files_tbl b.id) ~default:[] |> List.map fst
             in
             match
               suggest_for_book ~folder_patterns:fp ~file_patterns:fip ~title:b.title paths
             with
             | Some s -> Some (b, s)
             | None -> None)
  in
  let* evs, unseen_count = list_events db ~unseen:true ~limit:20 () in
  let changed_events = List.filter (fun (e : event_row) -> e.kind = "changed") evs in
  Lwt.return
    (continue_reading, recently_added, missing_books, missing_series, changed_events, unseen_count)

(* Covers, files & uploads ------------------------------------------------ *)

let get_book_cover (module C : Caqti_lwt.CONNECTION) id =
  let+ row = ok (C.find_opt Q.get_book_cover id) in
  Option.join row

let get_file (module C : Caqti_lwt.CONNECTION) ~book_id ~file_id =
  ok (C.find_opt Q.get_file_for_book (file_id, book_id))

let mark_file_missing (module C : Caqti_lwt.CONNECTION) file_id =
  ok (C.exec Q.mark_file_missing file_id)

let sanitise_segment s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '/' | '\\' | '\x00' | ':' | '*' | '?' | '"' | '<' | '>' | '|' -> Buffer.add_char b '_'
      | c -> Buffer.add_char b c)
    (String.trim s);
  let res = Buffer.contents b |> String.trim in
  if res = "" || res = "." || res = ".." then "Unknown" else res

let unique_rel_path ~library_dir ~author ~title =
  let dir_seg = sanitise_segment author in
  let base_seg = sanitise_segment title in
  let rec try_n n =
    let fname =
      if n = 1 then base_seg ^ ".epub" else Printf.sprintf "%s (%d).epub" base_seg n
    in
    let rel = dir_seg ^ "/" ^ fname in
    if Sys.file_exists (Filename.concat library_dir rel) then try_n (n + 1) else rel
  in
  try_n 1

type upload_error =
  | Already_in_library of int
  | Excluded of string
  | Invalid_epub of string

let upload_epub ((module C : Caqti_lwt.CONNECTION) as db) ~library_dir ~covers_dir
    ~filename bytes =
  let sha = Digestif.SHA256.(to_hex (digest_string bytes)) in
  let* existing = ok (C.find_opt Q.find_file_by_sha sha) in
  match existing with
  | Some book_id -> Lwt.return (Error (Already_in_library book_id))
  | None -> (
      let* excl = ok (C.find_opt Q.is_excluded_sha sha) in
      match excl with
      | Some s -> Lwt.return (Error (Excluded s))
      | None -> (
          match Epub.read_with_cover bytes with
          | Error e -> Lwt.return (Error (Invalid_epub (Epub.error_to_string e)))
          | Ok (meta, cover_bytes) ->
              let title = Option.value meta.title ~default:(Library.stem_of filename) in
              let author =
                match meta.authors with
                | a :: _ -> a.name
                | [] -> "Unknown Author"
              in
              let rel = unique_rel_path ~library_dir ~author ~title in
              let full = Filename.concat library_dir rel in
              Library.ensure_dir (Filename.dirname full);
              Out_channel.with_open_bin full (fun oc -> Out_channel.output_string oc bytes);
              let st = Unix.stat full in
              let snap = Library.snapshot_of_epub meta in
              let snap_json = Library.snapshot_to_json snap in
              let* book_id =
                let* () = ok (C.start ()) in
                Lwt.catch
                  (fun () ->
                    let* book_id =
                      ok
                        (C.find Library.Q.insert_book
                           ( (title, Library.sort_title_of title, meta.description),
                             (meta.publisher, meta.published, meta.language, meta.isbn),
                             (meta.series, snap.series_index, snap.series_index_end) ))
                    in
                    let* () = Library.set_authors db ~book_id meta.authors in
                    let* () =
                      match cover_bytes with
                      | Some cb ->
                          let crel =
                            Library.save_cover ~covers_dir ~book_id
                              ~cover_href:meta.cover_href cb
                          in
                          ok (C.exec Library.Q.set_book_cover (Some crel, book_id))
                      | None -> Lwt.return_unit
                    in
                    let* _ =
                      ok
                        (C.find Library.Q.insert_file
                           ( (book_id, rel, "epub"),
                             (st.st_size, sha, Some (int_of_float st.st_mtime)),
                             (meta.uid, Some snap_json) ))
                    in
                    let* () =
                      Library.record_event db ~kind:"added" ~book_id:(Some book_id)
                        (`Assoc [ ("path", `String rel); ("title", `String title) ])
                    in
                    let* () = ok (C.commit ()) in
                    Lwt.return book_id)
                  (fun exn ->
                    let* _ = C.rollback () in
                    (try Sys.remove full with _ -> ());
                    Lwt.fail exn)
              in
              let+ detail = get_book db book_id in
              Ok (Option.get detail)))

(* Metadata-only creation & enrichment ------------------------------------ *)

let save_downloaded_cover ~covers_dir ~book_id (ext, bytes) =
  Library.save_cover ~covers_dir ~book_id ~cover_href:(Some ("cover" ^ ext)) bytes

let create_book_from_candidate ((module C : Caqti_lwt.CONNECTION) as db) ~covers_dir
    ~cover (c : Lookup.candidate) =
  let* book_id =
    let* () = ok (C.start ()) in
    Lwt.catch
      (fun () ->
        let* book_id =
          ok
            (C.find Library.Q.insert_book
               ( (c.title, Library.sort_title_of c.title, c.description),
                 (c.publisher, c.published, c.language, c.isbn13),
                 (c.series, c.series_index, None) ))
        in
        let* () =
          match c.subtitle with
          | Some _ -> ok (C.exec (Q.update_book_opt_text "subtitle") (c.subtitle, book_id))
          | None -> Lwt.return_unit
        in
        let* () =
          match c.page_count with
          | Some _ -> ok (C.exec (Q.update_book_opt_int "page_count") (c.page_count, book_id))
          | None -> Lwt.return_unit
        in
        let authors =
          List.map (fun name -> { Epub.name; sort_name = None }) c.authors
        in
        let* () = Library.set_authors db ~book_id authors in
        let* () =
          match cover with
          | Some cov ->
              let crel = save_downloaded_cover ~covers_dir ~book_id cov in
              ok (C.exec Library.Q.set_book_cover (Some crel, book_id))
          | None -> Lwt.return_unit
        in
        let* () = ok (C.commit ()) in
        Lwt.return book_id)
      (fun exn ->
        let* _ = C.rollback () in
        Lwt.fail exn)
  in
  let+ detail = get_book db book_id in
  Option.get detail

let enrich_book_from_candidate ((module C : Caqti_lwt.CONNECTION) as db) ~covers_dir
    ~cover ~book_id (c : Lookup.candidate) =
  let* existing = get_book db book_id in
  match existing with
  | None -> Lwt.return None
  | Some _ ->
      let* () = ok (C.start ()) in
      let* () =
        Lwt.catch
          (fun () ->
            let set_opt_text col = function
              | Some _ as v ->
                  let* () = ok (C.exec (Q.update_book_opt_text col) (v, book_id)) in
                  ok (C.exec Q.upsert_override (book_id, col))
              | None -> Lwt.return_unit
            in
            let set_opt_int col = function
              | Some _ as v ->
                  let* () = ok (C.exec (Q.update_book_opt_int col) (v, book_id)) in
                  ok (C.exec Q.upsert_override (book_id, col))
              | None -> Lwt.return_unit
            in
            let set_opt_float col = function
              | Some _ as v ->
                  let* () = ok (C.exec (Q.update_book_opt_float col) (v, book_id)) in
                  ok (C.exec Q.upsert_override (book_id, col))
              | None -> Lwt.return_unit
            in
            let* () =
              ok (C.exec Q.update_book_title (c.title, Library.sort_title_of c.title, book_id))
            in
            let* () = ok (C.exec Q.upsert_override (book_id, "title")) in
            let* () = set_opt_text "subtitle" c.subtitle in
            let* () = set_opt_text "description" c.description in
            let* () = set_opt_text "publisher" c.publisher in
            let* () = set_opt_text "published" c.published in
            let* () = set_opt_text "language" c.language in
            let* () = set_opt_text "isbn13" c.isbn13 in
            let* () = set_opt_int "page_count" c.page_count in
            let* () = set_opt_text "series" c.series in
            let* () = set_opt_float "series_index" c.series_index in
            let* () =
              match c.authors with
              | [] -> Lwt.return_unit
              | xs ->
                  let authors = List.map (fun name -> { Epub.name; sort_name = None }) xs in
                  let* () = Library.set_authors db ~book_id authors in
                  ok (C.exec Q.upsert_override (book_id, "authors"))
            in
            let* () =
              match cover with
              | Some cov ->
                  let crel = save_downloaded_cover ~covers_dir ~book_id cov in
                  let* () = ok (C.exec Library.Q.set_book_cover (Some crel, book_id)) in
                  ok (C.exec Q.upsert_override (book_id, "cover"))
              | None -> Lwt.return_unit
            in
            ok (C.commit ()))
          (fun exn ->
            let* _ = C.rollback () in
            Lwt.fail exn)
      in
      get_book db book_id

(* Online backup export --------------------------------------------------- *)

let export_backup (module C : Caqti_lwt.CONNECTION) ~covers_dir =
  let tmp = Filename.temp_file "library-manager-backup-" ".db" in
  (try Sys.remove tmp with _ -> ());
  let cleanup () =
    List.iter
      (fun p -> try if Sys.file_exists p then Sys.remove p with _ -> ())
      [ tmp; tmp ^ "-wal"; tmp ^ "-shm" ];
    Lwt.return_unit
  in
  Lwt.finalize
    (fun () ->
      let* () = ok (C.exec Q.vacuum_into tmp) in
      (* Strip active login sessions from the exported snapshot. *)
      let* () =
        Db.with_connection tmp (fun (module S : Caqti_lwt.CONNECTION) ->
            let* () = ok (S.exec Q.clear_sessions ()) in
            ok (S.exec ((Caqti_type.unit ->. Caqti_type.unit) ~oneshot:true "PRAGMA journal_mode = DELETE") ()))
      in
      let db_bytes = In_channel.with_open_bin tmp In_channel.input_all in
      let add_member zip ~path ~deflate bytes =
        let file =
          if deflate then Zipc.File.deflate_of_binary_string bytes
          else Zipc.File.stored_of_binary_string bytes
        in
        match Result.bind file (fun f -> Zipc.Member.make ~path (Zipc.Member.File f)) with
        | Ok m -> Zipc.add m zip
        | Error e -> failwith ("backup zip: " ^ e)
      in
      let zip = add_member Zipc.empty ~path:"library.db" ~deflate:true db_bytes in
      let zip =
        if covers_dir <> "" && Sys.file_exists covers_dir then
          let entries =
            try Sys.readdir covers_dir |> Array.to_list |> List.sort String.compare
            with Sys_error _ -> []
          in
          List.fold_left
            (fun acc name ->
              if name = "" || name.[0] = '.' then acc
              else
                let full = Filename.concat covers_dir name in
                match Unix.stat full with
                | { Unix.st_kind = Unix.S_REG; _ } ->
                    let bytes = In_channel.with_open_bin full In_channel.input_all in
                    add_member acc ~path:("covers/" ^ name) ~deflate:false bytes
                | _ | (exception Unix.Unix_error _) -> acc)
            zip entries
        else zip
      in
      match Zipc.to_binary_string zip with
      | Ok s -> Lwt.return s
      | Error e -> Lwt.fail_with ("backup zip: " ^ e))
    cleanup
