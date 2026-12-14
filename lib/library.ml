(* Library scanner and reconciliation engine.

   Walks the library directory (following symlinks safely without cycles),
   identifies files by SHA-256, and reconciles disk state with SQLite in a
   single transaction:
   - unchanged files (same size + mtime) are never opened or hashed;
   - moves/renames update the existing book_files row (preserving book, cover,
     overrides and reading progress);
   - moved + edited files are matched by EPUB unique identifier when unambiguous;
   - in-place edits refresh changed fields from the file (file is source of
     truth), drop replaced overrides, and record a library_events entry;
   - duplicate copies link to the same book;
   - vanished files in scope are marked missing (never auto-deleted) and
     relinked if they reappear;
   - symlinked genre folders become 'folder' collections;
   - books removed by the user (excluded_files) are skipped. *)

open Lwt.Syntax
open Caqti_request.Infix

module StringSet = Set.Make (String)
module IntSet = Set.Make (Int)

module DevIno = struct
  type t = int * int
  let compare = compare
end

module DevInoSet = Set.Make (DevIno)

(* Types ------------------------------------------------------------------ *)

type walked_file = {
  rel_path : string;
  abs_path : string;
  size : int;
  mtime : int;
  collections : StringSet.t;
}

type walk_result = {
  files : walked_file list;
  broken_links : string list;
}

type report = {
  added : int;
  moved : int;
  changed : int;
  duplicates : int;
  missing : int;
  relinked : int;
  skipped_excluded : int;
  broken_links : string list;
  errors : (string * string) list;
}

let empty_report =
  {
    added = 0;
    moved = 0;
    changed = 0;
    duplicates = 0;
    missing = 0;
    relinked = 0;
    skipped_excluded = 0;
    broken_links = [];
    errors = [];
  }

(* Test hooks ------------------------------------------------------------- *)

(* Incremented every time a file is opened and hashed. *)
let hash_count = ref 0

(* Optional hook called before processing each walked file (for crash/rollback tests). *)
let before_file_hook : (string -> unit) ref = ref (fun _ -> ())

(* Helpers ---------------------------------------------------------------- *)

let is_supported_file name =
  String.ends_with ~suffix:".epub" (String.lowercase_ascii name)

let normalise_folder folder =
  let parts = String.split_on_char '/' folder |> List.filter (( <> ) "") in
  if List.exists (fun p -> p = ".." || p = ".") parts then
    invalid_arg "Library: folder must not contain . or .."
  else String.concat "/" parts

let scope_matches ~folder path =
  folder = "" || path = folder || String.starts_with ~prefix:(folder ^ "/") path

let ensure_dir path =
  let rec go p =
    if not (Sys.file_exists p) then (
      go (Filename.dirname p);
      Unix.mkdir p 0o750)
  in
  go path

let sort_title_of title =
  let lower = String.lowercase_ascii title in
  let strip prefix =
    let n = String.length prefix in
    if String.starts_with ~prefix lower && String.length title > n then
      Some (String.trim (String.sub title n (String.length title - n)))
    else None
  in
  match strip "the " with
  | Some s -> s
  | None -> (
      match strip "an " with
      | Some s -> s
      | None -> ( match strip "a " with Some s -> s | None -> title))

let stem_of path =
  let base = Filename.basename path in
  match String.rindex_opt base '.' with
  | Some i when i > 0 -> String.sub base 0 i
  | _ -> base

let sha256_file path =
  incr hash_count;
  let buf = Bytes.create 65536 in
  In_channel.with_open_bin path (fun ic ->
      let rec loop ctx =
        let n = In_channel.input ic buf 0 (Bytes.length buf) in
        if n = 0 then Digestif.SHA256.(to_hex (get ctx))
        else loop (Digestif.SHA256.feed_bytes ctx ~off:0 ~len:n buf)
      in
      loop (Digestif.SHA256.init ()))

let read_file_bytes path =
  In_channel.with_open_bin path In_channel.input_all

let cover_ext_of = function
  | Some href -> (
      match String.lowercase_ascii (Filename.extension href) with
      | ".png" -> ".png"
      | ".webp" -> ".webp"
      | ".gif" -> ".gif"
      | ".jpeg" | ".jpg" -> ".jpg"
      | _ -> ".jpg")
  | None -> ".jpg"

let save_cover ~covers_dir ~book_id ~cover_href cover_bytes =
  ensure_dir covers_dir;
  let ext = cover_ext_of cover_href in
  let rel = Printf.sprintf "%d%s" book_id ext in
  let full = Filename.concat covers_dir rel in
  Out_channel.with_open_bin full (fun oc -> Out_channel.output_string oc cover_bytes);
  rel

(* Walking ---------------------------------------------------------------- *)

let rel_to_root ~real_root real_path =
  let prefix = real_root ^ "/" in
  if String.starts_with ~prefix real_path then
    Some (String.sub real_path (String.length prefix) (String.length real_path - String.length prefix))
  else None

let collection_of ~genres_dir ~entry_rel ~rel_path ~entry_via_link ~entry_top =
  if genres_dir = "" then
    if entry_via_link then
      match entry_top with
      | Some col when not (String.starts_with ~prefix:(col ^ "/") rel_path) -> Some col
      | _ -> None
    else None
  else
    let prefix = genres_dir ^ "/" in
    if String.starts_with ~prefix entry_rel then
      let rest =
        String.sub entry_rel (String.length prefix)
          (String.length entry_rel - String.length prefix)
      in
      match String.split_on_char '/' rest with
      | genre :: _ :: _ when genre <> "" -> Some genre
      | _ -> None
    else None

let walk ~library_dir ?(genres_dir = "") ?(folder = "") () =
  let genres_dir = normalise_folder genres_dir in
  let folder = normalise_folder folder in
  if not (Sys.file_exists library_dir) then { files = []; broken_links = [] }
  else
    let real_root = Unix.realpath library_dir in
    let start_dir = if folder = "" then real_root else Filename.concat real_root folder in
    if not (Sys.file_exists start_dir) then { files = []; broken_links = [] }
    else
      let files_tbl : (string, walked_file) Hashtbl.t = Hashtbl.create 64 in
      let broken = ref [] in
      let add_file ~rel_path ~abs_path ~size ~mtime ~collection =
        match Hashtbl.find_opt files_tbl rel_path with
        | Some existing ->
            let collections =
              match collection with
              | Some c -> StringSet.add c existing.collections
              | None -> existing.collections
            in
            Hashtbl.replace files_tbl rel_path { existing with collections }
        | None ->
            let collections =
              match collection with Some c -> StringSet.singleton c | None -> StringSet.empty
            in
            Hashtbl.replace files_tbl rel_path { rel_path; abs_path; size; mtime; collections }
      in
      let rec visit ~ancestors ~logical_rel ~abs_dir ~via_symlink ~top_folder =
        let entries =
          try Sys.readdir abs_dir |> Array.to_list |> List.sort String.compare
          with Sys_error _ -> []
        in
        List.iter
          (fun name ->
            if name <> "" && name.[0] <> '.' then
              let entry_abs = Filename.concat abs_dir name in
              let entry_rel = if logical_rel = "" then name else logical_rel ^ "/" ^ name in
              let entry_top = match top_folder with Some _ -> top_folder | None -> Some name in
              match Unix.lstat entry_abs with
              | exception Unix.Unix_error _ -> ()
              | lstat -> (
                  let is_link = lstat.Unix.st_kind = Unix.S_LNK in
                  let entry_via_link = via_symlink || is_link in
                  match Unix.stat entry_abs with
                  | exception Unix.Unix_error _ ->
                      if is_link then broken := entry_rel :: !broken
                  | stat -> (
                      match stat.Unix.st_kind with
                      | Unix.S_DIR ->
                          let key = (stat.Unix.st_dev, stat.Unix.st_ino) in
                          if not (DevInoSet.mem key ancestors) then
                            visit
                              ~ancestors:(DevInoSet.add key ancestors)
                              ~logical_rel:entry_rel ~abs_dir:entry_abs
                              ~via_symlink:entry_via_link ~top_folder:entry_top
                      | Unix.S_REG when is_supported_file name ->
                          let real_file =
                            try Unix.realpath entry_abs with Unix.Unix_error _ -> entry_abs
                          in
                          let rel_path =
                            match rel_to_root ~real_root real_file with
                            | Some r -> r
                            | None -> entry_rel
                          in
                          let collection =
                            collection_of ~genres_dir ~entry_rel ~rel_path ~entry_via_link
                              ~entry_top
                          in
                          add_file ~rel_path ~abs_path:real_file
                            ~size:stat.Unix.st_size
                            ~mtime:(int_of_float stat.Unix.st_mtime)
                            ~collection
                      | _ -> ())))
          entries
      in
      let init_ancestors =
        let add_stat acc p =
          match Unix.stat p with
          | st -> DevInoSet.add (st.Unix.st_dev, st.Unix.st_ino) acc
          | exception Unix.Unix_error _ -> acc
        in
        let parts = if folder = "" then [] else String.split_on_char '/' folder in
        let rec build acc cur = function
          | [] -> acc
          | seg :: rest ->
              let next = Filename.concat cur seg in
              build (add_stat acc next) next rest
        in
        build (add_stat DevInoSet.empty real_root) real_root parts
      in
      let start_top =
        if folder = "" then None
        else Some (List.hd (String.split_on_char '/' folder))
      in
      let start_via_link =
        if folder = "" then false
        else
          let parts = String.split_on_char '/' folder in
          let rec check cur = function
            | [] -> false
            | seg :: rest ->
                let next = Filename.concat cur seg in
                let is_l =
                  match Unix.lstat next with
                  | st -> st.Unix.st_kind = Unix.S_LNK
                  | exception Unix.Unix_error _ -> false
                in
                is_l || check next rest
          in
          check real_root parts
      in
      visit ~ancestors:init_ancestors ~logical_rel:folder ~abs_dir:start_dir
        ~via_symlink:start_via_link ~top_folder:start_top;
      let files =
        Hashtbl.to_seq_values files_tbl |> List.of_seq
        |> List.sort (fun a b -> String.compare a.rel_path b.rel_path)
      in
      { files; broken_links = List.sort String.compare !broken }

(* Metadata snapshot & diffing -------------------------------------------- *)

type snapshot = {
  title : string option;
  authors : Epub.author list;
  description : string option;
  publisher : string option;
  published : string option;
  language : string option;
  isbn13 : string option;
  series : string option;
  series_index : float option;
  series_index_end : float option;
}

let snapshot_of_epub (m : Epub.metadata) : snapshot =
  {
    title = m.title;
    authors = m.authors;
    description = m.description;
    publisher = m.publisher;
    published = m.published;
    language = m.language;
    isbn13 = m.isbn;
    series = m.series;
    series_index = Option.map (fun (i : Naming.index) -> i.start) m.series_index;
    series_index_end = Option.bind m.series_index (fun (i : Naming.index) -> i.finish);
  }

let opt_str_json = function Some s -> `String s | None -> `Null
let opt_float_json = function Some f -> `Float f | None -> `Null

let snapshot_to_json (s : snapshot) : string =
  let authors_json =
    `List
      (List.map
         (fun (a : Epub.author) ->
           `Assoc [ ("name", `String a.name); ("sort_name", opt_str_json a.sort_name) ])
         s.authors)
  in
  Yojson.Safe.to_string
    (`Assoc
       [
         ("title", opt_str_json s.title);
         ("authors", authors_json);
         ("description", opt_str_json s.description);
         ("publisher", opt_str_json s.publisher);
         ("published", opt_str_json s.published);
         ("language", opt_str_json s.language);
         ("isbn13", opt_str_json s.isbn13);
         ("series", opt_str_json s.series);
         ("series_index", opt_float_json s.series_index);
         ("series_index_end", opt_float_json s.series_index_end);
       ])

let snapshot_of_json str : snapshot option =
  try
    let open Yojson.Safe.Util in
    let j = Yojson.Safe.from_string str in
    let str_opt k = member k j |> to_string_option in
    let float_opt k =
      match member k j with
      | `Float f -> Some f
      | `Int i -> Some (float_of_int i)
      | _ -> None
    in
    let authors =
      match member "authors" j with
      | `List items ->
          List.filter_map
            (fun item ->
              match member "name" item |> to_string_option with
              | Some name ->
                  Some { Epub.name; sort_name = member "sort_name" item |> to_string_option }
              | None -> None)
            items
      | _ -> []
    in
    Some
      {
        title = str_opt "title";
        authors;
        description = str_opt "description";
        publisher = str_opt "publisher";
        published = str_opt "published";
        language = str_opt "language";
        isbn13 = str_opt "isbn13";
        series = str_opt "series";
        series_index = float_opt "series_index";
        series_index_end = float_opt "series_index_end";
      }
  with _ -> None

let diff_snapshots (old_s : snapshot) (new_s : snapshot) =
  let diffs = ref [] in
  let check_opt name fmt a b =
    if a <> b then diffs := (name, fmt a, fmt b) :: !diffs
  in
  let fmt_s = function Some s -> `String s | None -> `Null in
  let fmt_f = function Some f -> `Float f | None -> `Null in
  let fmt_authors xs = `List (List.map (fun (a : Epub.author) -> `String a.name) xs) in
  check_opt "title" fmt_s old_s.title new_s.title;
  if old_s.authors <> new_s.authors then
    diffs := ("authors", fmt_authors old_s.authors, fmt_authors new_s.authors) :: !diffs;
  check_opt "description" fmt_s old_s.description new_s.description;
  check_opt "publisher" fmt_s old_s.publisher new_s.publisher;
  check_opt "published" fmt_s old_s.published new_s.published;
  check_opt "language" fmt_s old_s.language new_s.language;
  check_opt "isbn13" fmt_s old_s.isbn13 new_s.isbn13;
  check_opt "series" fmt_s old_s.series new_s.series;
  check_opt "series_index" fmt_f old_s.series_index new_s.series_index;
  check_opt "series_index_end" fmt_f old_s.series_index_end new_s.series_index_end;
  List.rev !diffs

(* Database queries ------------------------------------------------------- *)

type db_file = {
  id : int;
  book_id : int;
  path : string;
  size : int;
  mtime : int option;
  sha256 : string;
  missing_since : string option;
  epub_uid : string option;
  file_metadata : string option;
}

module Q = struct
  open Caqti_type

  let all_files =
    (unit ->* t3 (t3 int int string) (t3 int (option int) string) (t3 (option string) (option string) (option string)))
      "SELECT id, book_id, path, size, mtime, sha256, missing_since, epub_uid, file_metadata \
       FROM book_files"

  let all_excluded = (unit ->* string) "SELECT sha256 FROM excluded_files"

  let insert_book =
    (t3
       (t3 string string (option string))
       (t4 (option string) (option string) (option string) (option string))
       (t3 (option string) (option float) (option float))
    ->! int)
      "INSERT INTO books \
       (title, sort_title, description, publisher, published, language, isbn13, \
        series, series_index, series_index_end) \
       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?) RETURNING id"

  let set_book_cover =
    (t2 (option string) int ->. unit)
      "UPDATE books SET cover = ?, updated_at = datetime('now') WHERE id = ?"

  let find_author = (string ->? int) "SELECT id FROM authors WHERE name = ?"

  let insert_author =
    (t2 string string ->! int)
      "INSERT INTO authors (name, sort_name) VALUES (?, ?) RETURNING id"

  let delete_book_authors =
    (int ->. unit) "DELETE FROM book_authors WHERE book_id = ?"

  let insert_book_author =
    (t3 int int int ->. unit)
      "INSERT OR IGNORE INTO book_authors (book_id, author_id, position) VALUES (?, ?, ?)"

  let insert_file =
    (t3
       (t3 int string string)
       (t3 int string (option int))
       (t2 (option string) (option string))
    ->! int)
      "INSERT INTO book_files \
       (book_id, path, format, size, sha256, mtime, epub_uid, file_metadata) \
       VALUES (?, ?, ?, ?, ?, ?, ?, ?) RETURNING id"

  let update_file_stat =
    (t3 int int int ->. unit)
      "UPDATE book_files SET size = ?, mtime = ?, missing_since = NULL WHERE id = ?"

  let update_file_path =
    (t4 string int int int ->. unit)
      "UPDATE book_files SET path = ?, size = ?, mtime = ?, missing_since = NULL WHERE id = ?"

  let update_file_content =
    (t3 (t3 string string int) (t3 int (option string) (option string)) int ->. unit)
      "UPDATE book_files \
       SET path = ?, sha256 = ?, size = ?, mtime = ?, epub_uid = ?, file_metadata = ?, \
           missing_since = NULL \
       WHERE id = ?"

  let clear_missing =
    (int ->. unit) "UPDATE book_files SET missing_since = NULL WHERE id = ?"

  let mark_missing =
    (int ->. unit) "UPDATE book_files SET missing_since = datetime('now') WHERE id = ?"

  let get_overrides =
    (int ->* string) "SELECT field FROM book_overrides WHERE book_id = ?"

  let delete_override =
    (t2 int string ->. unit)
      "DELETE FROM book_overrides WHERE book_id = ? AND field = ?"

  let update_book_title =
    (t3 string string int ->. unit)
      "UPDATE books SET title = ?, sort_title = ?, updated_at = datetime('now') WHERE id = ?"

  let update_book_opt_text col =
    (t2 (option string) int ->. unit) ~oneshot:true
      (Printf.sprintf "UPDATE books SET %s = ?, updated_at = datetime('now') WHERE id = ?" col)

  let update_book_opt_float col =
    (t2 (option float) int ->. unit) ~oneshot:true
      (Printf.sprintf "UPDATE books SET %s = ?, updated_at = datetime('now') WHERE id = ?" col)

  let get_setting =
    (string ->? string) "SELECT value FROM settings WHERE key = ?"

  let insert_event =
    (t3 string (option int) string ->. unit)
      "INSERT INTO library_events (kind, book_id, details) VALUES (?, ?, ?)"

  let upsert_collection =
    (t2 string string ->. unit)
      "INSERT OR IGNORE INTO collections (name, source) VALUES (?, ?)"

  let find_collection =
    (t2 string string ->! int)
      "SELECT id FROM collections WHERE name = ? AND source = ?"

  let delete_folder_collections_for_book =
    (int ->. unit)
      "DELETE FROM book_collections WHERE book_id = ? AND collection_id IN \
       (SELECT id FROM collections WHERE source = 'folder')"

  let insert_book_collection =
    (t2 int int ->. unit)
      "INSERT OR IGNORE INTO book_collections (book_id, collection_id) VALUES (?, ?)"

  let prune_empty_folder_collections =
    (unit ->. unit)
      "DELETE FROM collections WHERE source = 'folder' AND id NOT IN \
       (SELECT DISTINCT collection_id FROM book_collections)"

  let upsert_scan_state =
    (string ->. unit)
      "INSERT OR REPLACE INTO scan_state (folder, scanned_at) VALUES (?, datetime('now'))"

  let scan_age_seconds =
    (string ->? int)
      "SELECT CAST((julianday('now') - julianday(scanned_at)) * 86400 AS INTEGER) \
       FROM scan_state WHERE folder = ?"
end

let ok = Db.or_fail

let set_authors (module C : Caqti_lwt.CONNECTION) ~book_id (authors : Epub.author list) =
  let* () = ok (C.exec Q.delete_book_authors book_id) in
  Lwt_list.iteri_s
    (fun pos (a : Epub.author) ->
      let* author_id =
        let* existing = ok (C.find_opt Q.find_author a.name) in
        match existing with
        | Some id -> Lwt.return id
        | None ->
            let sort_name = Option.value a.sort_name ~default:a.name in
            ok (C.find Q.insert_author (a.name, sort_name))
      in
      ok (C.exec Q.insert_book_author (book_id, author_id, pos)))
    authors

let record_event (module C : Caqti_lwt.CONNECTION) ~kind ~book_id details =
  ok (C.exec Q.insert_event (kind, book_id, Yojson.Safe.to_string details))

let apply_file_changes ((module C : Caqti_lwt.CONNECTION) as db) ~covers_dir ~book_id
    ~rel_path ~old_snap ~new_snap ~cover_href ~cover_bytes =
  let diffs =
    match old_snap with
    | Some s -> diff_snapshots s new_snap
    | None ->
        (* No prior snapshot: treat all non-empty fields in new_snap as changed. *)
        diff_snapshots
          {
            title = None;
            authors = [];
            description = None;
            publisher = None;
            published = None;
            language = None;
            isbn13 = None;
            series = None;
            series_index = None;
            series_index_end = None;
          }
          new_snap
  in
  let* overrides = ok (C.collect_list Q.get_overrides book_id) in
  let override_set = StringSet.of_list overrides in
  let replaced = ref [] in
  let* () =
    Lwt_list.iter_s
      (fun (field, _, _) ->
        let* () =
          if StringSet.mem field override_set then (
            replaced := field :: !replaced;
            ok (C.exec Q.delete_override (book_id, field)))
          else Lwt.return_unit
        in
        match field with
        | "title" ->
            let title = Option.value new_snap.title ~default:(stem_of rel_path) in
            ok (C.exec Q.update_book_title (title, sort_title_of title, book_id))
        | "authors" -> set_authors db ~book_id new_snap.authors
        | "description" -> ok (C.exec (Q.update_book_opt_text "description") (new_snap.description, book_id))
        | "publisher" -> ok (C.exec (Q.update_book_opt_text "publisher") (new_snap.publisher, book_id))
        | "published" -> ok (C.exec (Q.update_book_opt_text "published") (new_snap.published, book_id))
        | "language" -> ok (C.exec (Q.update_book_opt_text "language") (new_snap.language, book_id))
        | "isbn13" -> ok (C.exec (Q.update_book_opt_text "isbn13") (new_snap.isbn13, book_id))
        | "series" -> ok (C.exec (Q.update_book_opt_text "series") (new_snap.series, book_id))
        | "series_index" ->
            ok (C.exec (Q.update_book_opt_float "series_index") (new_snap.series_index, book_id))
        | "series_index_end" ->
            ok (C.exec (Q.update_book_opt_float "series_index_end") (new_snap.series_index_end, book_id))
        | _ -> Lwt.return_unit)
      diffs
  in
  let* () =
    match cover_bytes with
    | Some bytes when not (StringSet.mem "cover" override_set) ->
        let rel = save_cover ~covers_dir ~book_id ~cover_href bytes in
        ok (C.exec Q.set_book_cover (Some rel, book_id))
    | _ -> Lwt.return_unit
  in
  Lwt.return (diffs, List.rev !replaced)

(* Reconciliation --------------------------------------------------------- *)

let load_db_files (module C : Caqti_lwt.CONNECTION) =
  let+ rows = ok (C.collect_list Q.all_files ()) in
  List.map
    (fun ((id, book_id, path), (size, mtime, sha256), (missing_since, epub_uid, file_metadata)) ->
      { id; book_id; path; size; mtime; sha256; missing_since; epub_uid; file_metadata })
    rows

let reconcile ((module C : Caqti_lwt.CONNECTION) as db) ~library_dir ~covers_dir
    ?(folder = "") (walked : walk_result) =
  let folder = normalise_folder folder in
  let real_root =
    if Sys.file_exists library_dir then Unix.realpath library_dir else library_dir
  in
  let path_exists_on_disk rel =
    Sys.file_exists (Filename.concat real_root rel)
  in
  let* () = ok (C.start ()) in
  Lwt.catch
    (fun () ->
      let* db_files = load_db_files db in
      let* excluded_list = ok (C.collect_list Q.all_excluded ()) in
      let excluded = StringSet.of_list excluded_list in
      let by_path : (string, db_file) Hashtbl.t = Hashtbl.create (List.length db_files + 8) in
      let by_sha : (string, db_file list) Hashtbl.t = Hashtbl.create (List.length db_files + 8) in
      let by_uid : (string, db_file list) Hashtbl.t = Hashtbl.create (List.length db_files + 8) in
      let register_file (row : db_file) =
        Hashtbl.replace by_path row.path row;
        let shas = Option.value (Hashtbl.find_opt by_sha row.sha256) ~default:[] in
        Hashtbl.replace by_sha row.sha256 (row :: shas);
        match row.epub_uid with
        | Some u ->
            let uids = Option.value (Hashtbl.find_opt by_uid u) ~default:[] in
            Hashtbl.replace by_uid u (row :: uids)
        | None -> ()
      in
      List.iter register_file db_files;

      let claimed = ref IntSet.empty in
      let book_collections : (int, StringSet.t) Hashtbl.t = Hashtbl.create 32 in
      let record_book_cols book_id cols =
        let prev = Option.value (Hashtbl.find_opt book_collections book_id) ~default:StringSet.empty in
        Hashtbl.replace book_collections book_id (StringSet.union prev cols)
      in
      let report = ref { empty_report with broken_links = walked.broken_links } in

      let process_file (f : walked_file) =
        !before_file_hook f.rel_path;
        match Hashtbl.find_opt by_path f.rel_path with
        | Some row ->
            claimed := IntSet.add row.id !claimed;
            record_book_cols row.book_id f.collections;
            let* () =
              if row.missing_since <> None then (
                report := { !report with relinked = !report.relinked + 1 };
                let* () = ok (C.exec Q.clear_missing row.id) in
                record_event db ~kind:"relinked" ~book_id:(Some row.book_id)
                  (`Assoc [ ("path", `String f.rel_path) ]))
              else Lwt.return_unit
            in
            if row.size = f.size && row.mtime = Some f.mtime then Lwt.return_unit
            else
              let new_sha = sha256_file f.abs_path in
              if new_sha = row.sha256 then
                ok (C.exec Q.update_file_stat (f.size, f.mtime, row.id))
              else
                let bytes = read_file_bytes f.abs_path in
                (match Epub.read_with_cover bytes with
                | Error e ->
                    report :=
                      { !report with errors = (f.rel_path, Epub.error_to_string e) :: !report.errors };
                    Lwt.return_unit
                | Ok (meta, cover_bytes) ->
                    let new_snap = snapshot_of_epub meta in
                    let old_snap = Option.bind row.file_metadata snapshot_of_json in
                    let* diffs, replaced =
                      apply_file_changes db ~covers_dir ~book_id:row.book_id ~rel_path:f.rel_path
                        ~old_snap ~new_snap ~cover_href:meta.cover_href ~cover_bytes
                    in
                    let* () =
                      ok
                        (C.exec Q.update_file_content
                           ( (f.rel_path, new_sha, f.size),
                             (f.mtime, meta.uid, Some (snapshot_to_json new_snap)),
                             row.id ))
                    in
                    report := { !report with changed = !report.changed + 1 };
                    let diffs_json =
                      `List
                        (List.map
                           (fun (k, old_v, new_v) ->
                             `Assoc [ ("field", `String k); ("old", old_v); ("new", new_v) ])
                           diffs)
                    in
                    record_event db ~kind:"changed" ~book_id:(Some row.book_id)
                      (`Assoc
                         [
                           ("path", `String f.rel_path);
                           ("diffs", diffs_json);
                           ("replaced_overrides", `List (List.map (fun s -> `String s) replaced));
                         ]))
        | None ->
            let sha = sha256_file f.abs_path in
            if StringSet.mem sha excluded then (
              report := { !report with skipped_excluded = !report.skipped_excluded + 1 };
              Lwt.return_unit)
            else
              let matching_sha = Option.value (Hashtbl.find_opt by_sha sha) ~default:[] in
              let gone_match =
                List.find_opt
                  (fun (r : db_file) ->
                    (not (IntSet.mem r.id !claimed)) && not (path_exists_on_disk r.path))
                  matching_sha
              in
              (match gone_match with
              | Some row ->
                  (* MOVE (or relink of a previously missing file at a new path) *)
                  claimed := IntSet.add row.id !claimed;
                  record_book_cols row.book_id f.collections;
                  let* () = ok (C.exec Q.update_file_path (f.rel_path, f.size, f.mtime, row.id)) in
                  if row.missing_since <> None then (
                    report := { !report with relinked = !report.relinked + 1 };
                    record_event db ~kind:"relinked" ~book_id:(Some row.book_id)
                      (`Assoc [ ("from", `String row.path); ("to", `String f.rel_path) ]))
                  else (
                    report := { !report with moved = !report.moved + 1 };
                    record_event db ~kind:"moved" ~book_id:(Some row.book_id)
                      (`Assoc [ ("from", `String row.path); ("to", `String f.rel_path) ]))
              | None -> (
                  match matching_sha with
                  | row :: _ ->
                      (* DUPLICATE copy of an existing file still present on disk *)
                      record_book_cols row.book_id f.collections;
                      let* new_id =
                        ok
                          (C.find Q.insert_file
                             ( (row.book_id, f.rel_path, "epub"),
                               (f.size, sha, Some f.mtime),
                               (row.epub_uid, row.file_metadata) ))
                      in
                      claimed := IntSet.add new_id !claimed;
                      register_file
                        {
                          id = new_id;
                          book_id = row.book_id;
                          path = f.rel_path;
                          size = f.size;
                          mtime = Some f.mtime;
                          sha256 = sha;
                          missing_since = None;
                          epub_uid = row.epub_uid;
                          file_metadata = row.file_metadata;
                        };
                      report := { !report with duplicates = !report.duplicates + 1 };
                      Lwt.return_unit
                  | [] ->
                      (* Unknown hash: parse EPUB and check epub_uid against missing files *)
                      let bytes = read_file_bytes f.abs_path in
                      (match Epub.read_with_cover bytes with
                      | Error e ->
                          report :=
                            {
                              !report with
                              errors = (f.rel_path, Epub.error_to_string e) :: !report.errors;
                            };
                          Lwt.return_unit
                      | Ok (meta, cover_bytes) ->
                          let new_snap = snapshot_of_epub meta in
                          let snap_json = snapshot_to_json new_snap in
                          let uid_matches =
                            match meta.uid with
                            | None -> []
                            | Some u ->
                                Option.value (Hashtbl.find_opt by_uid u) ~default:[]
                                |> List.filter (fun (r : db_file) ->
                                       (not (IntSet.mem r.id !claimed))
                                       && not (path_exists_on_disk r.path))
                          in
                          (match uid_matches with
                          | [ row ] ->
                              (* MOVED + EDITED (unambiguous single match by epub_uid) *)
                              claimed := IntSet.add row.id !claimed;
                              record_book_cols row.book_id f.collections;
                              let old_snap = Option.bind row.file_metadata snapshot_of_json in
                              let* diffs, replaced =
                                apply_file_changes db ~covers_dir ~book_id:row.book_id
                                  ~rel_path:f.rel_path ~old_snap ~new_snap
                                  ~cover_href:meta.cover_href ~cover_bytes
                              in
                              let* () =
                                ok
                                  (C.exec Q.update_file_content
                                     ( (f.rel_path, sha, f.size),
                                       (f.mtime, meta.uid, Some snap_json),
                                       row.id ))
                              in
                              report :=
                                {
                                  !report with
                                  moved = !report.moved + 1;
                                  changed = !report.changed + (if diffs <> [] then 1 else 0);
                                };
                              let diffs_json =
                                `List
                                  (List.map
                                     (fun (k, old_v, new_v) ->
                                       `Assoc [ ("field", `String k); ("old", old_v); ("new", new_v) ])
                                     diffs)
                              in
                              record_event db ~kind:"changed" ~book_id:(Some row.book_id)
                                (`Assoc
                                   [
                                     ("from", `String row.path);
                                     ("to", `String f.rel_path);
                                     ("diffs", diffs_json);
                                     ( "replaced_overrides",
                                       `List (List.map (fun s -> `String s) replaced) );
                                   ])
                          | _ ->
                              (* NEW BOOK *)
                              let title = Option.value meta.title ~default:(stem_of f.rel_path) in
                              let* book_id =
                                ok
                                  (C.find Q.insert_book
                                     ( (title, sort_title_of title, meta.description),
                                       (meta.publisher, meta.published, meta.language, meta.isbn),
                                       (meta.series, new_snap.series_index, new_snap.series_index_end)
                                     ))
                              in
                              let* () = set_authors db ~book_id meta.authors in
                              let* () =
                                match cover_bytes with
                                | Some cb ->
                                    let rel =
                                      save_cover ~covers_dir ~book_id ~cover_href:meta.cover_href cb
                                    in
                                    ok (C.exec Q.set_book_cover (Some rel, book_id))
                                | None -> Lwt.return_unit
                              in
                              let* file_id =
                                ok
                                  (C.find Q.insert_file
                                     ( (book_id, f.rel_path, "epub"),
                                       (f.size, sha, Some f.mtime),
                                       (meta.uid, Some snap_json) ))
                              in
                              claimed := IntSet.add file_id !claimed;
                              register_file
                                {
                                  id = file_id;
                                  book_id;
                                  path = f.rel_path;
                                  size = f.size;
                                  mtime = Some f.mtime;
                                  sha256 = sha;
                                  missing_since = None;
                                  epub_uid = meta.uid;
                                  file_metadata = Some snap_json;
                                };
                              record_book_cols book_id f.collections;
                              report := { !report with added = !report.added + 1 };
                              record_event db ~kind:"added" ~book_id:(Some book_id)
                                (`Assoc [ ("path", `String f.rel_path); ("title", `String title) ])))))
      in
      let* () = Lwt_list.iter_s process_file walked.files in

      (* Mark vanished files in scope as missing *)
      let* () =
        Lwt_list.iter_s
          (fun (row : db_file) ->
            if
              scope_matches ~folder row.path
              && (not (IntSet.mem row.id !claimed))
              && row.missing_since = None
            then (
              report := { !report with missing = !report.missing + 1 };
              let* () = ok (C.exec Q.mark_missing row.id) in
              record_event db ~kind:"missing" ~book_id:(Some row.book_id)
                (`Assoc [ ("path", `String row.path) ]))
            else Lwt.return_unit)
          db_files
      in

      (* Reconcile 'folder' collections *)
      let* () =
        let entries = Hashtbl.to_seq book_collections |> List.of_seq in
        Lwt_list.iter_s
          (fun (book_id, cols) ->
            let* () =
              if folder = "" then ok (C.exec Q.delete_folder_collections_for_book book_id)
              else Lwt.return_unit
            in
            Lwt_list.iter_s
              (fun col_name ->
                let* () = ok (C.exec Q.upsert_collection (col_name, "folder")) in
                let* col_id = ok (C.find Q.find_collection (col_name, "folder")) in
                ok (C.exec Q.insert_book_collection (book_id, col_id)))
              (StringSet.elements cols))
          entries
      in
      let* () =
        if folder = "" then ok (C.exec Q.prune_empty_folder_collections ())
        else Lwt.return_unit
      in

      let* () = ok (C.exec Q.upsert_scan_state folder) in
      let* () = ok (C.commit ()) in
      let r = !report in
      Lwt.return { r with errors = List.rev r.errors })
    (fun exn ->
      let* _ = C.rollback () in
      Lwt.fail exn)

let get_genres_dir (module C : Caqti_lwt.CONNECTION) =
  let+ v = ok (C.find_opt Q.get_setting "genres_dir") in
  match v with
  | None -> ""
  | Some s -> ( try normalise_folder (String.trim s) with Invalid_argument _ -> "")

let scan db ~library_dir ~covers_dir ?(folder = "") () =
  let* genres_dir = get_genres_dir db in
  let walked = walk ~library_dir ~genres_dir ~folder () in
  reconcile db ~library_dir ~covers_dir ~folder walked

(* Staleness & single-flight coordinator ---------------------------------- *)

let ancestors_of folder =
  let folder = normalise_folder folder in
  if folder = "" then [ "" ]
  else
    let parts = String.split_on_char '/' folder in
    let rec go acc cur = function
      | [] -> acc
      | p :: rest ->
          let next = if cur = "" then p else cur ^ "/" ^ p in
          go (next :: acc) next rest
    in
    go [ "" ] "" parts

let is_stale db ~staleness_seconds ?(folder = "") () =
  let (module C : Caqti_lwt.CONNECTION) = db in
  let rec check = function
    | [] -> Lwt.return true
    | f :: rest -> (
        let* age = ok (C.find_opt Q.scan_age_seconds f) in
        match age with
        | Some secs when secs < staleness_seconds -> Lwt.return false
        | _ -> check rest)
  in
  check (ancestors_of folder)

module Coordinator = struct
  type state = Idle | Running of { folder : string; started_at : float }

  type t = {
    mutex : Lwt_mutex.t;
    mutable state : state;
    mutable active : (string * report option Lwt.t) option;
    mutable last_report : report option;
  }

  let create () =
    { mutex = Lwt_mutex.create (); state = Idle; active = None; last_report = None }

  let status t = (t.state, t.last_report)

  let run t ~with_db ~library_dir ~covers_dir ?(folder = "") ?(if_stale = false)
      ?(staleness_seconds = 120) () =
    let folder = normalise_folder folder in
    match t.active with
    | Some (active_folder, promise)
      when active_folder = "" || scope_matches ~folder:active_folder folder ->
        promise
    | _ ->
        Lwt_mutex.with_lock t.mutex (fun () ->
            let p =
              t.state <- Running { folder; started_at = Unix.gettimeofday () };
              Lwt.finalize
                (fun () ->
                  with_db (fun db ->
                      let* should_run =
                        if if_stale then is_stale db ~staleness_seconds ~folder ()
                        else Lwt.return true
                      in
                      if not should_run then Lwt.return None
                      else
                        let* r = scan db ~library_dir ~covers_dir ~folder () in
                        t.last_report <- Some r;
                        Lwt.return (Some r)))
                (fun () ->
                  t.state <- Idle;
                  t.active <- None;
                  Lwt.return_unit)
            in
            t.active <- Some (folder, p);
            p)
end
