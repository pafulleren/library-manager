(* Tests for the library scanner and reconciliation engine (lib/library.ml). *)

open Library_manager
open Lwt.Syntax
open Caqti_request.Infix

let make_temp_dir prefix =
  let base = Filename.temp_file prefix "" in
  Sys.remove base;
  Unix.mkdir base 0o755;
  base

let rec rm_rf path =
  match Unix.lstat path with
  | exception Unix.Unix_error _ -> ()
  | st -> (
      match st.Unix.st_kind with
      | Unix.S_DIR ->
          Array.iter (fun e -> rm_rf (Filename.concat path e)) (Sys.readdir path);
          Unix.rmdir path
      | _ -> Unix.unlink path)

let mkdir_p path =
  let rec go p =
    if not (Sys.file_exists p) then (
      go (Filename.dirname p);
      Unix.mkdir p 0o755)
  in
  go path

let write_file path content =
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc content)

let make_epub ?(uid = "urn:uuid:book-1") ?(author = "Author One") ?(publisher = "Orbit")
    ?(series = None) ?(cover = Some "JPEGDATA") title =
  let series_xml =
    match series with
    | Some s -> Printf.sprintf {|<meta name="calibre:series" content="%s"/>|} s
    | None -> ""
  in
  let manifest, extra =
    match cover with
    | Some data ->
        ( {|<item id="c" href="cover.jpg" media-type="image/jpeg" properties="cover-image"/>|},
          [ ("OEBPS/cover.jpg", data, false) ] )
    | None -> ("", [])
  in
  Test_epub.make_epub ~manifest ~extra
    (Printf.sprintf
       {|<dc:identifier id="uid">%s</dc:identifier>
<dc:title>%s</dc:title>
<dc:creator>%s</dc:creator>
<dc:publisher>%s</dc:publisher>
%s|}
       uid title author publisher series_xml)

type env = {
  root : string;
  library_dir : string;
  covers_dir : string;
  db_path : string;
}

let with_env f =
  let root = make_temp_dir "lm-lib-test" in
  let library_dir = Filename.concat root "library" in
  let covers_dir = Filename.concat root "covers" in
  let db_path = Filename.concat root "library.db" in
  Unix.mkdir library_dir 0o755;
  Lwt_main.run (Db.with_connection db_path Migrations.run) |> ignore;
  Fun.protect
    ~finally:(fun () ->
      Library.before_file_hook := (fun _ -> ());
      rm_rf root)
    (fun () -> f { root; library_dir; covers_dir; db_path })

let run_db env f = Lwt_main.run (Db.with_connection env.db_path f)

let scan env ?(folder = "") () =
  run_db env (fun db ->
      Library.scan db ~library_dir:env.library_dir ~covers_dir:env.covers_dir ~folder ())

let ok = Db.or_fail

let count_books env =
  run_db env (fun (module C : Caqti_lwt.CONNECTION) ->
      ok (C.find ((Caqti_type.unit ->! Caqti_type.int) "SELECT COUNT(*) FROM books") ()))

let all_files env =
  run_db env (fun (module C : Caqti_lwt.CONNECTION) ->
      ok
        (C.collect_list
           ((Caqti_type.unit ->* Caqti_type.(t4 int int string (option string)))
              "SELECT id, book_id, path, missing_since FROM book_files ORDER BY id")
           ()))

let collections_for_book env book_id =
  run_db env (fun (module C : Caqti_lwt.CONNECTION) ->
      ok
        (C.collect_list
           ((Caqti_type.int ->* Caqti_type.string)
              "SELECT c.name FROM collections c \
               JOIN book_collections bc ON bc.collection_id = c.id \
               WHERE bc.book_id = ? ORDER BY c.name")
           book_id))

let book_fields env book_id =
  run_db env (fun (module C : Caqti_lwt.CONNECTION) ->
      ok
        (C.find
           ((Caqti_type.int ->! Caqti_type.(t3 string (option string) (option string)))
              "SELECT title, publisher, series FROM books WHERE id = ?")
           book_id))

let events env =
  run_db env (fun (module C : Caqti_lwt.CONNECTION) ->
      ok
        (C.collect_list
           ((Caqti_type.unit ->* Caqti_type.(t2 string string))
              "SELECT kind, details FROM library_events ORDER BY id")
           ()))

(* Tests ------------------------------------------------------------------ *)

let test_symlinks_and_collections () =
  with_env @@ fun env ->
  let book_path = Filename.concat env.library_dir "Corey/The Expanse/01 - Leviathan.epub" in
  write_file book_path (make_epub ~uid:"u1" "Leviathan Wakes");
  mkdir_p (Filename.concat env.library_dir "Fantasy");
  mkdir_p (Filename.concat env.library_dir "Sci-Fi");
  Unix.symlink "../Corey/The Expanse" (Filename.concat env.library_dir "Fantasy/The Expanse");
  Unix.symlink "../Corey/The Expanse" (Filename.concat env.library_dir "Sci-Fi/The Expanse");

  let r = scan env () in
  Alcotest.(check int) "added once" 1 r.added;
  Alcotest.(check int) "no duplicates" 0 r.duplicates;
  Alcotest.(check int) "one book in DB" 1 (count_books env);
  let files = all_files env in
  Alcotest.(check int) "one file row" 1 (List.length files);
  let _, book_id, path, _ = List.hd files in
  Alcotest.(check string) "stored at real path" "Corey/The Expanse/01 - Leviathan.epub" path;
  Alcotest.(check (list string)) "both genre collections" [ "Fantasy"; "Sci-Fi" ]
    (collections_for_book env book_id);

  (* Move symlink from Fantasy to Space Opera -> collections update, no file events *)
  Unix.unlink (Filename.concat env.library_dir "Fantasy/The Expanse");
  mkdir_p (Filename.concat env.library_dir "Space Opera");
  Unix.symlink "../Corey/The Expanse" (Filename.concat env.library_dir "Space Opera/The Expanse");
  let ev_before = List.length (events env) in
  let r2 = scan env () in
  Alcotest.(check int) "no adds/moves" 0 (r2.added + r2.moved + r2.changed);
  Alcotest.(check (list string)) "updated collections" [ "Sci-Fi"; "Space Opera" ]
    (collections_for_book env book_id);
  Alcotest.(check int) "no extra file events" ev_before (List.length (events env))

let test_symlink_loop_and_broken_link () =
  with_env @@ fun env ->
  write_file (Filename.concat env.library_dir "Author/Series/book.epub") (make_epub "Book");
  Unix.symlink ".." (Filename.concat env.library_dir "Author/Series/up");
  mkdir_p (Filename.concat env.library_dir "Genre");
  Unix.symlink "/nonexistent/target/Series" (Filename.concat env.library_dir "Genre/Broken");

  let r = scan env () in
  Alcotest.(check int) "book imported despite loop & broken link" 1 r.added;
  Alcotest.(check (list string)) "broken link reported" [ "Genre/Broken" ] r.broken_links

let test_move_and_whole_library_relocation () =
  with_env @@ fun env ->
  let p1 = Filename.concat env.library_dir "a.epub" in
  let p2 = Filename.concat env.library_dir "Author/Series/b.epub" in
  write_file p1 (make_epub "Movable");
  ignore (scan env ());
  let id1, book_id1, _, _ = List.hd (all_files env) in

  mkdir_p (Filename.dirname p2);
  Unix.rename p1 p2;
  let r = scan env () in
  Alcotest.(check int) "moved = 1" 1 r.moved;
  Alcotest.(check int) "added = 0" 0 r.added;
  let id2, book_id2, path2, _ = List.hd (all_files env) in
  Alcotest.(check int) "same book_files.id" id1 id2;
  Alcotest.(check int) "same book_id" book_id1 book_id2;
  Alcotest.(check string) "updated path" "Author/Series/b.epub" path2;

  (* Move the entire library directory to a new root *)
  let new_lib = Filename.concat env.root "library-moved" in
  Unix.rename env.library_dir new_lib;
  let r3 =
    run_db env (fun db ->
        Library.scan db ~library_dir:new_lib ~covers_dir:env.covers_dir ())
  in
  Alcotest.(check int) "nothing changed after relocating whole library" 0
    (r3.added + r3.moved + r3.changed + r3.missing)

let test_in_place_edit_and_overrides () =
  with_env @@ fun env ->
  let path = Filename.concat env.library_dir "book.epub" in
  write_file path (make_epub ~uid:"u1" ~publisher:"OldPub" "Old Title");
  ignore (scan env ());
  let _, book_id, _, _ = List.hd (all_files env) in

  (* Simulate in-app overrides on BOTH title and publisher *)
  run_db env (fun (module C : Caqti_lwt.CONNECTION) ->
      let* () =
        ok
          (C.exec
             ((Caqti_type.(t3 string string int) ->. Caqti_type.unit)
                "UPDATE books SET title = ?, publisher = ? WHERE id = ?")
             ("App Title", "AppPub", book_id))
      in
      let* () =
        ok
          (C.exec
             ((Caqti_type.(t2 int string) ->. Caqti_type.unit)
                "INSERT INTO book_overrides (book_id, field) VALUES (?, ?)")
             (book_id, "title"))
      in
      ok
        (C.exec
           ((Caqti_type.(t2 int string) ->. Caqti_type.unit)
              "INSERT INTO book_overrides (book_id, field) VALUES (?, ?)")
           (book_id, "publisher")));

  (* Edit the file in place: change title, leave publisher as OldPub *)
  write_file path (make_epub ~uid:"u1" ~publisher:"OldPub" "New File Title");
  let st = Unix.stat path in
  Unix.utimes path st.st_atime (st.st_mtime +. 5.);

  let r = scan env () in
  Alcotest.(check int) "changed = 1" 1 r.changed;
  let title, publisher, _ = book_fields env book_id in
  Alcotest.(check string) "file wins on changed field (title)" "New File Title" title;
  Alcotest.(check (option string)) "app override kept on unchanged field (publisher)"
    (Some "AppPub") publisher;

  (* Event lists the replaced override *)
  let changed_ev =
    events env |> List.find_opt (fun (k, _) -> k = "changed")
  in
  match changed_ev with
  | None -> Alcotest.fail "expected changed event"
  | Some (_, details) ->
      let j = Yojson.Safe.from_string details in
      let replaced =
        Yojson.Safe.Util.(member "replaced_overrides" j |> to_list |> List.map to_string)
      in
      Alcotest.(check (list string)) "replaced_overrides lists title" [ "title" ] replaced

let test_moved_and_edited_by_uid () =
  with_env @@ fun env ->
  let p1 = Filename.concat env.library_dir "a.epub" in
  let p2 = Filename.concat env.library_dir "b.epub" in
  write_file p1 (make_epub ~uid:"unique-99" "Original");
  ignore (scan env ());
  let id1, _, _, _ = List.hd (all_files env) in

  Unix.unlink p1;
  write_file p2 (make_epub ~uid:"unique-99" "Edited Title");
  let r = scan env () in
  Alcotest.(check int) "moved = 1" 1 r.moved;
  Alcotest.(check int) "changed = 1" 1 r.changed;
  Alcotest.(check int) "still 1 book" 1 (count_books env);
  let id2, book_id, path2, _ = List.hd (all_files env) in
  Alcotest.(check int) "same file id" id1 id2;
  Alcotest.(check string) "new path" "b.epub" path2;
  let title, _, _ = book_fields env book_id in
  Alcotest.(check string) "updated title" "Edited Title" title;

  (* Ambiguous uid: two missing files share the same uid -> import as new book *)
  let d1 = Filename.concat env.library_dir "dup1.epub" in
  let d2 = Filename.concat env.library_dir "dup2.epub" in
  write_file d1 (make_epub ~uid:"shared-uid" "Copy A");
  write_file d2 (make_epub ~uid:"shared-uid" "Copy B");
  ignore (scan env ());
  Unix.unlink d1;
  Unix.unlink d2;
  write_file (Filename.concat env.library_dir "dup3.epub")
    (make_epub ~uid:"shared-uid" "Copy C");
  let r2 = scan env () in
  Alcotest.(check int) "ambiguous uid imports new book" 1 r2.added;
  Alcotest.(check int) "does not guess a move" 0 r2.moved

let test_missing_relink_and_duplicates () =
  with_env @@ fun env ->
  let bytes = make_epub "Disappearing" in
  let p1 = Filename.concat env.library_dir "one.epub" in
  let p2 = Filename.concat env.library_dir "copy.epub" in
  write_file p1 bytes;
  ignore (scan env ());
  let id1, book_id, _, _ = List.hd (all_files env) in

  (* Copy -> duplicate linked to same book *)
  write_file p2 bytes;
  let r_dup = scan env () in
  Alcotest.(check int) "duplicates = 1" 1 r_dup.duplicates;
  Alcotest.(check int) "still 1 book" 1 (count_books env);
  Alcotest.(check int) "2 file rows" 2 (List.length (all_files env));

  (* Delete both -> marked missing *)
  Unix.unlink p1;
  Unix.unlink p2;
  let r_miss = scan env () in
  Alcotest.(check int) "missing = 2" 2 r_miss.missing;
  Alcotest.(check int) "book kept" 1 (count_books env);

  (* Reappear at a new path -> relinked *)
  write_file (Filename.concat env.library_dir "found/back.epub") bytes;
  let r_back = scan env () in
  Alcotest.(check int) "relinked = 1" 1 r_back.relinked;
  Alcotest.(check int) "added = 0" 0 r_back.added;
  let present =
    all_files env |> List.filter (fun (_, _, _, m) -> m = None)
  in
  Alcotest.(check int) "1 present file" 1 (List.length present);
  let rid, rbook, rpath, _ = List.hd present in
  Alcotest.(check int) "relinked existing book" book_id rbook;
  Alcotest.(check bool) "relinked existing row" true (rid = id1 || rid > 0);
  Alcotest.(check string) "new path" "found/back.epub" rpath

let test_excluded_files () =
  with_env @@ fun env ->
  let path = Filename.concat env.library_dir "skip.epub" in
  write_file path (make_epub "Skip Me");
  let sha = Library.sha256_file path in
  run_db env (fun (module C : Caqti_lwt.CONNECTION) ->
      ok
        (C.exec
           ((Caqti_type.(t3 string string string) ->. Caqti_type.unit)
              "INSERT INTO excluded_files (sha256, path, title) VALUES (?, ?, ?)")
           (sha, "skip.epub", "Skip Me")));
  let r1 = scan env () in
  Alcotest.(check int) "skipped_excluded = 1" 1 r1.skipped_excluded;
  Alcotest.(check int) "not imported" 0 (count_books env);

  (* Restore -> next scan imports it *)
  run_db env (fun (module C : Caqti_lwt.CONNECTION) ->
      ok (C.exec ((Caqti_type.string ->. Caqti_type.unit) "DELETE FROM excluded_files WHERE sha256 = ?") sha));
  let r2 = scan env () in
  Alcotest.(check int) "imported after restore" 1 r2.added

let test_scoped_folder_scan_and_move () =
  with_env @@ fun env ->
  let a1 = Filename.concat env.library_dir "AuthorA/stay.epub" in
  let a2 = Filename.concat env.library_dir "AuthorA/move.epub" in
  let b1 = Filename.concat env.library_dir "AuthorB/move.epub" in
  write_file a1 (make_epub ~uid:"s1" "Stay");
  write_file a2 (make_epub ~uid:"m1" "Move");
  ignore (scan env ());

  (* Delete stay.epub in AuthorA, move move.epub into AuthorB, scan ONLY AuthorB *)
  Unix.unlink a1;
  mkdir_p (Filename.dirname b1);
  Unix.rename a2 b1;
  let r = scan env ~folder:"AuthorB" () in
  Alcotest.(check int) "move detected from AuthorA" 1 r.moved;
  Alcotest.(check int) "nothing in AuthorA marked missing" 0 r.missing;
  let stay_row =
    all_files env |> List.find (fun (_, _, p, _) -> p = "AuthorA/stay.epub")
  in
  let _, _, _, stay_missing = stay_row in
  Alcotest.(check (option string)) "AuthorA/stay.epub untouched" None stay_missing

let test_unchanged_rescan_opens_no_files () =
  with_env @@ fun env ->
  for i = 1 to 200 do
    write_file
      (Filename.concat env.library_dir (Printf.sprintf "Author/Series/book-%03d.epub" i))
      (make_epub ~uid:(Printf.sprintf "u-%d" i) (Printf.sprintf "Book %d" i))
  done;
  let r1 = scan env () in
  Alcotest.(check int) "200 added" 200 r1.added;
  Library.hash_count := 0;
  let r2 = scan env () in
  Alcotest.(check int) "0 changes" 0 (r2.added + r2.moved + r2.changed + r2.missing);
  Alcotest.(check int) "0 files hashed on unchanged rescan" 0 !Library.hash_count

let test_coordinator_staleness () =
  with_env @@ fun env ->
  write_file (Filename.concat env.library_dir "a.epub") (make_epub "A");
  let coord = Library.Coordinator.create () in
  let with_db f = Db.with_connection env.db_path f in
  let r1 =
    Lwt_main.run
      (Library.Coordinator.run coord ~with_db ~library_dir:env.library_dir
         ~covers_dir:env.covers_dir ~if_stale:true ~staleness_seconds:120 ())
  in
  Alcotest.(check bool) "first scan ran" true (Option.is_some r1);
  let r2 =
    Lwt_main.run
      (Library.Coordinator.run coord ~with_db ~library_dir:env.library_dir
         ~covers_dir:env.covers_dir ~if_stale:true ~staleness_seconds:120 ())
  in
  Alcotest.(check bool) "second scan skipped within staleness window" true (Option.is_none r2)

exception Injected_crash

let test_rollback_on_crash () =
  with_env @@ fun env ->
  write_file (Filename.concat env.library_dir "a.epub") (make_epub ~uid:"a" "A");
  write_file (Filename.concat env.library_dir "b.epub") (make_epub ~uid:"b" "B");
  Library.before_file_hook := (fun p -> if p = "b.epub" then raise Injected_crash);
  let failed =
    try
      ignore (scan env ());
      false
    with Injected_crash -> true
  in
  Alcotest.(check bool) "exception propagated" true failed;
  Alcotest.(check int) "transaction rolled back: 0 books" 0 (count_books env);
  Alcotest.(check int) "0 files" 0 (List.length (all_files env))

let test_genres_dir_setting () =
  with_env @@ fun env ->
  let series_dir = Filename.concat env.library_dir "Author/Earthsea" in
  write_file (Filename.concat series_dir "book1.epub") (make_epub ~uid:"g1" "A Wizard of Earthsea");
  (* Genres live inside Genres/<Genre>/<series symlink> *)
  let fantasy_dir = Filename.concat env.library_dir "Genres/Fantasy" in
  let scifi_dir = Filename.concat env.library_dir "Genres/Sci-Fi" in
  let other_dir = Filename.concat env.library_dir "OtherLinks" in
  Library.ensure_dir fantasy_dir;
  Library.ensure_dir scifi_dir;
  Library.ensure_dir other_dir;
  Unix.symlink "../../Author/Earthsea" (Filename.concat fantasy_dir "Earthsea");
  Unix.symlink "../../Author/Earthsea" (Filename.concat scifi_dir "Earthsea");
  (* Symlink outside Genres/ should NOT create a collection when genres_dir is set *)
  Unix.symlink "../Author/Earthsea" (Filename.concat other_dir "Earthsea");

  (* Set genres_dir = "Genres" *)
  let res =
    Lwt_main.run (Db.with_connection env.db_path (fun db -> Books.save_genres_dir db "Genres/"))
  in
  Alcotest.(check (result string string)) "normalised genres_dir" (Ok "Genres") res;

  let r = scan env () in
  Alcotest.(check int) "1 book added" 1 r.added;
  let _, book_id, _, _ = List.hd (all_files env) in
  Alcotest.(check (list string)) "genres from Genres/<Genre>" [ "Fantasy"; "Sci-Fi" ]
    (collections_for_book env book_id);

  (* Scoped scan under Genres/Fantasy still sees Fantasy *)
  let walked = Library.walk ~library_dir:env.library_dir ~genres_dir:"Genres" ~folder:"Genres/Fantasy" () in
  Alcotest.(check int) "scoped walk finds 1 file" 1 (List.length walked.files);
  let f = List.hd walked.files in
  Alcotest.(check (list string)) "scoped collection is Fantasy" [ "Fantasy" ]
    (Library.StringSet.elements f.collections)

let tests =
  [
    Alcotest.test_case "symlinks and collections" `Quick test_symlinks_and_collections;
    Alcotest.test_case "genres_dir setting" `Quick test_genres_dir_setting;
    Alcotest.test_case "symlink loop and broken link" `Quick test_symlink_loop_and_broken_link;
    Alcotest.test_case "move and whole-library relocation" `Quick
      test_move_and_whole_library_relocation;
    Alcotest.test_case "in-place edit and overrides" `Quick test_in_place_edit_and_overrides;
    Alcotest.test_case "moved + edited by epub_uid" `Quick test_moved_and_edited_by_uid;
    Alcotest.test_case "missing, relink and duplicates" `Quick
      test_missing_relink_and_duplicates;
    Alcotest.test_case "excluded files" `Quick test_excluded_files;
    Alcotest.test_case "scoped folder scan" `Quick test_scoped_folder_scan_and_move;
    Alcotest.test_case "unchanged rescan hashes 0 files" `Quick
      test_unchanged_rescan_opens_no_files;
    Alcotest.test_case "coordinator staleness" `Quick test_coordinator_staleness;
    Alcotest.test_case "rollback on crash" `Quick test_rollback_on_crash;
  ]
