(* Tests for the EPUB metadata reader (lib/epub.ml), using EPUBs built in
   memory so no binary fixtures are needed. *)

open Library_manager

let make_zip members =
  let add zip (path, contents, deflate) =
    let file =
      if deflate then Zipc.File.deflate_of_binary_string contents
      else Zipc.File.stored_of_binary_string contents
    in
    match Result.bind file (fun f -> Zipc.Member.make ~path (Zipc.Member.File f)) with
    | Ok m -> Zipc.add m zip
    | Error e -> failwith e
  in
  match Zipc.to_binary_string (List.fold_left add Zipc.empty members) with
  | Ok s -> s
  | Error e -> failwith e

let container ?(opf = "OEBPS/content.opf") () =
  Printf.sprintf
    {|<?xml version="1.0"?>
<container version="1.0" xmlns="urn:oasis:names:tc:opendocument:xmlns:container">
  <rootfiles><rootfile full-path="%s" media-type="application/oebps-package+xml"/></rootfiles>
</container>|}
    opf

(* Builds an EPUB. [metadata] and [manifest] are raw XML fragments. *)
let make_epub ?(version = "3.0") ?(opf_path = "OEBPS/content.opf") ?(uid_id = "uid")
    ?(manifest = "") ?(extra = []) metadata =
  let opf =
    Printf.sprintf
      {|<?xml version="1.0" encoding="UTF-8"?>
<package xmlns="http://www.idpf.org/2007/opf" version="%s" unique-identifier="%s">
  <metadata xmlns:dc="http://purl.org/dc/elements/1.1/" xmlns:opf="http://www.idpf.org/2007/opf">
%s
  </metadata>
  <manifest>%s</manifest>
  <spine/>
</package>|}
      version uid_id metadata manifest
  in
  make_zip
    ([ ("mimetype", "application/epub+zip", false);
       ("META-INF/container.xml", container ~opf:opf_path (), true);
       (opf_path, opf, true) ]
    @ extra)

let read_ok bytes =
  match Epub.read bytes with
  | Ok m -> m
  | Error e -> Alcotest.failf "read failed: %s" (Epub.error_to_string e)

let test_epub3 () =
  let epub =
    make_epub
      ~manifest:
        {|<item id="c" href="images/cover%20art.jpg" media-type="image/jpeg" properties="cover-image"/>|}
      ~extra:[ ("OEBPS/images/cover art.jpg", "JPEGDATA", false) ]
      {|<dc:identifier id="uid">urn:uuid:1234-abcd</dc:identifier>
<dc:identifier>urn:isbn:978-0-316-12908-4</dc:identifier>
<dc:title>  Abaddon's
  Gate </dc:title>
<dc:creator id="a1">James S. A. Corey</dc:creator>
<meta refines="#a1" property="file-as">Corey, James S. A.</meta>
<meta refines="#a1" property="role" scheme="marc:relators">aut</meta>
<dc:creator id="ill">Some Illustrator</dc:creator>
<meta refines="#ill" property="role" scheme="marc:relators">ill</meta>
<dc:description>&lt;p&gt;The third &lt;b&gt;Expanse&lt;/b&gt; novel.&lt;/p&gt;</dc:description>
<dc:publisher>Orbit</dc:publisher>
<dc:date>2013-06-04</dc:date>
<dc:language>en</dc:language>
<meta property="belongs-to-collection" id="s1">The Expanse</meta>
<meta refines="#s1" property="collection-type">series</meta>
<meta refines="#s1" property="group-position">3</meta>|}
  in
  let m = read_ok epub in
  Alcotest.(check (option string)) "title (whitespace collapsed)" (Some "Abaddon's Gate") m.title;
  Alcotest.(check (list string)) "authors (illustrator excluded)" [ "James S. A. Corey" ]
    (List.map (fun (a : Epub.author) -> a.name) m.authors);
  Alcotest.(check (option string)) "sort name from refinement" (Some "Corey, James S. A.")
    (List.hd m.authors).sort_name;
  Alcotest.(check (option string)) "description without HTML" (Some "The third Expanse novel.") m.description;
  Alcotest.(check (option string)) "publisher" (Some "Orbit") m.publisher;
  Alcotest.(check (option string)) "date" (Some "2013-06-04") m.published;
  Alcotest.(check (option string)) "language" (Some "en") m.language;
  Alcotest.(check (option string)) "isbn" (Some "9780316129084") m.isbn;
  Alcotest.(check (option string)) "uid" (Some "urn:uuid:1234-abcd") m.uid;
  Alcotest.(check (option string)) "series" (Some "The Expanse") m.series;
  Alcotest.(check (option (float 0.))) "series index" (Some 3.)
    (Option.map (fun (i : Naming.index) -> i.start) m.series_index);
  Alcotest.(check (option string)) "cover href (decoded, resolved)" (Some "OEBPS/images/cover art.jpg") m.cover_href;
  Alcotest.(check (option string)) "cover bytes" (Some "JPEGDATA") (Epub.cover epub m);
  match Epub.read_with_cover epub with
  | Ok (m2, cover_bytes) ->
      Alcotest.(check (option string)) "read_with_cover title" m.title m2.title;
      Alcotest.(check (option string)) "read_with_cover bytes" (Some "JPEGDATA") cover_bytes
  | Error e -> Alcotest.failf "read_with_cover failed: %s" (Epub.error_to_string e)

let test_epub2_calibre () =
  let epub =
    make_epub ~version:"2.0" ~opf_path:"content.opf" ~uid_id:"calibre_id"
      ~manifest:{|<item id="cover-img" href="cover.png" media-type="image/png"/>|}
      ~extra:[ ("cover.png", "PNGDATA", false) ]
      {|<dc:identifier id="calibre_id" opf:scheme="calibre">abc-123</dc:identifier>
<dc:identifier opf:scheme="ISBN">0-316-12908-X</dc:identifier>
<dc:title>Omnibus</dc:title>
<dc:creator opf:role="aut" opf:file-as="Author, An">An Author</dc:creator>
<dc:creator opf:role="aut">Second Author</dc:creator>
<meta name="calibre:series" content="The Expanse"/>
<meta name="calibre:series_index" content="1-3"/>
<meta name="cover" content="cover-img"/>|}
  in
  let m = read_ok epub in
  Alcotest.(check (list string)) "two authors" [ "An Author"; "Second Author" ]
    (List.map (fun (a : Epub.author) -> a.name) m.authors);
  Alcotest.(check (option string)) "file-as attribute" (Some "Author, An") (List.hd m.authors).sort_name;
  Alcotest.(check (option string)) "isbn-10 via scheme" (Some "031612908X") m.isbn;
  Alcotest.(check (option string)) "uid" (Some "abc-123") m.uid;
  Alcotest.(check (option string)) "calibre series" (Some "The Expanse") m.series;
  Alcotest.(check (option string)) "range index" (Some "1\xe2\x80\x933")
    (Option.map Naming.index_to_string m.series_index);
  Alcotest.(check (option string)) "EPUB 2 cover meta" (Some "cover.png") m.cover_href

let test_minimal_and_no_cover () =
  let m = read_ok (make_epub {|<dc:title>Only a title</dc:title>|}) in
  Alcotest.(check (option string)) "title" (Some "Only a title") m.title;
  Alcotest.(check int) "no authors" 0 (List.length m.authors);
  Alcotest.(check (option string)) "no cover" None m.cover_href;
  Alcotest.(check (option string)) "no series" None m.series

let test_non_series_collection_ignored () =
  let m =
    read_ok
      (make_epub
         {|<dc:title>T</dc:title>
<meta property="belongs-to-collection" id="c1">Some Set</meta>
<meta refines="#c1" property="collection-type">set</meta>|})
  in
  Alcotest.(check (option string)) "collection-type=set is not a series" None m.series

let test_isbn_edge_cases () =
  let m_prefixed =
    read_ok
      (make_epub
         {|<dc:title>T</dc:title>
<dc:identifier opf:scheme="ISBN">ISBN-13: 978-0-316-12908-4</dc:identifier>|})
  in
  Alcotest.(check (option string)) "strips ISBN-13 prefix" (Some "9780316129084") m_prefixed.isbn;
  let m_bad_x =
    read_ok
      (make_epub
         {|<dc:title>T</dc:title>
<dc:identifier opf:scheme="ISBN">978031612908X</dc:identifier>|})
  in
  Alcotest.(check (option string)) "rejects X in ISBN-13" None m_bad_x.isbn;
  let m_mid_x =
    read_ok
      (make_epub
         {|<dc:title>T</dc:title>
<dc:identifier opf:scheme="ISBN">0316X29084</dc:identifier>|})
  in
  Alcotest.(check (option string)) "rejects X in middle of ISBN-10" None m_mid_x.isbn

let test_broken_files () =
  let err name bytes expected =
    match Epub.read bytes with
    | Ok _ -> Alcotest.failf "%s: expected an error" name
    | Error e -> Alcotest.(check string) name (Epub.error_to_string expected) (Epub.error_to_string e)
  in
  err "not a zip" "definitely not a zip" Epub.Not_a_zip;
  err "no container" (make_zip [ ("mimetype", "application/epub+zip", false) ]) Epub.No_container;
  err "missing opf"
    (make_zip [ ("META-INF/container.xml", container (), false) ])
    Epub.No_package;
  err "malformed opf"
    (make_zip
       [ ("META-INF/container.xml", container (), false);
         ("OEBPS/content.opf", "<package><metadata>", false) ])
    Epub.Bad_package

let tests =
  [
    Alcotest.test_case "EPUB 3 metadata" `Quick test_epub3;
    Alcotest.test_case "EPUB 2 / Calibre metadata" `Quick test_epub2_calibre;
    Alcotest.test_case "minimal EPUB" `Quick test_minimal_and_no_cover;
    Alcotest.test_case "non-series collections" `Quick test_non_series_collection_ignored;
    Alcotest.test_case "ISBN edge cases" `Quick test_isbn_edge_cases;
    Alcotest.test_case "broken files" `Quick test_broken_files;
  ]
