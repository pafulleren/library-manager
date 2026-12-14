(* Tests for the naming-pattern engine (lib/naming.ml). *)

open Library_manager

let compile s =
  match Naming.parse s with
  | Ok p -> p
  | Error (pos, msg) -> Alcotest.failf "pattern %S invalid at %d: %s" s pos msg

let defaults_folder = Naming.compile_all Naming.default_folder_patterns
let defaults_file = Naming.compile_all Naming.default_file_patterns

let idx ?finish start = Some { Naming.start; finish }

let index_t =
  Alcotest.testable
    (fun fmt -> function
      | None -> Format.pp_print_string fmt "none"
      | Some i -> Format.pp_print_string fmt (Naming.index_to_string i))
    ( = )

let suggest ?(folder = defaults_folder) ?(file = defaults_file) ?title path =
  Naming.suggest ~folder_patterns:folder ~file_patterns:file ?title path

let check_suggestion name ?title ?folder ?file path ~series ~index ~part =
  match suggest ?folder ?file ?title path with
  | None ->
      if series <> None || index <> None then Alcotest.failf "%s: no suggestion" name
  | Some s ->
      Alcotest.(check (option string)) (name ^ ": series") series s.Naming.s_series;
      Alcotest.check index_t (name ^ ": index") index s.Naming.s_index;
      Alcotest.(check (option int)) (name ^ ": part") part s.Naming.s_part

let test_parse_errors () =
  let bad s expected_pos =
    match Naming.parse s with
    | Ok _ -> Alcotest.failf "%S should be invalid" s
    | Error (pos, _) -> Alcotest.(check int) (s ^ ": error position") expected_pos pos
  in
  bad "{index" 0;
  bad "{index} - {nope}" 10;
  bad "oops}" 4;
  bad "" 0;
  bad "{*} and more" 0;
  ignore (compile "{index}.{part}")

let test_index_parsing () =
  let check s expected =
    Alcotest.check index_t s expected (Naming.parse_index s)
  in
  check "3" (idx 3.);
  check "03" (idx 3.);
  check "2.5" (idx 2.5);
  check "1-3" (idx 1. ~finish:3.);
  check "1\xe2\x80\x933" (idx 1. ~finish:3.);
  check "01-03" (idx 1. ~finish:3.);
  check "1 to 3" (idx 1. ~finish:3.);
  check "1, 2 & 3" (idx 1. ~finish:3.);
  check "1+2" (idx 1. ~finish:2.);
  check "1 and 2" (idx 1. ~finish:2.);
  check "3-1" None;
  check "abc" None;
  check "1." None

let test_part_parsing () =
  let check s expected = Alcotest.(check (option int)) s expected (Naming.parse_part s) in
  check "1" (Some 1);
  check "II" (Some 2);
  check "iv" (Some 4);
  check "Two" (Some 2);
  check "x1" None

let test_defaults () =
  check_suggestion "your layout"
    "James S. A. Corey/The Expanse/03 - Abaddon's Gate.epub"
    ~series:(Some "The Expanse") ~index:(idx 3.) ~part:None;
  check_suggestion "dot style" "Author/Series/7. Title.epub"
    ~series:(Some "Series") ~index:(idx 7.) ~part:None;
  check_suggestion "hash style" "Author/Series/#12 Title.epub"
    ~series:(Some "Series") ~index:(idx 12.) ~part:None;
  check_suggestion "series in file name wins" "Author/Folder/Dune 2 - Messiah.epub"
    ~series:(Some "Dune") ~index:(idx 2.) ~part:None;
  check_suggestion "title (series #n)" "Author/x/Leviathan Wakes (The Expanse #1).epub"
    ~series:(Some "The Expanse") ~index:(idx 1.) ~part:None;
  check_suggestion "numbered series folder" "Author/02 - Series B/Title.epub"
    ~series:(Some "Series B") ~index:None ~part:None;
  check_suggestion "folder only, no number" "Author/Series/Some Title.epub"
    ~series:(Some "Series") ~index:None ~part:None;
  check_suggestion "too shallow: no series folder" "Author/Some Title.epub"
    ~series:None ~index:None ~part:None;
  check_suggestion "empty path does not crash" ""
    ~series:None ~index:None ~part:None;
  check_suggestion "root slash does not crash" "/"
    ~series:None ~index:None ~part:None;
  check_suggestion "underscores" "Author/Series/03_-_Title.epub"
    ~series:(Some "Series") ~index:(idx 3.) ~part:None;
  check_suggestion "padded hyphen is not an omnibus range"
    "Author/Series/Book 1 - 1984.epub"
    ~series:(Some "Series") ~index:(idx 1.) ~part:None;
  check_suggestion "Book 1 - 2nd Edition is not an omnibus"
    "Author/Series/Book 1 - 2nd Edition.epub"
    ~series:(Some "Series") ~index:(idx 1.) ~part:None

let test_omnibus () =
  check_suggestion "range" "Author/The Expanse/1-3 - Omnibus.epub"
    ~series:(Some "The Expanse") ~index:(idx 1. ~finish:3.) ~part:None;
  check_suggestion "list" "Author/Series/1, 2 & 3 - Collected.epub"
    ~series:(Some "Series") ~index:(idx 1. ~finish:3.) ~part:None

let test_parts () =
  check_suggestion "Act" "Author/Series/Volume 8 Act 1.epub"
    ~series:(Some "Series") ~index:(idx 8.) ~part:(Some 1);
  check_suggestion "Part" "Author/Series/Vol. 8 Part 2.epub"
    ~series:(Some "Series") ~index:(idx 8.) ~part:(Some 2);
  check_suggestion "Pt + roman" "Author/Series/08 Pt II.epub"
    ~series:(Some "Series") ~index:(idx 8.) ~part:(Some 2);
  check_suggestion "prefixed Pt + roman" "Author/Series/My Book 08 Pt II.epub"
    ~series:(Some "Series") ~index:(idx 8.) ~part:(Some 2);
  check_suggestion "prefixed Vol + Part" "Author/Series/My Series Vol. 8 Part 2.epub"
    ~series:(Some "Series") ~index:(idx 8.) ~part:(Some 2);
  check_suggestion "Vol does not match inside Revolution"
    "Author/Series/The Revolution 12 Part 2.epub"
    ~series:(Some "Series") ~index:None ~part:None;
  (* 8.1 is a decimal by default ... *)
  check_suggestion "8.1 is decimal by default" "Author/Series/8.1 - Title.epub"
    ~series:(Some "Series") ~index:(idx 8.1) ~part:None;
  (* ... unless the user adds {index}.{part}. *)
  let file = compile "{index}.{part} - {title}" :: defaults_file in
  check_suggestion "8.1 with a part pattern" ~file "Author/Series/8.1 - Title.epub"
    ~series:(Some "Series") ~index:(idx 8.) ~part:(Some 1)

let test_title_fallback () =
  check_suggestion "metadata title used when the file name doesn't match"
    ~title:"Volume 8 Act 1" "Author/Series/abc123.epub"
    ~series:(Some "Series") ~index:(idx 8.) ~part:(Some 1)

let test_custom_pattern_order () =
  let file = compile "{title} [{index}]" :: defaults_file in
  check_suggestion "custom pattern first" ~file "Author/Series/Title [4].epub"
    ~series:(Some "Series") ~index:(idx 4.) ~part:None;
  match suggest ~file "Author/Series/Title [4].epub" with
  | Some s -> Alcotest.(check (option string)) "reports the pattern" (Some "{title} [{index}]") s.Naming.pattern
  | None -> Alcotest.fail "no suggestion"

let test_long_names_are_fast () =
  (* A pathological name shouldn't make matching slow. *)
  let name = String.make 200 'a' ^ " - " ^ String.make 200 'b' in
  let t0 = Unix.gettimeofday () in
  for _ = 1 to 100 do
    ignore (Naming.first_match defaults_file name)
  done;
  let elapsed = Unix.gettimeofday () -. t0 in
  Alcotest.(check bool) (Printf.sprintf "100 matches in %.3fs" elapsed) true (elapsed < 1.0)

let tests =
  [
    Alcotest.test_case "invalid patterns" `Quick test_parse_errors;
    Alcotest.test_case "index values" `Quick test_index_parsing;
    Alcotest.test_case "part values" `Quick test_part_parsing;
    Alcotest.test_case "default patterns" `Quick test_defaults;
    Alcotest.test_case "multi-volume books" `Quick test_omnibus;
    Alcotest.test_case "multi-book volumes" `Quick test_parts;
    Alcotest.test_case "title fallback" `Quick test_title_fallback;
    Alcotest.test_case "custom pattern order" `Quick test_custom_pattern_order;
    Alcotest.test_case "long names stay fast" `Quick test_long_names_are_fast;
  ]
