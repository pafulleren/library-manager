(* EPUB metadata: reads META-INF/container.xml to find the OPF package
   document, then Dublin Core metadata, series info (Calibre and EPUB 3
   conventions), the package's unique identifier and the cover image.
   Pure: works on the file's bytes, never raises on bad input. *)

type author = { name : string; sort_name : string option }

type metadata = {
  title : string option;
  authors : author list;
  description : string option;
  publisher : string option;
  published : string option;
  language : string option;
  isbn : string option;
  uid : string option;  (* the package's unique identifier *)
  series : string option;
  series_index : Naming.index option;
  cover_href : string option;  (* path inside the zip *)
}

(* A tiny XML tree. Names are local names (namespace prefixes dropped). *)
type node = Element of string * (string * string) list * node list | Text of string

let local (_, name) = name

(* Lenient: unknown entities (e.g. &nbsp; from HTML descriptions) become a
   space rather than an error. *)
let parse_xml s =
  try
    let input =
      Xmlm.make_input ~strip:false
        ~entity:(fun e -> Some (if e = "nbsp" then " " else ""))
        (`String (0, s))
    in
    let rec children acc =
      match Xmlm.input input with
      | `El_start (name, attrs) ->
          let kids = children [] in
          children (Element (local name, List.map (fun (n, v) -> (local n, v)) attrs, kids) :: acc)
      | `El_end -> List.rev acc
      | `Data d -> children (Text d :: acc)
      | `Dtd _ -> children acc
    in
    (match Xmlm.input input with `Dtd _ -> () | _ -> ());
    match Xmlm.input input with
    | `El_start (name, attrs) ->
        let kids = children [] in
        Some (Element (local name, List.map (fun (n, v) -> (local n, v)) attrs, kids))
    | _ -> None
  with Xmlm.Error _ -> None

let rec text = function
  | Text t -> t
  | Element (_, _, kids) -> String.concat "" (List.map text kids)

let attr name attrs = List.assoc_opt name attrs

let rec find_all pred node =
  match node with
  | Text _ -> []
  | Element (_, _, kids) as e ->
      (if pred e then [ e ] else []) @ List.concat_map (find_all pred) kids

let named n = function Element (m, _, _) -> m = n | Text _ -> false

let first_named n node = match find_all (named n) node with x :: _ -> Some x | [] -> None

let clean s =
  let s = String.trim s in
  (* collapse whitespace *)
  let b = Buffer.create (String.length s) in
  let prev_space = ref false in
  String.iter
    (fun c ->
      if c = ' ' || c = '\n' || c = '\t' || c = '\r' then (
        if not !prev_space then Buffer.add_char b ' ';
        prev_space := true)
      else (
        Buffer.add_char b c;
        prev_space := false))
    s;
  let s = Buffer.contents b in
  if s = "" then None else Some s

(* Descriptions are often HTML (escaped inside the OPF). Keep text only. *)
let strip_html s =
  let b = Buffer.create (String.length s) in
  let in_tag = ref false in
  String.iter
    (fun c ->
      match c with
      | '<' -> in_tag := true
      | '>' when !in_tag ->
          in_tag := false;
          Buffer.add_char b ' '
      | c -> if not !in_tag then Buffer.add_char b c)
    s;
  let decode s =
    List.fold_left
      (fun s (e, r) -> Str.global_replace (Str.regexp_string e) r s)
      s
      [ ("&lt;", "<"); ("&gt;", ">"); ("&quot;", "\""); ("&#39;", "'"); ("&nbsp;", " "); ("&amp;", "&") ]
  in
  decode (Buffer.contents b)

(* "urn:isbn:978-0-..." / "ISBN-13: 978-..." / "0-316-12908-X" -> digits (and trailing X for ISBN-10) *)
let isbn_of s =
  let s = String.lowercase_ascii (String.trim s) in
  let strip_prefix prefixes s =
    match List.find_opt (fun p -> String.starts_with ~prefix:p s) prefixes with
    | Some p -> String.sub s (String.length p) (String.length s - String.length p)
    | None -> s
  in
  let s = strip_prefix [ "urn:isbn:"; "isbn-13:"; "isbn-10:"; "isbn13:"; "isbn10:"; "isbn:"; "isbn " ] s in
  let is_digit c = c >= '0' && c <= '9' in
  let chars =
    String.to_seq s |> Seq.filter (fun c -> is_digit c || c = 'x') |> String.of_seq
  in
  let n = String.length chars in
  if
    n = 13
    && String.for_all is_digit chars
    && (String.starts_with ~prefix:"978" chars || String.starts_with ~prefix:"979" chars)
  then Some chars
  else if n = 10 && String.for_all is_digit (String.sub chars 0 9) then
    Some (String.uppercase_ascii chars)
  else None

(* Resolve an href relative to the OPF's directory, with %-decoding. *)
let resolve ~base href =
  let href = Uri.pct_decode href in
  let href = match String.index_opt href '#' with Some i -> String.sub href 0 i | None -> href in
  let segments = String.split_on_char '/' (if base = "" then href else base ^ "/" ^ href) in
  let rec norm acc = function
    | [] -> List.rev acc
    | ("" | ".") :: rest -> norm acc rest
    | ".." :: rest -> norm (match acc with _ :: a -> a | [] -> []) rest
    | s :: rest -> norm (s :: acc) rest
  in
  String.concat "/" (norm [] segments)

let read_member zip path =
  match Zipc.find path zip with
  | Some m -> (
      match Zipc.Member.kind m with
      | Zipc.Member.File f -> (match Zipc.File.to_binary_string f with Ok s -> Some s | Error _ -> None)
      | Zipc.Member.Dir -> None)
  | None -> None

let parse_opf ~opf_dir opf =
  let metadata_el = first_named "metadata" opf in
  let meta_nodes = match metadata_el with Some m -> find_all (named "meta") m | None -> [] in
  let dc name =
    match metadata_el with
    | Some m -> find_all (named name) m
    | None -> []
  in
  let first_text name = List.find_map (fun n -> clean (text n)) (dc name) in
  (* EPUB 3 refinements: <meta refines="#id" property="file-as">Sort</meta> *)
  let refinement id property =
    List.find_map
      (function
        | Element (_, attrs, _) as n
          when attr "refines" attrs = Some ("#" ^ id) && attr "property" attrs = Some property ->
            clean (text n)
        | _ -> None)
      meta_nodes
  in
  let named_meta name =
    List.find_map
      (function
        | Element (_, attrs, _) when attr "name" attrs = Some name ->
            Option.bind (attr "content" attrs) clean
        | _ -> None)
      meta_nodes
  in
  let authors =
    dc "creator"
    |> List.filter (function
         | Element (_, attrs, _) as n ->
             let role =
               match attr "role" attrs with
               | Some r -> Some r
               | None -> Option.bind (attr "id" attrs) (fun id -> refinement id "role")
             in
             ignore n;
             role = None || role = Some "aut"
         | Text _ -> false)
    |> List.filter_map (function
         | Element (_, attrs, _) as n -> (
             match clean (text n) with
             | None -> None
             | Some name ->
                 let sort_name =
                   match attr "file-as" attrs with
                   | Some s -> clean s
                   | None -> Option.bind (attr "id" attrs) (fun id -> refinement id "file-as")
                 in
                 Some { name; sort_name })
         | Text _ -> None)
  in
  let package_attrs = match opf with Element (_, a, _) -> a | Text _ -> [] in
  let identifiers =
    List.filter_map
      (function
        | Element (_, attrs, _) as n -> Option.map (fun v -> (attrs, v)) (clean (text n))
        | Text _ -> None)
      (dc "identifier")
  in
  let uid =
    match attr "unique-identifier" package_attrs with
    | Some id -> List.find_map (fun (attrs, v) -> if attr "id" attrs = Some id then Some v else None) identifiers
    | None -> None
  in
  let isbn =
    let scheme_isbn =
      List.find_map
        (fun (attrs, v) ->
          match attr "scheme" attrs with
          | Some s when String.lowercase_ascii s = "isbn" -> isbn_of v
          | _ -> None)
        identifiers
    in
    match scheme_isbn with
    | Some i -> Some i
    | None ->
        List.find_map
          (fun (_, v) ->
            if String.starts_with ~prefix:"urn:isbn:" (String.lowercase_ascii v) then isbn_of v
            else None)
          identifiers
  in
  (* Series: Calibre's <meta name="calibre:series">, then EPUB 3
     belongs-to-collection (with collection-type "series" or unspecified). *)
  let series, series_index =
    match named_meta "calibre:series" with
    | Some s ->
        (Some s, Option.bind (named_meta "calibre:series_index") Naming.parse_index)
    | None -> (
        let collection =
          List.find_map
            (function
              | Element (_, attrs, _) as n when attr "property" attrs = Some "belongs-to-collection" -> (
                  let id = attr "id" attrs in
                  let ctype = Option.bind id (fun id -> refinement id "collection-type") in
                  match ctype with
                  | Some t when t <> "series" -> None
                  | _ -> Option.map (fun name -> (name, id)) (clean (text n)))
              | _ -> None)
            meta_nodes
        in
        match collection with
        | Some (name, id) ->
            ( Some name,
              Option.bind (Option.bind id (fun id -> refinement id "group-position")) Naming.parse_index )
        | None -> (None, None))
  in
  (* Cover: EPUB 3 properties="cover-image", EPUB 2 <meta name="cover">, then
     a manifest item that looks like a cover. *)
  let manifest_items =
    match first_named "manifest" opf with
    | Some m -> find_all (named "item") m |> List.filter_map (function Element (_, a, _) -> Some a | Text _ -> None)
    | None -> []
  in
  let is_image a = match attr "media-type" a with Some t -> String.starts_with ~prefix:"image/" t | None -> false in
  let href_of a = Option.map (resolve ~base:opf_dir) (attr "href" a) in
  let cover_href =
    let by_property =
      List.find_opt
        (fun a ->
          match attr "properties" a with
          | Some p -> List.mem "cover-image" (String.split_on_char ' ' p)
          | None -> false)
        manifest_items
    in
    let by_meta =
      Option.bind (named_meta "cover") (fun id ->
          List.find_opt (fun a -> attr "id" a = Some id && is_image a) manifest_items)
    in
    let by_name =
      List.find_opt
        (fun a ->
          is_image a
          && (match attr "id" a with
              | Some id -> let id = String.lowercase_ascii id in id = "cover" || id = "cover-image" || id = "coverimage"
              | None -> false))
        manifest_items
    in
    match by_property with
    | Some a -> href_of a
    | None -> (
        match by_meta with Some a -> href_of a | None -> Option.bind by_name href_of)
  in
  {
    title = first_text "title";
    authors;
    description = Option.bind (first_text "description") (fun d -> clean (strip_html d));
    publisher = first_text "publisher";
    published = first_text "date";
    language = first_text "language";
    isbn;
    uid;
    series;
    series_index;
    cover_href;
  }

type error = Not_a_zip | No_container | No_package | Bad_package

let error_to_string = function
  | Not_a_zip -> "not a valid zip/EPUB file"
  | No_container -> "META-INF/container.xml is missing"
  | No_package -> "the package document (OPF) is missing"
  | Bad_package -> "the package document (OPF) can't be parsed"

let read_from_zip zip =
  let rootfile =
    Option.bind (read_member zip "META-INF/container.xml") (fun c ->
        Option.bind (parse_xml c) (fun doc ->
            List.find_map
              (function
                | Element (_, attrs, _) -> attr "full-path" attrs
                | Text _ -> None)
              (find_all (named "rootfile") doc)))
  in
  match rootfile with
  | None -> Error No_container
  | Some path -> (
      match read_member zip path with
      | None -> Error No_package
      | Some opf_text -> (
          match parse_xml opf_text with
          | None -> Error Bad_package
          | Some opf ->
              let opf_dir = Filename.dirname path in
              let opf_dir = if opf_dir = "." then "" else opf_dir in
              Ok (parse_opf ~opf_dir opf)))

let read bytes =
  match Zipc.of_binary_string bytes with
  | Error _ -> Error Not_a_zip
  | Ok zip -> read_from_zip zip

(* Reads metadata and extracts the cover image in a single zip parse. *)
let read_with_cover bytes =
  match Zipc.of_binary_string bytes with
  | Error _ -> Error Not_a_zip
  | Ok zip -> (
      match read_from_zip zip with
      | Error e -> Error e
      | Ok m ->
          let cover_bytes = Option.bind m.cover_href (read_member zip) in
          Ok (m, cover_bytes))

(* The cover image bytes, if the EPUB has one. *)
let cover bytes (m : metadata) =
  match (m.cover_href, Zipc.of_binary_string bytes) with
  | Some href, Ok zip -> read_member zip href
  | _ -> None
