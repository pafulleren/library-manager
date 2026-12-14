(* Naming patterns: simple templates that extract series information from
   folder and file names, e.g. "{index} - {title}" or "{*}Vol{*}{index} Act {part}{*}".

   Placeholders:
     {series} {title} {author}  any text (lazy)
     {index}                    a number, decimal, or range ("1-3", "1, 2 & 3")
     {part}                     a whole number, Roman numeral or number word
     {*}                        any text, ignored
   Everything else matches literally, ignoring case; a run of spaces matches
   any run of spaces/underscores (and also nothing next to punctuation is NOT
   allowed: spaces in a pattern require at least one separator).

   Matching is a small backtracking matcher over the template, not regular
   expressions, so user patterns can't blow up. Inputs are file/folder names
   (short), and each placeholder tries at most O(n) split points. *)

type field = Series | Title | Author | Index | Part | Wildcard

type token = Literal of string | Space | Field of field

type t = { source : string; tokens : token list }

type index = { start : float; finish : float option }
(* finish = Some e for multi-volume books (omnibus) covering start..e *)

type result = {
  series : string option;
  title : string option;
  author : string option;
  index : index option;
  part : int option;
}

let empty_result = { series = None; title = None; author = None; index = None; part = None }

(* Parsing ---------------------------------------------------------------- *)

let field_of_name = function
  | "series" -> Some Series
  | "title" -> Some Title
  | "author" -> Some Author
  | "index" -> Some Index
  | "part" -> Some Part
  | "*" -> Some Wildcard
  | _ -> None

(* Returns Error (position, message) for invalid templates. *)
let parse source =
  let n = String.length source in
  let buf = Buffer.create 16 in
  let tokens = ref [] in
  let flush () =
    if Buffer.length buf > 0 then (
      tokens := Literal (Buffer.contents buf) :: !tokens;
      Buffer.clear buf)
  in
  let rec go i =
    if i >= n then Ok ()
    else
      match source.[i] with
      | '{' -> (
          match String.index_from_opt source i '}' with
          | None -> Error (i, "Unclosed {")
          | Some j -> (
              let name = String.lowercase_ascii (String.sub source (i + 1) (j - i - 1)) in
              match field_of_name name with
              | None -> Error (i, Printf.sprintf "Unknown placeholder {%s}" name)
              | Some f ->
                  flush ();
                  tokens := Field f :: !tokens;
                  go (j + 1)))
      | '}' -> Error (i, "Unexpected }")
      | ' ' | '_' ->
          flush ();
          (match !tokens with Space :: _ -> () | _ -> tokens := Space :: !tokens);
          let rec skip k = if k < n && (source.[k] = ' ' || source.[k] = '_') then skip (k + 1) else k in
          go (skip i)
      | c ->
          Buffer.add_char buf (Char.lowercase_ascii c);
          go (i + 1)
  in
  match go 0 with
  | Error e -> Error e
  | Ok () ->
      flush ();
      let tokens = List.rev !tokens in
      if tokens = [] then Error (0, "Pattern is empty")
      else if
        not
          (List.exists
             (function Field (Series | Index | Part | Title) -> true | _ -> false)
             tokens)
      then Error (0, "Pattern needs at least one of {series}, {index}, {part}, {title}")
      else Ok { source; tokens }

(* Values ----------------------------------------------------------------- *)

let is_digit c = c >= '0' && c <= '9'

let number_words =
  [ ("one", 1); ("two", 2); ("three", 3); ("four", 4); ("five", 5); ("six", 6);
    ("seven", 7); ("eight", 8); ("nine", 9); ("ten", 10); ("eleven", 11); ("twelve", 12) ]

let roman s =
  let value = function
    | 'i' -> Some 1 | 'v' -> Some 5 | 'x' -> Some 10 | 'l' -> Some 50 | 'c' -> Some 100
    | _ -> None
  in
  let s = String.lowercase_ascii s in
  let n = String.length s in
  if n = 0 || n > 8 then None
  else
    let rec go i acc =
      if i >= n then Some acc
      else
        match value s.[i] with
        | None -> None
        | Some v ->
            let next = if i + 1 < n then value s.[i + 1] else None in
            (match next with
             | Some nv when nv > v -> go (i + 1) (acc - v)
             | _ -> go (i + 1) (acc + v))
    in
    match go 0 0 with Some v when v > 0 -> Some v | _ -> None

let parse_part s =
  let s = String.trim (String.lowercase_ascii s) in
  if s <> "" && String.for_all is_digit s then int_of_string_opt s
  else match List.assoc_opt s number_words with Some v -> Some v | None -> roman s

let parse_number s =
  let s = String.trim s in
  let ok =
    s <> "" && is_digit s.[0]
    && String.for_all (fun c -> is_digit c || c = '.') s
    && List.length (String.split_on_char '.' s) <= 2
    && s.[String.length s - 1] <> '.'
  in
  if ok then float_of_string_opt s else None

(* "3", "03", "2.5", "1-3", "1–3", "01-03", "1 to 3", "1, 2 & 3", "1+2", "1 and 2" *)
let parse_index s =
  let s = String.trim (String.lowercase_ascii s) in
  (* Normalise all separators to a single ',' *)
  let replace_all ~sub ~by s =
    let b = Buffer.create (String.length s) in
    let ls = String.length sub in
    let rec go i =
      if i >= String.length s then ()
      else if i + ls <= String.length s && String.sub s i ls = sub then (
        Buffer.add_string b by;
        go (i + ls))
      else (
        Buffer.add_char b s.[i];
        go (i + 1))
    in
    go 0;
    Buffer.contents b
  in
  (* An ASCII hyphen is only a range separator when not padded with spaces
     (so "Book 1 - 1984" isn't read as an omnibus 1–1984). *)
  let replace_unpadded_hyphen s =
    let n = String.length s in
    let b = Buffer.create n in
    for i = 0 to n - 1 do
      if
        s.[i] = '-'
        && (i = 0 || s.[i - 1] <> ' ')
        && (i = n - 1 || s.[i + 1] <> ' ')
      then Buffer.add_char b '~'
      else Buffer.add_char b s.[i]
    done;
    Buffer.contents b
  in
  let range_seps = [ "\xe2\x80\x93" (* – *); "\xe2\x80\x94" (* — *); " to " ] in
  let list_seps = [ " and "; "&"; "+"; "," ] in
  let as_range =
    List.fold_left (fun acc sep -> replace_all ~sub:sep ~by:"~" acc) s range_seps
    |> replace_unpadded_hyphen
  in
  match String.split_on_char '~' as_range with
  | [ a; b ] -> (
      match (parse_number a, parse_number b) with
      | Some a, Some b when b > a -> Some { start = a; finish = Some b }
      | _ -> None)
  | [ single ] -> (
      let as_list =
        List.fold_left (fun acc sep -> replace_all ~sub:sep ~by:"," acc) single list_seps
      in
      let parts =
        String.split_on_char ',' as_list |> List.map String.trim |> List.filter (( <> ) "")
      in
      match List.map parse_number parts with
      | [ Some v ] -> Some { start = v; finish = None }
      | values when List.length values >= 2 && List.for_all Option.is_some values ->
          let values = List.map Option.get values in
          let lo = List.fold_left min infinity values
          and hi = List.fold_left max neg_infinity values in
          if hi > lo then Some { start = lo; finish = Some hi } else None
      | _ -> None)
  | _ -> None

(* Matching --------------------------------------------------------------- *)

let is_sep c = c = ' ' || c = '_'

let starts_with_ci s i lit =
  let n = String.length lit in
  i + n <= String.length s
  && (let rec go k = k >= n || (Char.lowercase_ascii s.[i + k] = lit.[k] && go (k + 1)) in
      go 0)

(* Characters a {index} may span. *)
let index_char c =
  is_digit c || c = '.' || c = '-' || c = ',' || c = '&' || c = '+' || c = ' '
  || c = '\xe2' || c = '\x80' || c = '\x93' || c = '\x94'
  || c = 't' || c = 'o' || c = 'a' || c = 'n' || c = 'd' || c = 'T' || c = 'O'
  || c = 'A' || c = 'N' || c = 'D'

let has_letter s =
  String.exists (fun c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || Char.code c >= 128) s

let assign r f v =
  let text = String.trim v in
  match f with
  | Wildcard -> Some r
  (* A series name needs a letter: otherwise "1, 2 & 3 - X" would match
     "{series} {index} - {title}" with series = "1,". *)
  | Series -> if has_letter text then Some { r with series = Some text } else None
  | Title -> if text = "" then None else Some { r with title = Some text }
  | Author -> if text = "" then None else Some { r with author = Some text }
  | Index -> (
      match parse_index v with Some i -> Some { r with index = Some i } | None -> None)
  | Part -> (
      match parse_part v with Some p -> Some { r with part = Some p } | None -> None)

let match_name t name =
  let n = String.length name in
  let rec go tokens i r =
    match tokens with
    | [] -> if i = n then Some r else None
    | Literal lit :: rest ->
        if starts_with_ci name i lit then go rest (i + String.length lit) r else None
    | Space :: rest ->
        if i < n && is_sep name.[i] then
          let rec skip k = if k < n && is_sep name.[k] then skip (k + 1) else k in
          go rest (skip i) r
        else None
    | Field f :: rest ->
        (* Text fields try the shortest span first (lazy); numbers try the
           longest first, so "12" isn't read as "1" and "II" as "I". Each
           candidate end is pre-checked against the next token before any
           substring is built, which keeps long names cheap. *)
        let max_end =
          match f with
          | Index ->
              let rec scan k = if k < n && index_char name.[k] then scan (k + 1) else k in
              scan i
          | Part ->
              let rec scan k =
                if k < n && not (is_sep name.[k] || name.[k] = '.' || name.[k] = '-') then
                  scan (k + 1)
                else k
              in
              scan i
          | _ -> n
        in
        let min_len = match f with Wildcard -> 0 | _ -> 1 in
        let next_can_match e =
          match rest with
          | [] -> e = n
          | Literal lit :: _ -> starts_with_ci name e lit
          | Space :: _ -> e < n && is_sep name.[e]
          | Field _ :: _ -> true
        in
        let attempt e =
          if not (next_can_match e) then None
          else
            match assign r f (String.sub name i (e - i)) with
            | None -> None
            | Some r' -> go rest e r'
        in
        let lo = i + min_len in
        (match f with
         | Index | Part ->
             let rec down e = if e < lo then None else match attempt e with Some x -> Some x | None -> down (e - 1) in
             down max_end
         | _ ->
             let rec up e = if e > max_end then None else match attempt e with Some x -> Some x | None -> up (e + 1) in
             up lo)
  in
  go t.tokens 0 empty_result

(* Tries patterns in order; first match wins. *)
let first_match patterns name =
  List.find_map (fun p -> match_name p name) patterns

(* Defaults ---------------------------------------------------------------- *)

(* Most specific first: the catch-all {series} must come last. *)
let default_folder_patterns = [ "{index} - {series}"; "{series} ({*})"; "{series}" ]

let default_file_patterns =
  [
    "Vol{*}{index} Part {part}{*}";
    "{*} Vol{*}{index} Part {part}{*}";
    "Vol{*}{index} Act {part}{*}";
    "{*} Vol{*}{index} Act {part}{*}";
    "{index} Pt {part}{*}";
    "{*} {index} Pt {part}{*}";
    "Book {index}{*}";
    "{series} {index} - {title}";
    "{index} - {title}";
    "{index}. {title}";
    "#{index} {title}";
    "{title} ({series} #{index})";
  ]

let compile_all sources =
  List.filter_map (fun s -> match parse s with Ok p -> Some p | Error _ -> None) sources

(* Suggestion for a book at [rel_path] (relative to the library root), using
   folder patterns on the parent folder and file patterns on the file name,
   then on [title] (from the file's metadata) as a fallback. *)
type suggestion = {
  s_series : string option;
  s_index : index option;
  s_part : int option;
  pattern : string option;  (* which file pattern matched, for display *)
}

let suggest ~folder_patterns ~file_patterns ?title rel_path =
  let parts = String.split_on_char '/' rel_path |> List.filter (( <> ) "") in
  let depth = List.length parts in
  if depth = 0 then None
  else
  (* Only Author/Series/file (or deeper) has a series folder. *)
  let folder_series =
    if depth >= 3 then
      let parent = List.nth parts (depth - 2) in
      match first_match folder_patterns parent with
      | Some { series = Some s; _ } -> Some s
      | _ -> None
    else None
  in
  let file = List.nth parts (depth - 1) in
  let stem =
    match String.rindex_opt file '.' with Some i when i > 0 -> String.sub file 0 i | _ -> file
  in
  let try_patterns name =
    List.find_map
      (fun p -> match match_name p name with Some r -> Some (r, p.source) | None -> None)
      file_patterns
  in
  let file_match =
    match try_patterns stem with
    | Some m -> Some m
    | None -> ( match title with Some t -> try_patterns t | None -> None)
  in
  let series, index, part, pattern =
    match file_match with
    | Some (r, src) ->
        ( (match r.series with Some s -> Some s | None -> folder_series),
          r.index, r.part, Some src )
    | None -> (folder_series, None, None, None)
  in
  if series = None && index = None then None
  else Some { s_series = series; s_index = index; s_part = part; pattern }

let index_to_string i =
  let num f = if Float.is_integer f then string_of_int (int_of_float f) else Printf.sprintf "%g" f in
  match i.finish with
  | None -> num i.start
  | Some e -> num i.start ^ "\xe2\x80\x93" ^ num e
