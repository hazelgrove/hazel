(* check_docs [ROOT]
   Verifies developer documentation against the repository tree:
   1. Relative links (and heading anchors) in docs/*.md, CONTRIBUTING.md and
      every README.md resolve to existing targets.
   2. In docs/overview.md: every backticked directory, file, module, constructor
      or function exists; every top-level src/ directory is mentioned; every
      other file in docs/ is linked; the library dependency diagram matches the
      libraries and implements fields in src/ dune files. *)

module StringSet = Set.Make (String)
module StringMap = Map.Make (String)

let starts_with ~prefix s = String.starts_with ~prefix s
let ends_with ~suffix s = String.ends_with ~suffix s

let chop_suffix s suffix =
  String.sub s 0 (String.length s - String.length suffix)

let is_upper = function 'A' .. 'Z' -> true | _ -> false
let is_lower = function 'a' .. 'z' -> true | _ -> false
let is_digit = function '0' .. '9' -> true | _ -> false
let is_ident_char = Source_text.is_ident_char

let is_ident s =
  let n = String.length s in
  n > 0
  && (is_upper s.[0] || is_lower s.[0] || s.[0] = '_')
  &&
  let rec loop i = i >= n || (is_ident_char s.[i] && loop (i + 1)) in
  loop 1

let is_plain_lower_ident s =
  let n = String.length s in
  n > 0
  && is_lower s.[0]
  &&
  let rec loop i =
    i >= n
    || (is_upper s.[i] || is_lower s.[i] || is_digit s.[i] || s.[i] = '_')
       && loop (i + 1)
  in
  loop 1

(* Walk the tree via Sys.readdir so lookups stay case-sensitive on macOS,
   matching Linux CI. *)
let collect_tree root =
  let files = ref StringSet.empty in
  let dirs = ref StringSet.empty in
  let skip_dir name =
    name = "node_modules"
    || starts_with ~prefix:"." name
    || starts_with ~prefix:"_" name
  in
  let rec walk rel =
    let full = if rel = "" then root else Filename.concat root rel in
    let entries = Sys.readdir full in
    Array.sort String.compare entries;
    Array.iter
      (fun name ->
        let path = if rel = "" then name else rel ^ "/" ^ name in
        let full_path = Filename.concat full name in
        match Sys.is_directory full_path with
        | true ->
            if not (skip_dir name) then (
              dirs := StringSet.add path !dirs;
              walk path)
        | false -> files := StringSet.add path !files
        | exception Sys_error _ -> ())
      entries
  in
  walk "";
  (!files, !dirs)

(* Discovery skips whole subtrees such as .github. Resolve explicit links
   there one component at a time, with the same case sensitivity as the index. *)
let linked_path_exists root path =
  let rec walk dir = function
    | [] -> Sys.file_exists dir
    | (".git" | "_build" | "node_modules") :: _ -> false
    | name :: rest ->
        Array.mem name (Sys.readdir dir) && walk (Filename.concat dir name) rest
  in
  try walk root (String.split_on_char '/' path) with Sys_error _ -> false

let read_file root rel =
  let path = Filename.concat root rel in
  In_channel.with_open_bin path In_channel.input_all

let read_lines root rel =
  let text = read_file root rel in
  let lines = String.split_on_char '\n' text in
  List.map
    (fun l ->
      let n = String.length l in
      if n > 0 && l.[n - 1] = '\r' then String.sub l 0 (n - 1) else l)
    lines

open Sexplib.Sexp

let rec collect_atoms = function
  | Atom s -> [ s ]
  | List xs -> List.concat_map collect_atoms xs

let find_field key fields =
  List.find_map
    (function
      | List (Atom k :: rest) when k = key -> Some rest
      | Atom _ | List _ -> None)
    fields

let dependencies fields =
  [ "libraries"; "implements" ]
  |> List.filter_map (fun key -> find_field key fields)
  |> List.concat_map (List.concat_map collect_atoms)

type dune_node = { dune_file : string; deps : StringSet.t }

type dune_info = {
  nodes : dune_node StringMap.t;
  wrapped_libs : string StringMap.t;
  all_libs : StringSet.t;
  all_exes : StringSet.t;
  external_deps : StringSet.t;
  generated_files : StringSet.t;
}

let is_top_src_dir dir =
  starts_with ~prefix:"src/" dir && not (String.contains_from dir 4 '/')

let parse_src_dunes root all_files =
  let nodes = ref StringMap.empty in
  let wrapped_libs = ref StringMap.empty in
  let all_libs = ref StringSet.empty in
  let all_exes = ref StringSet.empty in
  let external_deps = ref StringSet.empty in
  let generated_files = ref StringSet.empty in
  let add_gen dir f =
    let rel = if dir = "." then f else dir ^ "/" ^ f in
    generated_files := StringSet.add rel !generated_files
  in
  let rec scan_rule_copies dir = function
    | List [ Atom ("copy" | "copy#"); Atom _; Atom dst ] -> add_gen dir dst
    | List xs -> List.iter (scan_rule_copies dir) xs
    | Atom _ -> ()
  in
  let add_deps ds =
    List.iter (fun d -> external_deps := StringSet.add d !external_deps) ds
  in
  StringSet.iter
    (fun f ->
      if starts_with ~prefix:"src/" f && Filename.basename f = "dune" then (
        let dir = Filename.dirname f in
        let sexps = of_string_many (read_file root f) in
        let has_library = ref false in
        let has_exe = ref false in
        let exe_deps = ref StringSet.empty in
        List.iter
          (function
            | List (Atom "library" :: fields) -> (
                has_library := true;
                match find_field "name" fields with
                | Some [ Atom name ] ->
                    all_libs := StringSet.add name !all_libs;
                    let is_ppx =
                      match find_field "kind" fields with
                      | Some [ Atom "ppx_rewriter" ] -> true
                      | Some _ | None -> false
                    in
                    let wrapped =
                      match find_field "wrapped" fields with
                      | Some [ Atom "false" ] -> false
                      | Some _ | None -> true
                    in
                    let libs = dependencies fields in
                    add_deps libs;
                    if not is_ppx then (
                      nodes :=
                        StringMap.add name
                          { dune_file = f; deps = StringSet.of_list libs }
                          !nodes;
                      if wrapped then
                        wrapped_libs :=
                          StringMap.add
                            (String.capitalize_ascii name)
                            dir !wrapped_libs)
                | Some _ | None -> ())
            | List (Atom ("executable" | "executables") :: fields) ->
                has_exe := true;
                (match find_field "name" fields with
                | Some [ Atom name ] -> all_exes := StringSet.add name !all_exes
                | Some _ | None -> ());
                (match find_field "names" fields with
                | Some xs ->
                    List.iter
                      (fun name -> all_exes := StringSet.add name !all_exes)
                      (List.concat_map collect_atoms xs)
                | None -> ());
                let libs = dependencies fields in
                add_deps libs;
                List.iter (fun d -> exe_deps := StringSet.add d !exe_deps) libs
            | List (Atom "rule" :: fields) ->
                (match find_field "target" fields with
                | Some [ Atom t ] -> add_gen dir t
                | Some _ | None -> ());
                (match find_field "targets" fields with
                | Some xs ->
                    List.iter (add_gen dir) (List.concat_map collect_atoms xs)
                | None -> ());
                List.iter (scan_rule_copies dir) fields
            | Atom _ | List _ -> ())
          sexps;
        (* A top-level src/ directory with only executables (such as src/CLI)
           appears in the library diagram under its directory name. *)
        if (not !has_library) && !has_exe && is_top_src_dir dir then
          let name = Filename.basename dir in
          nodes := StringMap.add name { dune_file = f; deps = !exe_deps } !nodes))
    all_files;
  {
    nodes = !nodes;
    wrapped_libs = !wrapped_libs;
    all_libs = !all_libs;
    all_exes = !all_exes;
    external_deps = !external_deps;
    generated_files = !generated_files;
  }

(* ---------- Markdown fence, link, anchor and backtick scanning ---------- *)

type fence = { ch : char; len : int }

let detect_fence line =
  let n = String.length line in
  let rec skip_sp i = if i < n && line.[i] = ' ' then skip_sp (i + 1) else i in
  let i = skip_sp 0 in
  if i < n && (line.[i] = '`' || line.[i] = '~') then
    let ch = line.[i] in
    let rec count j = if j < n && line.[j] = ch then count (j + 1) else j in
    let j = count i in
    let run = j - i in
    if run >= 3 then
      let rest = String.sub line j (n - j) in
      (* CommonMark forbids backticks in an opening backtick fence's info
         string, which also prevents single-line ```code``` from opening one. *)
      if ch = '`' && String.contains rest '`' then None
      else Some ({ ch; len = run }, String.trim rest)
    else None
  else None

let is_closing_fence fence line =
  let n = String.length line in
  let rec skip_sp i = if i < n && line.[i] = ' ' then skip_sp (i + 1) else i in
  let i = skip_sp 0 in
  if i < n && line.[i] = fence.ch then
    let rec count j =
      if j < n && line.[j] = fence.ch then count (j + 1) else j
    in
    let j = count i in
    j - i >= fence.len && String.trim (String.sub line j (n - j)) = ""
  else false

(* A Markdown escape quotes one ASCII punctuation character. Find
   delimiters before removing the escapes, so e.g. \) stays in the path. *)
let escaped s i =
  s.[i] = '\\'
  && i + 1 < String.length s
  &&
  match s.[i + 1] with
  | '!' .. '/' | ':' .. '@' | '[' .. '`' | '{' .. '~' -> true
  | _ -> false

(* Mask inline code spans (`...`) and HTML comments (<!-- ... -->) in one pass
   over a single Markdown block, keeping newlines so diagnostics stay on their
   source lines. Escaped punctuation outside code spans is literal, while
   backslashes inside code spans are literal. Returns the masked lines and
   updates [in_comment] if an unclosed comment continues to later blocks. *)
let close_comment = Str.regexp_string "-->"

let scan_block ~in_comment ~on_code_span block =
  let blk = Array.of_list block in
  let text = String.concat "\n" (List.map snd block) in
  let n = String.length text in
  let out = Bytes.of_string text in
  let blank_range a b =
    for p = a to b - 1 do
      if text.[p] <> '\n' then Bytes.set out p ' '
    done
  in
  let rec count_bt i =
    if i < n && text.[i] = '`' then count_bt (i + 1) else i
  in
  let rec find_close k i =
    if i >= n then None
    else if text.[i] = '`' then
      let j = count_bt i in
      if j - i = k then Some (i, j) else find_close k j
    else find_close k (i + 1)
  in
  let count_newlines a b =
    let rec go p acc =
      if p >= b then acc
      else go (p + 1) (if text.[p] = '\n' then acc + 1 else acc)
    in
    go a 0
  in
  let rec loop i line_idx =
    if i < n then
      if !in_comment then
        match Str.search_forward close_comment text i with
        | stop ->
            in_comment := false;
            blank_range i (stop + 3);
            loop (stop + 3) (line_idx + count_newlines i (stop + 3))
        | exception Not_found -> blank_range i n
      else if text.[i] = '\n' then loop (i + 1) (line_idx + 1)
      else if escaped text i then loop (i + 2) line_idx
      else if text.[i] = '`' then
        let j = count_bt i in
        let k = j - i in
        match find_close k j with
        | Some (close_start, close_end) ->
            let content = String.sub text j (close_start - j) in
            on_code_span (fst blk.(line_idx)) content;
            blank_range i close_end;
            loop close_end (line_idx + count_newlines i close_end)
        | None -> loop j line_idx
      else if i + 4 <= n && String.sub text i 4 = "<!--" then (
        in_comment := true;
        match Str.search_forward close_comment text (i + 4) with
        | stop ->
            in_comment := false;
            blank_range i (stop + 3);
            loop (stop + 3) (line_idx + count_newlines i (stop + 3))
        | exception Not_found -> blank_range i n)
      else loop (i + 1) line_idx
  in
  loop 0 0;
  List.map2
    (fun (lineno, _) cleaned -> (lineno, cleaned))
    block
    (String.split_on_char '\n' (Bytes.to_string out))

let is_atx_heading line =
  let n = String.length line in
  let rec skip_sp i =
    if i < n && i < 3 && line.[i] = ' ' then skip_sp (i + 1) else i
  in
  let i = skip_sp 0 in
  let rec count_hash j =
    if j < n && line.[j] = '#' then count_hash (j + 1) else j
  in
  let j = count_hash i in
  let hashes = j - i in
  hashes >= 1 && hashes <= 6 && (j = n || line.[j] = ' ' || line.[j] = '\t')

let is_thematic_break line =
  let n = String.length line in
  let rec skip_sp i =
    if i < n && i < 3 && line.[i] = ' ' then skip_sp (i + 1) else i
  in
  let i = skip_sp 0 in
  if i < n && (line.[i] = '-' || line.[i] = '*' || line.[i] = '_') then
    let ch = line.[i] in
    let rec check j count =
      if j >= n then count >= 3
      else if line.[j] = ch then check (j + 1) (count + 1)
      else if line.[j] = ' ' || line.[j] = '\t' then check (j + 1) count
      else false
    in
    check i 0
  else false

let is_setext_underline line =
  let n = String.length line in
  let rec skip_sp i =
    if i < n && i < 3 && line.[i] = ' ' then skip_sp (i + 1) else i
  in
  let i = skip_sp 0 in
  if i < n && (line.[i] = '=' || line.[i] = '-') then
    let ch = line.[i] in
    let rec run j = if j < n && line.[j] = ch then run (j + 1) else j in
    let j = run i in
    String.trim (String.sub line j (n - j)) = ""
  else false

(* Quoted fences end when their enclosing quote ends. An indented code
   block needs four columns beyond any list marker and cannot interrupt
   a paragraph. Inline code spans and HTML comments are resolved once per
   Markdown block so anchors, links and backticks agree on what is live. *)
let iter_markdown ?(prose_block = fun _ -> ()) ?(code_span = fun _ _ -> ())
    ?(opening = fun _ _ -> ()) ?(code = fun _ _ _ -> ()) lines =
  let quote = Str.regexp " ? ? ?>[ \t]?" in
  let marker = Str.regexp " *\\([-*+]\\|[0-9]+[.)]\\)[ \t]+" in
  let rec unquote limit depth line =
    if depth < limit && Str.string_match quote line 0 then
      unquote limit (depth + 1) (Str.string_after line (Str.match_end ()))
    else (depth, line)
  in
  let fence = ref None and depth = ref 0 and in_comment = ref false in
  let list_indent = ref 0 and paragraph = ref false and pending = ref [] in
  let flush () =
    match List.rev !pending with
    | [] -> ()
    | block ->
        pending := [];
        let cleaned = scan_block ~in_comment ~on_code_span:code_span block in
        prose_block cleaned
  in
  let rec block ~base_indent lineno line =
    let blank = String.trim line = "" in
    let rec indent i col =
      if i = String.length line then col
      else
        match line.[i] with
        | ' ' -> indent (i + 1) (col + 1)
        | '\t' -> indent (i + 1) (((col / 4) + 1) * 4)
        | _ -> col
    in
    let spaces = base_indent + indent 0 0 in
    if (not blank) && spaces < !list_indent then list_indent := 0;
    if !in_comment then
      match Str.search_forward close_comment line 0 with
      | stop ->
          in_comment := false;
          let after =
            String.sub line (stop + 3) (String.length line - stop - 3)
          in
          if String.trim after <> "" then block ~base_indent lineno after
      | exception Not_found -> ()
    else if blank then (
      flush ();
      paragraph := false)
    else if (not !paragraph) && spaces >= !list_indent + 4 then ()
    else if !paragraph && is_setext_underline line then (
      flush ();
      paragraph := false)
    else if is_thematic_break line then (
      flush ();
      paragraph := false)
    else if is_atx_heading line then (
      flush ();
      if !in_comment then block ~base_indent lineno line
      else (
        pending := [ (lineno, line) ];
        flush ();
        paragraph := false))
    else if Str.string_match marker line 0 then (
      let m_end = Str.match_end () in
      flush ();
      if !in_comment then block ~base_indent lineno line
      else
        let col = base_indent + m_end in
        list_indent := col;
        paragraph := false;
        let rest = Str.string_after line m_end in
        if String.trim rest <> "" then block ~base_indent:col lineno rest)
    else
      match detect_fence line with
      | Some (f, info) ->
          flush ();
          if !in_comment then block ~base_indent lineno line
          else (
            paragraph := false;
            fence := Some (f, lineno);
            opening lineno info)
      | None ->
          paragraph := true;
          pending := (lineno, line) :: !pending
  in
  List.iteri
    (fun idx line ->
      let lineno = idx + 1 in
      (* Extra quote markers inside an example belong to its content.
         A pending block can also have opened a comment on an earlier line. *)
      let limit =
        if Option.is_some !fence || !in_comment then !depth else max_int
      in
      let level, text =
        let l, t = unquote limit 0 line in
        if l > !depth && !pending <> [] then (
          flush ();
          if !in_comment then unquote !depth 0 line else (l, t))
        else (l, t)
      in
      if level <> !depth then (
        flush ();
        depth := level;
        fence := None;
        in_comment := false;
        paragraph := false;
        list_indent := 0);
      match !fence with
      | Some (f, start) ->
          if is_closing_fence f text then fence := None
          else code start lineno text
      | None -> block ~base_indent:0 lineno text)
    lines;
  flush ()

let normalize_path base_dir rel =
  let raw_parts =
    if starts_with ~prefix:"/" rel then String.split_on_char '/' rel
    else
      let prefix =
        if base_dir = "." || base_dir = "" then []
        else String.split_on_char '/' base_dir
      in
      prefix @ String.split_on_char '/' rel
  in
  let rec step acc = function
    | [] -> Some (String.concat "/" (List.rev acc))
    | ("" | ".") :: tl -> step acc tl
    | ".." :: tl -> ( match acc with [] -> None | _ :: rest -> step rest tl)
    | seg :: tl -> step (seg :: acc) tl
  in
  step [] raw_parts

(* Slug the visible text. Markup contributes its contents, but punctuation
   and symbols such as the arrow in the deriver guide do not count. *)
let github_slug heading =
  let buf = Buffer.create 64 in
  let add u =
    match Uucp.Gc.general_category u with
    | `Ll | `Lm | `Lo | `Lt | `Lu | `Mc | `Mn | `Nd | `Nl | `Pc -> (
        match Uucp.Case.Map.to_lower u with
        | `Self -> Buffer.add_utf_8_uchar buf u
        | `Uchars us -> List.iter (Buffer.add_utf_8_uchar buf) us)
    | `Pd | `Zs ->
        if
          Uchar.equal u (Uchar.of_char ' ') || Uchar.equal u (Uchar.of_char '-')
        then Buffer.add_char buf '-'
    | `Cc | `Cf | `Cn | `Co | `Cs | `Me | `No | `Pe | `Pf | `Pi | `Po | `Ps
    | `Sc | `Sk | `Sm | `So | `Zl | `Zp ->
        ()
  in
  let rec inline = function
    | Omd.Text (_, text) | Omd.Code (_, text) ->
        let rec loop i =
          if i < String.length text then (
            let d = String.get_utf_8_uchar text i in
            add (Uchar.utf_decode_uchar d);
            loop (i + Uchar.utf_decode_length d))
        in
        loop 0
    | Omd.Concat (_, items) -> List.iter inline items
    | Omd.Link (_, link) -> inline link.label
    | Omd.Emph (_, body) | Omd.Strong (_, body) -> inline body
    | Omd.Hard_break _ | Omd.Soft_break _ -> Buffer.add_char buf '-'
    | Omd.Image _ | Omd.Html _ -> ()
  in
  inline heading;
  Buffer.contents buf

let extract_html_ids line =
  let n = String.length line in
  let ids = ref [] in
  let rec skip_hspace i =
    if i < n && (line.[i] = ' ' || line.[i] = '\t') then skip_hspace (i + 1)
    else i
  in
  let match_attr pos name =
    let k = String.length name in
    if
      pos + k < n
      && String.sub line pos k = name
      && (pos = 0 || not (is_ident_char line.[pos - 1]))
    then
      let eq = skip_hspace (pos + k) in
      if eq < n && line.[eq] = '=' then
        let qpos = skip_hspace (eq + 1) in
        if qpos < n && (line.[qpos] = '"' || line.[qpos] = '\'') then
          Some (qpos, line.[qpos])
        else None
      else None
    else None
  in
  let rec loop i =
    if i < n then
      let found =
        match match_attr i "id" with
        | Some _ as m -> m
        | None -> match_attr i "name"
      in
      match found with
      | Some (qpos, quote) -> (
          match String.index_from_opt line (qpos + 1) quote with
          | Some close ->
              ids := String.sub line (qpos + 1) (close - qpos - 1) :: !ids;
              loop (close + 1)
          | None -> loop (qpos + 1))
      | None -> loop (i + 1)
  in
  loop 0;
  !ids

let extract_anchors root rel =
  let lines = read_lines root rel in
  let anchors = ref StringSet.empty in
  let headings = ref StringSet.empty in
  Omd.headers (Omd.of_string (String.concat "\n" lines))
  |> List.iter (fun (_, _, heading) ->
      let base = github_slug heading in
      (* A literal "Repeat-1" can occupy the next suffix. *)
      let rec unique i =
        let slug = if i = 0 then base else Printf.sprintf "%s-%d" base i in
        if StringSet.mem slug !headings then unique (i + 1) else slug
      in
      headings := StringSet.add (unique 0) !headings);
  iter_markdown lines ~prose_block:(fun block ->
      List.iter
        (fun (_, line) ->
          if String.contains line '<' then
            List.iter
              (fun id -> anchors := StringSet.add id !anchors)
              (extract_html_ids line))
        block);
  StringSet.union !headings !anchors

let rec angle_end s i =
  if i >= String.length s then None
  else if escaped s i then angle_end s (i + 2)
  else if s.[i] = '>' then Some i
  else angle_end s (i + 1)

let unescape s =
  let buf = Buffer.create (String.length s) in
  let rec loop i =
    if i < String.length s then (
      let i = if escaped s i then i + 1 else i in
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

(* Decode CommonMark backslash escapes and HTML character references once,
   using Omd so inline links and reference definitions match wrapped links. *)
let decode_destination ~angle raw =
  let wrapped = if angle then "[x](<" ^ raw ^ ">)" else "[x](" ^ raw ^ ")" in
  match Omd.of_string wrapped with
  | [ Omd.Paragraph (_, Omd.Link (_, link)) ] -> link.destination
  (* Only a single link parsed from the synthetic wrapper carries an
     Omd-decoded destination; any other parse falls back to unescaping. *)
  | _ -> unescape raw

let first_hspace s =
  let n = String.length s in
  let rec loop i =
    if i >= n then n else if s.[i] = ' ' || s.[i] = '\t' then i else loop (i + 1)
  in
  loop 0

(* Extract all markdown link targets from a file, returning (lineno, raw_target)
   in document order. Handles multi-line [text\nmore](url), balanced parentheses
   in destinations, and reference-style definitions [ref]: url. *)
let extract_links lines =
  let links = ref [] in
  let scan_links block =
    let blk = Array.of_list block in
    let following idx offset =
      let j = idx + offset in
      if j < Array.length blk then String.trim (snd blk.(j)) else ""
    in
    (* After a line break, let Omd read just the pending destination and
       its closing delimiter from the same processed block. Later links
       keep their own line numbers. *)
    let continuation idx lineno suffix =
      let next = following idx 1 in
      if next <> "" then
        let text = "[x](" ^ suffix ^ "\n" ^ next ^ "\n" ^ following idx 2 in
        match Omd.of_string text with
        | Omd.Paragraph
            (_, (Omd.Link (_, link) | Omd.Concat (_, Omd.Link (_, link) :: _)))
          :: _
          when link.destination <> "" ->
            links := (lineno, link.destination) :: !links
        (* Only a link starting at the synthetic `[x](` prefix belongs to this
           continuation; any other block or trailing inline is left for the
           normal scan on its own line. *)
        | _ -> ()
    in
    let open_brackets = ref 0 in
    let extract_inline idx lineno line =
      let n = String.length line in
      let rec read_dest i depth =
        if i >= n then None
        else if escaped line i then read_dest (i + 2) depth
        else
          match line.[i] with
          | ' ' | '\t' -> Some i
          | '(' -> read_dest (i + 1) (depth + 1)
          | ')' -> if depth = 1 then Some i else read_dest (i + 1) (depth - 1)
          | _ (* url char *) -> read_dest (i + 1) depth
      in
      let rec skip_sp j =
        if j < n && (line.[j] = ' ' || line.[j] = '\t') then skip_sp (j + 1)
        else j
      in
      let skip_title_and_close j =
        let j = skip_sp j in
        let after_title =
          if j < n && (line.[j] = '"' || line.[j] = '\'' || line.[j] = '(') then
            let close_ch = if line.[j] = '(' then ')' else line.[j] in
            let rec scan k =
              if k >= n then n
              else if escaped line k then scan (k + 2)
              else if line.[k] = close_ch then k + 1
              else scan (k + 1)
            in
            scan (j + 1)
          else j
        in
        let after_sp = skip_sp after_title in
        if after_sp < n && line.[after_sp] = ')' then after_sp + 1 else after_sp
      in
      let rec loop i =
        if i < n then
          match line.[i] with
          | '\\' when i + 1 < n -> loop (i + 2)
          | '[' ->
              incr open_brackets;
              loop (i + 1)
          | ']' when i + 1 < n && line.[i + 1] = '(' && !open_brackets > 0 -> (
              decr open_brackets;
              let start = skip_sp (i + 2) in
              if start < n && line.[start] = '<' then
                match angle_end line (start + 1) with
                | Some stop ->
                    let dest =
                      decode_destination ~angle:true
                        (String.sub line (start + 1) (stop - start - 1))
                    in
                    links := (lineno, dest) :: !links;
                    loop (skip_title_and_close (stop + 1))
                | None -> loop (i + 2)
              else
                match read_dest start 1 with
                | Some stop ->
                    let dest =
                      decode_destination ~angle:false
                        (String.sub line start (stop - start))
                    in
                    if dest <> "" then links := (lineno, dest) :: !links;
                    let next =
                      if line.[stop] = ')' then stop + 1
                      else skip_title_and_close (stop + 1)
                    in
                    loop next
                | None ->
                    continuation idx lineno (String.sub line start (n - start));
                    loop (i + 2))
          | ']' ->
              if !open_brackets > 0 then decr open_brackets;
              loop (i + 1)
          | _ (* prose char *) -> loop (i + 1)
      in
      loop 0
    in
    let extract_ref_def idx lineno line =
      let trimmed = String.trim line in
      let n = String.length trimmed in
      (* GitHub footnotes contain prose, which extract_inline still scans. *)
      if n > 3 && trimmed.[0] = '[' && trimmed.[1] <> '^' then
        match String.index_from_opt trimmed 1 ']' with
        | Some close when close + 1 < n && trimmed.[close + 1] = ':' ->
            let rest =
              let rest =
                String.trim (String.sub trimmed (close + 2) (n - close - 2))
              in
              if rest = "" then following idx 1 else rest
            in
            (if rest <> "" then
               let dest =
                 if rest.[0] = '<' then
                   match angle_end rest 1 with
                   | Some stop ->
                       decode_destination ~angle:true
                         (String.sub rest 1 (stop - 1))
                   | None -> ""
                 else
                   decode_destination ~angle:false
                     (String.sub rest 0 (first_hspace rest))
               in
               if dest <> "" then links := (lineno, dest) :: !links);
            true
        | Some _ | None -> false
      else false
    in
    Array.iteri
      (fun idx (lineno, line) ->
        if not (extract_ref_def idx lineno line) then
          extract_inline idx lineno line)
      blk
  in
  iter_markdown lines ~prose_block:scan_links;
  List.rev !links

(* ---------- OCaml / Reason declaration scanner ---------- *)

type decls = {
  submodules : StringSet.t;
  ctors_and_submodules : StringSet.t;
  values_and_types : StringSet.t;
  (* Modules pulled in via `include` or `module X = Target`, as raw paths
     split on '.'. *)
  referenced_paths : string list list;
}

type src_tok = Ident of string | Pipe | Eq | Dot | LParen | RParen | Other

let tokenize_source ~reason text =
  let text = Source_text.code_of ~reason text in
  let n = String.length text in
  let toks = ref [] in
  let rec scan i =
    if i < n then
      match text.[i] with
      | ' ' | '\t' | '\r' | '\n' -> scan (i + 1)
      | '|' ->
          toks := Pipe :: !toks;
          scan (i + 1)
      | '=' ->
          toks := Eq :: !toks;
          scan (i + 1)
      | '.' ->
          toks := Dot :: !toks;
          scan (i + 1)
      | '(' ->
          toks := LParen :: !toks;
          scan (i + 1)
      | ')' ->
          toks := RParen :: !toks;
          scan (i + 1)
      | c when is_upper c || is_lower c || c = '_' ->
          let rec end_id j =
            if j < n && is_ident_char text.[j] then end_id (j + 1) else j
          in
          let j = end_id (i + 1) in
          toks := Ident (String.sub text i (j - i)) :: !toks;
          scan j
      | _ (* other punctuation *) ->
          toks := Other :: !toks;
          scan (i + 1)
  in
  scan 0;
  List.rev !toks

let rec read_cap_path acc = function
  | Ident name :: Dot :: rest when is_upper name.[0] ->
      read_cap_path (name :: acc) rest
  | Ident name :: rest when is_upper name.[0] -> (List.rev (name :: acc), rest)
  (* Only a capitalized identifier extends the path. Any other token
     belongs to the enclosing declaration and must be returned unchanged. *)
  | rest -> (List.rev acc, rest)

let skip_paren_group = function
  | LParen :: rest ->
      let rec loop depth = function
        | [] -> []
        | LParen :: tl -> loop (depth + 1) tl
        | RParen :: tl -> if depth = 1 then tl else loop (depth - 1) tl
        | (Ident _ | Pipe | Eq | Dot | Other) :: tl -> loop depth tl
      in
      loop 1 rest
  (* Only an opening parenthesis starts a group. Preserve every other
     input for the caller, including future token kinds. *)
  | toks -> toks

let scan_decls ~reason text =
  let submodules = ref StringSet.empty in
  let ctors_and_submodules = ref StringSet.empty in
  let values_and_types = ref StringSet.empty in
  let referenced_paths = ref [] in
  let add_sub name =
    submodules := StringSet.add name !submodules;
    ctors_and_submodules := StringSet.add name !ctors_and_submodules
  in
  let add_ctor name =
    ctors_and_submodules := StringSet.add name !ctors_and_submodules
  in
  let add_val name = values_and_types := StringSet.add name !values_and_types in
  let rec walk = function
    | [] -> ()
    | Ident "module" :: Ident ("type" | "rec") :: Ident name :: rest
      when is_upper name.[0] ->
        add_sub name;
        walk (Ident name :: rest)
    | Ident "module" :: Ident name :: Eq :: rest when is_upper name.[0] ->
        add_sub name;
        let path, rest' = read_cap_path [] rest in
        if path <> [] then referenced_paths := path :: !referenced_paths;
        walk rest'
    | Ident "module" :: Ident name :: rest when is_upper name.[0] ->
        add_sub name;
        walk rest
    | Ident "include"
      :: LParen
      :: Ident "module"
      :: Ident "type"
      :: Ident "of"
      :: rest ->
        let path, rest' = read_cap_path [] rest in
        if path <> [] then referenced_paths := path :: !referenced_paths;
        walk rest'
    | Ident "include" :: rest ->
        let path, rest' = read_cap_path [] rest in
        if path <> [] then referenced_paths := path :: !referenced_paths;
        walk rest'
    | Ident "exception" :: Ident name :: rest when is_upper name.[0] ->
        add_ctor name;
        walk rest
    | Pipe :: Ident name :: rest when is_upper name.[0] ->
        add_ctor name;
        walk rest
    | Ident ("let" | "and") :: Ident "rec" :: Ident name :: rest
      when is_lower name.[0] || name.[0] = '_' ->
        add_val name;
        walk rest
    | Ident ("let" | "and" | "val" | "external") :: Ident name :: rest
      when is_lower name.[0] || name.[0] = '_' ->
        add_val name;
        walk rest
    | Ident "type" :: rest -> (
        let rest =
          match rest with
          | Ident ("nonrec" | "rec") :: tl -> tl
          (* Only those literal modifiers may be discarded before parameters. *)
          | tl -> tl
        in
        (* Skip OCaml-style type parameters before the type name. *)
        let rec skip_tparams = function
          | Other :: Ident _ :: tl -> skip_tparams tl
          | LParen :: _ as tl -> skip_tparams (skip_paren_group tl)
          (* Anything outside the two parameter forms must remain available
             as the start of the type name. *)
          | tl -> tl
        in
        match skip_tparams rest with
        | Ident name :: Eq :: Ident ctor :: tl
          when (is_lower name.[0] || name.[0] = '_') && is_upper ctor.[0] ->
            add_val name;
            add_ctor ctor;
            walk tl
        | Ident name :: tl when is_lower name.[0] || name.[0] = '_' ->
            add_val name;
            walk tl
        (* Resume at the first unrecognized token so the main walk sees it,
           even if it starts a new kind of declaration. *)
        | tl -> walk tl)
    | (Ident _ | Pipe | Eq | Dot | LParen | RParen | Other) :: rest -> walk rest
  in
  walk (tokenize_source ~reason text);
  {
    submodules = !submodules;
    ctors_and_submodules = !ctors_and_submodules;
    values_and_types = !values_and_types;
    referenced_paths = !referenced_paths;
  }

(* ---------- Mermaid dependency diagram parser ---------- *)

type diagram_arrow = { lineno : int; src_id : string; dst_id : string }

type diagram = {
  start_line : int;
  labels : string list StringMap.t;
  standalone : (int * string) list;
  arrows : diagram_arrow list;
}

let trim_quotes s =
  let n = String.length s in
  if n >= 2 && s.[0] = '"' && s.[n - 1] = '"' then String.sub s 1 (n - 2) else s

let parse_node_token raw =
  let s = String.trim raw in
  match String.index_opt s '[' with
  | Some open_b ->
      let id = String.trim (String.sub s 0 open_b) in
      let close_b =
        match String.rindex_opt s ']' with
        | Some c -> c
        | None -> String.length s
      in
      let inner =
        String.sub s (open_b + 1) (max 0 (close_b - open_b - 1))
        |> String.trim |> trim_quotes
      in
      let libs =
        String.split_on_char '/' inner
        |> List.map String.trim
        |> List.filter (fun x -> x <> "")
      in
      (id, Some libs)
  | None -> (s, None)

let split_arrows line =
  let n = String.length line in
  let arrows = [ "-->"; "-.->"; "==>"; "->" ] in
  let skip_edge_label j =
    let rec skip_sp k =
      if k < n && (line.[k] = ' ' || line.[k] = '\t') then skip_sp (k + 1)
      else k
    in
    let k = skip_sp j in
    if k < n && line.[k] = '|' then
      match String.index_from_opt line (k + 1) '|' with
      | Some stop -> stop + 1
      | None -> k
    else k
  in
  let rec find_arrow i in_bracket =
    if i >= n then None
    else if line.[i] = '[' then find_arrow (i + 1) true
    else if line.[i] = ']' then find_arrow (i + 1) false
    else if in_bracket then find_arrow (i + 1) true
    else
      match
        List.find_opt
          (fun a ->
            let k = String.length a in
            i + k <= n && String.sub line i k = a)
          arrows
      with
      | Some a -> Some (i, i + String.length a)
      | None -> find_arrow (i + 1) false
  in
  let rec split acc start =
    match find_arrow start false with
    | None -> List.rev (String.sub line start (n - start) :: acc)
    | Some (pos, after) ->
        let seg = String.sub line start (pos - start) in
        split (seg :: acc) (skip_edge_label after)
  in
  match split [] 0 with
  | [] | [ _ ] -> []
  | parts ->
      let rec pairs acc = function
        | a :: (b :: _ as tl) -> pairs ((a, b) :: acc) tl
        | [] | [ _ ] -> List.rev acc
      in
      pairs [] parts

let is_diagram_header s =
  let has_kw kw =
    s = kw
    || starts_with ~prefix:kw s
       &&
       let c = s.[String.length kw] in
       c = ' ' || c = '\t'
  in
  split_arrows s = [] && (has_kw "flowchart" || has_kw "graph")

let is_mermaid_id s =
  let n = String.length s in
  n > 0
  && (is_upper s.[0] || is_lower s.[0] || s.[0] = '_')
  &&
  let rec loop i =
    i >= n
    || (is_upper s.[i]
       || is_lower s.[i]
       || is_digit s.[i]
       || s.[i] = '_'
       || s.[i] = '-')
       && loop (i + 1)
  in
  loop 1

let extract_first_mermaid_diagram lines =
  let start_line = ref 0 in
  let raw_lines = ref [] in
  iter_markdown lines
    ~opening:(fun lineno info ->
      if !start_line = 0 && String.lowercase_ascii info = "mermaid" then
        start_line := lineno)
    ~code:(fun start lineno line ->
      if start = !start_line then raw_lines := (lineno, line) :: !raw_lines);
  if !start_line = 0 then None
  else
    let labels = ref StringMap.empty in
    let arrows = ref [] in
    let standalone = ref [] in
    List.iter
      (fun (lineno, line) ->
        let trimmed = String.trim line in
        if
          trimmed <> ""
          && (not (starts_with ~prefix:"%%" trimmed))
          && not (is_diagram_header trimmed)
        then
          match split_arrows trimmed with
          | _ :: _ as edges ->
              List.iter
                (fun (lhs, rhs) ->
                  let src_id, src_lbl = parse_node_token lhs in
                  let dst_id, dst_lbl = parse_node_token rhs in
                  Option.iter
                    (fun ls -> labels := StringMap.add src_id ls !labels)
                    src_lbl;
                  Option.iter
                    (fun ls -> labels := StringMap.add dst_id ls !labels)
                    dst_lbl;
                  if src_id <> "" && dst_id <> "" then
                    arrows := { lineno; src_id; dst_id } :: !arrows)
                edges
          | [] ->
              let id, lbl = parse_node_token trimmed in
              if is_mermaid_id id && id <> "end" then (
                standalone := (lineno, id) :: !standalone;
                Option.iter
                  (fun ls -> labels := StringMap.add id ls !labels)
                  lbl))
      (List.rev !raw_lines);
    Some
      {
        start_line = !start_line;
        labels = !labels;
        standalone = List.rev !standalone;
        arrows = List.rev !arrows;
      }

(* ---------- Main checking logic ---------- *)

let file_extensions =
  StringSet.of_list
    [
      "re";
      "rei";
      "ml";
      "mli";
      "mly";
      "mll";
      "html";
      "css";
      "js";
      "ts";
      "json";
      "tldr";
      "md";
      "png";
      "svg";
      "tex";
      "hz";
      "hzt";
      "sh";
      "py";
    ]

let is_code_file f =
  List.exists
    (fun ext -> ends_with ~suffix:ext f)
    [ ".re"; ".rei"; ".ml"; ".mli"; ".mly"; ".mll" ]

let has_known_file_extension tok =
  match String.rindex_opt tok '.' with
  | None -> false
  | Some dot ->
      dot > 0
      &&
      let ext = String.sub tok (dot + 1) (String.length tok - dot - 1) in
      StringSet.mem ext file_extensions

let is_path_or_name_token tok =
  let n = String.length tok in
  n > 0
  &&
  let rec loop i =
    if i >= n then true
    else
      let c = tok.[i] in
      if is_ident_char c || c = '/' || c = '.' || c = '-' || c = '*' then
        loop (i + 1)
      else false
  in
  loop 0

let is_module_glob tok =
  let n = String.length tok in
  n >= 2
  && tok.[n - 1] = '*'
  && is_upper tok.[0]
  &&
  let rec loop i =
    if i >= n - 1 then true
    else
      let c = tok.[i] in
      (is_upper c || is_lower c || is_digit c || c = '_') && loop (i + 1)
  in
  loop 1

let check_repo root =
  let errors = ref [] in
  let err file lineno fmt =
    Printf.ksprintf
      (fun msg ->
        errors := Printf.sprintf "%s:%d: %s" file lineno msg :: !errors)
      fmt
  in
  let all_files, all_dirs = collect_tree root in
  let dune = parse_src_dunes root all_files in
  let anchor_cache = Hashtbl.create 32 in
  let anchors_of rel =
    match Hashtbl.find_opt anchor_cache rel with
    | Some a -> a
    | None ->
        let a = extract_anchors root rel in
        Hashtbl.add anchor_cache rel a;
        a
  in
  (* 1. Check relative links and heading anchors in docs/*.md, CONTRIBUTING.md
        and every README. *)
  let markdown_files =
    StringSet.elements all_files
    |> List.filter (fun p ->
        let base = String.lowercase_ascii (Filename.basename p) in
        p = "CONTRIBUTING.md"
        || (starts_with ~prefix:"docs/" p && ends_with ~suffix:".md" p)
        || base = "readme"
        || (starts_with ~prefix:"readme" base && ends_with ~suffix:".md" base))
  in
  let overview_link_targets = ref StringSet.empty in
  List.iter
    (fun file ->
      let lines = read_lines root file in
      let base_dir = Filename.dirname file in
      let links = extract_links lines in
      List.iter
        (fun (lineno, raw) ->
          let uri = Uri.of_string raw in
          if Uri.scheme uri = None && Uri.host uri = None then
            let path = Uri.pct_decode (Uri.path uri) in
            let target_opt =
              if path = "" then Some file else normalize_path base_dir path
            in
            let anchor_opt = Uri.fragment uri in
            match target_opt with
            | None ->
                err file lineno "broken link `%s` (escapes repository root)" raw
            | Some resolved ->
                let exists =
                  resolved = ""
                  || StringSet.mem resolved all_files
                  || StringSet.mem resolved all_dirs
                  || linked_path_exists root resolved
                in
                if not exists then
                  err file lineno "broken link `%s` (`%s` does not exist)" raw
                    resolved
                else (
                  if file = "docs/overview.md" then
                    overview_link_targets :=
                      StringSet.add resolved !overview_link_targets;
                  match anchor_opt with
                  | Some anchor
                    when anchor <> ""
                         && ends_with ~suffix:".md" resolved
                         && not
                              (Sys.is_directory (Filename.concat root resolved))
                    ->
                      let anchors = anchors_of resolved in
                      if not (StringSet.mem anchor anchors) then
                        if starts_with ~prefix:"#" raw then
                          err file lineno
                            "broken anchor `#%s` (heading not found in `%s`)"
                            anchor resolved
                        else
                          err file lineno
                            "broken anchor `%s` (`#%s` not found in `%s`)" raw
                            anchor resolved
                  | Some _ | None -> ()))
        links)
    markdown_files;
  (* 2. Check docs/overview.md against src/ and docs/. *)
  let overview = "docs/overview.md" in
  (if not (StringSet.mem overview all_files) then
     err overview 1 "missing `docs/overview.md`"
   else
     let overview_lines = read_lines root overview in
     (* Collect inline backticks outside fenced code blocks. *)
     let backticks = ref [] in
     iter_markdown overview_lines ~code_span:(fun lineno s ->
         backticks := (lineno, s) :: !backticks);
     let backticks = List.rev !backticks in
     let backtick_set =
       List.fold_left
         (fun acc (_, s) -> StringSet.add s acc)
         StringSet.empty backticks
     in
     (* 2a. Every top-level directory under src/ is mentioned. *)
     let src_top_dirs =
       StringSet.elements all_dirs |> List.filter is_top_src_dir
     in
     List.iter
       (fun d ->
         if
           (not (StringSet.mem d backtick_set))
           && not (StringSet.mem (d ^ "/") backtick_set)
         then err overview 1 "add `%s` to the Libraries table" d)
       src_top_dirs;
     (* 2b. Every other file in docs/ is linked. *)
     let docs_files =
       StringSet.elements all_files
       |> List.filter (fun f -> starts_with ~prefix:"docs/" f && f <> overview)
     in
     List.iter
       (fun f ->
         if not (StringSet.mem f !overview_link_targets) then
           err overview 1 "link `%s` from Topic docs" f)
       docs_files;
     (* 2c. Every backticked directory, file, module or function exists. *)
     let src_dirs = StringSet.filter (starts_with ~prefix:"src/") all_dirs in
     let src_files =
       StringSet.union
         (StringSet.filter (starts_with ~prefix:"src/") all_files)
         dune.generated_files
     in
     let src_file_basenames =
       StringSet.fold
         (fun f acc -> StringSet.add (Filename.basename f) acc)
         src_files StringSet.empty
     in
     let root_basenames =
       StringSet.fold
         (fun f acc ->
           if not (String.contains f '/') then StringSet.add f acc else acc)
         all_files StringSet.empty
     in
     let src_code_files =
       StringSet.elements all_files
       |> List.filter (fun f -> starts_with ~prefix:"src/" f && is_code_file f)
     in
     let mod_to_files =
       List.fold_left
         (fun acc f ->
           let m =
             f |> Filename.basename |> Filename.remove_extension
             |> String.capitalize_ascii
           in
           let prev = Option.value (StringMap.find_opt m acc) ~default:[] in
           StringMap.add m (f :: prev) acc)
         StringMap.empty src_code_files
     in
     let decl_cache = Hashtbl.create 128 in
     let decls_of_file f =
       match Hashtbl.find_opt decl_cache f with
       | Some d -> d
       | None ->
           let reason =
             ends_with ~suffix:".re" f || ends_with ~suffix:".rei" f
           in
           let d = scan_decls ~reason (read_file root f) in
           Hashtbl.add decl_cache f d;
           d
     in
     (* Collect declarations from a set of module files and any modules they
       `include` or alias, transitively. *)
     let reachable_decls start_files =
       let seen_files = Hashtbl.create 16 in
       let ctors_and_subs = ref StringSet.empty in
       let vals_and_types = ref StringSet.empty in
       let rec visit_file f =
         if not (Hashtbl.mem seen_files f) then (
           Hashtbl.add seen_files f ();
           let d = decls_of_file f in
           ctors_and_subs :=
             StringSet.union !ctors_and_subs d.ctors_and_submodules;
           vals_and_types := StringSet.union !vals_and_types d.values_and_types;
           List.iter visit_path d.referenced_paths)
       and visit_path = function
         | lib :: mod_name :: _ when StringMap.mem lib dune.wrapped_libs ->
             let lib_dir = StringMap.find lib dune.wrapped_libs in
             let prefix = lib_dir ^ "/" in
             let files =
               Option.value
                 (StringMap.find_opt mod_name mod_to_files)
                 ~default:[]
               |> List.filter (starts_with ~prefix)
             in
             List.iter visit_file files
         | first :: _ ->
             let files =
               Option.value (StringMap.find_opt first mod_to_files) ~default:[]
             in
             List.iter visit_file files
         | [] -> ()
       in
       List.iter visit_file start_files;
       (!ctors_and_subs, !vals_and_types)
     in
     (* Lazily index all src/ declarations for unqualified submodules,
       constructors and function names such as Model, Update, View, Insert. *)
     let all_src_index =
       lazy
         (let ctors_and_subs = ref StringSet.empty in
          let vals = ref StringSet.empty in
          let sub_to_files = ref StringMap.empty in
          List.iter
            (fun f ->
              let d = decls_of_file f in
              ctors_and_subs :=
                StringSet.union !ctors_and_subs d.ctors_and_submodules;
              vals := StringSet.union !vals d.values_and_types;
              StringSet.iter
                (fun s ->
                  let prev =
                    Option.value
                      (StringMap.find_opt s !sub_to_files)
                      ~default:[]
                  in
                  sub_to_files := StringMap.add s (f :: prev) !sub_to_files)
                d.submodules)
            src_code_files;
          (!ctors_and_subs, !vals, !sub_to_files))
     in
     let dir_exists name =
       StringSet.mem name all_dirs
       || StringSet.exists (ends_with ~suffix:("/" ^ name)) src_dirs
     in
     let file_path_exists name =
       StringSet.mem name all_files
       || StringSet.mem name dune.generated_files
       || StringSet.exists (ends_with ~suffix:("/" ^ name)) src_files
     in
     let check_members lineno tok scope_label files members =
       let ctors_and_subs, vals_and_types = reachable_decls files in
       List.iter
         (fun seg ->
           let ok =
             if is_upper seg.[0] then StringSet.mem seg ctors_and_subs
             else StringSet.mem seg vals_and_types
           in
           if not ok then
             err overview lineno "`%s` in `%s` not found in `%s`" seg tok
               scope_label)
         members
     in
     List.iter
       (fun (lineno, tok) ->
         if is_path_or_name_token tok then
           if ends_with ~suffix:"/" tok then (
             let name = chop_suffix tok "/" in
             if not (dir_exists name) then
               err overview lineno "directory `%s` does not exist" tok)
           else if String.contains tok '/' then (
             if (not (dir_exists tok)) && not (file_path_exists tok) then
               err overview lineno "path `%s` does not exist" tok)
           else if is_module_glob tok then (
             let prefix = chop_suffix tok "*" in
             let matches =
               StringMap.exists (fun m _ -> starts_with ~prefix m) mod_to_files
             in
             if not matches then
               err overview lineno "no module in src/ matches `%s`" tok)
           else if has_known_file_extension tok then (
             if
               (not (StringSet.mem tok src_file_basenames))
               && not (StringSet.mem tok root_basenames)
             then err overview lineno "file `%s` does not exist" tok)
           else if is_upper tok.[0] then (
             let parts = String.split_on_char '.' tok in
             if List.for_all is_ident parts then
               match parts with
               | [ single ] ->
                   let found =
                     StringMap.mem single mod_to_files
                     || StringMap.mem single dune.wrapped_libs
                     ||
                     let ctors_and_subs, _, _ = Lazy.force all_src_index in
                     StringSet.mem single ctors_and_subs
                   in
                   if not found then
                     err overview lineno
                       "module or constructor `%s` not found in src/" tok
               | first :: rest -> (
                   let lib_files =
                     match
                       (StringMap.find_opt first dune.wrapped_libs, rest)
                     with
                     | Some lib_dir, m2 :: tail ->
                         let prefix = lib_dir ^ "/" in
                         let fs =
                           Option.value
                             (StringMap.find_opt m2 mod_to_files)
                             ~default:[]
                           |> List.filter (starts_with ~prefix)
                         in
                         if fs = [] then None
                         else Some (first ^ "." ^ m2, fs, tail)
                     | _ (* not library-qualified *) -> None
                   in
                   match lib_files with
                   | Some (scope, fs, tail) ->
                       check_members lineno tok scope fs tail
                   | None -> (
                       match StringMap.find_opt first mod_to_files with
                       | Some fs -> check_members lineno tok first fs rest
                       | None -> (
                           match StringMap.find_opt first dune.wrapped_libs with
                           | Some lib_dir ->
                               err overview lineno
                                 "module `%s` in `%s` not found in `%s`"
                                 (List.hd rest) tok lib_dir
                           | None -> (
                               let _, _, sub_to_files =
                                 Lazy.force all_src_index
                               in
                               match StringMap.find_opt first sub_to_files with
                               | Some fs ->
                                   check_members lineno tok first fs rest
                               | None ->
                                   err overview lineno
                                     "module `%s` in `%s` not found in src/"
                                     first tok))))
               | [] -> ())
           else if is_plain_lower_ident tok then
             let found =
               StringSet.mem tok dune.all_libs
               || StringSet.mem tok dune.all_exes
               || StringSet.mem tok dune.external_deps
               || StringSet.mem tok src_file_basenames
               || StringSet.mem tok root_basenames
               ||
               let _, vals, _ = Lazy.force all_src_index in
               StringSet.mem tok vals
             in
             if not found then
               err overview lineno "name `%s` not found in src/" tok)
       backticks;
     (* 2d. Library dependency diagram matches (libraries ...) in src/*/dune. *)
     match extract_first_mermaid_diagram overview_lines with
     | None -> err overview 1 "missing Mermaid library dependency diagram"
     | Some diag ->
         let resolve id =
           Option.value (StringMap.find_opt id diag.labels) ~default:[ id ]
         in
         let seen_nodes = ref StringSet.empty in
         let adj = Hashtbl.create 32 in
         let add_edge a b =
           let prev =
             Option.value (Hashtbl.find_opt adj a) ~default:StringSet.empty
           in
           Hashtbl.replace adj a (StringSet.add b prev)
         in
         let check_node lineno id =
           let names = resolve id in
           List.iter
             (fun name ->
               seen_nodes := StringSet.add name !seen_nodes;
               if not (StringMap.mem name dune.nodes) then
                 err overview lineno
                   "unknown library `%s` in dependency diagram" name)
             names;
           names
         in
         List.iter
           (fun (line, id) -> ignore (check_node line id))
           diag.standalone;
         List.iter
           (fun { lineno; src_id; dst_id } ->
             let srcs = check_node lineno src_id in
             let dsts = check_node lineno dst_id in
             List.iter
               (fun s ->
                 List.iter
                   (fun d ->
                     add_edge s d;
                     match StringMap.find_opt d dune.nodes with
                     | Some info when StringMap.mem s dune.nodes ->
                         if not (StringSet.mem s info.deps) then
                           err overview lineno
                             "`%s` does not depend on `%s` in `%s`" d s
                             info.dune_file
                     | Some _ | None -> ())
                   dsts)
               srcs)
           diag.arrows;
         StringMap.iter
           (fun name info ->
             if not (StringSet.mem name !seen_nodes) then
               err overview diag.start_line
                 "library `%s` (from `%s`) is missing from dependency diagram"
                 name info.dune_file)
           dune.nodes;
         (* Every direct dune dependency between diagram nodes must be
           represented in the diagram (directly or transitively). *)
         let reachable start target =
           let visited = Hashtbl.create 16 in
           let rec dfs cur =
             if cur = target then true
             else if Hashtbl.mem visited cur then false
             else (
               Hashtbl.add visited cur ();
               let nexts =
                 Option.value (Hashtbl.find_opt adj cur)
                   ~default:StringSet.empty
               in
               StringSet.exists dfs nexts)
           in
           let nexts =
             Option.value (Hashtbl.find_opt adj start) ~default:StringSet.empty
           in
           StringSet.exists dfs nexts
         in
         StringMap.iter
           (fun dst info ->
             StringSet.iter
               (fun src ->
                 if StringMap.mem src dune.nodes && not (reachable src dst) then
                   err overview diag.start_line
                     "dependency `%s --> %s` (from `%s`) is missing from \
                      dependency diagram"
                     src dst info.dune_file)
               info.deps)
           dune.nodes);
  List.rev !errors

let () =
  let root =
    match Array.to_list Sys.argv with
    | [ _ ] -> "."
    | [ _; dir ] -> dir
    | [] | _ :: _ :: _ :: _ ->
        prerr_endline "usage: check_docs [ROOT]";
        exit 2
  in
  match check_repo root with
  | [] -> ()
  | _ :: _ as errs ->
      List.iter prerr_endline errs;
      prerr_endline
        "Update the listed links, names or diagram to match the tree, then run \
         `dune exec scripts/check_docs.exe`.";
      exit 1
