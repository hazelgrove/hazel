(* check_docs [ROOT]
   Verifies developer documentation against the repository tree:
   1. Relative links (and heading anchors) in docs/*.md, CONTRIBUTING.md and
      every README.md resolve to existing targets.
   2. In docs/overview.md: every backticked directory, file, module, constructor
      or function exists; every top-level src/ directory is mentioned; every
      other file in docs/ is linked; the library dependency diagram matches the
      (libraries ...) fields of src/*/dune. *)

module StringSet = Set.Make (String)
module StringMap = Map.Make (String)

let starts_with ~prefix s = String.starts_with ~prefix s
let ends_with ~suffix s = String.ends_with ~suffix s

let chop_suffix s suffix =
  String.sub s 0 (String.length s - String.length suffix)

let is_upper = function 'A' .. 'Z' -> true | _ -> false
let is_lower = function 'a' .. 'z' -> true | _ -> false
let is_digit = function '0' .. '9' -> true | _ -> false

let is_ident_char c =
  is_upper c || is_lower c || is_digit c || c = '_' || c = '\''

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
        if Sys.is_directory full_path then (
          if not (skip_dir name) then (
            dirs := StringSet.add path !dirs;
            walk path))
        else files := StringSet.add path !files)
      entries
  in
  walk "";
  (!files, !dirs)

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

(* ---------- Minimal dune s-expression parser ---------- *)

type sexp = Atom of string | List of sexp list

let parse_sexps text =
  let len = String.length text in
  let rec skip_ws i =
    if i >= len then len
    else
      match text.[i] with
      | ' ' | '\t' | '\r' | '\n' -> skip_ws (i + 1)
      | ';' ->
          let j =
            match String.index_from_opt text i '\n' with
            | Some nl -> nl + 1
            | None -> len
          in
          skip_ws j
      | _ (* non-whitespace, non-comment *) -> i
  in
  let parse_string i =
    let buf = Buffer.create 16 in
    let rec loop j =
      if j >= len then (Buffer.contents buf, len)
      else
        match text.[j] with
        | '"' -> (Buffer.contents buf, j + 1)
        | '\\' when j + 1 < len ->
            Buffer.add_char buf text.[j + 1];
            loop (j + 2)
        | c ->
            Buffer.add_char buf c;
            loop (j + 1)
    in
    loop (i + 1)
  in
  let parse_atom i =
    let rec loop j =
      if j >= len then j
      else
        match text.[j] with
        | ' ' | '\t' | '\r' | '\n' | '(' | ')' | ';' | '"' -> j
        | _ (* atom character *) -> loop (j + 1)
    in
    let j = loop i in
    (String.sub text i (j - i), j)
  in
  let rec parse_one i =
    let i = skip_ws i in
    if i >= len then None
    else
      match text.[i] with
      | '(' ->
          let rec elems j acc =
            let j = skip_ws j in
            if j >= len then (List (List.rev acc), len)
            else if text.[j] = ')' then (List (List.rev acc), j + 1)
            else
              match parse_one j with
              | None -> (List (List.rev acc), len)
              | Some (e, j') -> elems j' (e :: acc)
          in
          Some (elems (i + 1) [])
      | ')' -> None
      | '"' ->
          let s, j = parse_string i in
          Some (Atom s, j)
      | _ (* atom start *) ->
          let a, j = parse_atom i in
          Some (Atom a, j)
  in
  let rec all i acc =
    match parse_one i with
    | None -> List.rev acc
    | Some (e, j) -> all j (e :: acc)
  in
  all 0 []

let rec collect_atoms = function
  | Atom s -> [ s ]
  | List xs -> List.concat_map collect_atoms xs

let find_field key fields =
  List.find_map
    (function
      | List (Atom k :: rest) when k = key -> Some rest
      | Atom _ | List _ -> None)
    fields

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
        let sexps = parse_sexps (read_file root f) in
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
                    let libs =
                      match find_field "libraries" fields with
                      | Some xs -> List.concat_map collect_atoms xs
                      | None -> []
                    in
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
                let libs =
                  match find_field "libraries" fields with
                  | Some xs -> List.concat_map collect_atoms xs
                  | None -> []
                in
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

(* Blank inline code spans (`...`) with spaces so links inside code examples are
   ignored while link syntax around backticked text, e.g. [`foo`](bar), stays
   intact. Also returns the extracted single-backtick spans. *)
let scan_inline_code line =
  let n = String.length line in
  let out = Bytes.of_string line in
  let spans = ref [] in
  let rec count_bt i =
    if i < n && line.[i] = '`' then count_bt (i + 1) else i
  in
  let rec find_close k i =
    if i >= n then None
    else if line.[i] = '`' then
      let j = count_bt i in
      if j - i = k then Some (i, j) else find_close k j
    else find_close k (i + 1)
  in
  let rec loop i =
    if i < n then
      if line.[i] = '`' then
        let j = count_bt i in
        let k = j - i in
        match find_close k j with
        | Some (close_start, close_end) ->
            let content = String.sub line j (close_start - j) in
            spans := content :: !spans;
            for p = i to close_end - 1 do
              Bytes.set out p ' '
            done;
            loop close_end
        | None -> loop j
      else loop (i + 1)
  in
  loop 0;
  (Bytes.to_string out, List.rev !spans)

let has_scheme target =
  let n = String.length target in
  let is_scheme_char c =
    is_upper c || is_lower c || is_digit c || c = '+' || c = '-' || c = '.'
  in
  n > 1
  && (is_upper target.[0] || is_lower target.[0])
  &&
  let rec loop i =
    if i >= n then false
    else if target.[i] = ':' then true
    else if is_scheme_char target.[i] then loop (i + 1)
    else false
  in
  loop 1

let url_decode s =
  let n = String.length s in
  let hex c =
    match c with
    | '0' .. '9' -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' -> Some (Char.code c - Char.code 'a' + 10)
    | 'A' .. 'F' -> Some (Char.code c - Char.code 'A' + 10)
    | _ (* non-hex *) -> None
  in
  let buf = Buffer.create n in
  let rec loop i =
    if i < n then
      if s.[i] = '%' && i + 2 < n then (
        match (hex s.[i + 1], hex s.[i + 2]) with
        | Some hi, Some lo ->
            Buffer.add_char buf (Char.chr ((hi * 16) + lo));
            loop (i + 3)
        | _ (* malformed escape *) ->
            Buffer.add_char buf '%';
            loop (i + 1))
      else (
        Buffer.add_char buf s.[i];
        loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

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

(* Strip [label](url) to label, remove backticks and HTML tags, then turn into
   GitHub's heading anchor slug. *)
let github_slug heading =
  let n = String.length heading in
  (* Strip trailing closing ATX hashes. *)
  let rec trim_right i =
    if i > 0 && (heading.[i - 1] = ' ' || heading.[i - 1] = '\t') then
      trim_right (i - 1)
    else i
  in
  let e = trim_right n in
  let rec strip_hashes i =
    if i > 0 && heading.[i - 1] = '#' then strip_hashes (i - 1) else i
  in
  let e =
    let k = strip_hashes e in
    if k < e && (k = 0 || heading.[k - 1] = ' ' || heading.[k - 1] = '\t') then
      trim_right k
    else e
  in
  let text = String.sub heading 0 e in
  (* Unwrap [label](url) -> label. *)
  let unwrap_links s =
    let len = String.length s in
    let buf = Buffer.create len in
    let rec loop i =
      if i < len then
        if s.[i] = '[' then (
          match String.index_from_opt s (i + 1) ']' with
          | Some close_br when close_br + 1 < len && s.[close_br + 1] = '(' -> (
              match String.index_from_opt s (close_br + 2) ')' with
              | Some close_p ->
                  Buffer.add_substring buf s (i + 1) (close_br - i - 1);
                  loop (close_p + 1)
              | None ->
                  Buffer.add_char buf '[';
                  loop (i + 1))
          | Some _ | None ->
              Buffer.add_char buf '[';
              loop (i + 1))
        else (
          Buffer.add_char buf s.[i];
          loop (i + 1))
    in
    loop 0;
    Buffer.contents buf
  in
  let plain = unwrap_links text |> String.trim in
  let len = String.length plain in
  let buf = Buffer.create len in
  let rec loop i =
    if i < len then
      match plain.[i] with
      | '<' -> (
          match String.index_from_opt plain (i + 1) '>' with
          | Some close -> loop (close + 1)
          | None -> loop (i + 1))
      | 'A' .. 'Z' as c ->
          Buffer.add_char buf (Char.lowercase_ascii c);
          loop (i + 1)
      | ('a' .. 'z' | '0' .. '9' | '-' | '_') as c ->
          Buffer.add_char buf c;
          loop (i + 1)
      | ' ' ->
          Buffer.add_char buf '-';
          loop (i + 1)
      | c when Char.code c >= 128 ->
          (* Drop UTF-8 punctuation dashes (en/em dash: E2 80 93 / 94); keep
             other multibyte characters. *)
          if
            i + 2 < len
            && Char.code plain.[i] = 0xe2
            && Char.code plain.[i + 1] = 0x80
            && (Char.code plain.[i + 2] = 0x93 || Char.code plain.[i + 2] = 0x94)
          then loop (i + 3)
          else (
            Buffer.add_char buf c;
            loop (i + 1))
      | _ (* ASCII punctuation *) -> loop (i + 1)
  in
  loop 0;
  Buffer.contents buf

let extract_html_ids line =
  let n = String.length line in
  let ids = ref [] in
  let match_attr pos name =
    let k = String.length name in
    pos + k + 2 < n
    && String.sub line pos k = name
    && line.[pos + k] = '='
    && (line.[pos + k + 1] = '"' || line.[pos + k + 1] = '\'')
    && (pos = 0 || not (is_ident_char line.[pos - 1]))
  in
  let rec loop i =
    if i < n then
      let found =
        if match_attr i "id" then Some (i + 3, line.[i + 3])
        else if match_attr i "name" then Some (i + 5, line.[i + 5])
        else None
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
  let counts = Hashtbl.create 32 in
  let fence = ref None in
  List.iter
    (fun line ->
      match !fence with
      | Some f -> if is_closing_fence f line then fence := None
      | None -> (
          match detect_fence line with
          | Some (f, _) -> fence := Some f
          | None ->
              let n = String.length line in
              let rec count_h i =
                if i < n && line.[i] = '#' then count_h (i + 1) else i
              in
              let h = count_h 0 in
              if h >= 1 && h <= 6 && h < n && (line.[h] = ' ' || line.[h] = '\t')
              then (
                let text = String.sub line (h + 1) (n - h - 1) in
                let base = github_slug text in
                let prev =
                  Option.value (Hashtbl.find_opt counts base) ~default:0
                in
                Hashtbl.replace counts base (prev + 1);
                let slug =
                  if prev = 0 then base else Printf.sprintf "%s-%d" base prev
                in
                anchors := StringSet.add slug !anchors);
              List.iter
                (fun id -> anchors := StringSet.add id !anchors)
                (extract_html_ids line)))
    lines;
  !anchors

(* Extract all markdown link targets from a file, returning (lineno, raw_target)
   in document order. Handles multi-line [text\nmore](url), balanced parentheses
   in destinations, and reference-style definitions [ref]: url. *)
let extract_links lines =
  let links = ref [] in
  let fence = ref None in
  let open_brackets = ref 0 in
  let extract_inline lineno line =
    let n = String.length line in
    let rec read_dest i depth =
      if i >= n then None
      else
        match line.[i] with
        | ' ' | '\t' -> Some i
        | '(' -> read_dest (i + 1) (depth + 1)
        | ')' -> if depth = 1 then Some i else read_dest (i + 1) (depth - 1)
        | _ (* url char *) -> read_dest (i + 1) depth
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
            let rec skip_sp j =
              if j < n && (line.[j] = ' ' || line.[j] = '\t') then
                skip_sp (j + 1)
              else j
            in
            let start = skip_sp (i + 2) in
            if start < n && line.[start] = '<' then
              match String.index_from_opt line (start + 1) '>' with
              | Some stop ->
                  let dest = String.sub line (start + 1) (stop - start - 1) in
                  links := (lineno, dest) :: !links;
                  loop (stop + 1)
              | None -> loop (i + 2)
            else
              match read_dest start 1 with
              | Some stop ->
                  let dest = String.sub line start (stop - start) in
                  if dest <> "" then links := (lineno, dest) :: !links;
                  loop (stop + 1)
              | None -> loop (i + 2))
        | ']' ->
            if !open_brackets > 0 then decr open_brackets;
            loop (i + 1)
        | _ (* prose char *) -> loop (i + 1)
    in
    loop 0
  in
  let extract_ref_def lineno line =
    let trimmed = String.trim line in
    let n = String.length trimmed in
    if n > 3 && trimmed.[0] = '[' then
      match String.index_from_opt trimmed 1 ']' with
      | Some close when close + 1 < n && trimmed.[close + 1] = ':' ->
          let rest =
            String.trim (String.sub trimmed (close + 2) (n - close - 2))
          in
          if rest <> "" then
            let dest =
              if rest.[0] = '<' then
                match String.index_from_opt rest 1 '>' with
                | Some stop -> String.sub rest 1 (stop - 1)
                | None -> ""
              else
                let stop =
                  match String.index_opt rest ' ' with
                  | Some sp -> sp
                  | None -> String.length rest
                in
                String.sub rest 0 stop
            in
            if dest <> "" then links := (lineno, dest) :: !links
      | Some _ | None -> ()
  in
  List.iteri
    (fun idx line ->
      let lineno = idx + 1 in
      match !fence with
      | Some f -> if is_closing_fence f line then fence := None
      | None -> (
          match detect_fence line with
          | Some (f, _) ->
              fence := Some f;
              open_brackets := 0
          | None ->
              if String.trim line = "" then open_brackets := 0
              else (
                extract_ref_def lineno line;
                let cleaned, _ = scan_inline_code line in
                extract_inline lineno cleaned)))
    lines;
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
  let n = String.length text in
  let at i s =
    let k = String.length s in
    i + k <= n && String.sub text i k = s
  in
  let open_c, close_c = if reason then ("/*", "*/") else ("(*", "*)") in
  let rec skip_string i =
    if i >= n then n
    else
      match text.[i] with
      | '"' -> i + 1
      | '\\' -> skip_string (i + 2)
      | _ (* string char *) -> skip_string (i + 1)
  in
  let skip_quoted i =
    (* Matches {|...|} or {id|...|id} (lowercase delimiter). *)
    let rec del_end j =
      if j < n && (is_lower text.[j] || text.[j] = '_') then del_end (j + 1)
      else j
    in
    let bar = del_end (i + 1) in
    if bar < n && text.[bar] = '|' then
      let tag = "|" ^ String.sub text (i + 1) (bar - i - 1) ^ "}" in
      let tlen = String.length tag in
      let rec find k =
        if k + tlen > n then Some n
        else if at k tag then Some (k + tlen)
        else find (k + 1)
      in
      find (bar + 1)
    else None
  in
  let rec skip_block depth i =
    if i >= n then n
    else if at i open_c then skip_block (depth + 1) (i + 2)
    else if at i close_c then
      if depth = 1 then i + 2 else skip_block (depth - 1) (i + 2)
    else if text.[i] = '"' then skip_block depth (skip_string (i + 1))
    else skip_block depth (i + 1)
  in
  let toks = ref [] in
  let rec scan i =
    if i < n then
      if at i open_c then scan (skip_block 1 (i + 2))
      else if reason && at i "//" then
        let j = Option.value (String.index_from_opt text i '\n') ~default:n in
        scan j
      else
        match text.[i] with
        | ' ' | '\t' | '\r' | '\n' -> scan (i + 1)
        | '"' -> scan (skip_string (i + 1))
        | '{' -> (
            match skip_quoted i with
            | Some j -> scan j
            | None ->
                toks := Other :: !toks;
                scan (i + 1))
        | '\'' ->
            (* Character literal vs type variable ('a). *)
            if i + 2 < n && text.[i + 1] = '\\' then (
              match String.index_from_opt text (i + 2) '\'' with
              | Some stop when stop - i <= 6 -> scan (stop + 1)
              | Some _ | None ->
                  toks := Other :: !toks;
                  scan (i + 1))
            else if i + 2 < n && text.[i + 2] = '\'' then scan (i + 3)
            else (
              toks := Other :: !toks;
              scan (i + 1))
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
          match rest with Ident ("nonrec" | "rec") :: tl -> tl | tl -> tl
        in
        (* Skip OCaml-style type parameters before the type name. *)
        let rec skip_tparams = function
          | Other :: Ident _ :: tl -> skip_tparams tl
          | LParen :: _ as tl -> skip_tparams (skip_paren_group tl)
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

let split_arrow line =
  let n = String.length line in
  let arrows = [ "-->"; "-.->"; "==>"; "->" ] in
  let rec find i =
    if i >= n then None
    else
      match
        List.find_opt
          (fun a ->
            let k = String.length a in
            i + k <= n && String.sub line i k = a)
          arrows
      with
      | Some a ->
          let lhs = String.sub line 0 i in
          let after = i + String.length a in
          let rhs_raw = String.trim (String.sub line after (n - after)) in
          (* Strip optional Mermaid edge label |...| *)
          let rhs =
            if starts_with ~prefix:"|" rhs_raw then
              match String.index_from_opt rhs_raw 1 '|' with
              | Some stop ->
                  String.sub rhs_raw (stop + 1)
                    (String.length rhs_raw - stop - 1)
              | None -> rhs_raw
            else rhs_raw
          in
          Some (lhs, rhs)
      | None -> find (i + 1)
  in
  find 0

let extract_first_mermaid_diagram lines =
  let fence = ref None in
  let in_mermaid = ref false in
  let start_line = ref 0 in
  let raw_lines = ref [] in
  let done_diagram = ref false in
  List.iteri
    (fun idx line ->
      if not !done_diagram then
        let lineno = idx + 1 in
        match !fence with
        | Some f ->
            if is_closing_fence f line then (
              fence := None;
              if !in_mermaid then (
                in_mermaid := false;
                done_diagram := true))
            else if !in_mermaid then raw_lines := (lineno, line) :: !raw_lines
        | None -> (
            match detect_fence line with
            | Some (f, info) ->
                fence := Some f;
                if String.lowercase_ascii info = "mermaid" then (
                  in_mermaid := true;
                  start_line := lineno)
            | None -> ()))
    lines;
  if !start_line = 0 then None
  else
    let labels = ref StringMap.empty in
    let arrows = ref [] in
    List.iter
      (fun (lineno, line) ->
        let trimmed = String.trim line in
        if
          trimmed <> ""
          && (not (starts_with ~prefix:"%%" trimmed))
          && (not (starts_with ~prefix:"flowchart" trimmed))
          && not (starts_with ~prefix:"graph" trimmed)
        then
          match split_arrow trimmed with
          | Some (lhs, rhs) ->
              let src_id, src_lbl = parse_node_token lhs in
              let dst_id, dst_lbl = parse_node_token rhs in
              Option.iter
                (fun ls -> labels := StringMap.add src_id ls !labels)
                src_lbl;
              Option.iter
                (fun ls -> labels := StringMap.add dst_id ls !labels)
                dst_lbl;
              if src_id <> "" && dst_id <> "" then
                arrows := { lineno; src_id; dst_id } :: !arrows
          | None ->
              if String.contains trimmed '[' then
                let id, lbl = parse_node_token trimmed in
                Option.iter
                  (fun ls -> labels := StringMap.add id ls !labels)
                  lbl)
      (List.rev !raw_lines);
    Some
      { start_line = !start_line; labels = !labels; arrows = List.rev !arrows }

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
          if not (has_scheme raw) then
            let target_opt, anchor_opt =
              if starts_with ~prefix:"#" raw then
                (Some file, Some (String.sub raw 1 (String.length raw - 1)))
              else
                let path_part, anchor =
                  match String.index_opt raw '#' with
                  | Some h ->
                      ( String.sub raw 0 h,
                        Some
                          (String.sub raw (h + 1) (String.length raw - h - 1))
                      )
                  | None -> (raw, None)
                in
                let decoded = url_decode path_part in
                (normalize_path base_dir decoded, anchor)
            in
            match target_opt with
            | None ->
                err file lineno "broken link `%s` (escapes repository root)" raw
            | Some resolved ->
                let exists =
                  resolved = ""
                  || StringSet.mem resolved all_files
                  || StringSet.mem resolved all_dirs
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
                         && StringSet.mem resolved all_files
                         && ends_with ~suffix:".md" resolved ->
                      let anchors = anchors_of resolved in
                      if not (StringSet.mem anchor anchors) then
                        if raw = "#" ^ anchor then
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
     let fence = ref None in
     List.iteri
       (fun idx line ->
         let lineno = idx + 1 in
         match !fence with
         | Some f -> if is_closing_fence f line then fence := None
         | None -> (
             match detect_fence line with
             | Some (f, _) -> fence := Some f
             | None ->
                 let _, spans = scan_inline_code line in
                 List.iter
                   (fun s -> backticks := (lineno, s) :: !backticks)
                   spans))
       overview_lines;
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
         then err overview 1 "top-level directory `%s` is not mentioned" d)
       src_top_dirs;
     (* 2b. Every other file in docs/ is linked. *)
     let docs_files =
       StringSet.elements all_files
       |> List.filter (fun f -> starts_with ~prefix:"docs/" f && f <> overview)
     in
     List.iter
       (fun f ->
         if not (StringSet.mem f !overview_link_targets) then
           err overview 1 "doc file `%s` is not linked" f)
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
         (let subs = ref StringSet.empty in
          let ctors_and_subs = ref StringSet.empty in
          let vals = ref StringSet.empty in
          let sub_to_files = ref StringMap.empty in
          List.iter
            (fun f ->
              let d = decls_of_file f in
              subs := StringSet.union !subs d.submodules;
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
          (!subs, !ctors_and_subs, !vals, !sub_to_files))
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
                     let _, ctors_and_subs, _, _ = Lazy.force all_src_index in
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
                               let _, _, _, sub_to_files =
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
               let _, _, vals, _ = Lazy.force all_src_index in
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
         List.iter
           (fun { lineno; src_id; dst_id } ->
             let srcs = resolve src_id in
             let dsts = resolve dst_id in
             List.iter
               (fun s ->
                 seen_nodes := StringSet.add s !seen_nodes;
                 if not (StringMap.mem s dune.nodes) then
                   err overview lineno
                     "unknown library `%s` in dependency diagram" s)
               srcs;
             List.iter
               (fun d ->
                 seen_nodes := StringSet.add d !seen_nodes;
                 if not (StringMap.mem d dune.nodes) then
                   err overview lineno
                     "unknown library `%s` in dependency diagram" d)
               dsts;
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
    | _ ->
        prerr_endline "usage: check_docs [ROOT]";
        exit 2
  in
  match check_repo root with
  | [] -> ()
  | errs ->
      List.iter prerr_endline errs;
      exit 1
