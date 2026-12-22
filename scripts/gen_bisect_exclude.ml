(* Writes the bisect_ppx exclusions file, naming every serializer that
   [@@deriving sexp] / [@@deriving yojson] may generate in the [.re] and [.ml]
   files given as arguments, so that coverage measures handwritten code.
   Arguments with other extensions are skipped without being opened.

   Exclusions match top-level binding names, and a handwritten [t_of_sexp] has
   the same name as a derived one. So each file gets its own list of exact
   names, built from the types it declares, minus the names it binds itself.
   A name that is both derived and handwritten in one file stays instrumented.

   [@@deriving show] needs no entry (bisect_ppx already skips its output), and
   equal/compare are deliberately left in: their hand-written versions count.

   Names are found by regexp, over text whose comments and literals have been
   blanked out first (see [code_of]). *)

(* A type declaration, in Reason or OCaml syntax. [and] also matches value
   bindings; those only add names that nothing is derived under. *)
let type_decl =
  Str.regexp
    "\\b\\(type\\|and\\)[ \t\n\
     ]+\\(\\(nonrec\\|rec\\)[ \t\n\
     ]+\\)?\\(\\('[a-z_]+\\|([^()=]*)\\)[ \t\n\
     ]+\\)?\\([a-z_][A-Za-z0-9_']*\\)"

(* A name the file binds with [let] or [and]. *)
let value_binding =
  Str.regexp
    "\\b\\(let\\|and\\)[ \t\n\
     ]+\\(rec[ \t\n\
     ]+\\)?(?[ \t\n\
     ]*\\([a-z_][A-Za-z0-9_']*\\)"

(* What follows a name that is not a handwritten definition: a comma (a tuple
   pattern, which bisect_ppx never matches by name), or the rest of a
   re-export such as [let sexp_of_t = sexp_of_t;]. *)
let not_a_definition name =
  Str.regexp ("[ \t\n]*\\(,\\|=[ \t\n]*" ^ Str.quote name ^ "[ \t\n]*;\\)")

(* The percent signs of a quoted extension must be followed by a
   dotted identifier. Only horizontal blanks can precede its delimiter. *)
let quoted_extension =
  (* As in both comment lexers, continuation bytes must follow a lead byte. *)
  let utf8 = "[\192-\255][\128-\191]*" in
  let ident =
    "\\([a-zA-Z_]\\|" ^ utf8 ^ "\\)\\([a-zA-Z_0-9']\\|" ^ utf8 ^ "\\)*"
  in
  Str.regexp ("%%?" ^ ident ^ "\\(\\." ^ ident ^ "\\)*[ \t\012]*")

let is_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
  | _ -> false

(* Inside a comment the lexers consume two apostrophes or a complete
   character literal as one token. Its closing apostrophe cannot start
   another token, and a stray apostrophe cannot hide a comment boundary. *)
let comment_char =
  let escape =
    {|\\\([\\'"ntbr ]\|[0-9][0-9][0-9]\|x[0-9a-fA-F][0-9a-fA-F]\)|}
  in
  Str.regexp ("'\\([^'\\\\\r\n]\\|\r*\n\\|" ^ escape ^ "\\)?'")

(* Only OCaml recognizes octal character escapes inside comments. *)
let ocaml_octal_char = Str.regexp {|'\\o[0-3][0-7][0-7]'|}

(* [text] with comments and the contents of string and character literals
   turned into spaces, so that neither hides a binding name from the regexps
   above nor looks like one. [reason] selects the comment syntax. Block comments
   nest, and a string inside one may hold its closing delimiter. *)
let code_of ~reason text =
  let length = String.length text in
  let code = Bytes.of_string text in
  let at i prefix =
    let n = String.length prefix in
    i + n <= length && String.sub text i n = prefix
  in
  let blank start stop =
    for i = start to min stop length - 1 do
      if text.[i] <> '\n' then Bytes.set code i ' '
    done
  in
  let opening, closing = if reason then ("/*", "*/") else ("(*", "*)") in
  (* Each [skip_] function returns the position following what starts at [i]. *)
  let rec skip_string i =
    if i >= length then length
    else
      match text.[i] with
      | '"' -> i + 1
      | '\\' -> skip_string (i + 2)
      | _ -> skip_string (i + 1)
  in
  let rec skip_while accepts i =
    if i < length && accepts text.[i] then skip_while accepts (i + 1) else i
  in
  (* [{|...|}] or [{id|...|id}], or a quoted extension such as
     [{%name id|...|id}], if one starts at [i]. *)
  let skip_quoted i =
    let delimiter =
      if Str.string_match quoted_extension text (i + 1) then Str.match_end ()
      else i + 1
    in
    (* Reason also permits digits and apostrophes after the first letter.
       Both lexers normalize identifiers before comparing delimiters. *)
    let delimiter_end start =
      let letter = function
        | 'a' .. 'z' | '_' | '\128' .. '\255' -> true
        | _ -> false
      in
      if reason && start < length && letter text.[start] then
        skip_while (fun c -> is_ident_char c || c >= '\128') (start + 1)
      else skip_while letter start
    in
    let normalized start stop =
      Misc.Utf8_lexeme.normalize (String.sub text start (stop - start))
    in
    let bar = delimiter_end delimiter in
    if not (at bar "|") then None
    else
      match normalized delimiter bar with
      | Error _ -> None
      | Ok id ->
          let rec find k =
            match String.index_from_opt text k '|' with
            | None -> None
            | Some pipe ->
                let start = pipe + 1 in
                let stop = delimiter_end start in
                if at stop "}" && normalized start stop = Ok id then
                  Some (stop + 1)
                else find start
          in
          if Misc.Utf8_lexeme.is_lowercase id then find (bar + 1) else None
  in
  (* A character literal, as opposed to a type variable or a primed name. *)
  let skip_char i =
    if i > 0 && is_ident_char text.[i - 1] then None
    else if at (i + 1) "\\" then
      Option.map succ (String.index_from_opt text (min (i + 3) length) '\'')
    else if i + 2 < length && text.[i + 2] = '\'' then Some (i + 3)
    else None
  in
  let skip_string_literal i =
    match text.[i] with
    | '"' -> Some (skip_string (i + 1))
    | '{' -> skip_quoted i
    | _ -> None
  in
  let skip_literal i =
    if text.[i] = '\'' then skip_char i else skip_string_literal i
  in
  let rec skip_block depth i =
    if i >= length then length
    else if at i opening then skip_block (depth + 1) (i + 2)
    else if at i closing then
      if depth = 1 then i + 2 else skip_block (depth - 1) (i + 2)
    else if
      text.[i] = '\''
      && (Str.string_match comment_char text i
         || ((not reason) && Str.string_match ocaml_octal_char text i))
    then skip_block depth (Str.match_end ())
    else
      match skip_string_literal i with
      | Some stop -> skip_block depth stop
      | None -> skip_block depth (i + 1)
  in
  let rec scan i =
    if i < length then
      if at i opening then (
        let stop = skip_block 1 (i + 2) in
        blank i stop;
        scan stop)
      else if reason && at i "//" then (
        let stop =
          Option.value (String.index_from_opt text i '\n') ~default:length
        in
        blank i stop;
        scan stop)
      else
        match skip_literal i with
        | Some stop ->
            blank (i + 1) (stop - 1);
            scan stop
        | None -> scan (i + 1)
  in
  scan 0;
  Bytes.to_string code

let matches regexp group text =
  let rec from pos acc =
    match Str.search_forward regexp text pos with
    | exception Not_found -> acc
    | _ ->
        let found = (Str.matched_group group text, Str.match_end ()) in
        from (snd found) (found :: acc)
  in
  from 0 []

let handwritten_names text =
  matches value_binding 3 text
  |> List.filter_map (fun (name, stop) ->
      if Str.string_match (not_a_definition name) text stop then None
      else Some name)

let derived_names ty =
  [
    "sexp_of_" ^ ty;
    ty ^ "_of_sexp";
    "__" ^ ty ^ "_of_sexp__";
    "yojson_of_" ^ ty;
    ty ^ "_of_yojson";
  ]

let exclude path =
  let text =
    In_channel.with_open_bin path In_channel.input_all
    |> code_of ~reason:(Filename.check_suffix path ".re")
  in
  match Str.search_forward (Str.regexp_string "deriving") text 0 with
  | exception Not_found -> ()
  | _ -> (
      let handwritten = handwritten_names text in
      let names =
        matches type_decl 6 text
        |> List.concat_map (fun (ty, _) -> derived_names ty)
        |> List.filter (fun name -> not (List.mem name handwritten))
        |> List.sort_uniq String.compare
      in
      (* [file "path"] with no list would exclude the whole file. *)
      match names with
      | [] -> ()
      | _ :: _ ->
          Printf.printf "file \"%s\" [\n" path;
          List.iter (Printf.printf "  name \"%s\";\n") names;
          print_string "]\n")

let () =
  Array.to_list Sys.argv |> List.tl
  |> List.filter (fun path ->
      Filename.check_suffix path ".re" || Filename.check_suffix path ".ml")
  |> List.map (String.split_on_char '/')
  |> List.sort (List.compare String.compare)
  |> List.iter (fun segments -> exclude (String.concat "/" segments))
