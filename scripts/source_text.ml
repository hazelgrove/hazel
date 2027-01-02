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
