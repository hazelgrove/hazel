{
open Lexing
open Parser

(* Innermost-open-delimiter stack: Hazel disambiguates `;` by sort —
   directly inside module/signature braces it is the item separator,
   anywhere else (incl. inside parens/brackets nested in braces) it is
   the Seq operator. Track it here so the parser sees two tokens.
   NB stateful across lexbufs is fine: each parse starts fresh via
   reset from Interface. *)
let delim_stack : char list ref = ref []
let push_delim c = delim_stack := c :: !delim_stack
let pop_delim () =
  match !delim_stack with [] -> () | _ :: tl -> delim_stack := tl
let semi_token () =
  match !delim_stack with '{' :: _ -> MOD_SEMI | _ -> SEMI_COLON

(* The hints still waiting for their `test`. The editor gives the next `test`
   to the innermost of them, whatever parentheses, brackets or `end` lie
   between: `hint (test 1 end) test 2 end` is no hinted test with a test in
   its hint. As a token of its own, HINT_TEST cannot start a test there, so
   the parser gives up. *)
let open_hints = ref 0
let hint_token () = Int.incr open_hints; HINT
let test_token () =
  if !open_hints > 0 then (Int.decr open_hints; HINT_TEST) else TEST

(* At the close of @<...> the dot in >. starts a projection.
   At any other depth it is part of a floating-point comparison.
   Use the same delimiter stack as for item separators. *)
let close_args () =
  match !delim_stack with
  | '<' :: rest -> delim_stack := rest; true
  | _ -> false
let in_selection () =
  match !delim_stack with '.' :: _ -> true | _ -> false
let projects ~label = function
  | DOT -> true
  (* Reuse the delimiter stack to keep a later number's spelling too.
     A parenthesis around a selection has just been pushed by raw_token. *)
  | OPEN_PAREN when label ->
      pop_delim (); push_delim '.'; true
  | COMMA -> in_selection ()
  (* The grammar drops a refractor and its parentheses. Its argument
     still occupies the same label slot. *)
  | PROJECTOR_INVOKE _ when label && in_selection () -> true
  | TYP_AP_SYMBOL -> push_delim '<'; false
  | GREATER_THAN -> ignore (close_args ()); false
  | GREATER_THAN_FLOAT -> close_args ()
  (* Only a dot or a selection delimiter starts a label, apart from the
     transparent decorations handled above. *)
  | _ -> false

(* The token before, where it ended, and whether the next token
   starts a fact name or a projection label. *)
let last_token = ref ("", 0, false, false)

let reset () = delim_stack := []; open_hints := 0; last_token := ("", 0, false, false)

(* Whether the editor reads two tokens otherwise for the gap between them.
   Without one, it goes on with a token as long as it can: `a|=>b` has the
   operator `|=`, and `test$_$` is one name. With one, brackets hold a hole:
   `[ ]` is a list of one. *)
let gap_matters ~is_potential_token ~gap last next =
  if gap then
    match last, next with
    | "[", "]" | "{", "}" -> true
    | _ -> false
  else
    match last, next with
    | "", _ | _, "" | "[", "]" | "{", "}" -> false
    | _ ->
      let first =
        if Char.to_int next.[0] < 128 then String.prefix next 1
        else fst (Language.Token.split_nth next 1) in
      (* A trigger separates its argument from its neighbours, even in
         `in^^probe((x))`. Check here, before the weave removes the trigger. *)
      is_potential_token (last ^ first)
      && Option.is_none (Language.Token.of_projector_invoke next)

(* Keywords matched after lexing an identifier rather than as rules of their
   own: one more literal rule per keyword overflows ocamllex's transition
   table, since names span UTF-8. Same result, since a rule-level keyword
   only wins at equal length and longest match still lexes `theorems` as a
   name. *)
let ident_or_keyword = function
  | "undefined" -> UNDEF
  | "theorem" -> THEOREM
  | "forall" -> FORALL
  (* Menhir has no derivation syntax, and the editor expands these words as
     form openers rather than names or labels. *)
  | "of_prop" | "of_ctx" | "of_jdmt"
  | "of_alfa_exp" | "of_alfa_typ" | "of_alfa_pat" | "of_alfa_tpat" as k ->
      raise (Failure ("Lex error: derivation keyword: '" ^ k ^ "'"))
  (* The byte classes overapproximate Unicode names, including spaces. *)
  | i when Char.equal i.[0] '$' && not (Language.Token.is_unqualified_var i) ->
      raise (Failure ("Lex error: invalid dollar name: '" ^ i ^ "'"))
  | i -> IDENT i

(* A word, or `^` and a word, with a character outside ASCII, by what the editor
   takes it for: `Ćtr` is a constructor, and a word with U+00A0 no name. *)
let name ~ascii word =
  let open Language.Token in
  if String.for_all word ~f:(fun c -> Char.to_int c < 128) then ascii word
  else if is_livelit word then LIVELIT_IDENT word
  else if is_unqualified_var word then IDENT word
  else if is_ctr word then CONSTRUCTOR_IDENT word
  else raise (Failure ("Lex error: no name for the editor: '" ^ word ^ "'"))

let advance_line lexbuf =
  let pos = lexbuf.lex_curr_p in
  let pos' = { pos with
    pos_bol = lexbuf.lex_curr_pos;
    pos_lnum = pos.pos_lnum + 1
  } in
  lexbuf.lex_curr_p <- pos'

(* The lexer consumes a comment or a string at once. Keep diagnostics for the
   following token on the correct line (including CRLF input). *)
let advance_lines lexbuf text =
  let n = String.length text in
  let rec lines i count bol =
    if i >= n then (count, bol) else
    match text.[i] with
    | '\r' when i + 1 < n && Char.equal text.[i + 1] '\n' ->
        lines (i + 2) (count + 1) (i + 2)
    | '\r' | '\n' -> lines (i + 1) (count + 1) (i + 1)
    | _ -> lines (i + 1) count bol
  in
  let count, bol = lines 0 0 0 in
  if count > 0 then begin
    let pos = lexbuf.lex_curr_p in
    lexbuf.lex_curr_p <- { pos with
      pos_lnum = pos.pos_lnum + count;
      pos_bol = pos.pos_cnum - n + bol }
  end

(* The editor has only `\n` for the end of a line. *)
let between_quotes s =
  Util.StringUtil.unix_linebreaks (String.sub s ~pos:1 ~len:(String.length s - 2))

let parse_float_string s = 
  try
    let f = float_of_string s in
    f
  with
    | Failure _ -> print_endline ("Parse Float String Lexing Error On: " ^ s); 0.0

}
(* TODO We don't yet support negative floats in MakeTerm *)
(* Require leading digits before dot or exponent; no sign in the exponent
   because the editor splits `-` as an operator token. *)
let float =
  ['0'-'9']+ '.' ['0'-'9']* (['e' 'E'] ['0'-'9']+)?
  | ['0'-'9']+ ['e' 'E'] ['0'-'9']+
(* negative ints are done through unop *)
let int = ['0'-'9'] ['0'-'9']*

(* As Token.is_string and Token.is_quoted_label: a backslash is a character like any other. *)
let string = '"' [^ '"']* '"'
let quoted_label = '`' [^ '`']* '`'

let newline = '\r' | '\n' | "\r\n"

let whitespace = [' ' '\t']+

(* Names may contain Unicode: every non-ASCII character is a name character
   except the operator whitelist (Token.unicode_operator_chars in haz3lcore).
   ocamllex is byte-oriented with no Unicode property support, but the rule is
   now a fixed list rather than a property test, so we can spell it out in
   UTF-8: accept well-formed multi-byte sequences and subtract the five
   whitelisted operators, all of which happen to lead with 0xE2.

     e2 88 88  U+2208 IN
     e2 89 a0  U+2260 NOT EQUAL TO
     e2 89 ae  U+226E NOT LESS-THAN
     e2 89 af  U+226F NOT GREATER-THAN
     e2 8a 86  U+2286 SUBSET OF OR EQUAL TO

   Those five therefore fall through to the error rule here, matching the
   editor, which treats them as operators with no form rather than as names.

   Spelling out UTF-8 also narrows names from "any byte >= 0x80" to
   well-formed sequences, so malformed input now raises a lex error instead
   of lexing as a name. The editor's regexes work on decoded codepoints, so
   malformed bytes were never a name there either.

   The hole markers are subtracted for the same reason: the implicit-hole
   marker `¿` (c2 bf) and the operator-hole marker `⧖` (e2 a7 96). The
   editor puts them in neither class, so each is always its own token
   there, and the QUESTION and CONCAVE_HOLE rules below must win over
   `identifier` even when a marker abuts a name (`x¿`, `x⧖y`). Without
   the subtraction the fast path would lex that as one IDENT and silently
   disagree with the editor.

   ocamllex cannot test the case of a multi-byte character, nor whether it is
   a blank like U+00A0. So `name` below asks the editor's Token what a word
   with such a character is. *)
let cont = ['\128'-'\191']
let utf8_2 = ['\195'-'\223'] cont | '\194' (cont # ['\191'])
let utf8_4 = ['\240'-'\244'] cont cont cont
let utf8_3 =
    (['\224'-'\239'] # ['\226']) cont cont
  | '\226' (cont # ['\136' '\137' '\138' '\167']) cont
  | '\226' '\136' (cont # ['\136'])
  | '\226' '\137' (cont # ['\160' '\174' '\175'])
  | '\226' '\138' (cont # ['\134'])
  | '\226' '\167' (cont # ['\150'])
let nonascii = utf8_2 | utf8_3 | utf8_4
let name_start = ['a'-'z' '_'] | nonascii
let name_rest = ['a'-'z' 'A'-'Z' '0'-'9' '_'] | nonascii
(* `'` continues a name but does not start one, as in the editor. *)
let var_rest = name_rest | '\''
(* Token.is_unqualified_var also accepts a dollar before a name of
   either case, even outside derivation quotations. *)
let identifier = (name_start | '$' (name_start | ['A'-'Z'])) var_rest*
let constructor_ident = ['A'-'Z'] var_rest*
let sexp_string = '`' [^'`']* '`'
let ints = ['0'-'9']+
let projector_invoke = "^^" ['a'-'z' 'A'-'Z' '0'-'9' '_']+
(* Same name alphabet as `identifier`, minus `'`, matching Token.is_livelit:
   `^é` is a livelit in the editor, so it must be one token here too. *)
let livelit_ident = '^' name_start name_rest*
let comment = '#' [^ '#']* '#'
(* Face-shaped invalid tiles (same set as AST.invalid_token_examples).
   Exact matches so Menhir can round-trip MakeTerm Invalids; longest-match
   keeps these ahead of `?`/`_`/`o`/unknown `^`. *)
let invalid_face =
  "^o^" | "^_^" | "^w^" | "o^o" | "?_?" | "$_$"

rule raw_token =
    parse 
    | invalid_face as s { INVALID s }
    | whitespace { raw_token lexbuf }
    | comment as text { advance_lines lexbuf text; raw_token lexbuf }
    | newline { advance_line lexbuf; raw_token lexbuf }
    | ints as i { INT (Bigint.of_string i) }
    | float as f { FLOAT (parse_float_string f )}
    | string as s { advance_lines lexbuf s; STRING (between_quotes s) }
    | quoted_label as l { advance_lines lexbuf l; QUOTED_LABEL (between_quotes l) }
    | projector_invoke as p { PROJECTOR_INVOKE p }
    | livelit_ident as l { name l ~ascii:(fun l -> LIVELIT_IDENT l) }
    | "true" { TRUE }
    | "false" { FALSE }
    | "module" { MODULE }
    | "let" { LET }
    | "in" { IN }
    | "end" { END }
    | "fun" { FUN }
    | "case" { CASE }
    | "if" { IF }
    | "then" { THEN }
    | "else" { ELSE }
    | "[" { push_delim '['; OPEN_SQUARE_BRACKET }
    | "]" { pop_delim (); CLOSE_SQUARE_BRACKET }
    | "(" { push_delim '('; OPEN_PAREN }
    | ")" { pop_delim (); CLOSE_PAREN }
    | "{{{" { push_delim 't'; OPEN_TRIPLE_CURLY }
    | "}}}" { pop_delim (); CLOSE_TRIPLE_CURLY }
    | "{" { push_delim '{'; OPEN_CURLY }
    | "}" { pop_delim (); CLOSE_CURLY }
    | "->" { DASH_ARROW }
    | "=>" { EQUAL_ARROW }
    | "=" { SINGLE_EQUAL }
    | "..." { TUPLE_EXTENSION }
    | ".." { DOUBLE_DOT }
    | "." { DOT }
    (* Poly ops*)
    | "==" { DOUBLE_EQUAL }
    | "!=" { NOT_EQUAL }
    (* Int ops*)
    | "+" { PLUS }
    | "-" { MINUS }
    | "*" { TIMES }
    | "/" { DIVIDE }
    | "**" {POWER}
    | "<" { LESS_THAN}
    | "<<" { ERROR_HOLE }
    | "<=" { LESS_THAN_EQUAL }
    | ">" { GREATER_THAN }
    | ">=" { GREATER_THAN_EQUAL }
    (* Float ops *)
    | "+." { PLUS_FLOAT }
    | "-." { MINUS_FLOAT }
    | "*." { TIMES_FLOAT }
    | "/." { DIVIDE_FLOAT }
    | "**." {POWER_FLOAT}
    | "<." { LESS_THAN_FLOAT}
    | "<=." { LESS_THAN_EQUAL_FLOAT }
    | ">." { GREATER_THAN_FLOAT }
    | ">=." { GREATER_THAN_EQUAL_FLOAT }
    | "==." { DOUBLE_EQUAL_FLOAT }
    | "!=." { NOT_EQUAL_FLOAT }
    (* String Ops *)
    | "++" { STRING_CONCAT }
    (* Bool ops *)
    | "&&" { L_AND }
    | "||" { L_OR }
    | "!" { L_NOT }
    | "|" { TURNSTILE }
    | "," { COMMA }
    | ":" { COLON }
    (* Types *)
    | "SInt" { SINT_TYPE }
    | "Nat" { NAT_TYPE }
    | "Int" { INT_TYPE }
    | "Float" { FLOAT_TYPE }
    | "Bool" { BOOL_TYPE }
    | "String" { STRING_TYPE }
    | "Void" { VOID_TYPE }
    | "Unknown" { UNKNOWN }
    | "Internal" { INTERNAL }
    (* DHExp Annotations *)
    | "()" { UNIT }
    (* Filters *)
    | "pause" {PAUSE}
    | "debug" {DEBUG}
    | "hide" {HIDE}
    | "eval" {EVAL}
    (* Other *)
    | ";" { semi_token () }
    | "test" { test_token () }
    | "hint" { hint_token () }
    | "|>" { PIPELINE }
    | "::" { CONS }
    | "@<" {TYP_AP_SYMBOL}
    | "@" {AT_SYMBOL}
    | "?" | "??" | "?a" {QUESTION}
    | "\xc2\xbf" {QUESTION} (* ¿ implicit-hole marker (TextRoundtrip) *)
    | "\xe2\xa7\x96" {CONCAVE_HOLE} (* ⧖ concave-grout marker: an OPERATOR hole *)
    | "_" {WILD}
    | "use" {USE}
    | "fix" {FIX}
    | "typfun" {TYP_FUN}        (* value-level type abstraction *)
    | "abs" {TYP_ABS}     (* type-level type function (TypAbs) *)
    | "type" {TYP}
    | "~" {TILDE}
    | "/~" {SLASH_TILDE}
    | "?t" {T_TYP}
    | "?p" {P_PAT}
    | "?tp" {TP_TPAT}
    | "?e" {E_EXP}
    | "named_fun" {NAMED_FUN}
    | "poly" {POLY}
    | "rec" {REC}
    | identifier as i { name i ~ascii:ident_or_keyword }
    | constructor_ident as i { name i ~ascii:(fun i -> CONSTRUCTOR_IDENT i) }
    | eof { EOF }
    | _ { raise (Failure ("Lex error: unknown char: '" ^ Lexing.lexeme lexbuf ^ "'")) }

{
(* A number whose token does not say how it was spelled, `007` or `1.`. *)
let spelling_lost text = function
  | INT i -> not (String.equal text (Language.Atom.to_literal (Int i)))
  | FLOAT f -> not (String.equal text (Language.Atom.to_literal (Float f)))
  | _ -> false

(* The parser's token, or a failure where a gap, or its lack, makes the editor
   read other tokens than these. After a dot is a label's place, where the
   editor keeps a number as it is spelled. *)
let token ~is_potential_token lexbuf =
  let token = raw_token lexbuf in
  let text = lexeme lexbuf in
  let last, last_end, fact_name, label = !last_token in
  if gap_matters ~is_potential_token ~gap:(lexeme_start lexbuf > last_end) last text then
    raise (Failure ("Lex error: the editor reads '" ^ last ^ "' and '" ^ text ^ "' otherwise here"));
  if label && spelling_lost text token then
    raise (Failure ("Lex error: the editor keeps the spelling of the label '" ^ text ^ "'"));
  (* Dropping a projector in the grammar would turn its contents into
     a fact name or a selected field. A refractor such as a probe only
     decorates the token and leaves the name bare. *)
  let fact_name =
    match token with
    | THEOREM -> true
    | PROJECTOR_INVOKE trigger when fact_name || label && in_selection () ->
      let kind = Option.bind (Language.Token.of_projector_invoke_base trigger)
        ~f:Language.ProjectorKind.of_name_opt in
      if Option.exists kind ~f:Language.ProjectorKind.is_refractor then fact_name
      else raise (Failure "Lex error: projector in place of a name")
    | OPEN_PAREN when fact_name -> Option.is_some (Language.Token.of_projector_invoke last)
    (* Only a theorem introduces a fact name. Apart from transparent wrappers,
       the next token consumes that position. *)
    | _ -> false in
  last_token := (text, lexeme_end lexbuf, fact_name, projects ~label token);
  token
}
