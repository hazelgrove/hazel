(* Longest match: a closing hash anywhere wins over recovery at the
   first line boundary. Menhir has already consumed the opening hash.
   Reading the editor's text, only look for it outside other quotes. *)
let body = [^ '#']* '#' | [^ '#' '\r' '\n']*

rule after_hash = parse
  | body as text { text }

and next = parse
  | ('#' body
  | '"' [^ '"']* '"'
  | '`' [^ '`']* '`'
  | ['"' '`']
  | [' ' '\t' '\n' '\r']
  | [^ '#' '"' '`' ' ' '\t' '\n' '\r']+)
    { Lexing.lexeme lexbuf }
  | eof { "" }

{
let split text =
  let lexbuf = Lexing.from_string text in
  let rec go rev =
    match next lexbuf with
    | "" -> List.rev rev
    (* The editor keeps a bare quote on its own when cutting an
       existing run. On input it opens a literal for the remaining
       keystrokes, so keep that text together as before. *)
    | "\"" | "`" ->
        let i = Lexing.lexeme_start lexbuf in
        List.rev (String.drop_prefix text i :: rev)
    | piece -> go (piece :: rev)
  in
  go []
}
