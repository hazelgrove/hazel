{
open Lexing
let two_comments = ref false
let block_bytes = ref 0
}

(* Only raw pairs count inside a block. Remember the depth at the first
   line break for the proposed completion if the outer block never closes. *)
rule block depth first = parse
  | "#(" { block (depth + 1) first lexbuf }
  | ")#" { if depth = 1 then 0 else block (depth - 1) first lexbuf }
  | ['\n' '\r'] { block depth (if first = 0 then depth else first) lexbuf }
  | eof { if first = 0 then depth else first }
  | _ { block depth first lexbuf }

and line = parse
  | [^ '\n' '\r']* { Lexing.lexeme lexbuf }

and legacy = parse
  | [^ '#']* '#' | [^ '#' '\r' '\n']* { Lexing.lexeme lexbuf }

and body = parse
  | '(' {
      (* Both readers scan strings. Speculate on a copy of the cursor so
         an unmatched opener never consumes the next line. *)
      let probe = {lexbuf with lex_curr_pos = lexbuf.lex_curr_pos} in
      let missing = block 1 0 probe in
      block_bytes := !block_bytes + probe.lex_curr_pos - lexbuf.lex_curr_pos;
      if missing = 0 then begin
        lexbuf.lex_curr_pos <- probe.lex_curr_pos;
        lexbuf.lex_curr_p <- probe.lex_curr_p;
        (Lexing.lexeme lexbuf, 0)
      end else ("(" ^ line lexbuf, missing)
    }
  | "" { (line lexbuf, 0) }

and after_hash = parse
  | "" { if !two_comments then body lexbuf else (legacy lexbuf, 0) }

and next = parse
  | '#' { "#" ^ fst (after_hash lexbuf) }
  | ('"' [^ '"']* '"'
  | '`' [^ '`']* '`'
  | ['"' '`']
  | [' ' '\t' '\n' '\r']
  | [^ '#' '"' '`' ' ' '\t' '\n' '\r']+)
    { Lexing.lexeme lexbuf }
  | eof { "" }

{
let has_hash text = String.contains text '#'

(* A one-byte gap between tokens is already one piece, even a lone
   opening hash. No need to start a lexer for each space. *)
let split text =
  if String.length text = 1 then [text] else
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
