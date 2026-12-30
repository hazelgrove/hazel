exception Mismatch;
/* Menhir's lexer and parser, which read text as the editor does or fail */
let token: Lexing.lexbuf => MenhirParser.Parser.token;
let parse_program: string => MenhirParser.AST.exp;
let bail_note: ref(option(string));
type tok = {
  gap: string, /* whitespace and comments between the token before and this */
  text: string,
};
type lexed = {
  toks: list(tok),
  trailing_gap: string,
  /* the same tokens as Menhir reads them */
  for_menhir: list(MenhirParser.Interface.located_token),
};
/* A program's tokens as Menhir's lexer cuts them, each with the space and
   comments before it, and what follows the last. None if it can't lex it. */
let lex_with_gaps: string => option(lexed);
type materialize = (string, Segment.t) => option(Piece.t);
/* Whether two float tokens spell the same float */
let float_equal_toks: (string, string) => bool;
type parsed = {
  segment: Segment.t,
  refractors: list((Util.Id.t, string)),
};
let parsed_of_text:
  (
    ~materialize: materialize=?,
    ~loading: bool=?,
    ~collect_refractors: bool=?,
    ~root: Sort.t,
    string
  ) =>
  Core.result(parsed, string);
let of_text:
  (
    ~materialize: materialize=?,
    ~collect_refractors: bool=?,
    ~root: Sort.t,
    string
  ) =>
  option(Segment.t);
/* The tokens of a text, and the gap after the last. Unlike [lex_with_gaps],
   an unrecognized character becomes a token rather than failing; None only if
   a string, a comment or a quoted label is left open. */
let lex_tokens: string => option((list(tok), string));
/* A parsed segment as typing its text at `place` would give it, or None if that
   has other tokens. */
let as_typed: (~place: Form.Expansion.place, Segment.t) => option(Segment.t);
