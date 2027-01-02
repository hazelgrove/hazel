exception Mismatch;
/* Menhir's lexer and parser, which read text as the editor does or fail */
let token: Lexing.lexbuf => MenhirParser.Parser.token;
let parse_program: string => MenhirParser.AST.exp;
let bail_note: ref(option(string));
type tok = {
  gap: string,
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
/* Convert Menhir's parse directly, retaining the source's hole tokens. */
let term_of_lexed: lexed => option(Language.Exp.t);
/* Restore source gaps and refractor triggers in a bare segment (with
   projectors expanded and refractor triggers absent), unwrapping only the
   editor-added grouping parentheses recorded in `grouping_parens`. Returns
   the woven segment together with the IDs of editor-synthesized grouts that
   have no marker in the source (measured at zero width), or None if the
   source cannot be lexed or does not match the segment. */
let with_source_gaps:
  (~grouping_parens: Util.Id.Set.t=?, string, Segment.t) =>
  option((Segment.t, Util.Id.Set.t));
type materialize = (string, Segment.t) => option(Piece.t);
/* Whether two float tokens spell the same float */
let float_equal_toks: (string, string) => bool;
type target;
let group_targets:
  (~sort: Sort.t, list(target), Segment.t) => option(Segment.t);
type parsed = {
  segment: Segment.t,
  refractors: list((Util.Id.t, string)),
  /* Token indices in `lex_with_gaps` of refractor triggers that were replaced
     by a later-closing trigger targeting the same root id. */
  dropped_refractors: Core.Int.Set.t,
  /* Tile IDs of grouping parentheses inserted by `group_targets`. */
  grouping_parens: Util.Id.Set.t,
  targets: list(target),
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
/* A parsed segment as typing its text at `place` would give it, or None if that
   has other tokens. */
let as_typed: (~place: Form.Expansion.place, Segment.t) => option(Segment.t);
