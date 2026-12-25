exception Mismatch;
let bail_note: ref(option(string));
type tok = {
  gap: string, /* whitespace and comments between the token before and this */
  text: string,
};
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
/* The tokens of a text, and the gap after the last. None if a string, a comment
   or a quoted label is left open in it. */
let lex_with_gaps: string => option((list(tok), string));
