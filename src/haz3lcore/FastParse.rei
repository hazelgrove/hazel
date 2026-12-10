exception Mismatch;
let bail_note: ref(option(string));
let note: string => unit;
type tok = {
  gap: string,
  text: string,
};
let lex_with_gaps: string => option((list(tok), string));
let gap_pieces: string => list(Piece.t);
type materialize = (string, Segment.t) => option(Piece.t);
let weave:
  (
    ~materialize: materialize,
    ~collect_refractors: bool,
    list(tok),
    Segment.t
  ) =>
  (Segment.t, list((Util.Id.t, string)));
type parsed = {
  segment: Segment.t,
  refractors: list((Util.Id.t, string)),
};
let attempt:
  (~materialize: materialize, ~collect_refractors: bool, string) =>
  option(parsed);
let strip_appended_hole: Segment.t => option(Segment.t);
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
