exception Mismatch;
let bail_note: ref(option(string));
type tok = {
  gap: string,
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
   has other tokens. With `as_file` a word may touch what typing would join to
   it, as Menhir reads the `in` of `let x=1 in^x`. */
let as_typed:
  (~as_file: bool=?, ~place: Form.Expansion.place, Segment.t) =>
  option(Segment.t);
