exception Mismatch;
let bail_note: ref(option(string));
type tok = {
  gap: string,
  text: string,
};
type materialize = (string, Segment.t) => option(Piece.t);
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
let reads_as_typed: (~place: Form.Expansion.place, Segment.t) => bool;
